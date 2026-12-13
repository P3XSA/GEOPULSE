install.packages(c("rpart", "ranger"))


library(data.table)
library(here)
library(rpart)
library(ranger)

set.seed(42)
dir.create(here("outputs", "tables"), recursive = TRUE, showWarnings = FALSE)
dir.create(here("outputs", "models"), recursive = TRUE, showWarnings = FALSE)

#Load Phase 03 data and define the temporal split
votes <- as.data.table(readRDS(here("data", "processed", "model_data.rds")))

num_features <- c("us_alignment", "china_alignment", "russia_alignment",
                  "recent_us_alignment", "diplomatic_shift", "abstention_rate",
                  "non_participation_rate", "topic_alignment", "history_count",
                  "topic_history_count")
required <- c("undl_id", "ms_code", "date", "year", "topic", "aligned", num_features)
stopifnot(all(required %in% names(votes)))
stopifnot(all(votes$aligned %in% c(0, 1)))
stopifnot(all(votes$year %in% 2010:2025))
stopifnot(anyDuplicated(votes[, .(undl_id, ms_code)]) == 0L)
train_raw <- votes[year %in% 2010:2021]
valid_raw <- votes[year %in% 2022:2023]
# No test outcomes are used for fitting, tuning or selection.
stopifnot(nrow(train_raw) > 0L, nrow(valid_raw) > 0L)
stopifnot(length(unique(train_raw$aligned)) == 2L,
          length(unique(valid_raw$aligned)) == 2L)
stopifnot(length(intersect(train_raw$undl_id, valid_raw$undl_id)) == 0L)

split_summary <- data.table(
  Split = c("Training", "Validation", "Test (reserved)"),
  Period = c("2010-2021", "2022-2023", "2024-2025"),
  Observations = c(nrow(train_raw), nrow(valid_raw),
                   nrow(votes[year %in% 2024:2025]))
)
print(split_summary)
fwrite(split_summary, here("outputs", "tables", "classification_split_summary.csv"))
rm(votes)


#Training-only preprocessing
# Median imputation preserves observations with unavailable history.
# Missingness indicators distinguish imputed from observed values.
# A missing or previously unseen topic uses a training-defined fallback.
apply_preprocessor <- function(data, pp) {
  result <- data.frame(row.names = seq_len(nrow(data)))
  for (nm in pp$numeric) {
    value <- as.numeric(data[[nm]])
    missing <- !is.finite(value)
    value[missing] <- pp$medians[[nm]]
    result[[nm]] <- value
    result[[paste0(nm, "_missing")]] <- as.integer(missing)
  }
  topic <- as.character(data[["topic"]])
  topic[is.na(topic) | !topic %in% pp$topic_levels] <- pp$topic_fallback
  result$topic <- factor(topic, levels = pp$topic_levels)
  if (!is.null(pp$keep)) result <- result[, pp$keep, drop = FALSE]
  result
}

fit_preprocessor <- function(data, numeric) {
  medians <- vapply(numeric, function(nm) {
    x <- as.numeric(data[[nm]])
    x <- x[is.finite(x)]
    if (!length(x)) stop(paste("No training history for feature:", nm))
    median(x)
  }, numeric(1))
  topics <- as.character(data$topic)
  topics <- topics[!is.na(topics) & nzchar(topics)]
  stopifnot(length(topics) > 0L)
  levels <- sort(unique(topics))
  fallback <- if ("Other" %in% levels) "Other" else names(sort(table(topics), decreasing = TRUE))[1]
  pp <- list(numeric = numeric, medians = medians, topic_levels = levels,
             topic_fallback = fallback, keep = NULL)
  x <- apply_preprocessor(data, pp)
  # Constant training predictors cannot help a classifier.
  pp$keep <- names(x)[vapply(x, function(z) length(unique(z)) > 1L, logical(1))]
  stopifnot(length(pp$keep) > 0L)
  pp
}

pp <- fit_preprocessor(train_raw, num_features)
x_train <- apply_preprocessor(train_raw, pp)
x_valid <- apply_preprocessor(valid_raw, pp)
y_train <- as.integer(train_raw$aligned)
y_valid <- as.integer(valid_raw$aligned)
train_df <- x_train
train_df$aligned <- factor(y_train, levels = c(0, 1),
                           labels = c("Not_aligned", "Aligned"))
stopifnot(!anyNA(x_train), !anyNA(x_valid))
prevalence <- mean(y_train)
class_weights <- c(Not_aligned = 1, Aligned = (1 - prevalence) / prevalence)

prep_summary <- data.table(Feature = num_features,
                           Training_Median = unname(pp$medians[num_features]),
                           Training_Missing = vapply(num_features, function(nm)
                             sum(!is.finite(as.numeric(train_raw[[nm]]))), integer(1)))
fwrite(prep_summary, here("outputs", "tables", "classification_preprocessing.csv"))
cat("\nTraining prevalence:", round(prevalence, 4), "\n")
cat("Predictor count after preprocessing:", ncol(x_train), "\n")


#Evaluation helpers
# Positive class = Aligned. Average precision is a stepwise PR summary.
# All validation threshold decisions maximise F1; ties use balanced
# accuracy then closeness to 0.50. Probabilities are not calibrated here.
safe_div <- function(a, b) if (b > 0) a / b else 0

classification_metrics <- function(y, p, threshold = 0.5) {
  stopifnot(length(y) == length(p), length(y) > 0L,
            all(y %in% c(0, 1)), all(is.finite(p)),
            all(p >= 0 & p <= 1))
  pred <- as.integer(p >= threshold)
  tp <- sum(y == 1 & pred == 1)
  tn <- sum(y == 0 & pred == 0)
  fp <- sum(y == 0 & pred == 1)
  fn <- sum(y == 1 & pred == 0)
  precision <- safe_div(tp, tp + fp)
  recall <- safe_div(tp, tp + fn)
  specificity <- safe_div(tn, tn + fp)
  data.table(Threshold = threshold, Accuracy = (tp + tn) / length(y),
             Precision = precision, Recall = recall, Specificity = specificity,
             F1 = safe_div(2 * precision * recall, precision + recall),
             Balanced_Accuracy = (recall + specificity) / 2,
             TP = tp, TN = tn, FP = fp, FN = fn)
}

probability_metrics <- function(y, p) {
  positives <- sum(y == 1)
  negatives <- sum(y == 0)
  auc <- NA_real_
  ap <- NA_real_
  if (positives > 0 && negatives > 0) {
    ranks <- rank(p, ties.method = "average")
    auc <- (sum(ranks[y == 1]) - positives * (positives + 1) / 2) /
      (positives * negatives)
    ord <- order(p, decreasing = TRUE)
    ends <- cumsum(rle(p[ord])$lengths)
    tp <- cumsum(y[ord] == 1)[ends]
    recall <- tp / positives
    precision <- tp / ends
    ap <- sum(diff(c(0, recall)) * precision)
  }
  data.table(ROC_AUC = auc, Average_Precision = ap,
             Brier = mean((y - p)^2))
}

threshold_grid <- seq(0.05, 0.95, by = 0.025)
choose_threshold <- function(y, p) {
  results <- rbindlist(lapply(threshold_grid, function(t)
    classification_metrics(y, p, t)))
  results[, Distance := abs(Threshold - 0.5)]
  setorder(results, -F1, -Balanced_Accuracy, Distance, Threshold)
  results$Threshold[1]
}

score_candidate <- function(name, configuration, p, threshold = NULL) {
  if (is.null(threshold)) threshold <- choose_threshold(y_valid, p)
  cbind(data.table(Model = name, Configuration = configuration),
        classification_metrics(y_valid, p, threshold),
        probability_metrics(y_valid, p))
}


#Simple benchmarks
# Constant probability is the training prevalence. At 0.50 it
# predicts the training majority class.
p_majority <- rep(prevalence, length(y_valid))
# Historical alignment uses only earlier years. For missing history,
# use the overall training prevalence rather than a future statistic.
p_history <- as.numeric(valid_raw$us_alignment)
p_history[!is.finite(p_history)] <- prevalence
majority_result <- score_candidate("Majority class", "Training prevalence", p_majority, 0.5)
history_result <- score_candidate("Historical alignment", "Previous years", p_history)

#Logistic regression 
cat("\nLOGISTIC REGRESSION\n")
logistic <- glm(aligned ~ ., data = train_df, family = binomial(),
                control = glm.control(maxit = 50))
if (!logistic$converged) warning("Logistic regression did not converge; review before interpreting.")
p_logistic <- as.numeric(predict(logistic, newdata = x_valid, type = "response"))
logistic_result <- score_candidate("Logistic regression", "Unweighted GLM", p_logistic)
print(logistic_result)


#Decision tree and pruning
cat("\n--- DECISION TREE TUNING ---\n")
# Grow on training only, then evaluate pruned versions on validation.
tree_full <- rpart(aligned ~ ., data = train_df, method = "class",
                   control = rpart.control(cp = 0.0005, minsplit = 100,
                                           minbucket = 30, maxdepth = 15, xval = 0))
cp_grid <- c(0.0005, 0.001, 0.003, 0.01)
tree_candidates <- vector("list", length(cp_grid))
tree_scores <- vector("list", length(cp_grid))
for (i in seq_along(cp_grid)) {
  fit <- prune(tree_full, cp = cp_grid[i])
  p <- as.numeric(predict(fit, newdata = x_valid, type = "prob")[, "Aligned"])
  tree_candidates[[i]] <- list(model = fit, p = p)
  tree_scores[[i]] <- score_candidate("Decision tree", paste0("cp=", cp_grid[i]), p)
}
tree_tuning <- rbindlist(tree_scores)
best_tree <- order(-tree_tuning$F1, -tree_tuning$Average_Precision,
                   -cp_grid)[1]
tree <- tree_candidates[[best_tree]]$model
p_tree <- tree_candidates[[best_tree]]$p
tree_result <- tree_tuning[best_tree]
print(tree_tuning)
rm(tree_candidates, tree_scores, tree_full)


#Random forest and hyperparameter tuning 
cat("\n RANDOM FOREST TUNING \n")
# Modest candidate grid to keep runtime practical on student laptops.
# Candidate 3 tests upweighting the minority class; validation remains
# unweighted so performance reflects the observed voting distribution.
threads <- 2L # Increase if your computer has sufficient resources.
forest_grid <- data.table(
  mtry = pmin(c(max(1L, floor(sqrt(ncol(x_train)))), 8L, 8L), ncol(x_train)),
  min_node_size = c(20L, 50L, 50L),
  weighted = c(FALSE, FALSE, TRUE)
)
forest_scores <- vector("list", nrow(forest_grid))
best_forest_f1 <- -Inf
best_forest_ap <- -Inf
forest <- NULL
p_forest <- NULL
best_forest <- NA_integer_
for (i in seq_len(nrow(forest_grid))) {
  cfg <- forest_grid[i]
  label <- sprintf("mtry=%d; min.node.size=%d; weighted=%s",
                   cfg$mtry, cfg$min_node_size, cfg$weighted)
  cat("Training candidate", i, "of", nrow(forest_grid), ":", label, "\n")
  fit <- ranger(aligned ~ ., data = train_df, probability = TRUE,
                num.trees = 200L, mtry = cfg$mtry,
                min.node.size = cfg$min_node_size,
                class.weights = if (cfg$weighted) unname(class_weights) else NULL,
                importance = "impurity", respect.unordered.factors = "order",
                num.threads = threads, seed = 42L + i)
  p <- as.numeric(predict(fit, data = x_valid, num.threads = threads)$predictions[, "Aligned"])
  result <- score_candidate("Random forest", label, p)
  forest_scores[[i]] <- result
  if (result$F1 > best_forest_f1 ||
      (result$F1 == best_forest_f1 && result$Average_Precision > best_forest_ap)) {
    best_forest_f1 <- result$F1
    best_forest_ap <- result$Average_Precision
    best_forest <- i
    forest <- fit
    p_forest <- p
  }
  rm(fit)
  invisible(gc())
}
forest_tuning <- rbindlist(forest_scores)
forest_result <- forest_tuning[best_forest]
print(forest_tuning)


#Select the best classifier using validation ONLY
validation_summary <- rbindlist(list(majority_result, history_result,
                                     logistic_result, tree_result, forest_result))
setorder(validation_summary, -F1, -Average_Precision)
learned_names <- c("Logistic regression", "Decision tree", "Random forest")
champion <- validation_summary[Model %in% learned_names]$Model[1]
thresholds <- setNames(validation_summary$Threshold, validation_summary$Model)
cat("\n--- VALIDATION MODEL COMPARISON ---\n")
print(validation_summary)
cat("Selected learned classifier:", champion, "\n")
cat("Highest validation F1 across all models:", validation_summary$Model[1], "\n")


#Save trained models and validation evidence
# Keep models fitted on training years only. Do not refit after tuning;
# this preserves the relationship between validation and thresholds.
# Phase 07 will load these frozen models and score the reserved test set.
bundle <- list(
  preprocessor = pp,
  apply_preprocessor = apply_preprocessor,
  models = list("Logistic regression" = logistic,
                "Decision tree" = tree, "Random forest" = forest),
  thresholds = thresholds,
  training_prevalence = prevalence,
  champion = champion,
  training_years = 2010:2021,
  validation_years = 2022:2023,
  test_years = 2024:2025,
  positive_class = "Aligned",
  validation_summary = validation_summary,
  logistic_converged = logistic$converged
)
saveRDS(bundle, here("outputs", "models", "classification_models.rds"))
fwrite(validation_summary, here("outputs", "tables", "classification_validation_summary.csv"))
fwrite(tree_tuning, here("outputs", "tables", "classification_tree_tuning.csv"))
fwrite(forest_tuning, here("outputs", "tables", "classification_forest_tuning.csv"))

validation_predictions <- valid_raw[, .(undl_id, ms_code, date, year, topic, aligned)]
validation_predictions[, `:=`(p_majority = p_majority, p_history = p_history,
                              p_logistic = p_logistic, p_tree = p_tree,
                              p_forest = p_forest)]
fwrite(validation_predictions, here("outputs", "tables", "classification_validation_predictions.csv"))

importance <- data.table(Feature = names(forest$variable.importance),
                         Importance = as.numeric(forest$variable.importance))
setorder(importance, -Importance)
fwrite(importance, here("outputs", "tables", "classification_forest_importance.csv"))
# Impurity importance is exploratory, not causal, and may favor
# continuous predictors. Phase 07 can assess permutation importance.

writeLines(capture.output(sessionInfo()),
           here("outputs", "models", "classification_session_info.txt"))
cat("\nCLASSIFICATION TRAINING COMPLETED\n")
cat("Selected classifier:", champion, "\n")
cat("Models saved in outputs/models/classification_models.rds\n")
cat("Test years 2024-2025 have not been scored.\n")