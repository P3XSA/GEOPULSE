library(data.table)
library(here)
library(ggplot2)
library(scales)
library(rpart)
library(ranger)

set.seed(42)
for (folder in c("tables", "figures")) {
  dir.create(here("outputs", folder), recursive = TRUE, showWarnings = FALSE)
}
model_path <- here("outputs", "models", "classification_models.rds")
if (!file.exists(model_path)) stop("Complete 06_classification.R first: saved model bundle not found.")
b <- readRDS(model_path)
votes <- as.data.table(readRDS(here("data", "processed", "model_data.rds")))
required <- c("undl_id", "ms_code", "date", "year", "topic", "aligned", b$preprocessor$numeric)
missing_columns <- setdiff(required, names(votes))
if (length(missing_columns)) stop("Missing columns: ", paste(missing_columns, collapse = ", "))
stopifnot(identical(as.integer(b$test_years), 2024:2025),
          !length(intersect(b$test_years, c(b$training_years, b$validation_years))))
test <- votes[year %in% b$test_years]
stopifnot(nrow(test) > 0L, all(test$aligned %in% c(0, 1)),
          anyDuplicated(test[, .(undl_id, ms_code)]) == 0L,
          !length(intersect(test$undl_id, votes[year %in% c(b$training_years, b$validation_years), undl_id])))
rm(votes)
# Reuse exactly the preprocessing parameters learned on training years.
# Recreate the Phase 06 helper explicitly to avoid depending on a saved
# function's original global environment.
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

x <- apply_preprocessor(test, b$preprocessor)
y <- as.integer(test$aligned)
stopifnot(!anyNA(x), length(unique(y)) == 2L)
model_names <- c("Majority class", "Historical alignment", "Logistic regression", "Decision tree", "Random forest")
stopifnot(all(model_names %in% names(b$thresholds)))
cat("\n--- INDEPENDENT TESTING ---\n")
cat("Validation-selected classifier:", b$champion, "\n")
cat("Test observations:", nrow(test), "\n")

# 1. Generate predictions using frozen models ----------------
p_history <- as.numeric(test$us_alignment)
p_history[!is.finite(p_history)] <- b$training_prevalence
probs <- setNames(list(
  rep(b$training_prevalence, nrow(test)),
  p_history,
  as.numeric(predict(b$models[["Logistic regression"]], newdata = x, type = "response")),
  as.numeric(predict(b$models[["Decision tree"]], newdata = x, type = "prob")[, "Aligned"]),
  as.numeric(predict(b$models[["Random forest"]], data = x, num.threads = 2L)$predictions[, "Aligned"])
), model_names)
stopifnot(all(vapply(probs, function(p) length(p) == length(y) && all(is.finite(p) & p >= 0 & p <= 1), logical(1))))

# 2. Metrics consistent with Phase 06 -------------------------
safe_div <- function(a, b) if (b > 0) a / b else 0
# Tied probability scores are evaluated together.
curve_points <- function(y, p) {
  ord <- order(p, decreasing = TRUE)
  ends <- cumsum(rle(p[ord])$lengths)
  tp <- cumsum(y[ord] == 1)[ends]
  fp <- ends - tp
  data.table(TPR = c(0, tp / sum(y == 1)),
             FPR = c(0, fp / sum(y == 0)),
             Recall = c(0, tp / sum(y == 1)),
             Precision = c(1, tp / ends))
}
metrics <- function(y, p, threshold) {
  predicted <- as.integer(p >= threshold)
  tp <- sum(y == 1 & predicted == 1)
  tn <- sum(y == 0 & predicted == 0)
  fp <- sum(y == 0 & predicted == 1)
  fn <- sum(y == 1 & predicted == 0)
  precision <- safe_div(tp, tp + fp)
  recall <- safe_div(tp, tp + fn)
  specificity <- safe_div(tn, tn + fp)
  auc <- ap <- NA_real_
  if (length(unique(y)) == 2L) {
    c <- curve_points(y, p)
    auc <- sum(diff(c$FPR) * (head(c$TPR, -1) + tail(c$TPR, -1)) / 2)
    ap <- sum(diff(c$Recall) * tail(c$Precision, -1))
  }
  data.table(Observations = length(y), Prevalence = mean(y), Threshold = threshold,
             Accuracy = mean(y == predicted), Precision = precision, Recall = recall,
             Specificity = specificity, F1 = safe_div(2 * precision * recall, precision + recall),
             Balanced_Accuracy = if (length(unique(y)) == 2L) (recall + specificity) / 2 else NA_real_,
             ROC_AUC = auc, Average_Precision = ap, Brier = mean((y - p)^2),
             TP = tp, TN = tn, FP = fp, FN = fn)
}
score <- function(idx) rbindlist(lapply(model_names, function(nm) {
  cbind(data.table(Model = nm), metrics(y[idx], probs[[nm]][idx], b$thresholds[[nm]]))
}))
summary <- score(seq_along(y))
summary[, Validation_Selected := Model == b$champion]
print(summary)
by_year <- rbindlist(lapply(sort(unique(test$year)), function(yr) {
  cbind(data.table(Year = yr), score(which(test$year == yr)))
}))
# Topic summaries with at least 100 observations; retain counts and prevalence.
topics <- test[, .N, by = topic][N >= 100 & !is.na(topic), topic]
by_topic <- rbindlist(lapply(topics, function(t) {
  cbind(data.table(Topic = t), score(which(test$topic == t)))
}))

# 3. Save predictions and evidence ---------------------------
save_table <- function(tab, filename) fwrite(tab, here("outputs", "tables", filename))
save_table(summary, "classification_test_summary.csv")
save_table(by_year, "classification_test_by_year.csv")
save_table(by_topic, "classification_test_by_topic.csv")
predictions <- copy(test[, .(undl_id, ms_code, date, year, topic, aligned)])
for (nm in model_names) {
  key <- gsub(" ", "_", tolower(nm))
  predictions[, (paste0("p_", key)) := probs[[nm]]]
  predictions[, (paste0("pred_", key)) := as.integer(probs[[nm]] >= b$thresholds[[nm]])]
}
save_table(predictions, "classification_test_predictions.csv")
validation <- copy(as.data.table(b$validation_summary))
comparison <- merge(validation[, .(Model, Validation_F1 = F1, Validation_AUC = ROC_AUC)],
                    summary[, .(Model, Test_F1 = F1, Test_AUC = ROC_AUC)], by = "Model")
comparison[, `:=`(F1_Change = Test_F1 - Validation_F1, AUC_Change = Test_AUC - Validation_AUC)]
save_table(comparison, "classification_validation_test_comparison.csv")


# 4. Calibration and confusion matrix data -------------------
calibration <- rbindlist(lapply(model_names, function(nm) {
  d <- data.table(p = probs[[nm]], y = y)
  d[, Bin := pmin(9L, floor(p * 10))]
  d[, .(Model = nm, Mean_Score = mean(p), Observed_Alignment = mean(y), Count = .N), by = Bin]
}))
save_table(calibration, "classification_calibration.csv")
confusion <- rbindlist(lapply(model_names, function(nm) {
  d <- summary[Model == nm]
  data.table(Model = nm, Actual = c("Not aligned", "Not aligned", "Aligned", "Aligned"),
             Predicted = c("Not aligned", "Aligned", "Not aligned", "Aligned"),
             Count = c(d$TN, d$FP, d$FN, d$TP))
}))
save_table(confusion, "classification_confusion_matrices.csv")
curves <- rbindlist(lapply(model_names, function(nm) {
  cbind(data.table(Model = nm), curve_points(y, probs[[nm]]))
}))

# 5. Consistent GEOPULSE plot design -------------------------
navy <- "#142B45"; blue <- "#286FA7"; teal <- "#0D9488"; red <- "#C4515C"
palette <- setNames(c("#718096", "#D6A43B", blue, red, teal), model_names)
source_note <- "GEOPULSE | UN voting records | Held-out 2024-2025 outcomes"
pct <- scales::label_percent(accuracy = 1)
geo_theme <- theme_minimal(base_size = 12) + theme(
  plot.title = element_text(face = "bold", colour = navy, size = 17),
  plot.subtitle = element_text(colour = "#526477"),
  plot.caption = element_text(colour = "#718096", hjust = 0),
  panel.grid.minor = element_blank(), legend.position = "bottom",
  plot.background = element_rect(fill = "white", colour = NA),
  plot.margin = margin(14, 16, 14, 16))
save_plot <- function(p, file, w = 10, h = 6) {
  ggsave(here("outputs", "figures", file), plot = p, width = w, height = h, dpi = 300, bg = "white")
}


# 16: Overall comparison
long <- melt(summary, id.vars = "Model", measure.vars = c("Accuracy", "F1", "Balanced_Accuracy", "ROC_AUC", "Average_Precision"), variable.name = "Metric", value.name = "Score")
p16 <- ggplot(long, aes(Score, Model, fill = Model)) + geom_col(width = .7) +
  facet_wrap(~Metric, ncol = 3) + scale_fill_manual(values = palette, guide = "none") +
  scale_x_continuous(labels = pct, limits = c(0, 1)) + geo_theme +
  labs(title = "How well do the classifiers generalise?", subtitle = "Independent test metrics; thresholds frozen after validation", x = NULL, y = NULL, caption = source_note)
save_plot(p16, "16_classification_comparison.png", 12, 8)
# 17: Confusion matrices
p17 <- ggplot(confusion, aes(Predicted, Actual, fill = Count)) +
  geom_tile(colour = "white") + geom_text(aes(label = scales::comma(Count)), colour = navy, size = 3.4) +
  scale_fill_gradient(low = "#F1F5F9", high = "#75B6C8") +
  facet_wrap(~Model, ncol = 3) + coord_equal() + geo_theme +
  theme(panel.grid = element_blank(), axis.text.x = element_text(angle = 25, hjust = 1)) +
  labs(title = "Where do prediction errors occur?", subtitle = "Counts at validation-selected decision thresholds", caption = source_note)
save_plot(p17, "17_confusion_matrices.png", 12, 8)
# 18: ROC curves
p18 <- ggplot(curves, aes(FPR, TPR, colour = Model)) + geom_abline(slope = 1, intercept = 0, linetype = 2, colour = "grey60") +
  geom_path(linewidth = .85) + scale_colour_manual(values = palette) + coord_equal() +
  scale_x_continuous(labels = pct) + scale_y_continuous(labels = pct) + geo_theme +
  labs(title = "Discriminating aligned from non-aligned votes", subtitle = "Receiver operating characteristic curves", x = "False positive rate", y = "True positive rate", caption = source_note)
save_plot(p18, "18_roc_curves.png", 9, 7)
# 19: Precision-recall curves
p19 <- ggplot(curves, aes(Recall, Precision, colour = Model)) + geom_hline(yintercept = mean(y), linetype = 2, colour = "grey55") +
  geom_step(direction = "vh", linewidth = .85) + scale_colour_manual(values = palette) +
  scale_x_continuous(labels = pct) + scale_y_continuous(labels = pct, limits = c(0, 1)) + geo_theme +
  labs(title = "Detecting the minority alignment class", subtitle = "Dashed line: observed test prevalence; AP reported in test summary", x = "Recall", y = "Precision", caption = source_note)
save_plot(p19, "19_precision_recall.png", 10, 6)
# 20: Calibration (raw scores, no post-test recalibration)
p20 <- ggplot(calibration, aes(Mean_Score, Observed_Alignment)) + geom_abline(slope = 1, intercept = 0, linetype = 2, colour = "grey55") +
  geom_line(colour = blue, linewidth = .6) + geom_point(aes(size = Count), colour = teal, alpha = .8) +
  facet_wrap(~Model, ncol = 3) + coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
  scale_x_continuous(labels = pct) + scale_y_continuous(labels = pct) + geo_theme +
  labs(title = "Can we trust the model scores as probabilities?", subtitle = "Observed alignment versus mean predicted score in fixed-width bins", x = "Mean predicted score", y = "Observed alignment", caption = source_note)
save_plot(p20, "20_calibration.png", 12, 8)
# 21: Annual performance under voting shifts
p21 <- ggplot(by_year, aes(factor(Year), F1, fill = Model)) + geom_col(position = "dodge", width = .8) +
  scale_fill_manual(values = palette) + scale_y_continuous(labels = pct, limits = c(0, 1)) + geo_theme +
  labs(title = "Does performance survive changing voting behaviour?", subtitle = "F1-score by test year, without changing decision thresholds", x = "Year", y = "F1-score", caption = source_note)
save_plot(p21, "21_annual_model_performance.png", 10, 6)
# 22: Feature importance from the already-fitted forest (training evidence)
forest <- b$models[["Random forest"]]
importance <- data.table(Feature = names(forest$variable.importance), Importance = as.numeric(forest$variable.importance))
setorder(importance, -Importance)
if (nrow(importance)) {
  p22 <- ggplot(head(importance, 12), aes(Importance, reorder(Feature, Importance))) +
    geom_col(fill = blue, width = .72) + geo_theme +
    labs(title = "What drives the Random Forest?", subtitle = "Training impurity importance; descriptive, not causal", x = "Impurity importance", y = NULL, caption = "GEOPULSE | Forest fitted on 2010-2021")
  save_plot(p22, "22_forest_feature_importance.png", 10, 7)
}
# 23: Topic-specific errors for the validation-selected classifier
champion_topics <- by_topic[Model == b$champion]
if (nrow(champion_topics)) {
  p23 <- ggplot(champion_topics, aes(F1, reorder(Topic, F1))) + geom_col(fill = teal, width = .7) +
    scale_x_continuous(labels = pct, limits = c(0, 1)) + geo_theme +
    labs(title = "Which diplomatic issues are hardest to predict?", subtitle = paste(b$champion, "| topics with at least 100 eligible test votes"), x = "F1-score", y = NULL, caption = source_note)
  save_plot(p23, "23_topic_model_performance.png", 10, 6)
}

# 6. Resolution-level bootstrap uncertainty -----------------
# Country votes on one resolution are dependent. Resample whole
# resolutions instead of individual rows; stratify by test year.
# These intervals are conditional on the fitted classifier, not on
# repeated training, and do not model dependence across resolutions.
cp <- probs[[b$champion]]
cl <- as.integer(cp >= b$thresholds[[b$champion]])
boot_data <- test[, .(undl_id, year)]
boot_data[, `:=`(TP = as.integer(y == 1 & cl == 1), FP = as.integer(y == 0 & cl == 1),
                 FN = as.integer(y == 1 & cl == 0), TN = as.integer(y == 0 & cl == 0))]
resolution_counts <- boot_data[, lapply(.SD, sum), by = .(year, undl_id), .SDcols = c("TP", "FP", "FN", "TN")]
strata <- split(seq_len(nrow(resolution_counts)), resolution_counts$year)
bootstrap <- rbindlist(lapply(seq_len(500), function(i) {
  idx <- unlist(lapply(strata, function(s) s[sample.int(length(s), length(s), replace = TRUE)]), use.names = FALSE)
  z <- colSums(resolution_counts[idx, .(TP, FP, FN, TN)])
  data.table(F1 = safe_div(2 * z["TP"], 2 * z["TP"] + z["FP"] + z["FN"]),
             Accuracy = (z["TP"] + z["TN"]) / sum(z))
}))
intervals <- rbindlist(lapply(c("F1", "Accuracy"), function(m) {
  data.table(Model = b$champion, Metric = m, Estimate = summary[Model == b$champion][[m]],
             Lower_95 = unname(quantile(bootstrap[[m]], .025)), Upper_95 = unname(quantile(bootstrap[[m]], .975)), Replicates = nrow(bootstrap))
}))
save_table(intervals, "classification_bootstrap_intervals.csv")
print(intervals)
cat("\n--- EVALUATION COMPLETE ---\n")
cat("Validation-selected classifier:", b$champion, "\n")
print(summary[Model == b$champion])
cat("Best test F1 (descriptive only, not a new model selection):", summary$Model[which.max(summary$F1)], "\n")
cat("Outputs saved in outputs/tables and outputs/figures.\n")
cat("Predictions are conditional on both countries casting Yes, No or Abstain.\n")
