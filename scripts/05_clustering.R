install.packages("cluster")

library(data.table)
library(here)
library(ggplot2)
library(cluster)

set.seed(42)
fig_dir <- here("outputs", "figures")
tab_dir <- here("outputs", "tables")
mod_dir <- here("outputs", "models")
for (folder in c(fig_dir, tab_dir, mod_dir)) {
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
}
save_table <- function(x, name) fwrite(x, file.path(tab_dir, name))
save_plot <- function(p, name, width = 10, height = 6) {
  ggsave(file.path(fig_dir, name), plot = p, width = width,
         height = height, units = "in", dpi = 300, bg = "white")
  cat("Saved:", name, "\n")
}
navy <- "#142B45"
blue <- "#286FA7"
teal <- "#0D9488"
grey <- "#718096"
palette <- c("#286FA7", "#C4515C", "#0D9488", "#D6A43B",
             "#7556A6", "#5B7485", "#D17A44", "#477D49")
pct <- scales::label_percent(accuracy = 1)
source_note <- "GEOPULSE | Source: UN voting records (unvotes.csv)"
theme_set(theme_minimal(base_size = 12) + theme(
  plot.title = element_text(face = "bold", size = 18, colour = navy),
  plot.subtitle = element_text(colour = grey, margin = margin(b = 12)),
  plot.caption = element_text(colour = grey, hjust = 0, size = 9),
  axis.title = element_text(face = "bold", colour = navy),
  panel.grid.minor = element_blank(), legend.position = "bottom",
  plot.background = element_rect(fill = "white", colour = NA),
  plot.margin = margin(18, 22, 18, 22)))

# Select a fixed descriptive study period
history <- as.data.table(readRDS(here("data", "processed", "alignment_history.rds")))
votes <- history[year >= 2016 & year <= 2025,
                 .(undl_id, ms_code, ms_name, ms_vote, date, topic)]
rm(history)
stopifnot(nrow(votes) > 0, !anyDuplicated(votes[, .(undl_id, ms_code)]),
          all(votes$ms_vote %in% c("Y", "N", "A", "X")))
valid <- c("Y", "N", "A")
n_resolutions <- uniqueN(votes$undl_id)
coverage <- votes[, .(records = .N, cast = sum(ms_vote %in% valid)), by = ms_code]
coverage[, `:=`(coverage = records / n_resolutions,
                participation = cast / n_resolutions)]
coverage[, eligible := coverage >= 0.95 & participation >= 0.75]
country_names <- votes[order(date, undl_id), .(Country = ms_name[.N]), by = ms_code]
country_names[is.na(Country) | Country == "", Country := ms_code]
coverage <- merge(coverage, country_names, by = "ms_code", all.x = TRUE)
setorder(coverage, -participation)
save_table(coverage, "cluster_country_eligibility.csv")
save_table(coverage[eligible == FALSE], "cluster_excluded_countries.csv")

# Construct one-hot voting matrix
# Non-voting is its own category. A missing record is not an X.
# Remove resolutions with any missing record among selected countries.
# No z-scoring: each resolution receives equal weight.
make_matrix <- function(min_participation) {
  codes <- coverage[coverage >= 0.95 & participation >= min_participation, ms_code]
  wide <- dcast(votes[ms_code %in% codes], ms_code ~ undl_id, value.var = "ms_vote")
  raw <- as.matrix(wide[, -"ms_code"])
  rownames(raw) <- wide$ms_code
  raw <- raw[, colSums(is.na(raw)) == 0, drop = FALSE]
  stopifnot(nrow(raw) > 8, ncol(raw) > 0, all(raw %in% c(valid, "X")))
  blocks <- lapply(c("Y", "N", "A", "X"), function(v) {
    b <- 1 * (raw == v)
    colnames(b) <- paste(v, colnames(raw), sep = "_")
    b
  })
  x <- do.call(cbind, blocks)
  stopifnot(all(rowSums(x) == ncol(raw)))
  list(raw = raw, x = x)
}
main <- make_matrix(0.75)
x <- main$x
raw <- main$raw
codes <- rownames(x)
cat("\n--- VOTING MATRIX ---\n")
cat("Countries:", nrow(x), "\nResolutions:", ncol(raw), "\nFeatures:", ncol(x), "\n")
cat("Incomplete resolutions omitted:", n_resolutions - ncol(raw), "\n")

# Compare candidate cluster counts
# Euclidean distance on one-hot vectors: squared distance equals
# twice the count of disagreements across common resolutions.
d <- dist(x)
ward <- hclust(d, method = "ward.D2")
k_values <- 2:8
km_fits <- vector("list", length(k_values))
metrics <- vector("list", length(k_values))
for (i in seq_along(k_values)) {
  k <- k_values[i]
  set.seed(42 + k)
  fit <- kmeans(x, centers = k, nstart = 25, iter.max = 200, algorithm = "Lloyd")
  km_fits[[i]] <- fit
  km_sil <- silhouette(fit$cluster, d)
  ward_labels <- cutree(ward, k = k)
  ward_sil <- silhouette(ward_labels, d)
  metrics[[i]] <- data.table(k = k, withinss = fit$tot.withinss,
                             kmeans_silhouette = mean(km_sil[, "sil_width"]),
                             ward_silhouette = mean(ward_sil[, "sil_width"]),
                             min_kmeans_size = min(fit$size),
                             min_ward_size = min(table(ward_labels)))
}
metrics <- rbindlist(metrics)

# Select the highest mean silhouette among solutions with at least
# 3 countries in every K-means cluster; fall back if none qualify.
# This discourages interpreting very small groups as broad blocs.
choices <- metrics[min_kmeans_size >= 3]
if (nrow(choices) == 0) choices <- metrics
best_k <- choices[order(-kmeans_silhouette, k), k][1]
fit <- km_fits[[match(best_k, k_values)]]
km_labels <- fit$cluster
ward_labels <- cutree(ward, k = best_k)
metrics[, selected := k == best_k]
save_table(metrics, "cluster_k_evaluation.csv")
cat("\n--- CLUSTER COUNT EVALUATION ---\n")
print(metrics)
cat("Selected K:", best_k, "\n")


# Adjusted Rand Index (label-invariant agreement) 
# ARI compares partitions, not arbitrary numeric cluster IDs.
# 1 = identical, approximately 0 = chance-level agreement.
ari <- function(a, b) {
  stopifnot(length(a) == length(b))
  tab <- table(a, b)
  choose2 <- function(v) v * (v - 1) / 2
  s <- sum(choose2(tab))
  r <- sum(choose2(rowSums(tab)))
  c <- sum(choose2(colSums(tab)))
  pairs <- choose2(sum(tab))
  if (pairs == 0) return(NA_real_)
  expected <- r * c / pairs
  denominator <- (r + c) / 2 - expected
  if (abs(denominator) < 1e-12) return(1)
  (s - expected) / denominator
}
method_ari <- ari(km_labels, ward_labels)


# Stability: bootstrap entire resolutions
# Resample resolutions with replacement, retaining all four
# indicators together; do not resample individual vote columns.
B <- 30L
nr <- ncol(raw)
boot_ari <- numeric(B)
set.seed(2026)
for (b in seq_len(B)) {
  idx <- sample.int(nr, nr, replace = TRUE)
  columns <- unlist(lapply(0:3, function(j) idx + j * nr), use.names = FALSE)
  bootstrap_fit <- kmeans(x[, columns, drop = FALSE], centers = best_k,
                          nstart = 10, iter.max = 200, algorithm = "Lloyd")
  boot_ari[b] <- ari(km_labels, bootstrap_fit$cluster)
  if (b %% 10 == 0) cat("Bootstrap runs completed:", b, "/", B, "\n")
}
bootstrap <- data.table(Replicate = seq_len(B), ARI = boot_ari)
save_table(bootstrap, "cluster_bootstrap_stability.csv")

# Sensitivity to participation filter
# Same time period and K, lower participation threshold (60%).
# Compare assignments for countries present in both fits.
sens <- make_matrix(0.60)
set.seed(42 + best_k)
sens_fit <- kmeans(sens$x, centers = best_k, nstart = 25,
                   iter.max = 200, algorithm = "Lloyd")
common <- intersect(codes, rownames(sens$x))
sensitivity_ari <- ari(km_labels[match(common, codes)],
                       sens_fit$cluster[match(common, rownames(sens$x))])
sensitivity <- data.table(Threshold = c(0.75, 0.60),
                          Countries = c(nrow(x), nrow(sens$x)), Resolutions = c(ncol(raw), ncol(sens$raw)),
                          K = best_k, Shared_countries = length(common), ARI_vs_primary = c(1, sensitivity_ari))
save_table(sensitivity, "cluster_threshold_sensitivity.csv")

# PCA for visualisation (NOT clustering input)
# Center only: no scaling of individual binary vote indicators.
pca <- prcomp(x, center = TRUE, scale. = FALSE, rank. = 2)
variance <- 100 * pca$sdev^2 / sum(pca$sdev^2)
sil <- silhouette(km_labels, d)
centroid_distance <- sqrt(rowSums((x - fit$centers[km_labels, , drop = FALSE])^2))


#Country and cluster profiles 
# Reference-country agreement is descriptive only. It was not
# provided as a separate predictor or used to label clusters.
ref_agreement <- function(ref) {
  ref_idx <- match(ref, codes)
  if (is.na(ref_idx)) return(rep(NA_real_, nrow(raw)))
  ref_votes <- raw[ref_idx, ]
  out <- vapply(seq_len(nrow(raw)), function(i) {
    if (i == ref_idx) return(NA_real_)
    v <- raw[i, ]
    ok <- v %in% valid & ref_votes %in% valid
    if (!any(ok)) return(NA_real_)
    mean(v[ok] == ref_votes[ok])
  }, numeric(1))
  out
}
profiles <- data.table(ms_code = codes, Cluster = km_labels,
                       Ward_cluster = as.integer(ward_labels), PC1 = pca$x[, 1], PC2 = pca$x[, 2],
                       Silhouette = as.numeric(sil[, "sil_width"]), Distance_to_centroid = centroid_distance,
                       yes_rate = rowMeans(raw == "Y"), no_rate = rowMeans(raw == "N"),
                       abstain_rate = rowMeans(raw == "A"), nonvoting_rate = rowMeans(raw == "X"),
                       us_alignment = ref_agreement("USA"), china_alignment = ref_agreement("CHN"),
                       russia_alignment = ref_agreement("RUS"))
profiles <- merge(profiles, country_names, by = "ms_code", all.x = TRUE)
setorder(profiles, Cluster, Distance_to_centroid)
save_table(profiles, "cluster_country_membership.csv")
profile_vars <- c("yes_rate", "no_rate", "abstain_rate", "nonvoting_rate",
                  "us_alignment", "china_alignment", "russia_alignment")
mean_or_na <- function(v) if (all(is.na(v))) NA_real_ else mean(v, na.rm = TRUE)
summary <- profiles[, c(list(Countries = .N,
                             Mean_silhouette = mean(Silhouette),
                             Representative = paste(head(ms_code, 3), collapse = ", ")),
                        lapply(.SD, mean_or_na)), by = Cluster, .SDcols = profile_vars]
save_table(summary, "cluster_profiles.csv")
# Topic-specific vote shares for interpreting the discovered groups.
topic_votes <- votes[ms_code %in% codes & undl_id %in% colnames(raw)]
topic_votes[, Cluster := km_labels[match(ms_code, codes)]]
topic_country <- topic_votes[, .(yes = mean(ms_vote == "Y"),
                                 no = mean(ms_vote == "N"), abstain = mean(ms_vote == "A"),
                                 nonvoting = mean(ms_vote == "X")), by = .(Cluster, ms_code, topic)]
topic_summary <- topic_country[, .(yes = mean(yes), no = mean(no),
                                   abstain = mean(abstain), nonvoting = mean(nonvoting), Countries = .N),
                               by = .(Cluster, topic)]
save_table(topic_summary, "cluster_topic_profiles.csv")


# Export evaluation and model objects
evaluation <- data.table(Metric = c("Selected K", "K-means silhouette", "Ward silhouette",
                                    "K-means vs Ward ARI", "Bootstrap mean ARI", "Bootstrap median ARI",
                                    "Bootstrap min ARI", "Participation sensitivity ARI", "Countries",
                                    "Common resolutions", "One-hot features", "PCA first two variance percent"),
                         Value = c(best_k, metrics[k == best_k, kmeans_silhouette],
                                   metrics[k == best_k, ward_silhouette], method_ari, mean(boot_ari),
                                   median(boot_ari), min(boot_ari), sensitivity_ari, nrow(x), ncol(raw),
                                   ncol(x), sum(variance[1:2])))
save_table(evaluation, "cluster_evaluation_summary.csv")
saveRDS(list(kmeans = fit, ward = ward, pca = pca, country_codes = codes,
             resolutions = colnames(raw), features = colnames(x),
             period = c(2016L, 2025L), evaluation = evaluation),
        file.path(mod_dir, "geopolitical_clustering.rds"))


# Visualisation: elbow and silhouette
p10 <- ggplot(metrics, aes(k, withinss)) +
  geom_line(colour = blue, linewidth = 1) + geom_point(colour = navy, size = 2.8) +
  geom_vline(xintercept = best_k, linetype = "dashed", colour = teal) +
  scale_x_continuous(breaks = k_values) +
  labs(title = "How many voting blocs should we identify?", subtitle = "K-means elbow curve | Dashed line: silhouette-selected K",
       x = "Number of clusters", y = "Within-cluster sum of squares", caption = source_note)
save_plot(p10, "10_cluster_elbow.png")
long_metrics <- melt(metrics, id.vars = "k", measure.vars = c("kmeans_silhouette", "ward_silhouette"),
                     variable.name = "Method", value.name = "Silhouette")
long_metrics[, Method := factor(Method, levels = c("kmeans_silhouette", "ward_silhouette"),
                                labels = c("K-means", "Hierarchical (Ward)"))]
p11 <- ggplot(long_metrics, aes(k, Silhouette, colour = Method)) +
  geom_hline(yintercept = 0, colour = grey, linetype = "dotted") +
  geom_line(linewidth = 1) + geom_point(size = 2.8) +
  geom_vline(xintercept = best_k, linetype = "dashed", colour = grey) +
  scale_x_continuous(breaks = k_values) + scale_colour_manual(values = c(blue, teal)) +
  labs(title = "Comparing cluster separation", subtitle = "Higher mean silhouette indicates better-defined clusters",
       x = "Number of clusters", y = "Mean silhouette width", colour = NULL, caption = source_note)
save_plot(p11, "11_cluster_silhouette.png")

# Visualisation: PCA and cluster profiles
profiles[, Bloc := factor(Cluster, levels = seq_len(best_k))]
selected <- profiles[ms_code %in% c("USA", "CHN", "RUS", "GBR", "IND", "LKA", "JPN", "FRA", "DEU", "BRA")]
p12 <- ggplot(profiles, aes(PC1, PC2, colour = Bloc)) +
  geom_point(size = 2.7, alpha = 0.85) +
  geom_text(data = selected, aes(label = ms_code), check_overlap = TRUE,
            vjust = -0.9, size = 3.4, show.legend = FALSE) +
  scale_colour_manual(values = palette[seq_len(best_k)]) +
  labs(title = "The structure of global voting behaviour",
       subtitle = "PCA projection of full voting matrix | Labels: selected countries",
       x = sprintf("PC1 (%.1f%% variance)", variance[1]),
       y = sprintf("PC2 (%.1f%% variance)", variance[2]), colour = "Cluster", caption = source_note)
save_plot(p12, "12_cluster_pca.png", 11, 7)
long_profiles <- melt(summary, id.vars = "Cluster", measure.vars = profile_vars,
                      variable.name = "Indicator", value.name = "Rate")
long_profiles[, Indicator := factor(Indicator, levels = profile_vars,
                                    labels = c("Yes", "No", "Abstain", "Non-voting", "US agreement", "China agreement", "Russia agreement"))]
long_profiles[, Label := ifelse(is.na(Rate), "NA", scales::percent(Rate, accuracy = 1))]
p13 <- ggplot(long_profiles, aes(Indicator, factor(Cluster), fill = Rate)) +
  geom_tile(colour = "white", linewidth = 0.6) +
  geom_text(aes(label = Label), colour = navy, size = 3.7) +
  scale_fill_gradient(low = "#F1F5F9", high = "#79B9C6", limits = c(0, 1), labels = pct, na.value = "#D9DEE5") +
  theme(panel.grid = element_blank(), axis.text.x = element_text(angle = 30, hjust = 1)) +
  labs(title = "What distinguishes the discovered clusters?",
       subtitle = "Mean country rates | Self-comparisons excluded from reference agreement",
       x = NULL, y = "Cluster", fill = "Rate", caption = source_note)
save_plot(p13, "13_cluster_profiles.png", 11, 6)


# Visualisation: bootstrap stability
p14 <- ggplot(bootstrap, aes(Replicate, ARI)) +
  geom_hline(yintercept = mean(boot_ari), linetype = "dashed", colour = teal) +
  geom_point(colour = blue, size = 2.6) +
  coord_cartesian(ylim = c(min(0, min(boot_ari)), 1)) +
  labs(title = "Do voting blocs survive resampling?",
       subtitle = sprintf("%d resolution bootstrap runs | Mean ARI: %.3f", B, mean(boot_ari)),
       x = "Bootstrap replicate", y = "Adjusted Rand Index", caption = source_note)
save_plot(p14, "14_cluster_stability.png")

# Visualisation: global cluster map
map_packages <- c("sf", "rnaturalearth", "rnaturalearthdata")
if (all(vapply(map_packages, requireNamespace, logical(1), quietly = TRUE))) {
  world <- rnaturalearth::ne_countries(scale = "medium", returnclass = "sf")
  world <- world[world$admin != "Antarctica", ]
  world$map_code <- ifelse(is.na(world$iso_a3) | world$iso_a3 %in% c("", "-99"),
                           world$adm0_a3, world$iso_a3)
  world$Bloc <- factor(profiles$Cluster[match(world$map_code, profiles$ms_code)], levels = seq_len(best_k))
  save_table(profiles[!ms_code %in% world$map_code], "cluster_map_unmatched.csv")
  p15 <- ggplot(world) + geom_sf(aes(fill = Bloc), colour = "white", linewidth = 0.13) +
    scale_fill_manual(values = palette[seq_len(best_k)], na.value = "#D4D9E0") +
    coord_sf(expand = FALSE) + theme_void(base_size = 12) +
    theme(plot.title = element_text(face = "bold", size = 18, colour = navy),
          plot.subtitle = element_text(colour = grey, margin = margin(b = 12)),
          plot.caption = element_text(colour = grey, hjust = 0, size = 9),
          legend.position = "bottom", plot.margin = margin(18, 22, 18, 22)) +
    labs(title = "Geography of UN voting blocs", subtitle = "2016-2025 | Grey: excluded or unmatched countries",
         fill = "Cluster", caption = paste(source_note, "| Map: Natural Earth"))
  save_plot(p15, "15_global_cluster_map.png", 13, 7)
} else {
  cat("Map skipped: install sf, rnaturalearth and rnaturalearthdata.\n")
}

# Results 
cat("\n--- CLUSTER EVALUATION SUMMARY ---\n")
print(evaluation)
cat("\n--- CLUSTER PROFILES ---\n")
print(summary)
cat("\n--- SELECTED COUNTRIES ---\n")
print(profiles[ms_code %in% c("USA", "CHN", "RUS", "LKA", "IND", "GBR", "JPN", "DEU"),
               .(ms_code, Country, Cluster, Silhouette, us_alignment)])
cat("\n--- GEOPOLITICAL CLUSTERING COMPLETED ---\n")