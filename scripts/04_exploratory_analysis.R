install.packages(c(
  "ggplot2",
  "scales",
  "sf",
  "rnaturalearth",
  "rnaturalearthdata"
))

library(data.table)
library(here)
library(ggplot2)

#1 load data and create output dir

history <- as.data.table(readRDS(here("data", "processed", "alignment_history.rds")))
profiles <- as.data.table(readRDS(here("data", "processed", "country_year_features.rds")))
model_data <- as.data.table(readRDS(here("data", "processed", "model_data.rds")))

fig_dir <- here("outputs", "figures")
tab_dir <- here("outputs", "tables")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(tab_dir, recursive = TRUE, showWarnings = FALSE)

#exclude 2026 from all observed annual comparisons
#the 2026 feature snapshot contains history through 2025 only
observed <- history[year <= 2025]
eligible <- observed[!is.na(aligned)]
modern <- model_data[year >= 2010 & year <= 2025]

stopifnot(nrow(modern) > 0, all(modern$aligned %in% c(0, 1)))

#2 constraints for chart styling

navy <- "#142b45"
blue <- "#286fa7"
teal <- "#0d9488"
red <- "#c4515c"
grey <- "#718096"
light <- "#e5ebf1"
pct <- scales::label_percent(accuracy = 1)
pp <- function(x) sprintf("%+.0f pp", 100 * x)

geo_theme <- theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 18, colour = navy),
    plot.subtitle = element_text(size = 11, colour = grey, margin = margin(b = 12)),
    plot.caption = element_text(size = 9, colour = grey, hjust = 0, margin = margin(t = 12)),
    axis.title = element_text(colour = navy, face = "bold"),
    axis.text = element_text(colour = navy),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(colour = light, linewidth = 0.35),
    legend.position = "bottom",
    legend.title = element_text(colour = navy, face = "bold"),
    plot.background = element_rect(fill = "white", colour = NA),
    plot.margin = margin(18, 22, 18, 22)
  )

theme_set(geo_theme)

save_plot <- function(plot, filename, width = 10, height = 6) {
  print(plot)
  ggsave(file.path(fig_dir, filename), plot = plot,
         width = width, height = height, units = "in", dpi = 300, bg = "white")
  cat("Saved: ", filename, "\n")
}

save_table <- function(data, filename) {
  fwrite(data, file.path(tab_dir, filename))
}

source_note <- "GEOPULSE | Source: Uploaded UN voting records (unvotes.csv)"


#3 historical voting alignment, 1946-2025

annual <- eligible[, .(
  alignment = mean(aligned),
  comparisons = .N,
  countries = uniqueN(ms_code),
  resolutions = uniqueN(undl_id)
), by = year][order(year)]


save_table(annual, "eda_historical_alignment.csv")

p1 <- ggplot(annual, aes(year, alignment)) +
  annotate("rect", xmin = 2010, xmax = 2025, ymin = -Inf, ymax = Inf,
           fill = blue, alpha = 0.07) +
  geom_line(colour = blue, linewidth = 1) +
  geom_point(colour = navy, size = 1.4) +
  scale_y_continuous(labels = pct, limits = c(0, 1)) +
  scale_x_continuous(breaks = seq(1950, 2020, 10)) +
  labs(title = "Eight decades of diplomatic voting alignment",
       subtitle = "Annual share of jointly cast votes matching the USA | Shaded: modelling period",
       x = "Year", y = "US voting alignment", caption = source_note)

save_plot(p1, "01_historical_alignment.png")

#4 Global alignment during the modelling period

modern_annual <- modern[, .(
  alignment = mean(aligned), comparisons = .N,
  resolutions = uniqueN(undl_id)
), by = year][order(year)]

save_table(modern_annual, "eda_modern_annual_alignment.csv")

p2 <- ggplot(modern_annual, aes(year, alignment)) +
  geom_line(colour = blue, linewidth = 1.15) +
  geom_point(colour = navy, size = 2.5) +
  geom_point(data = modern_annual[year == 2025], colour = red, size = 3.5) +
  geom_text(data = modern_annual[year %in% c(2022, 2024, 2025)],
            aes(label = scales::percent(alignment, accuracy = 0.1)),
            vjust = -1, colour = navy, size = 3.5) +
  scale_x_continuous(breaks = 2010:2025) +
  scale_y_continuous(labels = pct, limits = c(0, 1)) +
  labs(title = "A changing alignment landscape",
       subtitle = "Annual voting agreement with the USA | 2010-2025",
       x = "Year", y = "US voting alignment", caption = source_note)

save_plot(p2, "02_modern_alignment.png", 11, 6)

#5 Selected country trends

# A deliberately selected comparison group, not a representative sample.
selected <- c("GBR", "CHN", "RUS", "IND", "LKA", "JPN")
country_labels <- c(GBR = "United Kingdom", CHN = "China", RUS = "Russia",
                    IND = "India", LKA = "Sri Lanka", JPN = "Japan")

country_trends <- modern[ms_code %in% selected, .(
  alignment = mean(aligned), comparisons = .N
), by = .(ms_code, year)][order(ms_code, year)]
country_trends[, Country := factor(unname(country_labels[ms_code]),
                                   levels = unname(country_labels))]

save_table(country_trends, "eda_selected_country_trends.csv")

p3 <- ggplot(country_trends, aes(year, alignment)) +
  geom_line(colour = blue, linewidth = 0.9) +
  geom_point(colour = navy, size = 1.5) +
  facet_wrap(~Country, ncol = 3) +
  scale_x_continuous(breaks = c(2010, 2015, 2020, 2025)) +
  scale_y_continuous(labels = pct, limits = c(0, 1)) +
  theme(strip.text = element_text(face = "bold", colour = navy, size = 11)) +
  labs(title = "Different countries, different diplomatic trajectories",
       subtitle = "Selected countries | Identical vertical scales for fair comparison",
       x = "Year", y = "US voting alignment", caption = source_note)

save_plot(p3, "03_country_trends.png", 12, 7)


#6 Highest and lowest country alignment

# Use the most recent observed country name as a display label.
country_names <- modern[order(date, undl_id), .(
  Country = ms_name[.N]
), by = ms_code]
country_names[is.na(Country) | Country == "", Country := ms_code]

rankings <- modern[, .(alignment = mean(aligned), comparisons = .N),
                   by = ms_code]
rankings <- merge(rankings, country_names, by = "ms_code", all.x = TRUE)
rankings <- rankings[order(-alignment, ms_code)]

# Minimum sample size is a descriptive choice; document it in the report.
rankings[, rank_eligible := comparisons >= 100]
save_table(rankings, "eda_country_rankings.csv")

rankable <- rankings[rank_eligible == TRUE]
stopifnot(nrow(rankable) >= 20)
rank_extremes <- rbind(
  head(rankable, 10)[, Group := "Highest agreement"],
  tail(rankable, 10)[, Group := "Lowest agreement"]
)
rank_extremes[, Label := paste(Country, paste0("(", ms_code, ")"))]
rank_extremes[, Label := factor(Label, levels = Label[order(alignment, ms_code)])]

p4 <- ggplot(rank_extremes, aes(alignment, Label, fill = Group)) +
  geom_col(width = 0.72) +
  geom_text(aes(label = scales::percent(alignment, accuracy = 0.1)),
            hjust = -0.15, size = 3.2, colour = navy) +
  scale_fill_manual(values = c("Highest agreement" = teal, "Lowest agreement" = red)) +
  scale_x_continuous(labels = pct, limits = c(0, 1)) +
  theme(panel.grid.major.y = element_blank()) +
  labs(title = "The extremes of US voting alignment",
       subtitle = "Top and bottom 10 countries | 2010-2025 | At least 100 jointly cast votes",
       x = "US voting alignment", y = NULL, fill = NULL, caption = source_note)

save_plot(p4, "04_country_rankings.png", 12, 9)


#7 Alignment by resolution topic 

# The topic labels were generated by our title-keyword rules in Phase 03.
# They are not official UN topic classifications.
topics <- modern[, .(
  alignment = mean(aligned), comparisons = .N,
  resolutions = uniqueN(undl_id)
), by = topic][order(-alignment)]

save_table(topics, "eda_topic_alignment.csv")

p5 <- ggplot(topics, aes(alignment, reorder(topic, alignment))) +
  geom_col(fill = blue, width = 0.7) +
  geom_text(aes(label = paste0(scales::percent(alignment, accuracy = 0.1),
                               "  (", scales::comma(resolutions), " res.)")),
            hjust = -0.08, colour = navy, size = 3.4) +
  scale_x_continuous(labels = pct, limits = c(0, 1),
                     expand = expansion(mult = c(0, 0.12))) +
  theme(panel.grid.major.y = element_blank()) +
  labs(title = "Diplomacy depends on the issue",
       subtitle = "US voting agreement by title-derived resolution topic | 2010-2025",
       x = "US voting alignment", y = NULL, caption = source_note)

save_plot(p5, "05_topic_alignment.png", 11, 6)


#8 Pairwise country voting similarity heatmap

# Use all jointly cast votes for each country pair, not only resolutions
# on which the USA participated. Non-voting is excluded pairwise.
heat_codes <- c("USA", "GBR", "CAN", "FRA", "DEU", "JPN", "CHN",
                "RUS", "IND", "LKA", "BRA", "ZAF")

pair_votes <- observed[year >= 2010 & ms_code %in% heat_codes,
                       .(undl_id, ms_code, ms_vote)]
pair_votes[!ms_vote %in% c("Y", "N", "A"), ms_vote := NA_character_]
wide <- dcast(pair_votes, undl_id ~ ms_code, value.var = "ms_vote")
stopifnot(all(heat_codes %in% names(wide)))

pair_grid <- CJ(Country1 = heat_codes, Country2 = heat_codes)

pair_grid[, c("similarity", "comparisons") := {
  x <- wide[[Country1]]
  y <- wide[[Country2]]
  valid <- !is.na(x) & !is.na(y)
  n <- sum(valid)
  list(if (n > 0) mean(x[valid] == y[valid]) else NA_real_, n)
}, by = .(Country1, Country2)]

save_table(pair_grid, "eda_pairwise_similarity.csv")

pair_grid[, Country1 := factor(Country1, levels = heat_codes)]
pair_grid[, Country2 := factor(Country2, levels = rev(heat_codes))]
pair_grid[, tile_label := ifelse(is.na(similarity), "-", scales::percent(similarity, accuracy = 1))]

p6 <- ggplot(pair_grid, aes(Country1, Country2, fill = similarity)) +
  geom_tile(colour = "white", linewidth = 0.5) +
  geom_text(aes(label = tile_label, colour = similarity >= 0.60), size = 3) +
  scale_colour_manual(values = c("TRUE" = "white", "FALSE" = navy),
                      na.value = navy, guide = "none") +
  scale_fill_gradient(low = "#EFF5FA", high = "#173E67", limits = c(0, 1),
                      labels = pct, na.value = "#D9DEE5") +
  coord_equal() +
  theme(panel.grid = element_blank(), axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Who votes like whom?",
       subtitle = "Pairwise exact voting agreement among 12 selected countries | 2010-2025",
       x = NULL, y = NULL, fill = "Agreement", caption = source_note)

save_plot(p6, "06_country_similarity.png", 10, 9)


#9 Diplomatic Shift Index

# 2026 snapshot = 2023-2025 alignment minus 2020-2022 alignment.
# Require at least 50 jointly cast votes in EACH three-year window.
window_counts <- modern[year >= 2020, .(
  recent_n = sum(year >= 2023 & year <= 2025),
  earlier_n = sum(year >= 2020 & year <= 2022)
), by = ms_code]

shift_data <- merge(profiles[year == 2026, .(
  ms_code, diplomatic_shift, recent_us_alignment
)], window_counts, by = "ms_code")
shift_data <- merge(shift_data, country_names, by = "ms_code", all.x = TRUE)
shift_data <- shift_data[recent_n >= 50 & earlier_n >= 50 & !is.na(diplomatic_shift)]
shift_data[, earlier_us_alignment := recent_us_alignment - diplomatic_shift]
setorder(shift_data, diplomatic_shift, ms_code)

save_table(shift_data, "eda_diplomatic_shift.csv")

stopifnot(nrow(shift_data) >= 16)
shift_extremes <- rbind(head(shift_data, 8), tail(shift_data, 8))
shift_extremes[, Direction := ifelse(diplomatic_shift >= 0, "Increase", "Decrease")]

p7 <- ggplot(shift_extremes, aes(diplomatic_shift, reorder(ms_code, diplomatic_shift), fill = Direction)) +
  geom_col(width = 0.72) +
  geom_vline(xintercept = 0, colour = navy, linewidth = 0.5) +
  scale_fill_manual(values = c("Increase" = teal, "Decrease" = red)) +
  scale_x_continuous(labels = pp) +
  theme(panel.grid.major.y = element_blank()) +
  labs(title = "Where has diplomatic voting alignment shifted?",
       subtitle = "2023-2025 vs 2020-2022 | Eight largest and eight smallest shifts",
       x = "Change in US voting agreement (percentage points)", y = "Country code",
       fill = NULL, caption = paste(source_note, "| Minimum 50 comparisons per period"))

save_plot(p7, "07_diplomatic_shift.png", 10, 7)


#10 US voting behaviour: investigate the 2025 change

# Each record here represents one resolution's US vote.
us_votes <- observed[ms_code == "USA" & year >= 2010, .(
  undl_id, year, ms_vote
)]
stopifnot(anyDuplicated(us_votes$undl_id) == 0)

us_patterns <- us_votes[, .(resolutions = .N), by = .(year, ms_vote)]
us_patterns[, share := resolutions / sum(resolutions), by = year]
us_patterns[, Vote := factor(ms_vote, levels = c("Y", "N", "A", "X"),
                             labels = c("Yes", "No", "Abstain", "Non-voting"))]

save_table(us_patterns, "eda_us_vote_patterns.csv")

p8 <- ggplot(us_patterns, aes(factor(year), share, fill = Vote)) +
  geom_col(width = 0.8) +
  scale_fill_manual(values = c("Yes" = teal, "No" = red,
                               "Abstain" = "#D6A43B", "Non-voting" = grey)) +
  scale_y_continuous(labels = pct, limits = c(0, 1), expand = expansion(mult = c(0, 0.01))) +
  theme(panel.grid.major.x = element_blank(), axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "How the United States itself voted",
       subtitle = "Share of recorded US voting decisions by year | One observation per resolution",
       x = "Year", y = "Share of resolutions", fill = NULL, caption = source_note)

save_plot(p8, "08_us_vote_behaviour.png", 11, 6)

# Descriptive breakdown for investigating the US vote mix and agreement
# conditional on the US vote and topic, at country-resolution level.
# These are not causal effects.
modern_detail <- eligible[year >= 2010 & year <= 2025]
us_context <- modern_detail[, .(alignment = mean(aligned), comparisons = .N),
                            by = .(year, us_vote, topic)]
save_table(us_context, "eda_alignment_by_us_vote_and_topic.csv")



# 11 Global alignment map 

# Uses modern geographic boundaries to display 2010-2025 averages.
# Countries with fewer than 100 comparisons or unavailable map matches
# are not assigned an invented score.

map_packages <- c("sf", "rnaturalearth", "rnaturalearthdata")
missing_packages <- map_packages[!vapply(map_packages, requireNamespace,
                                         logical(1), quietly = TRUE)]

if (length(missing_packages) == 0) {
  world <- rnaturalearth::ne_countries(scale = "medium", returnclass = "sf")
  world <- world[world$admin != "Antarctica", ]
  world$map_code <- ifelse(is.na(world$iso_a3) | world$iso_a3 %in% c("", "-99"),
                           world$adm0_a3, world$iso_a3)
  # Natural Earth uses some non-ISO identifiers. Use the sovereign ADM0
  # identifier only when the ISO field is missing, not a guessed score.
  world$alignment <- rankable$alignment[match(world$map_code, rankable$ms_code)]
  
  unmatched <- rankable[!ms_code %in% world$map_code]
  save_table(unmatched, "eda_map_unmatched_countries.csv")
  cat("Eligible country codes unmatched on map:", nrow(unmatched), "\n")
  
  p9 <- ggplot(world) +
    geom_sf(aes(fill = alignment), colour = "white", linewidth = 0.13) +
    scale_fill_gradient(low = "#E5EEF6", high = "#123C68", limits = c(0, 1),
                        labels = pct, na.value = "#D4D9E0") +
    coord_sf(expand = FALSE) +
    theme_void(base_size = 12) +
    theme(plot.title = element_text(face = "bold", colour = navy, size = 19),
          plot.subtitle = element_text(colour = grey, margin = margin(b = 12)),
          plot.caption = element_text(colour = grey, size = 9, hjust = 0),
          legend.position = "bottom", plot.margin = margin(18, 22, 18, 22),
          plot.background = element_rect(fill = "white", colour = NA)) +
    labs(title = "The geography of US diplomatic voting alignment",
         subtitle = "2010-2025 | Grey: reference country, insufficient observations or no matched data",
         fill = "Agreement", caption = paste(source_note, "| Map: Natural Earth"))
  
  save_plot(p9, "09_global_alignment_map.png", 13, 7)
} else {
  cat("\nMap skipped. Install missing packages:", paste(missing_packages, collapse = ", "), "\n")
}

# 12 Summary for the report

cat("\n--- GEOPULSE EDA SUMMARY ---\n")
cat("Modelling observations:", nrow(modern), "\n")
cat("Overall alignment:", scales::percent(mean(modern$aligned), accuracy = 0.01), "\n")
cat("\nAnnual alignment (2010-2025):\n")
print(modern_annual)
cat("\nTop five countries (minimum 100 comparisons):\n")
print(head(rankable, 5))
cat("\nBottom five countries (minimum 100 comparisons):\n")
print(tail(rankable, 5))
cat("\nAlignment by topic:\n")
print(topics)
cat("\nUS votes in 2024 and 2025:\n")
print(us_patterns[year %in% c(2024, 2025)])
cat("\n--- EXPLORATORY ANALYSIS COMPLETED ---\n")
cat("Figures:", fig_dir, "\nTables:", tab_dir, "\n")


