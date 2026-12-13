library(data.table)
library(here)

#loading cleaned dataset
votes <- readRDS(
  here("data", "processed", "votes_clean.rds")
)

#retain variables required for feature engineering

votes <- votes[, .(
  undl_id,
  ms_code,
  ms_name,
  ms_vote,
  vote_labels,
  date,
  year,
  title
)]

cat("Observations: ", nrow(votes), "\n")


#Helper function
#calculate a rate safety, return NA when theres insufficient history

safe_rate <- function(numerator, denominator) {
  ifelse(
    denominator > 0,
    numerator / denominator,
    NA_real_
  )
}

#determine whether 2 countries voted identically

agreement <- function(country_vote, reference_vote) {
  
  valid <- c("Y", "N", "A")
  
  ifelse(
    country_vote %in% valid &
      reference_vote %in% valid,
    as.integer(country_vote == reference_vote),
    NA_integer_
  )
}


#extract reference country votes

get_reference_vote <- function(country_code) {
  
  reference <- votes[
    ms_code == country_code,
    .(undl_id, ms_vote)
  ]
  
  reference$ms_vote[
    match(votes$undl_id, reference$undl_id)
  ]
}

votes[, us_vote := get_reference_vote("USA")]

votes[, china_vote := get_reference_vote("CHN")]

votes[, russia_vote := get_reference_vote("RUS")]


#calculate voting agreement

votes[, aligned := agreement(ms_vote, us_vote)]

votes[, aligned_china := agreement(ms_vote, china_vote)]

votes[, aligned_russia := agreement(ms_vote, russia_vote)]

#exclude countries agreeing with themselves

votes[ms_code == "USA", aligned := NA_integer_]

votes[ms_code == "CHN", aligned_china := NA_integer_]

votes[ms_code == "RUS", aligned_russia := NA_integer_]


#automatic resolution topic classification

classify_topic <- function(title) {

  title <- tolower(title)
  
  title[is.na(title)] <- ""
  
  fcase(
    grepl(
      "palestine | israel | jerusalem | golan | middle east",
      title
    ),
    "Middle East",
    
    grepl(
      "decoloniz | decolonis | colonial | self-determination",
      title
    ),
    "Decolonisation",
    
    grepl(
      "nuclear | disarmament | weapon | missile | arms",
      title
    ),
    "Disarmament",
    
    grepl(
      "human rights | torture | descrimination | racism | death-penalty |freedom | refugee",
      title
    ),
    "Human Rights",
    
    grepl(
      "climate | environment | biodiversity | polution | marine | ocean",
      title
    ),
    "Environment",
    
    grepl(
      "security | military | terrorism | conflict | peacekeeping | peace",
      title
    ),
    "International Security",
    
    grepl(
      "economic | development | trade | poverty | debt | finance",
      title
    ),
    "Economic Development",
    
    default = "other"
  )
}

#classify each resolution once

resolution_topics <- unique(
  votes[, .(undl_id, title)]
)

resolution_topics[, topic := classify_topic(title)]

stopifnot(
  anyDuplicated(resolution_topics$undl_id) == 0
)

votes[, topic := resolution_topics$topic[
  match(undl_id, resolution_topics$undl_id)
]]

cat("RESOLUTION TOPICS")

print(
  resolution_topics[, .N, by = topic][order(-N)]
)


#save historical alignment dataset

dir.create(
  here("data", "processed"),
  recursive = TRUE,
  showWarnings = FALSE
)

saveRDS(
  votes,
  here("data", "processed", "alignment_history.rds")
)


#select historical feature-building period

history <- votes[
  year >= 2000 &
    year <= 2025 &
    ms_code != "USA"
]

cat("FEATURE ENGINEERING PERIOD")
cat("Historical Observation", nrow(history), "\n")


#calculate annual country statistics

annual <- history[, .(
  
  us_matches = sum(aligned, na.rm = TRUE),
  
  us_comparisons = sum(!is.na(aligned)),
  
  china_matches = sum(aligned_china, na.rm = TRUE),
  
  china_comparisons = sum(!is.na(aligned_china)),
  
  russia_matches = sum(aligned_russia, na.rm = TRUE),
  
  russia_comparisons = sum(!is.na(aligned_russia)),
  
  abstentions = sum(ms_vote == "A"),
  
  non_participation = sum(ms_vote == "X"),
  
  votes_cast = sum(ms_vote %in% c("Y", "N", "A")),
  
  total_records = .N

  ), by = .(ms_code, year)]


#create a complete country-year panel
#missing years get 0 observations, they do not get 0 alignment scores

country_years <- CJ(
  ms_code = unique(history$ms_code),
  year = 2000:2026
)

annual <- merge(
  country_years,
  annual,
  by = c("ms_code", "year"),
  all.x = TRUE
)

count_columns <- setdiff(
  names(annual),
  c("ms_code", "year")
)

annual[, (count_columns) := lapply(
  .SD,
  function(x) {
    x[is.na(x)] <- 0L
    x
  }
), .SDcols = count_columns]

setorder(annual, ms_code, year)


#calculate historical alignment features
#shift() make sure that current years results are excluded from its own predictors

annual[, ':=' (
  
  us_alignment = safe_rate(
    shift(cumsum(us_matches), fill = 0),
    shift(cumsum(us_comparisons), fill = 0)
  ),
  
  china_alignment = safe_rate(
    shift(cumsum(china_matches), fill = 0),
    shift(cumsum(china_comparisons), fill = 0)
  ),
  
  russia_alignment = safe_rate(
    shift(cumsum(russia_matches), fill = 0),
    shift(cumsum(russia_comparisons), fill = 0)
  ),
  
  abstention_rate = safe_rate(
    shift(cumsum(abstentions), fill = 0),
    shift(cumsum(votes_cast), fill = 0)
  ),
  
  non_participation_rate = safe_rate(
    shift(cumsum(non_participation), fill = 0),
    shift(cumsum(total_records), fill = 0)
  ),
  
  history_count = shift(
    cumsum(us_comparisons),
    fill = 0
  )

), by = ms_code]


#calculate recent three-year alignment

annual[, recent_us_alignment := safe_rate(
  
  frollsum(
    shift(us_matches, fill = 0),
    n = 3
  ),
  
  frollsum(
    shift(us_comparisons, fill = 0),
    n = 3
  )

), by = ms_code]


#calculate diplomatic shift index

annual[, diplomatic_shift :=
         recent_us_alignment - 
          shift(recent_us_alignment, n = 3),
       
       by = ms_code
]


#select country-level predictors

country_features <- annual[, .(
  ms_code,
  year,
  us_alignment,
  china_alignment,
  russia_alignment,
  recent_us_alignment,
  diplomatic_shift,
  abstention_rate,
  non_participation_rate,
  history_count
)]

saveRDS(
  country_features,
  here("data", "processed", "country_year_features.rds")
)


#calculate topic-specific historical alignment

topic_history <- history[, .(
  
  topic_matches = sum(aligned, na.rm = TRUE),
  
  topic_comparisons = sum(!is.na(aligned))
  
), by = .(ms_code, topic, year)]

setorder(topic_history, ms_code, topic, year)

topic_history[, ':='(
  
  topic_alignment = safe_rate(
    shift(cumsum(topic_matches), fill = 0),
    shift(cumsum(topic_comparisons), fill = 0)
  ),
  
  topic_history_count = shift(
    cumsum(topic_comparisons),
    fill = 0
  )
  
), by = .(ms_code, topic)]

topic_features <- topic_history[, .(
  
  ms_code,
  year,
  topic,
  topic_alignment,
  topic_history_count
  
)]


#create classification dataset
#exclude non-participation and US self-comparisons

model_data <- history[
  
  year >= 2010 &
    year <= 2025 &
    !is.na(aligned),
  
  .(
    undl_id,
    ms_code,
    ms_name,
    date,
    year,
    topic,
    aligned
    
  )
]

#join join historical country level predictors

model_data <- merge(
  model_data,
  country_features,
  by = c("ms_code", "year"),
  all.x = TRUE
)

#join historical topic specific predictors

model_data <- merge(
  model_data,
  topic_features,
  by = c("ms_code", "year", "topic"),
  all.x = TRUE
)

setorder(model_data, date, undl_id, ms_code)


#validate engineered features

stopifnot(
  all(model_data$aligned %in% c(0, 1))
)

stopifnot(
  all(model_data$year >= 2010 &
        model_data$year <= 2025)
)

stopifnot(
  anyDuplicated(
    model_data[, .(undl_id, ms_code)]
  ) == 0
)

#validate all probability based features

rate_features <- c(
  "us_alignment",
  "china_alignment",
  "russia_alignment",
  "recent_us_alignment",
  "abstention_rate",
  "non_participation_rate",
  "topic_alignment"
)

for (feature in rate_features) {
  
  values <- model_data[[feature]]
  
  stopifnot(
    all(
      values >= 0 & values <= 1,
      na.rm = TRUE
    )
  )
}

#diplomatic shift must be between -1 and +1

stopifnot(
  all(
    abs(model_data$diplomatic_shift) <= 1,
    na.rm = TRUE
  )
)


#feature quality summary

feature_names <- c(
  "topic",
  rate_features,
  "diplomatic_shift",
  "history_count",
  "topic_history_count"
)

feature_summary <- data.table(
  
  Feature = feature_names,
  
  Missing_Count = sapply(
    model_data[, ..feature_names], 
    function(x) sum(is.na(x))
    )
)

feature_summary[, Missing_Percentage := round(
  Missing_Count / nrow(model_data) * 100,
  2
)]

cat("FEATURE QUALITY SUMMARY")

print(feature_summary)


#Target variable distribution 

target_distribution <- model_data[, .N, by = aligned]

target_distribution[, Percentage :=round( 
  N / sum(N) * 100, 
  2
)]

cat("CLASSIFICATION TARGET")

print(target_distribution)

#Annual alignment summary

annual_alignment <- model_data[, . (
  
  observations = .N,  
  
  aligned = sum(aligned),
                                     
  Alignment_Percentage = round(
    mean(aligned) * 100,
    2
  ) 
), by = year] 

setorder(annual_alignment, year)

cat("ANNUAL ALIGNMENT")

print(annual_alignment)

#Export results 
dir.create(
  here("outputs", "tables"),
  recursive = TRUE,
  showWarnings = FALSE 
) 
saveRDS(
  model_data,
  here("data", "processed", "model_data.rds")
)
  
  fwrite(
    feature_summary,
    here("outputs", "tables",
          "feature_summary.csv")
  )
  fwrite(
    target_distribution,
    here("outputs", "tables",
          "target_distribution.csv")
  )
  fwrite(
    annual_alignment,
    here("outputs", "tables",
          "annual_alignment.csv")
  )
  fwrite(
    resolution_topics,
    here("outputs", "tables",
          "resolution_topics.csv")
  )
  
  
#final confirmation
  
cat("FEATURE ENGINEERING COMPLETED")

cat("Modelling Observation: ",
    nrow(model_data), "\n")

cat("Modelling Variables: ",
    ncol(model_data), "\n")
  
cat("Unique Country Codes: ",
    uniqueN(model_data$ms_code), "\n")  

cat("Unique resolutions: ",
    uniqueN(model_data$undl_id), "\n")  

cat("MODELLING DATR PREVIEW")

print(head(model_data))
  
  
  
  
  
  
  
  
  
  
  
  