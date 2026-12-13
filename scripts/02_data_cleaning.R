install.packages("here")

library(data.table)
library(here)

#import raw csv
unvotes <- fread(here("data", "raw", "unvotes.csv"))

original_rows <- nrow(unvotes)
original_columns <- ncol(unvotes)

print("ORIGINAL DATABASE")
cat("Rows: ", original_rows, "\n")
cat("Columns: ", original_columns, "\n")

#remove completely duplicate rows
duplicate_count <- sum(duplicated(unvotes))

unvotes <- unique(unvotes)

print("DUPLICATE RECORDS")
cat("duplicates Removed: ", duplicate_count, "\n")

#standardize character variables

character_columns <- names(unvotes)[
  sapply(unvotes, is.character)
]

unvotes[, (character_columns) := lapply(
  .SD,
  function(x) {
    x <- trimws(x)
    x[x == ""] <- NA_character_
    x
  }
), .SDcols = character_columns]


#converting the data types

unvotes[, date := as.IDate(date, format = "%Y-%m-%d")]

unvotes[, ms_code := toupper(ms_code)]
unvotes[, ms_vote := toupper(ms_vote)]


#validate important variables

valid_votes <- c("Y", "N", "A", "X")

invalid_records <- unvotes[
  is.na(undl_id) |
  is.na(ms_code) |
  is.na(date) |
  is.na(ms_vote) |
  !ms_vote %in% valid_votes
]

print("DATA VALIDATION")
cat("Invalid Important Records: ", nrow(invalid_records), "\n")

stopifnot(nrow(invalid_records) == 0)

#validate unique country-resolution pairs
duplicate_pairs <- sum(
  duplicated(unvotes[,.(undl_id, ms_code)])
)

cat("Duplicate Country-resolution Pairs: ",
    duplicate_pairs, "\n")

stopifnot(duplicate_pairs == 0)


#create readable voting labels

vote_labels <- c(
  Y = "Yes",
  N = "No",
  A = "Abstain",
  X = "Non-voting"
)

unvotes[, vote_labels := unname(vote_labels[ms_vote])]


#create temporal variables
unvotes[, year := as.integer(format(date, "%Y"))]

unvotes[, month := as.integer(format(date, "%m"))]

unvotes[, decade := (year %/% 10) * 10]


#create participation indicator
unvotes[, participated := as.integer(ms_vote != "X")]


#check missing metadata

print("MISSING METADATA")

cat("Missing Subjects: ",
    sum(is.na(unvotes$subjects)), "\n")

cat("Missing Agenda Titles: ",
    sum(is.na(unvotes$agenda_title)), "\n")

cat("Missing Sessions: ",
    sum(is.na(unvotes$session)), "\n")


#check resolution metadata consistency

resolution_check <- unvotes[, .(
  unique_dates = uniqueN(date),
  unique_titles = uniqueN(title)
), by = undl_id]

inconsistent_resolution <- resolution_check[
  unique_dates > 1 | unique_titles > 1
]

print("Resolution Consistency")

cat("Inconsistent resolutions: ",
    nrow(inconsistent_resolution), "\n")

stopifnot(nrow(inconsistent_resolution) == 0)


#sort observations order

setorder(unvotes, date, undl_id, ms_code)


#create cleaning summary

cleaning_summary <- data.table(
  Metric = c(
    "Original Observations",
    "Cleaned Observations",
    "Duplicate Rows Removed",
    "Invalid Important Records",
    "Duplicate Country-resolution Pairs",
    "Original Variables",
    "Cleaned Variables",
    "Missing Subjects",
    "Missing Agenda Titles",
    "Missing Sessions"
  ),
  value = c(
    original_rows,
    nrow(unvotes),
    duplicate_count,
    nrow(invalid_records),
    duplicate_pairs,
    original_columns,
    ncol(unvotes),
    sum(is.na(unvotes$subjects)),
    sum(is.na(unvotes$agenda_title)),
    sum(is.na(unvotes$session))
  )
)

print("CLEANING SUMMARY")
print(cleaning_summary)


#create outpit dir

dir.create(
  here("data", "processed"),
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  here("outputs", "tables"),
  recursive = TRUE,
  showWarnings = FALSE
)


#save cleaned dataset

saveRDS(
  unvotes,
  here("data", "processed", "votes_clean.rds")
)

fwrite(
  cleaning_summary,
  here("outputs", "tables", "cleaning_summary.csv")
)


#final confirmations

print("DATA CLEANING COMPLETED")

cat("Final Rows: ", nrow(unvotes), "\n")
cat("Final Columns: ", ncol(unvotes), "\n")

cat("Cleaned Saved to: \n")
cat(here("data", "processed", "votes_clean.rds"), "\n")