install.packages("data.table")


library(data.table)

unvotes <- fread("../data/raw/unvotes.csv")



print("DATASET DIAMENSIONS")

cat("Total Records: ", nrow(unvotes), "\n")
cat("Total Variables: ", ncol(unvotes), "\n")



print("DATASET STRUCTURE")

str(unvotes)




print("COLUMN NAMES")

print(names(unvotes))



print("DATA PREVIEW")

print(head(unvotes))



print("VARIABLE TYPES")

variable_types <- data.table(
  variable = names(unvotes),
  Data_Type = sapply(unvotes, function(x) class(x)[1])
)

print(variable_types)



print("MISSING VALUES")

missing_values <- sapply(unvotes, function(x){
  if (is.character(x)) {
    sum(is.na(x) | trimws(x) == "")
  } else {
    sum(is.na(x))
  }
})

missing_summary <- data.table(
  Variable = names(missing_values),
  Missing_Count = as.integer(missing_values),
  Missing_Percentage = round(
    missing_values / nrow(unvotes) * 100, 2
  )
)

setorder(missing_summary, -Missing_Count)

print(missing_summary)



print("DUPLICATE RECORDS")

cat(
  "Complete Duplicate Rows: ",
  sum(duplicated(unvotes)), "\n"
)

cat(
  "Duplicate Coutnry-resolution Pairs: ",
  sum(duplicated(unvotes[,.(undl_id, ms_code)])), "\n"
)



print("HISTORICAL COVERAGE")

vote_dates <- as.Date(unvotes$date, format = "%Y-%m-%d")

cat("Earliest Date: ", format(min(vote_dates, na.rm = TRUE)), "\n")
cat("Latest Date: ", format(max(vote_dates, na.rm = TRUE)), "\n")
cat("Invalid or Missing Dates: ", sum(is.na(vote_dates)), "\n")



print("DATASET COVERAGE")

cat("Unique Member Codes: ", unique(unvotes$ms_code, na.rm = TRUE), "\n")
cat("Unique Member Codes Count: ", length(unique(unvotes$ms_code, na.rm = TRUE)), "\n")
cat("Unique Resolutions: ", unique(unvotes$undl_id, na.rm = TRUE), "\n")
cat("Unique Resolutions: ", length(unique(unvotes$undl_id, na.rm = TRUE)), "\n")
cat("Unique Sessions: ", unique(unvotes$session, na.rm = TRUE), "\n")
cat("Unique Sessions: ", length(unique(unvotes$session, na.rm = TRUE)), "\n")



print("VOTING DISTRIBUTION")

vote_distribution <- unvotes[, .N, by = ms_vote]

vote_distribution[, Percentage := round(
  N / sum(N) * 100, 2
)]

setorder(vote_distribution, -N)

print(vote_distribution)



print("INVALID VOTING CODES")

valid_votes <- c("Y", "N", "A", "X")

invalid_votes <- unvotes[!ms_vote %in% valid_votes]

cat("invalid voting records: ", nrow(invalid_votes), "\n")



print("NUMERICAL SUMMARY")

summary(unvotes[,.(
  total_yes,
  total_no,
  total_abstentions,
  total_non_voting,
  total_ms
)])



#export

dir.create("../outputs/tables", recursive = TRUE, showWarnings = FALSE)

fwrite(variable_types, "../outputs/tables/variable_types.csv")
fwrite(missing_summary, "../outputs/tables/missing_summary.csv")
fwrite(vote_distribution, "../outputs/tables/vote_distribution.csv")

print("DATA AUDIT COMPLETED")