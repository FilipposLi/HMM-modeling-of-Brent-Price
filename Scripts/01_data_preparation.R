# ============================================================
# STEP 01: DATA PREPARATION
# Project: Brent Price Analysis
# ============================================================

# 1. SET PROJECT PATHS ----------------------------------------

raw_file <- "data/raw/DCOILBRENTEU_2015-01-01_to_latest.csv"

processed_dir <- "data/processed"

if (!file.exists(raw_file)) {
  stop("Raw data file not found. Check that the project is open and the file exists.")
}

if (!dir.exists(processed_dir)) {
  stop("The data/processed folder does not exist.")
}


# 2. DEFINE RESEARCH PERIODS ----------------------------------

main_start <- as.Date("2015-01-01")
main_end   <- as.Date("2026-02-28")

later_start <- as.Date("2026-03-01")


# 3. CHECK OUTPUT FILES ---------------------------------------

output_files <- c(
  "brent_main_sample_all_dates.csv",
  "brent_later_period_all_dates.csv",
  "brent_main_sample_valid_prices.csv",
  "brent_later_period_valid_prices.csv",
  "missing_observation_audit.csv",
  "missing_observations_by_year.csv",
  "missing_observations_by_weekday.csv",
  "01_data_preparation_summary.txt"
)

existing_outputs <- file.path(processed_dir, output_files)
existing_outputs <- existing_outputs[file.exists(existing_outputs)]

if (length(existing_outputs) > 0) {
  stop(
    "Some output files already exist. No files were overwritten:\n",
    paste(existing_outputs, collapse = "\n")
  )
}


# 4. READ RAW DATA --------------------------------------------

raw_data <- read.csv(
  raw_file,
  stringsAsFactors = FALSE,
  na.strings = c("", ".", "NA")
)

if (!all(c("observation_date", "DCOILBRENTEU") %in% names(raw_data))) {
  stop("The raw CSV does not contain the expected columns.")
}

data <- data.frame(
  date = as.Date(raw_data$observation_date),
  price = suppressWarnings(as.numeric(raw_data$DCOILBRENTEU))
)

if (any(is.na(data$date))) {
  stop("Some dates could not be parsed.")
}


# 5. VALIDATE DATA --------------------------------------------

if (anyDuplicated(data$date) > 0) {
  stop("Duplicate dates were found.")
}

data <- data[order(data$date), ]

if (any(data$price <= 0, na.rm = TRUE)) {
  stop("Non-positive oil prices were found. Investigate before proceeding.")
}

if (any(is.na(data$price) & !is.na(raw_data$DCOILBRENTEU))) {
  stop("Some price values could not be converted to numeric.")
}


# 6. SEPARATE THE RESEARCH PERIODS ----------------------------

main_sample_all <- data[
  data$date >= main_start & data$date <= main_end,
]

later_period_all <- data[
  data$date >= later_start,
]

if (nrow(main_sample_all) == 0) {
  stop("The main research sample is empty.")
}

if (nrow(later_period_all) == 0) {
  stop("The later-period dataset is empty.")
}


# 7. CREATE VALID-PRICE DATASETS ------------------------------

main_sample_valid <- main_sample_all[
  !is.na(main_sample_all$price),
]

later_period_valid <- later_period_all[
  !is.na(later_period_all$price),
]


# 8. AUDIT MISSING OBSERVATIONS --------------------------------

missing_data <- data[is.na(data$price), ]

missing_data$weekday_number <- as.POSIXlt(missing_data$date)$wday

missing_data$weekday <- weekdays(missing_data$date)

missing_data$year <- format(missing_data$date, "%Y")

missing_data$month <- format(missing_data$date, "%m")

missing_data$weekend_flag <- missing_data$weekday_number %in% c(0, 6)


# 9. SUMMARISE MISSING OBSERVATIONS BY YEAR --------------------

missing_by_year <- aggregate(
  is.na(price) ~ format(date, "%Y"),
  data = data,
  FUN = sum
)

names(missing_by_year) <- c("year", "missing_observations")

total_by_year <- aggregate(
  date ~ format(date, "%Y"),
  data = data,
  FUN = length
)

names(total_by_year) <- c("year", "total_observations")

missing_by_year <- merge(
  total_by_year,
  missing_by_year,
  by = "year"
)

missing_by_year$missing_percentage <-
  100 * missing_by_year$missing_observations /
  missing_by_year$total_observations


# 10. SUMMARISE MISSING OBSERVATIONS BY WEEKDAY ---------------

missing_by_weekday <- aggregate(
  is.na(price) ~ weekdays(date),
  data = data,
  FUN = sum
)

names(missing_by_weekday) <- c("weekday", "missing_observations")


# 11. CALCULATE OVERALL SUMMARY -------------------------------

total_observations <- nrow(data)

valid_observations <- sum(!is.na(data$price))

missing_observations <- sum(is.na(data$price))

valid_percentage <- 100 * valid_observations / total_observations

missing_percentage <- 100 * missing_observations / total_observations

main_valid_count <- nrow(main_sample_valid)

later_valid_count <- nrow(later_period_valid)


# 12. SAVE PROCESSED DATA -------------------------------------

write.csv(
  main_sample_all,
  file.path(processed_dir, "brent_main_sample_all_dates.csv"),
  row.names = FALSE
)

write.csv(
  later_period_all,
  file.path(processed_dir, "brent_later_period_all_dates.csv"),
  row.names = FALSE
)

write.csv(
  main_sample_valid,
  file.path(processed_dir, "brent_main_sample_valid_prices.csv"),
  row.names = FALSE
)

write.csv(
  later_period_valid,
  file.path(processed_dir, "brent_later_period_valid_prices.csv"),
  row.names = FALSE
)

write.csv(
  missing_data,
  file.path(processed_dir, "missing_observation_audit.csv"),
  row.names = FALSE
)

write.csv(
  missing_by_year,
  file.path(processed_dir, "missing_observations_by_year.csv"),
  row.names = FALSE
)

write.csv(
  missing_by_weekday,
  file.path(processed_dir, "missing_observations_by_weekday.csv"),
  row.names = FALSE
)


# 13. SAVE SUMMARY REPORT -------------------------------------

summary_text <- c(
  "BRENT PRICE ANALYSIS",
  "STEP 01: DATA PREPARATION SUMMARY",
  "============================================",
  "",
  paste("First date:", min(data$date)),
  paste("Last date:", max(data$date)),
  paste("Total observations:", total_observations),
  paste("Valid price observations:", valid_observations),
  paste("Missing price observations:", missing_observations),
  paste("Valid observations (%):", round(valid_percentage, 2)),
  paste("Missing observations (%):", round(missing_percentage, 2)),
  "",
  "MAIN RESEARCH SAMPLE",
  "--------------------------------------------",
  paste("Period:", main_start, "to", main_end),
  paste("Total rows:", nrow(main_sample_all)),
  paste("Valid prices:", main_valid_count),
  paste("Missing prices:", sum(is.na(main_sample_all$price))),
  "",
  "LATER PERIOD (RESERVED)",
  "--------------------------------------------",
  paste("Period starts:", later_start),
  paste("Total rows:", nrow(later_period_all)),
  paste("Valid prices:", later_valid_count),
  paste("Missing prices:", sum(is.na(later_period_all$price))),
  "",
  "MISSING OBSERVATION AUDIT",
  "--------------------------------------------",
  paste("Missing observations on weekends:",
        sum(missing_data$weekend_flag)),
  paste("Missing observations on weekdays:",
        sum(!missing_data$weekend_flag)),
  "",
  "Original raw data was not modified.",
  "No missing prices were interpolated or imputed.",
  "============================================"
)

writeLines(
  summary_text,
  file.path(processed_dir, "01_data_preparation_summary.txt")
)


# 14. PRINT RESULTS -------------------------------------------

cat("\n")
cat("============================================\n")
cat("STEP 01: DATA PREPARATION COMPLETED\n")
cat("============================================\n\n")

cat("Total observations:", total_observations, "\n")
cat("Valid prices:", valid_observations, "\n")
cat("Missing prices:", missing_observations, "\n")
cat("Valid percentage:", round(valid_percentage, 2), "%\n")
cat("Missing percentage:", round(missing_percentage, 2), "%\n\n")

cat("MAIN RESEARCH SAMPLE\n")
cat("Rows:", nrow(main_sample_all), "\n")
cat("Valid prices:", main_valid_count, "\n\n")

cat("LATER PERIOD\n")
cat("Rows:", nrow(later_period_all), "\n")
cat("Valid prices:", later_valid_count, "\n\n")

cat("Missing observations on weekends:",
    sum(missing_data$weekend_flag), "\n")

cat("Missing observations on weekdays:",
    sum(!missing_data$weekend_flag), "\n\n")

cat("Processed files saved in:", processed_dir, "\n")
cat("============================================\n")


#Missing dates, compare with days of
# Display all missing dates in chronological order

missing_audit <- read.csv(
  "data/processed/missing_observation_audit.csv"
)

missing_audit$date <- as.Date(missing_audit$date)

print(
  missing_audit[, c("date", "weekday")],
  row.names = FALSE
)