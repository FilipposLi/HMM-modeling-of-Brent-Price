# ============================================================
# STEP 07A: HMM DATASET PREPARATION AND VALIDATION
# Brent Crude Oil Returns
# Main sample: 2015-01-01 to 2026-02-28
# ============================================================

# 1. FILE PATHS

input_file <- "data/processed/brent_main_sample_returns.csv"

output_file <- "data/processed/brent_hmm_main_sample.csv"

summary_file <- "results/tables/07_hmm_dataset_summary.txt"

interval_file <- "results/tables/07_return_interval_distribution.csv"

# 2. CHECK FILES

if (!file.exists(input_file)) {
  stop("Input file not found: ", input_file)
}

outputs <- c(output_file, summary_file, interval_file)

existing <- outputs[file.exists(outputs)]

if (length(existing) > 0) {
  stop(
    "Output files already exist. Rename or archive them first:\n",
    paste(existing, collapse = "\n")
  )
}

# 3. LOAD DATA

data <- read.csv(input_file, stringsAsFactors = FALSE)

required_columns <- c(
  "previous_date",
  "date",
  "previous_price",
  "price",
  "calendar_days_between_prices",
  "log_return_pct"
)

missing_columns <- setdiff(required_columns, names(data))

if (length(missing_columns) > 0) {
  stop(
    "Required columns missing: ",
    paste(missing_columns, collapse = ", ")
  )
}

# 4. CONVERT AND VALIDATE DATES

data$previous_date <- as.Date(data$previous_date)
data$date <- as.Date(data$date)

if (anyNA(data$previous_date) || anyNA(data$date)) {
  stop("Invalid or missing dates detected.")
}

if (anyDuplicated(data$date) > 0) {
  stop("Duplicate observation dates detected.")
}

if (!all(diff(data$date) > 0)) {
  stop("Dates are not strictly increasing.")
}

if (min(data$date) < as.Date("2015-01-01") ||
    max(data$date) > as.Date("2026-02-28")) {
  stop("Observations fall outside the main research period.")
}

# 5. CHECK NUMERIC VALUES

numeric_columns <- c(
  "previous_price",
  "price",
  "calendar_days_between_prices",
  "log_return_pct"
)

for (column in numeric_columns) {
  if (!is.numeric(data[[column]])) {
    stop("Column is not numeric: ", column)
  }
  
  if (any(!is.finite(data[[column]]))) {
    stop("Missing or non-finite values in: ", column)
  }
}

if (any(data$previous_price <= 0) ||
    any(data$price <= 0)) {
  stop("Non-positive prices detected.")
}

if (any(data$calendar_days_between_prices <= 0)) {
  stop("Non-positive calendar intervals detected.")
}

# 6. VERIFY RETURN CALCULATIONS

calculated_returns <- 100 * (
  log(data$price) - log(data$previous_price)
)

return_difference <- abs(
  data$log_return_pct - calculated_returns
)

maximum_return_difference <- max(return_difference)

if (maximum_return_difference > 1e-8) {
  stop("Return calculation verification failed.")
}

# 7. VERIFY DATE INTERVALS

calculated_intervals <- as.numeric(
  data$date - data$previous_date
)

if (!all(
  calculated_intervals ==
  data$calendar_days_between_prices
)) {
  stop("Calendar interval verification failed.")
}

# 8. CHECK CONSECUTIVE OBSERVATION SEQUENCE

if (nrow(data) > 1) {
  
  if (!all(
    data$previous_date[-1] == data$date[-nrow(data)]
  )) {
    stop("Previous-date sequence is inconsistent.")
  }
  
}

# 9. CALCULATE INTERVAL DISTRIBUTION

interval_distribution <- as.data.frame(
  table(data$calendar_days_between_prices)
)

names(interval_distribution) <- c(
  "calendar_days_between_prices",
  "observations"
)

interval_distribution$calendar_days_between_prices <-
  as.numeric(
    as.character(
      interval_distribution$calendar_days_between_prices
    )
  )

interval_distribution$percentage <-
  interval_distribution$observations / nrow(data) * 100

# 10. CALCULATE GAP STATISTICS

total_returns <- nrow(data)

returns_over_3_days <- sum(
  data$calendar_days_between_prices > 3
)

percentage_over_3_days <-
  returns_over_3_days / total_returns * 100

# 11. CREATE MODELLING DATASET

# Preserve all original observations and return values.
# No imputation, winsorisation or standardisation.

hmm_data <- data[, required_columns]

write.csv(
  hmm_data,
  output_file,
  row.names = FALSE
)

# 12. SAVE INTERVAL DISTRIBUTION

write.csv(
  interval_distribution,
  interval_file,
  row.names = FALSE
)

# 13. CREATE SUMMARY

summary_lines <- c(
  "STEP 07A: HMM DATASET PREPARATION",
  "",
  "RESEARCH PERIOD",
  "Start: 2015-01-01",
  "End: 2026-02-28",
  "",
  "DATASET INFORMATION",
  paste("Number of returns:", total_returns),
  paste("First return date:", min(data$date)),
  paste("Last return date:", max(data$date)),
  paste("Mean return (%):", mean(data$log_return_pct)),
  paste("Standard deviation (%):", sd(data$log_return_pct)),
  paste("Minimum return (%):", min(data$log_return_pct)),
  paste("Maximum return (%):", max(data$log_return_pct)),
  "",
  "DATA VALIDATION",
  "Duplicate dates: 0",
  "Missing or non-finite numeric values: 0",
  "Date ordering: verified",
  "Return calculations: verified",
  "Calendar intervals: verified",
  "",
  "CALENDAR INTERVALS",
  paste("Returns spanning more than 3 calendar days:",
        returns_over_3_days),
  paste("Percentage spanning more than 3 calendar days:",
        percentage_over_3_days, "%"),
  "",
  "MODELLING DATASET",
  output_file,
  "",
  "No observations were removed or modified.",
  "No missing prices were imputed.",
  "Returns remain in percentage log-return units."
)

writeLines(summary_lines, summary_file)

# 14. CONSOLE OUTPUT

cat("\nSTEP 07A COMPLETED SUCCESSFULLY\n")

cat("\nNumber of returns:", total_returns, "\n")

cat("First return date:", as.character(min(data$date)), "\n")

cat("Last return date:", as.character(max(data$date)), "\n")

cat("\nMean return (%):", mean(data$log_return_pct), "\n")

cat("Standard deviation (%):", sd(data$log_return_pct), "\n")

cat("Minimum return (%):", min(data$log_return_pct), "\n")

cat("Maximum return (%):", max(data$log_return_pct), "\n")

cat("\nReturns spanning more than 3 calendar days:",
    returns_over_3_days, "\n")

cat("Percentage spanning more than 3 calendar days:",
    percentage_over_3_days, "%\n")

cat("\nCALENDAR INTERVAL DISTRIBUTION\n")

print(interval_distribution)

cat("\nMaximum return verification difference:",
    maximum_return_difference, "\n")

cat("\nModelling dataset saved:", output_file, "\n")

cat("Summary saved:", summary_file, "\n")

cat("Interval distribution saved:", interval_file, "\n")