# ============================================================
# STEP 02: LOG RETURN CALCULATION
# Project: Brent Price Analysis
# ============================================================


# 1. CHECK INPUT FILES ----------------------------------------

main_file <- "data/processed/brent_main_sample_valid_prices.csv"

later_file <- "data/processed/brent_later_period_valid_prices.csv"

processed_dir <- "data/processed"

if (!file.exists(main_file) || !file.exists(later_file)) {
  stop("Required prepared price files were not found.")
}


# 2. PROTECT EXISTING OUTPUTS ---------------------------------

output_files <- c(
  "brent_main_sample_returns.csv",
  "brent_later_period_returns.csv",
  "02_return_calculation_summary.txt"
)

existing_outputs <- file.path(processed_dir, output_files)
existing_outputs <- existing_outputs[file.exists(existing_outputs)]

if (length(existing_outputs) > 0) {
  stop(
    "Output files already exist. No files were overwritten:\n",
    paste(existing_outputs, collapse = "\n")
  )
}


# 3. READ PREPARED PRICE DATA ---------------------------------

main_prices <- read.csv(main_file, stringsAsFactors = FALSE)

later_prices <- read.csv(later_file, stringsAsFactors = FALSE)

main_prices$date <- as.Date(main_prices$date)

later_prices$date <- as.Date(later_prices$date)


# 4. DEFINE RETURN CALCULATION FUNCTION -----------------------

calculate_returns <- function(price_data) {
  
  price_data <- price_data[order(price_data$date), ]
  
  if (anyDuplicated(price_data$date) > 0) {
    stop("Duplicate dates detected in price data.")
  }
  
  if (any(is.na(price_data$price))) {
    stop("Missing prices detected in valid-price dataset.")
  }
  
  if (any(price_data$price <= 0)) {
    stop("Non-positive prices detected.")
  }
  
  if (nrow(price_data) < 2) {
    stop("Insufficient observations to calculate returns.")
  }
  
  previous_date <- price_data$date[-nrow(price_data)]
  
  current_date <- price_data$date[-1]
  
  previous_price <- price_data$price[-nrow(price_data)]
  
  current_price <- price_data$price[-1]
  
  log_return <- 100 * (
    log(current_price) - log(previous_price)
  )
  
  returns <- data.frame(
    previous_date = previous_date,
    date = current_date,
    previous_price = previous_price,
    price = current_price,
    calendar_days_between_prices =
      as.integer(current_date - previous_date),
    log_return_pct = log_return
  )
  
  return(returns)
}


# 5. CALCULATE MAIN SAMPLE RETURNS ----------------------------

main_returns <- calculate_returns(main_prices)


# 6. CALCULATE LATER PERIOD RETURNS ---------------------------

# Important:
# Returns are calculated only within the later period.
# The first later-period price is NOT compared with
# the last main-sample price.

later_returns <- calculate_returns(later_prices)


# 7. VALIDATE RETURN SERIES -----------------------------------

if (any(!is.finite(main_returns$log_return_pct))) {
  stop("Non-finite returns detected in main sample.")
}

if (any(!is.finite(later_returns$log_return_pct))) {
  stop("Non-finite returns detected in later period.")
}


# 8. CALCULATE SUMMARY STATISTICS -----------------------------

summarise_returns <- function(returns) {
  
  data.frame(
    observations = nrow(returns),
    mean_return_pct = mean(returns$log_return_pct),
    standard_deviation_pct = sd(returns$log_return_pct),
    minimum_return_pct = min(returns$log_return_pct),
    maximum_return_pct = max(returns$log_return_pct),
    observations_over_3_calendar_days =
      sum(returns$calendar_days_between_prices > 3),
    percentage_over_3_calendar_days =
      100 * mean(returns$calendar_days_between_prices > 3)
  )
}

main_summary <- summarise_returns(main_returns)

later_summary <- summarise_returns(later_returns)


# 9. SAVE RETURN DATASETS --------------------------------------

write.csv(
  main_returns,
  file.path(processed_dir, "brent_main_sample_returns.csv"),
  row.names = FALSE
)

write.csv(
  later_returns,
  file.path(processed_dir, "brent_later_period_returns.csv"),
  row.names = FALSE
)


# 10. SAVE SUMMARY REPORT -------------------------------------

summary_text <- c(
  "BRENT PRICE ANALYSIS",
  "STEP 02: LOG RETURN CALCULATION",
  "============================================",
  "",
  "Return formula:",
  "100 * (log(P_t) - log(P_previous))",
  "",
  "MAIN RESEARCH SAMPLE",
  "--------------------------------------------",
  paste("Return observations:", main_summary$observations),
  paste("Mean return (%):",
        round(main_summary$mean_return_pct, 5)),
  paste("Standard deviation (%):",
        round(main_summary$standard_deviation_pct, 5)),
  paste("Minimum return (%):",
        round(main_summary$minimum_return_pct, 5)),
  paste("Maximum return (%):",
        round(main_summary$maximum_return_pct, 5)),
  paste("Intervals over 3 calendar days:",
        main_summary$observations_over_3_calendar_days),
  paste("Percentage over 3 calendar days (%):",
        round(main_summary$percentage_over_3_calendar_days, 2)),
  "",
  "LATER PERIOD",
  "--------------------------------------------",
  paste("Return observations:", later_summary$observations),
  paste("Mean return (%):",
        round(later_summary$mean_return_pct, 5)),
  paste("Standard deviation (%):",
        round(later_summary$standard_deviation_pct, 5)),
  paste("Minimum return (%):",
        round(later_summary$minimum_return_pct, 5)),
  paste("Maximum return (%):",
        round(later_summary$maximum_return_pct, 5)),
  paste("Intervals over 3 calendar days:",
        later_summary$observations_over_3_calendar_days),
  paste("Percentage over 3 calendar days (%):",
        round(later_summary$percentage_over_3_calendar_days, 2)),
  "",
  "Returns were calculated separately within each period.",
  "No prices were interpolated or imputed.",
  "============================================"
)

writeLines(
  summary_text,
  file.path(processed_dir, "02_return_calculation_summary.txt")
)


# 11. PRINT RESULTS -------------------------------------------

cat("\n")
cat("============================================\n")
cat("STEP 02: RETURN CALCULATION COMPLETED\n")
cat("============================================\n\n")

cat("MAIN RESEARCH SAMPLE\n")
print(main_summary)

cat("\nLATER PERIOD\n")
print(later_summary)

cat("\nReturn datasets saved in:", processed_dir, "\n")

cat("============================================\n")