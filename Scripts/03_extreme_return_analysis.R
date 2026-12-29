# ============================================================
# STEP 03: EXTREME RETURN ANALYSIS
# ============================================================

input_file <- "data/processed/brent_main_sample_returns.csv"

output_dir <- "results/tables"

if (!file.exists(input_file)) {
  stop("Main return dataset not found.")
}

if (!dir.exists(output_dir)) {
  stop("Results/tables directory not found.")
}

output_file <- file.path(
  output_dir,
  "extreme_return_observations.csv"
)

if (file.exists(output_file)) {
  stop("Output file already exists. No overwrite performed.")
}


# 1. LOAD RETURNS ---------------------------------------------

returns <- read.csv(
  input_file,
  stringsAsFactors = FALSE
)

returns$date <- as.Date(returns$date)
returns$previous_date <- as.Date(returns$previous_date)


# 2. SORT RETURNS BY ABSOLUTE SIZE ----------------------------

returns <- returns[
  order(abs(returns$log_return_pct), decreasing = TRUE),
]


# 3. SELECT TOP 20 EXTREME OBSERVATIONS -----------------------

extreme_returns <- head(returns, 20)


# 4. DISPLAY RESULTS ------------------------------------------

cat("\nTOP 20 EXTREME RETURNS\n")
cat("======================\n\n")

print(
  extreme_returns[, c(
    "previous_date",
    "date",
    "previous_price",
    "price",
    "calendar_days_between_prices",
    "log_return_pct"
  )],
  row.names = FALSE
)


# 5. SAVE RESULTS ---------------------------------------------

write.csv(
  extreme_returns,
  output_file,
  row.names = FALSE
)


# 6. DISPLAY SUMMARY ------------------------------------------

cat("\nExtreme return analysis completed.\n")

cat("Largest positive return:",
    max(returns$log_return_pct), "%\n")

cat("Largest negative return:",
    min(returns$log_return_pct), "%\n")

cat("Results saved to:", output_file, "\n")