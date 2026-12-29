# ============================================================
# STEP 04: EXPLORATORY DATA ANALYSIS
# ============================================================

input_file <- "data/processed/brent_main_sample_returns.csv"

figure_dir <- "results/figures"
table_dir <- "results/tables"

if (!file.exists(input_file)) {
  stop("Main sample returns file not found.")
}

if (!dir.exists(figure_dir) || !dir.exists(table_dir)) {
  stop("Required results folders were not found.")
}

output_files <- c(
  "brent_daily_returns.png",
  "brent_absolute_returns.png",
  "brent_return_distribution.png",
  "brent_rolling_volatility.png",
  "04_exploratory_statistics.csv"
)

output_paths <- c(
  file.path(figure_dir, output_files[1:4]),
  file.path(table_dir, output_files[5])
)

if (any(file.exists(output_paths))) {
  stop("One or more output files already exist. No files overwritten.")
}


# 1. LOAD DATA -----------------------------------------------

returns <- read.csv(
  input_file,
  stringsAsFactors = FALSE
)

returns$date <- as.Date(returns$date)

returns <- returns[order(returns$date), ]


# 2. DAILY RETURNS PLOT --------------------------------------

png(
  file.path(figure_dir, "brent_daily_returns.png"),
  width = 1400,
  height = 700
)

plot(
  returns$date,
  returns$log_return_pct,
  type = "l",
  main = "Brent Daily Log Returns (2015–2026)",
  xlab = "Date",
  ylab = "Log return (%)"
)

abline(h = 0, lty = 2)

dev.off()


# 3. ABSOLUTE RETURNS PLOT -----------------------------------

png(
  file.path(figure_dir, "brent_absolute_returns.png"),
  width = 1400,
  height = 700
)

plot(
  returns$date,
  abs(returns$log_return_pct),
  type = "l",
  main = "Absolute Brent Daily Log Returns",
  xlab = "Date",
  ylab = "Absolute log return (%)"
)

dev.off()


# 4. RETURN DISTRIBUTION -------------------------------------

png(
  file.path(figure_dir, "brent_return_distribution.png"),
  width = 1200,
  height = 700
)

hist(
  returns$log_return_pct,
  breaks = 60,
  probability = TRUE,
  main = "Distribution of Brent Daily Log Returns",
  xlab = "Log return (%)"
)

curve(
  dnorm(
    x,
    mean = mean(returns$log_return_pct),
    sd = sd(returns$log_return_pct)
  ),
  add = TRUE,
  lwd = 2
)

dev.off()


# 5. ROLLING 30-OBSERVATION VOLATILITY -----------------------

rolling_window <- 30

rolling_volatility <- rep(NA_real_, nrow(returns))

for (i in rolling_window:nrow(returns)) {
  
  rolling_volatility[i] <- sd(
    returns$log_return_pct[
      (i - rolling_window + 1):i
    ]
  )
}

png(
  file.path(figure_dir, "brent_rolling_volatility.png"),
  width = 1400,
  height = 700
)

plot(
  returns$date,
  rolling_volatility,
  type = "l",
  main = "Brent Rolling 30-Observation Volatility",
  xlab = "Date",
  ylab = "Standard deviation of returns (%)"
)

dev.off()


# 6. DESCRIPTIVE STATISTICS ----------------------------------

statistics <- data.frame(
  statistic = c(
    "Observations",
    "Mean",
    "Median",
    "Standard deviation",
    "Minimum",
    "Maximum",
    "Skewness",
    "Kurtosis"
  ),
  
  value = c(
    nrow(returns),
    mean(returns$log_return_pct),
    median(returns$log_return_pct),
    sd(returns$log_return_pct),
    min(returns$log_return_pct),
    max(returns$log_return_pct),
    mean(
      (returns$log_return_pct -
         mean(returns$log_return_pct))^3
    ) / sd(returns$log_return_pct)^3,
    mean(
      (returns$log_return_pct -
         mean(returns$log_return_pct))^4
    ) / sd(returns$log_return_pct)^4
  )
)

write.csv(
  statistics,
  file.path(table_dir, "04_exploratory_statistics.csv"),
  row.names = FALSE
)


# 7. PRINT RESULTS -------------------------------------------

cat("\n")
cat("============================================\n")
cat("STEP 04: EXPLORATORY ANALYSIS COMPLETED\n")
cat("============================================\n\n")

print(statistics)

cat("\nFigures saved in:", figure_dir, "\n")
cat("Statistics saved in:", table_dir, "\n")

cat("============================================\n")