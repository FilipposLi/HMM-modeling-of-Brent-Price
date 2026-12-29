# ============================================================
# STEP 06A: DISTRIBUTIONAL DIAGNOSTICS
# Brent Crude Oil Returns
# Main sample: 2015-01-01 to 2026-02-28
# ============================================================

# 1. FILE PATHS
input_file <- "data/processed/brent_main_sample_returns.csv"

figure_dir <- "results/figures"
table_dir <- "results/tables"

output_files <- c(
  "results/figures/brent_return_normal_qq.png",
  "results/figures/brent_return_distribution_comparison.png",
  "results/tables/06_distributional_diagnostics.csv",
  "results/tables/06_distributional_diagnostics_summary.txt"
)

# 2. CHECK INPUT AND OUTPUT FILES
if (!file.exists(input_file)) {
  stop("Input file not found: ", input_file)
}

existing_outputs <- output_files[file.exists(output_files)]

if (length(existing_outputs) > 0) {
  stop(
    "The following output files already exist. ",
    "Rename or archive them before running this script:\n",
    paste(existing_outputs, collapse = "\n")
  )
}

# 3. LOAD DATA
returns_data <- read.csv(input_file)

if (!"log_return_pct" %in% names(returns_data)) {
  stop("Column 'log_return_pct' was not found.")
}

r <- returns_data$log_return_pct
r <- r[is.finite(r)]

if (length(r) < 10) {
  stop("Insufficient valid return observations.")
}

n <- length(r)

# 4. BASIC DISTRIBUTIONAL STATISTICS
sample_mean <- mean(r)
sample_sd <- sd(r)
sample_skewness <- mean((r - sample_mean)^3) / sample_sd^3

# Pearson kurtosis: normal distribution = 3
sample_kurtosis <- mean((r - sample_mean)^4) / sample_sd^4

# 5. NORMAL DISTRIBUTION: MAXIMUM LIKELIHOOD ESTIMATION
normal_mean <- mean(r)
normal_sd_mle <- sqrt(mean((r - normal_mean)^2))

normal_loglik <- sum(
  dnorm(r, mean = normal_mean, sd = normal_sd_mle, log = TRUE)
)

normal_aic <- -2 * normal_loglik + 2 * 2
normal_bic <- -2 * normal_loglik + log(n) * 2

# 6. STUDENT-t DISTRIBUTION: MAXIMUM LIKELIHOOD ESTIMATION
# Parameters:
# location = unrestricted
# scale = exp(parameter), ensuring positive scale
# degrees of freedom = 2 + exp(parameter), ensuring df > 2

student_t_nll <- function(par, x) {
  
  location <- par[1]
  scale <- exp(par[2])
  df <- 2 + exp(par[3])
  
  log_density <- dt(
    (x - location) / scale,
    df = df,
    log = TRUE
  ) - log(scale)
  
  if (any(!is.finite(log_density))) {
    return(1e100)
  }
  
  -sum(log_density)
}

initial_parameters <- c(
  mean(r),
  log(sd(r)),
  log(8 - 2)
)

student_t_fit <- optim(
  par = initial_parameters,
  fn = student_t_nll,
  x = r,
  method = "L-BFGS-B",
  lower = c(-Inf, -Inf, log(0.01)),
  upper = c(Inf, Inf, log(198)),
  hessian = TRUE
)

if (student_t_fit$convergence != 0) {
  warning("Student-t optimisation did not fully converge.")
}

student_t_location <- student_t_fit$par[1]
student_t_scale <- exp(student_t_fit$par[2])
student_t_df <- 2 + exp(student_t_fit$par[3])

student_t_loglik <- -student_t_fit$value

student_t_aic <- -2 * student_t_loglik + 2 * 3
student_t_bic <- -2 * student_t_loglik + log(n) * 3

# 7. NORMALITY TESTS
shapiro_test <- shapiro.test(r)

jarque_bera_statistic <- n / 6 * (
  sample_skewness^2 +
    (sample_kurtosis - 3)^2 / 4
)

jarque_bera_p <- pchisq(
  jarque_bera_statistic,
  df = 2,
  lower.tail = FALSE
)

# 8. EXTREME-TAIL ANALYSIS
# Compare observed exceedances with normal-distribution expectations.

z_scores <- (r - normal_mean) / normal_sd_mle

thresholds <- c(2, 3, 4)

tail_results <- data.frame(
  threshold_sd = thresholds,
  observed_count = sapply(
    thresholds,
    function(k) sum(abs(z_scores) > k)
  ),
  observed_percentage = sapply(
    thresholds,
    function(k) mean(abs(z_scores) > k) * 100
  ),
  normal_expected_percentage = sapply(
    thresholds,
    function(k) 2 * pnorm(-k) * 100
  )
)

# 9. DISTRIBUTION COMPARISON TABLE
comparison_table <- data.frame(
  distribution = c("Normal", "Student-t"),
  location = c(normal_mean, student_t_location),
  scale = c(normal_sd_mle, student_t_scale),
  degrees_of_freedom = c(NA, student_t_df),
  log_likelihood = c(normal_loglik, student_t_loglik),
  AIC = c(normal_aic, student_t_aic),
  BIC = c(normal_bic, student_t_bic)
)

# 10. SAVE NORMAL Q-Q PLOT
png(
  "results/figures/brent_return_normal_qq.png",
  width = 1200,
  height = 900,
  res = 120
)

qqnorm(
  r,
  main = "Normal Q-Q Plot of Brent Returns",
  xlab = "Theoretical Normal Quantiles",
  ylab = "Observed Return Quantiles"
)

qqline(r, col = "red", lwd = 2)

dev.off()

# 11. SAVE DISTRIBUTION COMPARISON PLOT
png(
  "results/figures/brent_return_distribution_comparison.png",
  width = 1200,
  height = 900,
  res = 120
)

hist(
  r,
  probability = TRUE,
  breaks = 80,
  main = "Brent Returns: Normal vs Student-t Fit",
  xlab = "Log return (%)",
  col = "grey85",
  border = "white"
)

x_grid <- seq(
  min(r),
  max(r),
  length.out = 2000
)

lines(
  x_grid,
  dnorm(
    x_grid,
    mean = normal_mean,
    sd = normal_sd_mle
  ),
  col = "blue",
  lwd = 2
)

lines(
  x_grid,
  dt(
    (x_grid - student_t_location) / student_t_scale,
    df = student_t_df
  ) / student_t_scale,
  col = "red",
  lwd = 2
)

legend(
  "topright",
  legend = c("Normal fit", "Student-t fit"),
  col = c("blue", "red"),
  lwd = 2,
  bty = "n"
)

dev.off()

# 12. SAVE TABLES
write.csv(
  comparison_table,
  "results/tables/06_distributional_diagnostics.csv",
  row.names = FALSE
)

# 13. SAVE SUMMARY
summary_lines <- c(
  "STEP 06A: DISTRIBUTIONAL DIAGNOSTICS",
  "",
  paste("Observations:", n),
  "",
  "DESCRIPTIVE STATISTICS",
  paste("Mean:", sample_mean),
  paste("Standard deviation:", sample_sd),
  paste("Skewness:", sample_skewness),
  paste("Pearson kurtosis:", sample_kurtosis),
  "",
  "NORMALITY TESTS",
  paste("Shapiro-Wilk statistic:", unname(shapiro_test$statistic)),
  paste("Shapiro-Wilk p-value:", shapiro_test$p.value),
  paste("Shapiro-Wilk p-value (%):", shapiro_test$p.value * 100),
  paste("Jarque-Bera statistic:", jarque_bera_statistic),
  paste("Jarque-Bera p-value:", jarque_bera_p),
  paste("Jarque-Bera p-value (%):", jarque_bera_p * 100),
  "",
  "NORMAL DISTRIBUTION FIT",
  paste("Mean:", normal_mean),
  paste("Scale:", normal_sd_mle),
  paste("Log-likelihood:", normal_loglik),
  paste("AIC:", normal_aic),
  paste("BIC:", normal_bic),
  "",
  "STUDENT-t DISTRIBUTION FIT",
  paste("Location:", student_t_location),
  paste("Scale:", student_t_scale),
  paste("Degrees of freedom:", student_t_df),
  paste("Log-likelihood:", student_t_loglik),
  paste("AIC:", student_t_aic),
  paste("BIC:", student_t_bic),
  "",
  "TAIL EXCEEDANCE RESULTS",
  capture.output(print(tail_results)),
  "",
  "MODEL COMPARISON",
  capture.output(print(comparison_table)),
  "",
  "Note: Lower AIC and BIC indicate a better fit,",
  "after accounting for the number of estimated parameters.",
  "These comparisons are in-sample distributional diagnostics,",
  "not evidence that a particular HMM specification is optimal."
)

writeLines(
  summary_lines,
  "results/tables/06_distributional_diagnostics_summary.txt"
)

# 14. CONSOLE OUTPUT
cat("\nSTEP 06A COMPLETED\n")

cat("\nOBSERVATIONS:", n, "\n")

cat("\nDESCRIPTIVE STATISTICS\n")
cat("Mean:", sample_mean, "\n")
cat("Standard deviation:", sample_sd, "\n")
cat("Skewness:", sample_skewness, "\n")
cat("Pearson kurtosis:", sample_kurtosis, "\n")

cat("\nNORMALITY TESTS\n")
print(shapiro_test)
cat("Shapiro-Wilk p-value (%):", shapiro_test$p.value * 100, "\n")
cat("Jarque-Bera statistic:", jarque_bera_statistic, "\n")
cat("Jarque-Bera p-value:", jarque_bera_p, "\n")
cat("Jarque-Bera p-value (%):", jarque_bera_p * 100, "\n")

cat("\nDISTRIBUTION COMPARISON\n")
print(comparison_table)

cat("\nTAIL EXCEEDANCE RESULTS\n")
print(tail_results)

cat("\nStudent-t optimisation convergence code:",
    student_t_fit$convergence, "\n")

cat("\nFigures saved in:", figure_dir, "\n")
cat("Tables saved in:", table_dir, "\n")