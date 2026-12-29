# ============================================================
# STEP 11D: THREE-STATE STUDENT-t HMM ESTIMATION
# Brent Crude Oil Returns
# ============================================================


# 1. Load packages --------------------------------------------

library(cmdstanr)
library(posterior)


# 2. Define project paths -------------------------------------

data_file <- "data/processed/brent_hmm_main_sample.csv"

stan_file <- "scripts/11_three_state_student_t_hmm.stan"

model_dir <- "results/models/3_state_HMM"

table_dir <- "results/tables/3_state_HMM"

figure_dir <- "results/figures/3_state_HMM"

cmdstan_dir <- file.path(model_dir, "cmdstan_output")

dir.create(model_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(table_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(figure_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(cmdstan_dir, recursive = TRUE, showWarnings = FALSE)


# 3. Load and validate data ----------------------------------

hmm_data <- read.csv(data_file)

y <- as.numeric(hmm_data$log_return_pct)

if (length(y) != 2833) {
  stop("Unexpected number of observations.")
}

if (any(!is.finite(y))) {
  stop("Non-finite return observations detected.")
}

N <- length(y)

stan_data <- list(
  N = N,
  y = y
)

cat("\nTHREE-STATE STUDENT-t HMM\n")
cat("==============================\n")
cat("Observations:", N, "\n")
cat("First date:", hmm_data$date[1], "\n")
cat("Last date:", hmm_data$date[N], "\n")


# 4. Compile model --------------------------------------------

cat("\nCompiling Stan model...\n")

model_3state <- cmdstan_model(
  stan_file,
  force_recompile = FALSE
)

cat("Stan model compiled successfully.\n")


# 5. Bayesian estimation -------------------------------------

cat("\nStarting Bayesian estimation...\n")
cat("Four MCMC chains will run.\n")
cat("Progress will be displayed in the console.\n\n")

start_time <- Sys.time()

fit_3state <- model_3state$sample(
  data = stan_data,
  
  seed = 20261125,
  
  chains = 4,
  parallel_chains = 4,
  
  iter_warmup = 3000,
  iter_sampling = 12000,
  
  refresh = 100,
  
  output_dir = cmdstan_dir,
  output_basename = "11_three_state_student_t",
  
  save_warmup = FALSE
)

end_time <- Sys.time()

runtime_minutes <- as.numeric(
  difftime(end_time, start_time, units = "mins")
)

cat("\nEstimation completed.\n")
cat("Runtime:", round(runtime_minutes, 2), "minutes\n")


# 6. Save fitted model ----------------------------------------

fit_file <- file.path(
  model_dir,
  "11_three_state_student_t_fit.rds"
)

saveRDS(
  fit_3state,
  fit_file
)

cat("Fitted model saved:", fit_file, "\n")


# 7. Posterior parameter summary -----------------------------

posterior_summary <- fit_3state$summary()

write.csv(
  posterior_summary,
  file.path(
    table_dir,
    "11_three_state_posterior_summary.csv"
  ),
  row.names = FALSE
)

cat("\nPosterior parameter summary saved.\n")


# 8. MCMC convergence diagnostics ----------------------------

diagnostics <- fit_3state$diagnostic_summary()

write.csv(
  diagnostics,
  file.path(
    table_dir,
    "11_three_state_mcmc_diagnostics.csv"
  ),
  row.names = FALSE
)

cat("\nMCMC diagnostic summary:\n")
print(diagnostics)


# 9. Calculate overall diagnostic indicators -----------------

divergences <- sum(diagnostics$num_divergent)

treedepth_exceeded <- sum(
  diagnostics$num_max_treedepth
)

ebfmi_percent <- diagnostics$ebfmi * 100

summary_text <- file.path(
  table_dir,
  "11_three_state_estimation_summary.txt"
)

sink(summary_text)

cat("THREE-STATE STUDENT-t HMM\n")
cat("==============================\n\n")

cat("Number of observations:", N, "\n")
cat("First date:", hmm_data$date[1], "\n")
cat("Last date:", hmm_data$date[N], "\n\n")

cat("MCMC CONFIGURATION\n")
cat("------------------------------\n")
cat("Chains: 4\n")
cat("Iterations per chain: 15000\n")
cat("Warm-up per chain: 3000\n")
cat("Retained draws per chain: 12000\n")
cat("Total retained draws: 48000\n\n")

cat("RUNTIME\n")
cat("------------------------------\n")
cat("Minutes:", round(runtime_minutes, 2), "\n\n")

cat("CONVERGENCE SUMMARY\n")
cat("------------------------------\n")

cat("Maximum Rhat:",
    max(posterior_summary$rhat, na.rm = TRUE), "\n")

cat("Minimum bulk ESS:",
    min(posterior_summary$ess_bulk, na.rm = TRUE), "\n")

cat("Minimum tail ESS:",
    min(posterior_summary$ess_tail, na.rm = TRUE), "\n\n")

cat("SAMPLING DIAGNOSTICS\n")
cat("------------------------------\n")

cat("Divergences:", divergences, "\n")

cat("Divergence percentage:",
    round(100 * divergences / 48000, 4), "%\n")

cat("Treedepth exceedances:",
    treedepth_exceeded, "\n\n")

cat("E-BFMI by chain:\n")

for (i in seq_along(ebfmi_percent)) {
  cat(
    "Chain", i, ":",
    round(ebfmi_percent[i], 2), "%\n"
  )
}

sink()


# 10. Completion message --------------------------------------

cat("\nSTEP 11D COMPLETED SUCCESSFULLY\n")
cat("-----------------------------------\n")

cat("Fitted model:\n", fit_file, "\n")

cat("Posterior summary saved.\n")
cat("MCMC diagnostics saved.\n")
cat("Estimation summary saved.\n")

cat("\nNext step: convergence assessment and trace plots.\n")