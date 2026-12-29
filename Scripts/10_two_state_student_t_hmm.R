# ============================================================
# STEP 10: TWO-STATE STUDENT-T BAYESIAN HMM
# ============================================================

library(cmdstanr)
library(posterior)

cat("\n========================================\n")
cat("TWO-STATE STUDENT-T HMM\n")
cat("========================================\n")

# ------------------------------------------------------------
# 1. CHECK CMDSTAN
# ------------------------------------------------------------

cat("\nCmdStan version:\n")
print(cmdstanr::cmdstan_version())

# ------------------------------------------------------------
# 2. LOAD RESEARCH DATA
# ------------------------------------------------------------

data_file <- file.path(
  "data",
  "processed",
  "brent_hmm_main_sample.csv"
)

if (!file.exists(data_file)) {
  stop("HMM dataset not found.")
}

brent <- read.csv(data_file)

if (!"log_return_pct" %in% names(brent)) {
  stop("Column log_return_pct not found.")
}

returns <- brent$log_return_pct

if (any(!is.finite(returns))) {
  stop("Returns contain missing or non-finite values.")
}

N <- length(returns)

cat("\nNumber of observations:", N, "\n")
cat("Mean return (%):", mean(returns), "\n")
cat("SD of returns (%):", sd(returns), "\n")

# ------------------------------------------------------------
# 3. PREPARE STAN DATA
# ------------------------------------------------------------

stan_data <- list(
  N = N,
  y = returns
)

# ------------------------------------------------------------
# 4. COMPILE MODEL
# ------------------------------------------------------------

stan_file <- file.path(
  "scripts",
  "10_two_state_student_t_hmm.stan"
)

if (!file.exists(stan_file)) {
  stop("Stan model file not found.")
}

cat("\nCompiling Stan model...\n")

model <- cmdstan_model(stan_file)

cat("\nModel compilation successful.\n")

# ------------------------------------------------------------
# 5. PREPARE OUTPUT DIRECTORY
# ------------------------------------------------------------

output_dir <- file.path(
  "results",
  "models",
  "two_state_student_t"
)

if (dir.exists(output_dir)) {
  stop(
    "Output directory already exists. ",
    "Please inspect existing results before rerunning."
  )
}

dir.create(
  output_dir,
  recursive = TRUE
)

# ------------------------------------------------------------
# 6. RUN MCMC
# ------------------------------------------------------------

cat("\nStarting Bayesian estimation...\n")

cat("Number of chains: 4\n")
cat("Iterations per chain: 15,000\n")
cat("Warm-up per chain: 3,000\n")
cat("Retained iterations per chain: 12,000\n")

cat("Total iterations: 60,000\n")
cat("Total retained draws: 48,000\n")

cat("\nSampling progress will be displayed below.\n\n")

fit <- model$sample(
  data = stan_data,
  
  seed = 20261125,
  
  chains = 4,
  parallel_chains = 4,
  
  iter_warmup = 3000,
  iter_sampling = 12000,
  
  adapt_delta = 0.95,
  max_treedepth = 12,
  
  refresh = 1000,
  
  output_dir = output_dir
)

cat("\nMCMC estimation completed.\n")

# ------------------------------------------------------------
# 7. POSTERIOR SUMMARY
# ------------------------------------------------------------

posterior_summary <- fit$summary()

cat("\nPOSTERIOR SUMMARY\n")
print(posterior_summary)

write.csv(
  posterior_summary,
  file.path(
    "results",
    "tables",
    "10_two_state_student_t_posterior.csv"
  ),
  row.names = FALSE
)

# ------------------------------------------------------------
# 8. MCMC DIAGNOSTICS
# ------------------------------------------------------------

diagnostics <- fit$diagnostic_summary()

cat("\nMCMC DIAGNOSTICS\n")
print(diagnostics)

# Divergent transitions as a percentage
divergences <- sum(diagnostics$num_divergent)

total_draws <- 4 * 12000

divergence_percentage <-
  100 * divergences / total_draws

cat(
  "\nDivergent transitions:",
  divergences,
  "\n"
)

cat(
  "Divergent transitions (%):",
  divergence_percentage,
  "%\n"
)

# ------------------------------------------------------------
# 9. SAVE DIAGNOSTICS
# ------------------------------------------------------------

diagnostic_file <- file.path(
  "results",
  "tables",
  "10_two_state_student_t_diagnostics.txt"
)

writeLines(
  capture.output({
    print(diagnostics)
    
    cat("\nDivergent transitions:", divergences)
    
    cat(
      "\nDivergent transitions (%):",
      divergence_percentage,
      "%"
    )
  }),
  diagnostic_file
)

# ------------------------------------------------------------
# 10. SAVE FIT OBJECT
# ------------------------------------------------------------

saveRDS(
  fit,
  file.path(
    "results",
    "models",
    "10_two_state_student_t_fit.rds"
  )
)

cat("\n========================================\n")
cat("STEP 10 COMPLETED\n")
cat("========================================\n")