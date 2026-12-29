data {
  int<lower=1> N;
  vector[N] y;
}

parameters {
  simplex[3] initial_prob;

  array[3] simplex[3] transition_row;

  real log_sigma1;
  real log_sigma_gap1;
  real log_sigma_gap2;

  real<lower=0> nu_minus_two;
}

transformed parameters {

  real<lower=0> sigma1;
  real<lower=0> sigma2;
  real<lower=0> sigma3;

  real<lower=2> nu;

  matrix[3, 3] transition;

  sigma1 = exp(log_sigma1);

  sigma2 = sigma1 + exp(log_sigma_gap1);

  sigma3 = sigma2 + exp(log_sigma_gap2);

  nu = 2 + nu_minus_two;

  for (i in 1:3) {
    for (j in 1:3) {
      transition[i, j] = transition_row[i][j];
    }
  }
}

model {

  // --------------------------------------------------
  // 1. Priors
  // --------------------------------------------------

  initial_prob ~ dirichlet(rep_vector(1.0, 3));

  // Each state has an expected prior persistence of 80%
  transition_row[1] ~ dirichlet([8.0, 1.0, 1.0]');
  transition_row[2] ~ dirichlet([1.0, 8.0, 1.0]');
  transition_row[3] ~ dirichlet([1.0, 1.0, 8.0]');

  // Volatility scale priors
  log_sigma1 ~ normal(log(1.5), 0.7);

  log_sigma_gap1 ~ normal(log(1.5), 0.7);

  log_sigma_gap2 ~ normal(log(1.5), 0.7);

  // Student-t degrees of freedom prior
  nu_minus_two ~ exponential(0.1);


  // --------------------------------------------------
  // 2. Forward algorithm
  // --------------------------------------------------

  {
    vector[3] log_alpha;

    // Initial observation
    for (j in 1:3) {

      real emission;

      if (j == 1) {
        emission = student_t_lpdf(y[1] | nu, 0, sigma1);
      } else if (j == 2) {
        emission = student_t_lpdf(y[1] | nu, 0, sigma2);
      } else {
        emission = student_t_lpdf(y[1] | nu, 0, sigma3);
      }

      log_alpha[j] = log(initial_prob[j]) + emission;
    }

    // Remaining observations
    for (t in 2:N) {

      vector[3] next_log_alpha;

      for (j in 1:3) {

        real emission;

        if (j == 1) {
          emission = student_t_lpdf(y[t] | nu, 0, sigma1);
        } else if (j == 2) {
          emission = student_t_lpdf(y[t] | nu, 0, sigma2);
        } else {
          emission = student_t_lpdf(y[t] | nu, 0, sigma3);
        }

        next_log_alpha[j] =
          emission +
          log_sum_exp(
            log_alpha + log(transition[, j])
          );
      }

      log_alpha = next_log_alpha;
    }

    // Marginal likelihood
    target += log_sum_exp(log_alpha);
  }
}
