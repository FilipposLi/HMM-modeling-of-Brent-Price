data {
  int<lower=1> N;
  vector[N] y;
}

parameters {
  simplex[2] initial_prob;

  vector<lower=0, upper=1>[2] stay_prob;

  real log_sigma1;
  real log_sigma_gap;

  real<lower=0> nu_minus_two;
}

transformed parameters {
  real<lower=0> sigma1;
  real<lower=0> sigma2;
  real<lower=2> nu;

  matrix[2, 2] transition;

  sigma1 = exp(log_sigma1);
  sigma2 = sigma1 + exp(log_sigma_gap);

  nu = 2 + nu_minus_two;

  // Transition matrix
  transition[1, 1] = stay_prob[1];
  transition[1, 2] = 1 - stay_prob[1];

  transition[2, 1] = 1 - stay_prob[2];
  transition[2, 2] = stay_prob[2];
}

model {
  // Prior distributions
  initial_prob ~ dirichlet(rep_vector(1.0, 2));

  stay_prob ~ beta(8, 2);

  log_sigma1 ~ normal(log(1.5), 0.7);
  log_sigma_gap ~ normal(log(1.5), 0.7);

  nu_minus_two ~ exponential(0.1);

  // Forward algorithm: marginalise hidden states
  {
    vector[2] log_alpha;

    for (j in 1:2) {
      log_alpha[j] =
        log(initial_prob[j]) +
        student_t_lpdf(y[1] | nu, 0, 
          j == 1 ? sigma1 : sigma2);
    }

    for (t in 2:N) {
      vector[2] next_log_alpha;

      for (j in 1:2) {
        real emission;

        if (j == 1) {
          emission = student_t_lpdf(
            y[t] | nu, 0, sigma1
          );
        } else {
          emission = student_t_lpdf(
            y[t] | nu, 0, sigma2
          );
        }

        next_log_alpha[j] =
          emission +
          log_sum_exp(
            log_alpha + log(transition[, j])
          );
      }

      log_alpha = next_log_alpha;
    }

    target += log_sum_exp(log_alpha);
  }
}
