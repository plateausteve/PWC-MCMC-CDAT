// Bayesian 1d paired comparison model (Thurstone-Mosteller with rater discrimination)
// Replication of MCMCpack::MCMCpaircompare with explicit priors
//
// Model:
//   P(choose item j1 over j2) = Phi(alpha_r * (theta_j1 - theta_j2))
//
// Priors matching MCMCpack defaults when theta_sd = 1 and alpha_sd = 2:
//   theta_i ~ Normal(0, theta_sd)
//   alpha_r ~ Normal(0, alpha_sd), constrained > 0 to resolve sign-flip non-identifiability
//   (MCMCpack initialises alpha=1 and stays in the positive mode; this matches that)

data {
  int<lower=1> N;                         // number of pairwise comparisons
  int<lower=1> I;                         // number of items
  int<lower=1> R;                         // number of raters
  array[N] int<lower=1, upper=I> item1;   // index of item j1
  array[N] int<lower=1, upper=I> item2;   // index of item j2
  array[N] int<lower=1, upper=R> rater;   // index of rater
  array[N] int<lower=0, upper=1> choice;  // 1 = item j1 chosen, 0 = item j2 chosen
  real<lower=0> theta_sd;                 // prior SD for item locations
  real<lower=0> alpha_sd;                 // prior SD for rater discrimination
}

parameters {
  vector[I] theta;               // item latent quality values
  vector<lower=0>[R] alpha;      // rater discrimination (constrained positive)
}

model {
  // Priors: theta_sd = 1 matches MCMCpack theta Normal(0, 1);
  // alpha_sd = 2 matches MCMCpack alpha Normal(0, 4) variance.
  theta ~ normal(0, theta_sd);
  alpha ~ normal(0, alpha_sd);   // half-normal due to lower=0 constraint

  // Likelihood: probit link
  for (n in 1:N) {
    real eta = alpha[rater[n]] * (theta[item1[n]] - theta[item2[n]]);
    choice[n] ~ bernoulli(Phi(eta));
  }
}

generated quantities {
  // Log-likelihood for each observation (for LOO-IC later)
  vector[N] log_lik;
  for (n in 1:N) {
    real eta = alpha[rater[n]] * (theta[item1[n]] - theta[item2[n]]);
    log_lik[n] = bernoulli_lpmf(choice[n] | Phi(eta));
  }
}
