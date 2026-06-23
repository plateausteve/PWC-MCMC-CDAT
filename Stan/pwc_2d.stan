// Bayesian 2d paired comparison model with rater perceptual orientation angle
// Replication of MCMCpack::MCMCpaircompare2d with explicit priors
//
// Model:
//   P(choose j1 over j2) = Phi(cos(gamma_r) * (theta1_j1 - theta1_j2)
//                             + sin(gamma_r) * (theta2_j1 - theta2_j2))
//
// Identifiability constraints (same as MCMCpack theta.constraints):
//   Item idx_c1 (5074): theta1 > 0, theta2 < 0
//   Item idx_c2 (5495): theta1 < 0, theta2 > 0
//
// Priors:
//   theta1, theta2 ~ Normal(0, theta_sd)  [theta_sd = 1 matches MCMCpack default]
//   gamma_r        ~ Uniform(0, pi/2)  [rater angle in first quadrant]

data {
  int<lower=1> N;                          // number of pairwise comparisons
  int<lower=1> I;                          // number of items
  int<lower=1> R;                          // number of raters
  array[N] int<lower=1, upper=I> item1;    // index of item j1
  array[N] int<lower=1, upper=I> item2;    // index of item j2
  array[N] int<lower=1, upper=R> rater;    // index of rater
  array[N] int<lower=0, upper=1> choice;   // 1 = j1 chosen, 0 = j2 chosen
  int<lower=1, upper=I> idx_c1;            // index of anchor item 1 (5074)
  int<lower=1, upper=I> idx_c2;            // index of anchor item 2 (5495)
  real<lower=0> theta_sd;                  // prior SD for item coordinates
}

parameters {
  // Unconstrained theta parameters for all items except the two anchors
  vector[I - 2] theta1_unc;
  vector[I - 2] theta2_unc;

  // Anchor item 1 (5074): theta1 > 0, theta2 < 0
  real<lower=0> theta1_c1_pos;
  real<upper=0> theta2_c1_neg;

  // Anchor item 2 (5495): theta1 < 0, theta2 > 0
  real<upper=0> theta1_c2_neg;
  real<lower=0> theta2_c2_pos;

  // Rater orientation angles in [0, pi/2]
  vector<lower=0, upper=pi()/ 2>[R] gamma;
}

transformed parameters {
  // Assemble full theta vectors by slotting constrained anchors into place
  vector[I] theta1;
  vector[I] theta2;

  {
    int unc_idx = 1;
    for (i in 1:I) {
      if (i == idx_c1) {
        theta1[i] = theta1_c1_pos;
        theta2[i] = theta2_c1_neg;
      } else if (i == idx_c2) {
        theta1[i] = theta1_c2_neg;
        theta2[i] = theta2_c2_pos;
      } else {
        theta1[i] = theta1_unc[unc_idx];
        theta2[i] = theta2_unc[unc_idx];
        unc_idx += 1;
      }
    }
  }
}

model {
  // Priors: theta_sd = 1 matches MCMCpack Normal(0, 1) variance.
  theta1_unc    ~ normal(0, theta_sd);
  theta2_unc    ~ normal(0, theta_sd);
  theta1_c1_pos ~ normal(0, theta_sd);
  theta2_c1_neg ~ normal(0, theta_sd);
  theta1_c2_neg ~ normal(0, theta_sd);
  theta2_c2_pos ~ normal(0, theta_sd);

  // Uniform prior on rater orientation angle
  gamma ~ uniform(0, pi() / 2);

  // Likelihood: probit with angular projection
  for (n in 1:N) {
    real diff1 = theta1[item1[n]] - theta1[item2[n]];
    real diff2 = theta2[item1[n]] - theta2[item2[n]];
    real eta   = cos(gamma[rater[n]]) * diff1 + sin(gamma[rater[n]]) * diff2;
    choice[n] ~ bernoulli(Phi(eta));
  }
}

generated quantities {
  // Per-observation log-likelihood for LOO-IC
  vector[N] log_lik;
  for (n in 1:N) {
    real diff1 = theta1[item1[n]] - theta1[item2[n]];
    real diff2 = theta2[item1[n]] - theta2[item2[n]];
    real eta   = cos(gamma[rater[n]]) * diff1 + sin(gamma[rater[n]]) * diff2;
    log_lik[n] = bernoulli_lpmf(choice[n] | Phi(eta));
  }
}
