## PPMC with item win test statistics

# A function to examine the difference between proportion of observed win rates for each item and simulated win rates for each item, based on the same simulated sets of data above.
# 
# Compute observed win rate for each item in observed and simulated, which is the proportion of times it was chosen in comparisons in the observed data.
# 
# For each posterior predictive simulated data set: - Compute simulated win rate for each item - Calculate the chi-square-like discrepancy of win rates, which is the sum for all j of the squared difference between observed win proportions and simulated win proportions (+ $\epsilon$ as small number to avoid divide by 0 errors) - Compare observed vs simulated to get a p-value
# 

compute_ppp_item_chisq <- function(observed_binary, sim_matrix, itemj1, itemj2, epsilon = 1e-6) {
  all_items <- unique(c(itemj1, itemj2))
  n_items <- length(all_items)
  n_reps <- nrow(sim_matrix)
  
  # Compute observed win counts per item
  obs_wins <- setNames(rep(0, n_items), all_items)
  for (i in seq_along(observed_binary)) {
    winner <- if (observed_binary[i] == 1) itemj1[i] else itemj2[i]
    obs_wins[as.character(winner)] <- obs_wins[as.character(winner)] + 1
  }
  obs_rates <- obs_wins / sum(obs_wins)
  
  # Compute discrepancy of observed win rates vs each simulated replication
  sim_discrepancies <- numeric(n_reps)
  for (r in 1:n_reps) {
    sim_wins <- setNames(rep(0, n_items), all_items)
    for (i in seq_along(observed_binary)) {
      winner <- if (sim_matrix[r, i] == 1) itemj1[i] else itemj2[i]
      sim_wins[as.character(winner)] <- sim_wins[as.character(winner)] + 1
    }
    sim_rates <- sim_wins / sum(sim_wins)
    
    # Chi-square style discrepancy
    sim_discrepancies[r] <- sum((obs_rates - sim_rates)^2 / (sim_rates + epsilon))
  }
  
  obs_discrepancy <- median(sim_discrepancies)  # Treating this as the expected baseline
  ppp <- mean(sim_discrepancies >= obs_discrepancy)
  
  list(
    observed = obs_discrepancy,
    simulated = sim_discrepancies,
    ppp = ppp
  )
}

# First, feed the simulated data for the 2dDP model into it.

itemChisq2dDP <- compute_ppp_item_chisq(
  observed_binary = observed_binary,
  sim_matrix = sim_2dDP,
  itemj1 = pairDataCDAT$itemj1,
  itemj2 = pairDataCDAT$itemj2
)
itemChisq2dDP


# Plot the observed proportion of item wins to the distribution of simulated item wins in each comparison.


# Density of simulated proportions
dens <- density(itemChisq2dDP$simulated)

# Plot
plot(dens, main = "Posterior Predictive Density (2D DP Prior Model)",
     xlab = "Simulated Chi-square Discrepancy of Proportion of Item Wins",
     ylab = "Density", lwd = 2, col = "steelblue")

# Add observed value as a vertical red line
abline(v = itemChisq2dDP$observed, col = "red", lwd = 2, lty = 2)

# Add legend
legend("topright", legend = "Median of Discrepancies (Simulated to Observed)", col = "red", lty = 2, lwd = 2)


# Next, the 2d model


itemChisq2d <- compute_ppp_item_chisq(
  observed_binary = observed_binary,
  sim_matrix = sim_2d,
  itemj1 = pairDataCDAT$itemj1,
  itemj2 = pairDataCDAT$itemj2
)
itemChisq2d


# Plot the observed proportion of item wins to the distribution of simulated item wins in each comparison.


# Density of simulated proportions
dens <- density(itemChisq2d$simulated)

# Plot
plot(dens, main = "Posterior Predictive Density (2D Normal Prior Model)",
     xlab = "Simulated Chi-square Discrepancy of Proportion of Item Wins",
     ylab = "Density", lwd = 2, col = "steelblue")

# Add observed value as a vertical red line
abline(v = itemChisq2d$observed, col = "red", lwd = 2, lty = 2)

# Add legend
legend("topright", legend = "Median of Discrepancies (Simulated to Observed)", col = "red", lty = 2, lwd = 2)


# Finally, the 1d model


itemChisq1d <- compute_ppp_item_chisq(
  observed_binary = observed_binary,
  sim_matrix = sim_1d,
  itemj1 = pairDataCDAT$itemj1,
  itemj2 = pairDataCDAT$itemj2
)
itemChisq1d


# Plot the observed proportion of item wins to the distribution of simulated item wins in each comparison.


# Density of simulated proportions
dens <- density(itemChisq1d$simulated)

# Plot
plot(dens, main = "Posterior Predictive Density (1D Normal Prior Model)",
     xlab = "Simulated Chi-square Discrepancy of Proportion of Item Wins",
     ylab = "Density", lwd = 2, col = "steelblue")

# Add observed value as a vertical red line
abline(v = itemChisq1d$observed, col = "red", lwd = 2, lty = 2)

# Add legend
legend("topright", legend = "Median of Discrepancies (Simulated to Observed)", col = "red", lty = 2, lwd = 2)

