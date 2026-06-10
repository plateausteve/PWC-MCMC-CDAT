install.packages("gganimate")
install.packages("gifski")  # For GIF rendering
install.packages("av")      # For video rendering (MP4, MOV)
install.packages("transformr")  # Needed for smooth transitions in gganimate
install.packages("ggforce")

library(gifski)
library(av)
library(reshape2)
library(transformr)
library(coda)  # MCMC diagnostics and extraction
library(gganimate)
library(dplyr)
library(tidyr)
library(ggplot2)
library(ggforce)
library(MCMCpack)
library(purrr)


load("pairDataCDAT.Rda")

colnames(pairDataCDAT) <- c("judge","itemj1", "itemj2","choice")
# That loads it under its save label as 'set4'
# Now prepare the data for easy matching to student responses as PDFs labeled by 4-digit random code
# Create a named vector for the mapping: names are the original IDs and values are the new numbers.
lookup <- c("60" = 1121, "61" = 1154, "62" = 1222, "63" = 1637,
            "64" = 1995, "65" = 3369, "66" = 4004, "67" = 4209,
            "68" = 4268, "69" = 4841, "70" = 5074, "71" = 5495,
            "72" = 5710, "73" = 8294, "74" = 8980, "75" = 9899)

# Map the itemj1 and itemj2 columns using the lookup vector.
pairDataCDAT$itemj1 <- lookup[as.character(pairDataCDAT$itemj1)]
pairDataCDAT$itemj2 <- lookup[as.character(pairDataCDAT$itemj2)]
pairDataCDAT$choice <- lookup[as.character(pairDataCDAT$choice)]

# Sort for easy matching in theta.start matrix below
pairDataCDAT <- pairDataCDAT[order(pairDataCDAT$itemj1), ] 

save(pairDataCDAT, file = "pairDataCDAT.1.Rda")

##############################################
## 2d DP pairwise comparison model
##############################################
set.seed(1234)
I <- length(unique(pairDataCDAT$judge))
J <- length(unique(pairDataCDAT$scripti)) # This is not used in the code below

# Initialize Respondent-Specific Parameters (γ)
# The vector γγ represents each respondent’s perceptual orientation in the 2D latent space.
# Initially, all respondents are assigned a value of π/4π/4 (45° in radians).
# The second line randomizes the starting values within a small range [π/4−0.4,π/4+0.4][π/4−0.4,π/4+0.4] 
# to introduce slight variation.

gamma.start <- rep(pi/4,I) 
# If used, this would replace the constant with I random values from a uniform distribution between 0 and π/2,
# using a broader random initialization instead of the current approach, which uses a small random variation around π/4.
# runif(I)*pi/2. 
gamma.start <- runif(I, pi/4-.4, pi/4+.4) 

# Initialize Object (Statement) Parameters (θ)
theta.start <- matrix(0, 16, 2) # 16 scripts, two dimensions
# Creates a 16×2 matrix (theta.start) to store the latent attributes of statements along two dimensions.
# Initially, all values are set to 0.


# Specific starting values are set for certain scripts:

# Find the matching indices for the anchor scripts in the matrix by viewing them in order
unique(pairDataCDAT$itemj1)

# These values anchor certain scripts in the latent space.
theta.start[11,1] <- 1   ## script 5074 has high creative elaboration
theta.start[11,2] <- -1  ## script 5074 has low conventional representation
theta.start[12,1] <- -1  ## script 5495 has low creative elaboration
theta.start[12,2] <- 1   ## script 5495 has high conventional representation

# theta.constraints: Constraints on the statement parameters θ:


out.2dDP <- MCMCpaircompare2dDP(pairDataCDAT,
                                theta.constraints=list( 
                                  # Note that "+" = constrained to be positive and "-" = constrained to be negative
                                  # Note that "n" = fixed value if desired
                                  '5074' = list(1, "+"),  # Constraining each item to one quadrant based on theory
                                  '5074' = list(2, "-"),
                                  '5495' = list(1, "-"), 
                                  '5495' = list(2, "+")   
                                  ),  
                                verbose=1000, # Prints status updates every __ iterations.
                                burnin=0, # Discards the first __ samples to allow the Markov Chain to stabilize.
                                mcmc=1000,  # Runs __ iterations for estimation.
                                thin=1,      # Keeps every __th sample to reduce autocorrelation.
                                seed = 1234, # Ensures reproducibility of results.
                                gamma.start=gamma.start, # Uses the initialized respondent perception values.
                                alpha = 1,         # Sets the Dirichlet Process concentration parameter.
                                cluster.max=4,    # Allows up to _ clusters of respondents.
                                cluster.mcmc=50,   # Runs 50 iterations of MCMC for clustering.
                                alpha.fixed=FALSE, # Allows the concentration parameter to be learned from the data.
                                a0=1, b0=1,        # Hyperparameters for the Dirichlet Process prior.
                                theta.start=theta.start,
                                store.theta=TRUE, store.gamma=TRUE, # Saves both rater-specific and item-specific estimates.
                                tune=.3,          # Sets the tuning parameter for the Metropolis-Hastings step.
                                procrustes=FALSE)  # Disables Procrustes alignment, which adjusts rotations to make dimensions comparable across simulations.

save(out.2dDP, file="out-2dDP-CDAT.Rda")

gammas <- out.2dDP[, grep("gamma", colnames(out))]
gamma.hat <- colMeans(gammas)
M <- nrow(out) ## number of MCMC draws

summary.mcmc(out.2dDP)

# mean posterior probability that the model assigns the correct response to each comparison

items <- sort(unique(c(pairDataCDAT$itemj1, pairDataCDAT$itemj2)))
judges <- sort(unique(pairDataCDAT$judge))

# Index match
item_index <- setNames(seq_along(items), items)
judge_index <- setNames(seq_along(judges), judges)



mcmc_mat <- as.matrix(out.2dDP)

# Posterior draws
theta1_samples <- mcmc_mat[, grep("^theta1\\.", colnames(mcmc_mat))]
theta2_samples <- mcmc_mat[, grep("^theta2\\.", colnames(mcmc_mat))]
gamma_samples  <- mcmc_mat[, grep("^gamma\\.",  colnames(mcmc_mat))]

n_samples <- nrow(theta1_samples)

# Helper to get projection vector
proj_vec <- function(gamma) c(cos(gamma), sin(gamma))

# Loop over each row of pairDataCDAT
posterior_probs <- map_dbl(1:nrow(pairDataCDAT), function(i) {
  row <- pairDataCDAT[i, ]
  j1 <- item_index[[as.character(row$itemj1)]]
  j2 <- item_index[[as.character(row$itemj2)]]
  ri <- judge_index[[as.character(row$judge)]]
  y_obs <- row$choice
  
  probs <- numeric(n_samples)
  
  for (s in 1:n_samples) {
    gamma_i <- gamma_samples[s, ri]
    g_vec <- proj_vec(gamma_i)
    
    theta_j1 <- c(theta1_samples[s, j1], theta2_samples[s, j1])
    theta_j2 <- c(theta1_samples[s, j2], theta2_samples[s, j2])
    
    diff_proj <- sum(g_vec * (theta_j1 - theta_j2))
    p <- pnorm(diff_proj)
    
    probs[s] <- if (y_obs == row$itemj1) p else (1 - p)
  }
  
  mean(probs)
})

mean(posterior_probs)  # Your in-sample posterior predictive p-value

mean(posterior_probs > 0.5)

# Table 1: Posterior Estimates of θ Parameters (Latent Item Positions)
# 1. Create a summary dataframe of θ₁ and θ₂

theta1_cols <- grep("^theta1\\.", colnames(mcmc_mat), value = TRUE)
theta2_cols <- gsub("theta1", "theta2", theta1_cols)

theta_summary <- data.frame(
  ItemID = gsub("theta1\\.", "", theta1_cols),
  theta1_mean = apply(mcmc_mat[, theta1_cols], 2, mean),
  theta1_sd   = apply(mcmc_mat[, theta1_cols], 2, sd),
  theta1_lb   = apply(mcmc_mat[, theta1_cols], 2, quantile, probs = 0.025),
  theta1_ub   = apply(mcmc_mat[, theta1_cols], 2, quantile, probs = 0.975),
  theta2_mean = apply(mcmc_mat[, theta2_cols], 2, mean),
  theta2_sd   = apply(mcmc_mat[, theta2_cols], 2, sd),
  theta2_lb   = apply(mcmc_mat[, theta2_cols], 2, quantile, probs = 0.025),
  theta2_ub   = apply(mcmc_mat[, theta2_cols], 2, quantile, probs = 0.975)
)


# Table 2: Posterior Estimates of γ Parameters (Rater Orientations)

gamma_cols <- grep("^gamma\\.", colnames(mcmc_mat), value = TRUE)

gamma_summary <- data.frame(
  JudgeID   = gsub("gamma\\.", "", gamma_cols),
  gamma_mean = apply(mcmc_mat[, gamma_cols], 2, mean),
  gamma_sd   = apply(mcmc_mat[, gamma_cols], 2, sd),
  gamma_lb   = apply(mcmc_mat[, gamma_cols], 2, quantile, probs = 0.025),
  gamma_ub   = apply(mcmc_mat[, gamma_cols], 2, quantile, probs = 0.975)
)


#Table 3 (Optional): Posterior Mode Cluster Assignments

# Extract the most common cluster assignment for each rater:
  
cluster_cols <- grep("^cluster\\.", colnames(mcmc_mat), value = TRUE)

get_mode <- function(x) {
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}

cluster_summary <- data.frame(
  JudgeID = gsub("cluster\\.", "", cluster_cols),
  cluster_mode = apply(mcmc_mat[, cluster_cols], 2, get_mode)
)

# Combine with gamma_summary
gamma_summary <- merge(gamma_summary, cluster_summary, by = "JudgeID")
gamma_summary


#############################################
#
# Simple plots and histograms of model output
#
#############################################

# Four is best practice with different seeds and different chains
# Try different priors

df_theta <- data.frame(
  script = unique(pairDataCDAT$itemj1),
  theta1 = summary(out.2dDP)$statistics[grepl("theta1", rownames(summary(out.2dDP)$statistics)), "Mean"],
  theta2 = summary(out.2dDP)$statistics[grepl("theta2", rownames(summary(out.2dDP)$statistics)), "Mean"]
)

ggplot(df_theta, aes(x = theta1, y = theta2, label = script)) +
  geom_point() +
  geom_text(vjust = -0.5) +
  theme_minimal() +
  labs(title = "Item Positions in 2D Latent Space", x = "Dimension 1 Creative", y = "Dimension 2 Graphic Convention")


# Identify Clusters of Judges

df_clusters <- data.frame(
  respondent = as.numeric(gsub("cluster.", "", rownames(summary(out.2dDP)$statistics[grepl("cluster", rownames(summary(out.2dDP)$statistics)), ]))),
  cluster = summary(out.2dDP)$statistics[grepl("cluster", rownames(summary(out.2dDP)$statistics)), "Mean"]
)

# Histogram of clusters

ggplot(df_clusters, aes(x = cluster)) +
  geom_histogram(bins = 10, alpha = 0.5) +
  theme_minimal() +
  labs(title = "Distribution of Judge Clusters", x = "Cluster", y = "Count")

# Compare Judge Sensitivities

df_gamma <- data.frame(
  respondent = as.numeric(gsub("gamma.", "", rownames(summary(out.2dDP)$statistics[grepl("gamma", rownames(summary(out.2dDP)$statistics)), ]))),
  gamma = summary(out.2dDP)$statistics[grepl("gamma", rownames(summary(out.2dDP)$statistics)), "Mean"]
)

ggplot(df_gamma, aes(x = gamma)) +
  geom_histogram(bins = 20, fill = "red", alpha = 0.5) +
  theme_minimal() +
  labs(title = "Distribution of Judge Sensitivities", x = "Gamma Value", y = "Count")

# Latent Space Plot with Confidence Intervals

# Extract theta values and credible intervals
df_theta <- data.frame(
  script = unique(pairDataCDAT$itemj1),
  theta1_mean = summary(out.2dDP)$statistics[grepl("theta1", rownames(summary(out.2dDP)$statistics)), "Mean"],
  theta2_mean = summary(out.2dDP)$statistics[grepl("theta2", rownames(summary(out.2dDP)$statistics)), "Mean"],
  theta1_lower = summary(out.2dDP)$quantiles[grepl("theta1", rownames(summary(out.2dDP)$quantiles)), "2.5%"],
  theta1_upper = summary(out.2dDP)$quantiles[grepl("theta1", rownames(summary(out.2dDP)$quantiles)), "97.5%"],
  theta2_lower = summary(out.2dDP)$quantiles[grepl("theta2", rownames(summary(out.2dDP)$quantiles)), "2.5%"],
  theta2_upper = summary(out.2dDP)$quantiles[grepl("theta2", rownames(summary(out.2dDP)$quantiles)), "97.5%"]
)

# Plot latent space with confidence intervals
ggplot(df_theta, aes(x = theta1_mean, y = theta2_mean, label = script)) +
  geom_point(size = 3, color = "blue") +  # Mean positions
  geom_errorbar(aes(ymin = theta2_lower, ymax = theta2_upper), width = 0, color = "gray") +  # Vertical error bars
  geom_errorbarh(aes(xmin = theta1_lower, xmax = theta1_upper), height = 0, color = "gray") +  # Horizontal error bars
  geom_text(vjust = -0.5, hjust = 0.5, size = 3) +  # Labels for scripts
  theme_minimal() +
  labs(title = "Item Positions in 2D Latent Space with Credible Intervals",
       x = "Dimension 1 Creative (Theta1)", 
       y = "Dimension 2 Convention (Theta2)")


# Extract gamma values from the MCMC summary

# Get full MCMC summary
gamma_stats <- summary(out.2dDP)$statistics

# Extract posterior mean gammas
gamma_cols <- grep("^gamma\\.", colnames(out.2dDP), value = TRUE)
gamma_samples <- as.matrix(out.2dDP[, gamma_cols])
gamma_means <- colMeans(gamma_samples)
judge_ids <- as.numeric(gsub("gamma\\.", "", names(gamma_means)))



# Convert radians to 2D coordinates (unit circle)
df_gamma <- data.frame(
  judge_id = judge_ids,
  gamma_angle = gamma_means,
  gamma1 = cos(gamma_means),
  gamma2 = sin(gamma_means)
)



library(ggrepel)
geom_text_repel(
  aes(x = 1.1 * gamma1, y = 1.1 * gamma2, label = judge_id),
  size = 3, force = 5, max.overlaps = Inf,
  segment.size = 0.3,
  segment.color = "gray30"
)



ggplot(df_gamma, aes(x = 0, y = 0)) +
  geom_segment(aes(xend = gamma1, yend = gamma2),
               arrow = arrow(length = unit(0.15, "inches")),
               color = "blue") +
  geom_text_repel(aes(x = 1.1 * gamma1, y = 1.1 * gamma2, label = judge_ids),
                  size = 3, max.overlaps = Inf, force = 1) +
  coord_fixed() +
  xlim(-0.2, 1.2) + ylim(-0.2, 1.2) +
  theme_minimal() +
  labs(title = "Judge Orientations (Gamma as Radians)",
       x = "Latent Dimension 1 Creativity", y = "Latent Dimension 2 Convention")

######################################################
#
# 2d model with normal prior
#
####################################

out.2d <- MCMCpaircompare2d(pairDataCDAT,
                                theta.constraints=list( 
                                  # Note that "+" = constrained to be positive and "-" = constrained to be negative
                                  # Note that "n" = fixed value if desired
                                  '5074' = list(1, "+"),  # Constraining each item to one quadrant based on theory
                                  '5074' = list(2, "-"),
                                  '5495' = list(1, "-"), 
                                  '5495' = list(2, "+")   
                                ),  
                                # The below settings are all the same as Yu & Quinn (2022) except the cluster.max = 16 
                                verbose=100, # Prints status updates every __ iterations.
                                burnin=0, # Discards the first __ samples to allow the Markov Chain to stabilize.
                                mcmc=5000,  # Runs __ iterations for estimation.
                                thin=5,      # Keeps every __th sample to reduce autocorrelation.
                                seed = 12345, # Ensures reproducibility of results.
                                alpha.fixed=FALSE, # Allows the concentration parameter to be learned from the data.
                                theta.start=theta.start,
                                store.theta=TRUE, store.alpha=TRUE, # Saves both rater-specific and item-specific estimates.
                                #tune=.08,          # Sets the tuning parameter for the Metropolis-Hastings step.
                                procrustes=FALSE)  # Disables Procrustes alignment, which adjusts rotations to make dimensions comparable across simulations.

save(out.2d, file="out-2d-CDAT.Rda")

summary(out.2d)
plot(out.2d)


out.1d <- MCMCpaircompare(pairDataCDAT,
                            theta.constraints = list('3369' = list("+")),
                            # The below settings are all the same as Yu & Quinn (2022) except the cluster.max = 16 
                            verbose=100, # Prints status updates every __ iterations.
                            burnin=0, # Discards the first __ samples to allow the Markov Chain to stabilize.
                            mcmc=5000,  # Runs __ iterations for estimation.
                            thin=5,      # Keeps every __th sample to reduce autocorrelation.
                            seed = 12345, # Ensures reproducibility of results.
                            alpha.fixed=FALSE, # Allows the concentration parameter to be learned from the data.
                            theta.start=theta.start,
                            store.theta=TRUE, store.alpha=TRUE, # Saves both rater-specific and item-specific estimates.
                            #tune=.08,          # Sets the tuning parameter for the Metropolis-Hastings step.
                            procrustes=FALSE)  # Disables Procrustes alignment, which adjusts rotations to make dimensions comparable across simulations.
summary(out.1d)

summary_1d <- summary(out.1d)
summary_1d_theta_stats <- as.data.frame(summary_1d$statistics) %>%
  mutate(
    variable = row.names(.),
    item = str_trunc(variable, 4, side = c("left"), ellipsis = ""),
    variable = sub("\\..*$", "", variable)
  ) %>%
  rename(
    Mean_1d = Mean,
    SD_1d = SD
  ) %>%
  filter(str_detect(variable, "theta")) %>%
  select(item, Mean_1d, SD_1d)



summary_2d <- summary(out.2d)
summary_2d_theta_stats <- as.data.frame((summary_2d$statistics)) %>%
  mutate(
    variable = row.names(.),
    item = str_trunc(variable, 4, side = c("left"), ellipsis = ""),
    variable = sub("\\..*$", "", variable)
  ) %>%
  filter(str_detect(variable, "theta")) %>%
  pivot_wider(
    id_cols = item,
    names_from = variable,
    values_from = c("Mean", "SD")
  ) %>%
  mutate(
    Mean_theta_sum = Mean_theta1 + Mean_theta2
  ) %>%
  left_join(
    summary_1d_theta_stats,
    by = c("item")
  )
  
plot(summary_2d_theta_stats$Mean_theta_sum, summary_2d_theta_stats$Mean_1d)

cor(summary_2d_theta_stats$Mean_theta_sum, summary_2d_theta_stats$Mean_1d)

pr <- prcomp(summary_2d_theta_stats[, c("Mean_theta1", "Mean_theta2")])
summary(pr)

ggplot(summary_2d_theta_stats, aes(x = Mean_theta1, y = Mean_theta2, color = Mean_1d)) +
  geom_point(size = 3) +
  theme_minimal() +
  coord_equal() +
  scale_color_gradient2()

summary_2dDP <- summary(out.2dDP)
summary_2dDP_theta_stats <- as.data.frame((summary_2dDP$statistics)) %>%
  mutate(
    variable = row.names(.),
    item = str_trunc(variable, 4, side = c("left"), ellipsis = ""),
    variable = sub("\\..*$", "", variable),
    variable = paste0(variable, "DP")
  ) %>%
  filter(str_detect(variable, "theta")) %>%
  pivot_wider(
    id_cols = item,
    names_from = variable,
    values_from = c("Mean", "SD")
  ) %>%
  mutate(
    Mean_theta_sumDP = Mean_theta1DP + Mean_theta2DP
  ) %>%
  left_join(
    summary_2d_theta_stats,
    by = c("item")
  )

cortheta <- summary_2dDP_theta_stats %>%
  select(Mean_theta_sumDP, Mean_theta_sum, Mean_1d, Mean_theta1, Mean_theta1DP, Mean_theta2, Mean_theta2DP) %>%
  cor()

cortheta

corSD <- summary_2dDP_theta_stats %>%
  select(SD_theta1DP, SD_theta1, SD_theta2DP, SD_theta2, SD_1d) %>%
  cor()

corSD

regSD <- lm(data = summary_2dDP_theta_stats, SD_theta1 ~ SD_theta1DP)
summary(regSD)

plot(regSD)
plot(summary_2dDP_theta_stats$SD_theta1, summary_2dDP_theta_stats$SD_theta1DP)



## PPDC of three outputs

posterior_samples_1d <- as.matrix(out.1d)
posterior_samples_2d <- as.matrix(out.2d)
posterior_samples_2dDP <- as.matrix(out.2dDP)
