library(here)

library(ggplot2)
library(tidyverse)
library(tidyr)

# Load data
load(here::here("Out", "summary2dWideThetas.Rdata"))
load(here::here("Out", "summary2dDPWideThetas.Rdata"))
load(here::here("Out", "summary2d.Rdata"))
load(here::here("Data", "pairDataCDAT.1.Rda"))
pairDataCDAT$itemj1 <- as.character(pairDataCDAT$itemj1)
pairDataCDAT$itemj2 <- as.character(pairDataCDAT$itemj2)

#####################
#
# Create a matrix that shows for each pair of judges' percent of same choices given item combination
#
#####################

data <- pairDataCDAT %>%
  # For each item pairing new columns with the lower number is left and higher is right. 
  mutate(
    j1 = pmin(itemj1, itemj2),
    j2 = pmax(itemj1, itemj2),
    pair = paste(j1, j2, sep = "_")
  ) %>%
  select(rater, pair, choice) %>%
  arrange(rater)

data_wide <- data %>%
  pivot_wider(names_from = rater, values_from = choice)%>%
  arrange(pair)

# All possible combinations are present in the 120 rows of the data_wide data frame

# List of raters IDs and length of list for creating the rater by rater matrix
raters <- colnames(data_wide)[-1]
n_raters <- length(raters)

# Initialize agreement matrix - same dimnames of course both dimensions
agreement_matrix <- matrix(NA, n_raters, n_raters,
                           dimnames = list(raters, raters))

# Calculate proportion agreement for each rater pair
for (i in 1:n_raters) {
  for (ii in 1:n_raters) {
    x <- data_wide[[raters[i]]]
    y <- data_wide[[raters[ii]]]
    
    # Only consider rows where both raters made a choice
    valid_pairs <- !is.na(x) & !is.na(y)
    agree <- x[valid_pairs] == y[valid_pairs]
    n_valid <- sum(valid_pairs)
    # Print number of shared judgments
    cat("Rater", raters[i], "vs", raters[ii], ":", n_valid, "shared pairs\n")
    
    # Compute proportion agreement among the valid or shared pairs
    agreement_matrix[i, ii] <- ifelse(sum(valid_pairs) == 0, NA, mean(agree))
  }
}

# Result
agreement_matrix <- round(agreement_matrix, 3)
agreement_matrix[upper.tri(agreement_matrix, diag = TRUE)] <- NA

# Convert to long format and filter NAs
agreement_df <- as.data.frame(as.table(agreement_matrix)) %>%
  filter(!is.na(Freq)) %>%
  rename(rater1 = Var1, rater2 = Var2, agreement = Freq)

# ── Gamma estimates for each rater ─────────────────────────────────────────
# Extract posterior means of gamma from the 2d model summary
gamma_means_df <- summary2d |>
  tibble::rownames_to_column("parameter") |>
  filter(str_detect(parameter, "^gamma\\.")) |>
  mutate(
    rater     = str_extract(parameter, "\\d+"),
    gamma_rad = Mean,
    gamma_deg = Mean * (180 / pi)
  ) |>
  select(rater, gamma_rad, gamma_deg)

# Rater order sorted by gamma angle (low → high)
rater_order <- gamma_means_df |>
  arrange(gamma_deg) |>
  pull(rater)

# ── Heatmap ordered by gamma ────────────────────────────────────────────────
# Ordering raters by gamma angle makes the cluster structure visible:
# high-agreement blocks should align with gamma clusters.
agreement_df_ordered <- agreement_df |>
  mutate(
    rater1 = factor(rater1, levels = rater_order),
    rater2 = factor(rater2, levels = rater_order)
  )

ggplot(agreement_df_ordered, aes(x = rater1, y = rater2, fill = agreement)) +
  geom_tile(color = "white") +
  scale_fill_gradient(low = "white", high = "steelblue", na.value = "grey90") +
  labs(title = "Rater Pairwise Agreement Heatmap (ordered by gamma angle)",
       subtitle = "Raters sorted low \u2192 high gamma; cluster blocks should be visible",
       x = "Rater", y = "Rater", fill = "Agreement") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# ── Gamma distance vs. pairwise agreement ──────────────────────────────────
# For each rater pair, compute the absolute difference in gamma angle.
# Hypothesis: pairs with similar gamma (small distance) should agree more.
agreement_gamma <- agreement_df |>
  left_join(gamma_means_df |> select(rater, gamma_rad, gamma_deg),
            by = c("rater1" = "rater")) |>
  rename(gamma1_rad = gamma_rad, gamma1_deg = gamma_deg) |>
  left_join(gamma_means_df |> select(rater, gamma_rad, gamma_deg),
            by = c("rater2" = "rater")) |>
  rename(gamma2_rad = gamma_rad, gamma2_deg = gamma_deg) |>
  mutate(gamma_dist_deg = abs(gamma1_deg - gamma2_deg))

# Summary correlation
r_gamma_agree <- cor(agreement_gamma$gamma_dist_deg,
                     agreement_gamma$agreement,
                     use = "complete.obs")
cat("Pearson r (gamma distance vs. pairwise agreement):",
    round(r_gamma_agree, 3), "\n")

ggplot(agreement_gamma, aes(x = gamma_dist_deg, y = agreement,
                             label = paste(rater1, rater2, sep = "-"))) +
  geom_point(alpha = 0.6, size = 2) +
  geom_smooth(method = "lm", se = TRUE, linewidth = 0.8) +
  labs(
    x        = "Gamma distance between rater pair (degrees)",
    y        = "Pairwise choice agreement (proportion)",
    title    = "Pairwise agreement vs. perceptual orientation distance",
    subtitle = paste0("Pearson r = ", round(r_gamma_agree, 3),
                      " \u2014 pairs with similar gamma orientations agree more")
  )

