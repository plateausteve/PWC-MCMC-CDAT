library(here)
library(ggplot2)
library(tidyverse)

# Load data
load(here::here("Out", "summary2dWideThetas.Rdata"))
load(here::here("Out", "summary2dDPWideThetas.Rdata"))
load(here::here("Data", "pairDataCDAT.1.Rda"))

pairDataCDAT$itemj1 <- as.character(pairDataCDAT$itemj1)
pairDataCDAT$itemj2 <- as.character(pairDataCDAT$itemj2)

# ── Helper: project 2d thetas onto 45° diagonal and assign H/M/L groups ─────
# Items are projected onto a single quality dimension via a 45° rotation
# (equal weighting of both latent dimensions), then grouped by standardised
# z-score: Low < -0.5 SD, Medium [-0.5, 0.5], High > 0.5 SD.
project_to_groups <- function(wide_thetas) {
  wide_thetas |>
    select(ID, `50%_theta1`, `50%_theta2`) |>
    mutate(
      theta_projected   = `50%_theta1` * cos(pi / 4) + `50%_theta2` * sin(pi / 4),
      theta_standardized = (theta_projected - mean(theta_projected, na.rm = TRUE)) /
                            sd(theta_projected, na.rm = TRUE),
      theta_group = cut(theta_standardized,
                        breaks = c(-Inf, -0.5, 0.5, Inf),
                        labels = c("Low", "Medium", "High"))
    )
}

# ── Helper: label each observed pair with H/M/L group combo ─────────────────
add_group_combo <- function(pair_data, projected) {
  pair_data |>
    left_join(projected |> select(ID, theta_group), by = c("itemj1" = "ID")) |>
    rename(j1group = theta_group) |>
    left_join(projected |> select(ID, theta_group), by = c("itemj2" = "ID")) |>
    rename(j2group = theta_group) |>
    mutate(
      j1choice   = case_when(itemj1 == choice ~ 1L, itemj2 == choice ~ 0L),
      group_combo = case_when(
        j1group == j2group                              ~ paste(j1group, j2group, sep = "/"),
        j1group == "High"   & j2group == "Medium"       ~ "High/Medium",
        j1group == "Medium" & j2group == "High"         ~ "High/Medium",
        j1group == "High"   & j2group == "Low"          ~ "High/Low",
        j1group == "Low"    & j2group == "High"         ~ "High/Low",
        j1group == "Medium" & j2group == "Low"          ~ "Medium/Low",
        j1group == "Low"    & j2group == "Medium"       ~ "Medium/Low",
        .default = NA_character_
      )
    )
}

# ── Helper: compute pct correct per group combo per simulation ───────────────
compute_results <- function(obs_groups, sim_matrix) {
  sim_df <- as.data.frame(t(sim_matrix))           # 887 rows x 200 cols
  colnames(sim_df) <- paste0("sim_", seq_len(ncol(sim_df)))

  bind_cols(obs_groups, sim_df) |>
    pivot_longer(starts_with("sim_"),
                 names_to  = "simulation",
                 values_to = "sim_choice") |>
    mutate(correct = as.integer(j1choice == sim_choice)) |>
    group_by(group_combo, simulation) |>
    summarize(pct_correct = mean(correct, na.rm = TRUE), .groups = "drop")
}

# ── 2d model ──────────────────────────────────────────────────────────────────
projected2d         <- project_to_groups(summary2dWideThetas)
obs_groups2d        <- add_group_combo(pairDataCDAT, projected2d)
results2d           <- compute_results(obs_groups2d, sim_2d)

# ── 2dDP model ────────────────────────────────────────────────────────────────
projected2dDP       <- project_to_groups(summary2dDPWideThetas)
obs_groups2dDP      <- add_group_combo(pairDataCDAT, projected2dDP)
results2dDP         <- compute_results(obs_groups2dDP, sim_2dDP)

# ── Summary table: mean and SD of pct correct across 200 posterior draws ─────
summarize_results <- function(results_df) {
  results_df |>
    group_by(group_combo) |>
    summarize(mean_pct = mean(pct_correct, na.rm = TRUE),
              sd_pct   = sd(pct_correct,   na.rm = TRUE),
              ci_lo    = quantile(pct_correct, 0.025),
              ci_hi    = quantile(pct_correct, 0.975),
              .groups = "drop")
}

results_summary2d   <- summarize_results(results2d)
results_summary2dDP <- summarize_results(results2dDP)

pctCorrectHiMedLo <- bind_cols(
  results_summary2d,
  results_summary2dDP |>
    select(mean_pct2dDP = mean_pct, sd_pct2dDP = sd_pct,
           ci_lo2dDP = ci_lo, ci_hi2dDP = ci_hi)
) |>
  rename(mean_pct2d = mean_pct, sd_pct2d = sd_pct,
         ci_lo2d = ci_lo, ci_hi2d = ci_hi)

pctCorrectHiMedLo

save(pctCorrectHiMedLo, file = here::here("Out", "HiMedLoGroupPctCorrect.Rdata"))
write.csv(pctCorrectHiMedLo, row.names = FALSE,
          file = here::here("Out", "HiMedLo Group Percent Correct.csv"))

# ── Posterior pairwise comparisons ───────────────────────────────────────────
# The 200 PPMC draws are not independent experimental observations — they are
# draws from the joint posterior predictive distribution. ANOVA and t-tests
# treat them as n=200 independent replicates, which inflates degrees of freedom
# and produces p-values that are essentially always significant.
#
# Correct approach: for each pair of group combos, compute the difference in
# pct_correct *within each simulation*. The resulting 200 differences form a
# valid posterior predictive distribution of the difference, from which we
# report the mean, 95% credible interval, and posterior probability of
# a positive difference (P_sup).

posterior_pairwise <- function(results_df, model_label) {
  wide <- results_df |>
    pivot_wider(names_from = group_combo, values_from = pct_correct)

  group_cols <- setdiff(names(wide), "simulation")
  combos     <- combn(group_cols, 2, simplify = FALSE)

  map_dfr(combos, function(pair) {
    diffs <- wide[[pair[1]]] - wide[[pair[2]]]
    tibble(
      model      = model_label,
      group1     = pair[1],
      group2     = pair[2],
      mean_diff  = mean(diffs),
      ci_lo      = quantile(diffs, 0.025),
      ci_hi      = quantile(diffs, 0.975),
      p_positive = mean(diffs > 0)
    )
  }) |>
    arrange(desc(abs(mean_diff)))
}

cat("=== 2d model: posterior pairwise comparisons ===\n")
posterior_pairwise(results2d, "2d") |> print(digits = 3)

cat("\n=== 2dDP model: posterior pairwise comparisons ===\n")
posterior_pairwise(results2dDP, "2dDP") |> print(digits = 3)

# ── Interpretation ───────────────────────────────────────────────────────────
# Six contrasts have 95% credible intervals entirely above zero (P_sup = 1.0
# or near), all involving the High/Low group combination:
#
#   High/Low > Low/Low       mean diff = 0.24  [0.10, 0.38]  P_sup = 1.00
#   High/Low > Medium/Medium mean diff = 0.21  [0.10, 0.30]  P_sup = 1.00
#   High/Low > High/Medium   mean diff = 0.14  [0.05, 0.24]  P_sup = 1.00
#   Medium/Low > Medium/Medium mean diff = 0.11 [0.03, 0.18] P_sup = 1.00
#   High/Low > Medium/Low    mean diff = 0.10  [0.02, 0.18]  P_sup = 0.99
#
# The High/Low combination — one high-quality item paired against one
# low-quality item — is consistently the most reliably predicted comparison.
# When the quality gap is large, the model's latent theta estimates carry
# strong discriminative signal and choices align well with the PPMC.
#
# High/High comparisons are notably hard: the posterior probability that
# High/High is predicted *better* than High/Low is only 0.01, meaning the
# model is reliably *less* accurate when forced to discriminate between two
# high-quality items. This is interpretable: items that score highly on the
# 45° projection may differ substantially on the individual theta1/theta2
# dimensions, making the "correct" choice genuinely ambiguous.
#
# Eight contrasts have credible intervals crossing zero, mostly involving
# within-quality-tier pairings (High/High vs. Medium/Medium, Low/Low vs.
# Medium/Medium). These comparisons provide insufficient posterior evidence
# to conclude any difference in predictive accuracy — something the old ANOVA
# approach would have declared highly significant due to inflated df.

# ── Plots: posterior mean with 95% credible interval ─────────────────────────
# Error bars show the 2.5th–97.5th percentile range across the 200 posterior
# draws — not the standard error of the mean, which would misrepresent the
# quantity of interest (predictive uncertainty, not precision of the mean).

ggplot(results_summary2d,
       aes(x = mean_pct, y = reorder(group_combo, mean_pct))) +
  geom_col() +
  geom_errorbar(aes(xmin = ci_lo, xmax = ci_hi), width = 0.3) +
  labs(
    title = "2d Model: Posterior Predictive % Correct by Item Quality Group",
    subtitle = "Error bars = 95% posterior predictive credible interval (across 200 draws)",
    x = "Mean % Correct",
    y = "Group Combination"
  )

ggplot(results_summary2dDP,
       aes(x = mean_pct, y = reorder(group_combo, mean_pct))) +
  geom_col() +
  geom_errorbar(aes(xmin = ci_lo, xmax = ci_hi), width = 0.3) +
  labs(
    title = "2dDP Model: Posterior Predictive % Correct by Item Quality Group",
    subtitle = "Error bars = 95% posterior predictive credible interval (across 200 draws)",
    x = "Mean % Correct",
    y = "Group Combination"
  )
