library(tidyverse)
library(here)

load(here("Out", "mcmc_list2d.Rdata"))

item_ids <- c("1121", "1154", "1222", "1637", "1995", "3369",
              "4004", "4209", "4268", "4841", "5074", "5495",
              "5710", "8294", "8980", "9899")

mcmc_mat <- as.matrix(mcmc_list2d[[1]])

if (requireNamespace("gganimate", quietly = TRUE) &&
    requireNamespace("gifski", quietly = TRUE)) {
  # Thin to every 10th draw -> 100 frames
  walk_df <- map_dfr(item_ids, \(id) {
    tibble(
      iteration = seq_len(nrow(mcmc_mat)),
      item      = id,
      theta1    = mcmc_mat[, paste0("theta1.", id)],
      theta2    = mcmc_mat[, paste0("theta2.", id)]
    )
  }) |>
    filter(iteration %% 10 == 0) |>
    mutate(item = factor(item, levels = item_ids))

  anim <- ggplot(walk_df, aes(x = theta1, y = theta2,
                               color = item, group = item)) +
    geom_path(alpha = 0.45, linewidth = 0.4) +
    geom_point(size = 1.8) +
    scale_color_manual(
      values = setNames(scales::hue_pal()(16), item_ids),
      name = "Item"
    ) +
    labs(
      title = "2D Posterior MH Random Walk - Iteration {frame_along}",
      x     = expression(theta[1]),
      y     = expression(theta[2])
    ) +
    theme_minimal(base_size = 13) +
    coord_fixed() +
    gganimate::transition_reveal(iteration)

  gganimate::animate(
    anim,
    nframes    = n_distinct(walk_df$iteration),
    fps        = 5,
    end_pause  = 10,   # 2-second hold at last frame (10 frames x 5fps)
    width      = 700,
    height     = 600,
    renderer   = gganimate::gifski_renderer(loop = TRUE)
  )

  gganimate::anim_save(here("Out", "mcmc_walk_2d.gif"))
} else {
  message("Skipping animation because gganimate or gifski is unavailable.")
}

# --- Posterior sample density plots: build both datasets first, then shared limits ---
posterior_df <- map_dfr(item_ids, \(id) {
  map_dfr(seq_along(mcmc_list2d), \(ch) {
    mat <- as.matrix(mcmc_list2d[[ch]])
    tibble(
      item   = id,
      theta1 = mat[, paste0("theta1.", id)],
      theta2 = mat[, paste0("theta2.", id)]
    )
  })
}) |>
  mutate(item = factor(item, levels = item_ids))

item_colors <- setNames(scales::hue_pal()(16), item_ids)

mcmc_means <- posterior_df |>
  group_by(item) |>
  summarise(theta1 = mean(theta1), theta2 = mean(theta2))

# --- Stan replication ---
library(rstan)

stan_fit_2d <- readRDS(here("Out", "stan_fit_2d.rds"))
stan_draws  <- rstan::extract(stan_fit_2d, pars = c("theta1", "theta2"))

# stan_draws$theta1 is [n_draws × n_items]; items indexed in sorted item_ids order
stan_posterior_df <- map_dfr(seq_along(item_ids), \(i) {
  tibble(
    item   = item_ids[i],
    theta1 = stan_draws$theta1[, i],
    theta2 = stan_draws$theta2[, i]
  )
}) |>
  mutate(item = factor(item, levels = item_ids))

stan_means <- stan_posterior_df |>
  group_by(item) |>
  summarise(theta1 = mean(theta1), theta2 = mean(theta2))

# Shared axis limits so both plots represent the same 2D space
x_lim <- range(c(posterior_df$theta1, stan_posterior_df$theta1))
y_lim <- range(c(posterior_df$theta2, stan_posterior_df$theta2))

p_mcmc <- ggplot(posterior_df, aes(x = theta1, y = theta2, color = item)) +
  geom_point(alpha = 0.06, size = 0.8, shape = 16) +
  geom_point(data = mcmc_means, shape = 3, size = 4, stroke = 1.2) +
  ggrepel::geom_label_repel(
    data          = mcmc_means,
    aes(label     = item),
    size          = 3,
    label.size    = 0.2,
    label.padding = unit(0.15, "lines"),
    show.legend   = FALSE
  ) +
  scale_color_manual(values = item_colors, name = "Item") +
  labs(
    title = "MCMCpack (MH sampler)",
    x     = expression(theta[1]),
    y     = expression(theta[2])
  ) +
  theme_minimal(base_size = 13) +
  coord_fixed(xlim = x_lim, ylim = y_lim) +
  theme(legend.position = "none")

ggsave(here("Out", "mcmc_posterior_density_2d.png"),
       width = 7, height = 6, dpi = 150)

p_stan <- ggplot(stan_posterior_df, aes(x = theta1, y = theta2, color = item)) +
  geom_point(alpha = 0.06, size = 0.8, shape = 16) +
  geom_point(data = stan_means, shape = 3, size = 4, stroke = 1.2) +
  ggrepel::geom_label_repel(
    data          = stan_means,
    aes(label     = item),
    size          = 3,
    label.size    = 0.2,
    label.padding = unit(0.15, "lines"),
    show.legend   = FALSE
  ) +
  scale_color_manual(values = item_colors, name = "Item") +
  labs(
    title = "Stan (HMC/NUTS)",
    x     = expression(theta[1]),
    y     = expression(theta[2])
  ) +
  theme_minimal(base_size = 13) +
  coord_fixed(xlim = x_lim, ylim = y_lim) +
  theme(legend.position = "none")

ggsave(here("Out", "stan_posterior_density_2d.png"),
       width = 7, height = 6, dpi = 150)

# --- Side-by-side patchwork comparison ---
library(patchwork)

(p_mcmc | p_stan) +
  plot_annotation(
    title    = "2D posterior samples by item: MCMCpack vs. Stan",
    subtitle = "All post-warmup draws shown; + marks posterior mean. Stan (HMC) clouds are broader,\nconsistent with more thorough joint posterior exploration.",
    theme    = theme(plot.title    = element_text(size = 14, face = "bold"),
                     plot.subtitle = element_text(size = 10))
  )

ggsave(here("Out", "posterior_density_comparison.png"),
       width = 13, height = 6, dpi = 150)
