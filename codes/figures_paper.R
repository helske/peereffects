# Figures of the main paper (first-time fathers, workplace x occupation).
# Run from the main folder (containing codes/, result_files/ and figures/).
source("codes/figure_helpers.R")
case <- "wp_occ_fb"
results <- readRDS(paste0("result_files/causal_effects_", case, ".rds"))

# Peer effect over time (monthly) ---------------------------------------------
p <- results$time |>
  ace_only() |>
  month_date() |>
  ggplot(aes(time, mean)) +
  reform_lines +
  zero_line +
  geom_ribbon(aes(ymin = q2.5, ymax = q97.5), fill = cols[1], alpha = alpha) +
  geom_line(colour = cols[1], linewidth = 0.8) +
  date_axis +
  ylab(ylab_ace) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
p
save_fig(p, "peer_effect_by_time")

# Peer effect over time by education (quarterly) -------------------------------
p <- results$education_quarter |>
  ace_only() |>
  quarter_date() |>
  ggplot(aes(time, mean)) +
  reform_lines +
  zero_line + 
  geom_ribbon(aes(ymin = q2.5, ymax = q97.5), fill = cols[1], alpha = alpha) +
  geom_line(colour = cols[1], linewidth = 0.8) +
  facet_wrap(~ education) +
  date_axis +
  ylab(ylab_ace) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
p
save_fig(p, "peer_effect_by_time_and_education")

# Peer effect by number of earlier quota users -------------------------------

d <- bind_rows(
  results$past_leaves_history |> ace_only() |> filter(past_leaves == 0),
  results$past_leaves |> ace_only() |> mutate(history = "all")
) |>
  mutate(history = factor(history, levels = c("no", "all", "yes")))

p <- d |>
  ggplot(aes(past_leaves, mean)) +
  zero_line +
  geom_pointrange(
    data = d |> filter(past_leaves == 0),
    aes(ymin = q2.5, ymax = q97.5, colour = history),
    position = position_dodge(width = 0.5)
  ) +
  geom_pointrange(
    data = d |> filter(past_leaves != 0),
    aes(ymin = q2.5, ymax = q97.5), colour = cols[1]
  ) +
  scale_colour_manual(
    values = c(all = cols[1], no = "#D55E00", yes = "#009E73"),
    breaks = c("all", "no", "yes"),
    labels = c(
      "Overall",
      "No prior fathers", 
      "Prior fathers, only non-users"
    )
  ) +
  labs(x = "Number of prior quota users", y = ylab_ace,
       colour = NULL)

p
save_fig(p, "peer_effect_by_past_leaves_history")
