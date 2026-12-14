# Figures of the additional analyses for the supplement
source("codes/figure_helpers.R")

main <- readRDS("result_files/causal_effects_wp_occ_fb.rds")
experienced <- readRDS("result_files/causal_effects_wp_occ_exp.rds")
wp <- readRDS("result_files/causal_effects_wp_fb.rds")
# main model averaged over focal births with time gap over eight months
main_gap8 <- readRDS("result_files/causal_effects_wp_occ_fb_main_gap8.rds")
# model refitted to focal births with time gap over eight months
gap8 <- readRDS("result_files/causal_effects_wp_occ_gap.rds")
# model refitted to focal births from the 2010 policy period onwards
r2010 <- readRDS("result_files/causal_effects_wp_occ_2010.rds")

# Additional results from the main model -------------------------------------

## Interventional means over time per education ------------------------------

uptake_labels <- c(do0 = "do(no quota)", do1 = "do(quota)")
p <- main$education_quarter$groups |>
  filter(quantity %in% c("do0", "do1")) |>
  quarter_date() |>
  ggplot(aes(time, mean)) +
  reform_lines +
  geom_ribbon(aes(ymin = q2.5, ymax = q97.5, fill = quantity), alpha = alpha) +
  geom_line(aes(colour = quantity), linewidth = 0.8) +
  facet_wrap(~ education) +
  scale_colour_manual(NULL, values = cols[1:2], labels = uptake_labels) +
  scale_fill_manual(NULL, values = cols[1:2], labels = uptake_labels) +
  date_axis +
  ylab("P(quota | do(peer))") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
p
save_fig(p, "supp_uptake_by_time_and_education", height = 6)

## Peer effect by earlier quota users, education, and reform ------------------

p <- main$reform_past_leaves_education |>
  ace_only() |>
  reform_labels() |>
  ggplot(aes(past_leaves, mean)) +
  zero_line +
  geom_pointrange(
    aes(ymin = q2.5, ymax = q97.5, colour = reform), 
    position = position_dodge(0.5)
  ) +
  scale_colour_manual(values = cols[1:3]) +
  facet_wrap(~ education) +
  labs(x = "Number of prior quota users before peer", y = ylab_ace,
       colour = NULL)
p
save_fig(p, "supp_peer_effect_by_past_leaves_education_and_period", height = 6)

## Peer effect by time gap ----------------------------------------------------
p <- main$timegap |>
  ace_only() |>
  gap_x(main$gap_means) |>
  ggplot(aes(gap_mean, mean)) +
  zero_line +
  geom_ribbon(aes(ymin = q2.5, ymax = q97.5), fill = cols[1], alpha = alpha) +
  geom_line(colour = cols[1], linewidth = 0.8) +
  gap_axis +
  labs(x = "Age gap (months)", y = ylab_ace)
p
save_fig(p, "supp_peer_effect_by_timegap")

## Peer effect by workplace size and overlap ----------------------------------

d <- bind_rows(
  main$size_overlap |> ace_only(),
  main$size |> ace_only() |> mutate(overlap = "all")
) |>
  mutate(overlap = factor(overlap, levels = c("no", "all", "yes")))

p <- d |>
  ggplot(aes(size, mean)) +
  zero_line +
  geom_pointrange(
    aes(ymin = q2.5, ymax = q97.5, colour = overlap),
    position = position_dodge(0.5)
  ) +
  scale_colour_manual(
    values = cols,
    breaks = c("all","no", "yes"),
    labels = c(
      "Overall",
      "No overlap", 
      "Overlap"
    )
  ) +
  labs(x = "Number of employees", y = ylab_ace, colour = NULL)

p
save_fig(p, "supp_peer_effect_by_size_and_overlap")


## Baseline, peer effect and relative increase by education and reform period -
panel_labels <- c(
  do0 = "P(quota | do(no quota))",
  ace = "Peer effect (percentage points)",
  pct_increase = "Relative peer effect (%)"
)
p <- main$education_reform$groups |>
  reform_labels() |>
  filter(quantity %in% names(panel_labels)) |>
  mutate(
    across(c(mean, q2.5, q97.5), \(x) if_else(quantity == "pct_increase", x, 100 * x)),
    ref = if_else(quantity == "do0", NA_real_, 0),
    quantity = factor(panel_labels[quantity], levels = panel_labels)
  ) |>
  ggplot(aes(education, mean, colour = reform)) +
  geom_hline(aes(yintercept = ref), linetype = "dashed", linewidth = 0.3, na.rm = TRUE) +
  geom_pointrange(aes(ymin = q2.5, ymax = q97.5), position = position_dodge(0.5)) +
  facet_wrap(~ quantity, ncol = 1, scales = "free_y") +
  scale_colour_manual(NULL, values = cols) +
  scale_x_discrete(labels = \(x) sub(" ", "\n", x)) +
  labs(x = NULL, y = NULL)
p
save_fig(p, "supp_peer_effect_by_education_and_reform", height = 8)

## Differences between education groups by reform period ----------------------
d <- main$education_reform$comparisons |>
  filter(quantity == "ace_diff") |>
  reform_labels() |>
  mutate(
    pair = factor(paste0(group_a, " vs.\n", group_b)),
    pair = factor(pair, levels = rev(unique(pair))),
    offset = (as.integer(reform) - 2) * 0.27,
    y = as.integer(pair) + offset,
    label = sprintf("P(Δ > 0) = %.2f", prob_greater),
    label_x = max(q97.5) + 0.05 * diff(range(c(q2.5, q97.5)))
  )
p <- d |>
  ggplot(aes(mean, y)) +
  geom_vline(
    xintercept = 0, linetype = "dashed", linewidth = 0.3, alpha = 0.5
  ) +
  geom_pointrange(aes(xmin = q2.5, xmax = q97.5, colour = reform)) +
  geom_text(
    aes(x = label_x, label = label), hjust = 0, size = 3.5, 
    show.legend = FALSE
  ) +
  scale_y_continuous(
    NULL, breaks = seq_along(levels(d$pair)), labels = levels(d$pair),
    minor_breaks = NULL
  ) +
  scale_colour_manual(NULL, values = cols) +
  coord_cartesian(clip = "off") +
  xlab("Difference Δ of the peer effect") +
  theme(
    panel.grid.major.y = element_blank(),
    plot.margin = margin(5.5, 120, 5.5, 5.5)
  )
p
save_fig(p, "supp_peer_effect_by_reform_and_education", height = 7)

## Peer effect by prior leave-taking and workplace size -----------------------

p <- main$past_leaves_size |>
  ace_only() |>
  ggplot(aes(past_leaves, mean)) +
  zero_line +
  geom_pointrange(
    aes(ymin = q2.5, ymax = q97.5, colour = size),
    position = position_dodge(0.6)
  ) +
  scale_colour_manual(values = cols) +
  labs(x = "Number of prior quota users", y = ylab_ace,
       colour = "Number of employees")
p
save_fig(p, "supp_peer_effect_by_past_leaves_and_size")

## Sensitivity to unobserved confounder ---------------------------------------
sensitivity <- readRDS("result_files/sensitivity_confounder_u_wp_occ_fb.rds")

p <- sensitivity$aces |>
  filter(type == "approx") |>
  ggplot(aes(delta, mean)) +
  zero_line +
  geom_ribbon(aes(ymin = q2.5, ymax = q97.5), fill = cols[1], alpha = alpha) +
  geom_line(colour = cols[1], linewidth = 0.8) +
  geom_pointrange(
    data = sensitivity$aces |> filter(type == "exact" & gamma != 1.15),
    aes(ymin = q2.5, ymax = q97.5), colour = cols[2]
  ) +
  geom_vline(
    data = sensitivity$benchmark_values, aes(xintercept = delta),
    linetype = "dotted", linewidth = 0.3
  ) +
  geom_text(
    data = sensitivity$benchmark_values, aes(x = delta, y = -Inf, label = label),
    angle = 90, hjust = -0.05, vjust = -0.4, size = 3.5
  ) +
  labs(
    x = "Effect of the confounder on the probability of quota use",
    y = ylab_ace
  )
p
save_fig(p, "supp_sensitivity_unobserved_confounder")

# Experienced fathers ---------------------------------------------------------
fb_exp <- list("First-time fathers" = main, "Experienced fathers" = experienced)

p <- plot_time(fb_exp, by_education = TRUE)
p
save_fig(p, "supp_exp_peer_effect_by_education_and_time", height = 6)

p <- plot_past_leaves(fb_exp)
p
save_fig(p, "supp_exp_peer_effect_by_past_leaves")

# own quota use and reform period at the previous birth
p <- experienced$own_prev$groups |>
  filter(quantity == "ace", own_prev != "unknown") |>
  mutate(
    own_leave = sub(":.*", "", own_prev),
    own_reform = factor(
      sub(".*:", "", own_prev),
      levels = c("Before 2003", "2003", "2007", "2010", "2013"),
      labels = c("Before 2003", "2003-2006", "2007-2009", "2010-2012", "2013-2021")
    ),
    own_leave = factor(
      own_leave, levels = c("no", "yes", "pre-2005"),
      labels = c("No", "Yes", "Unknown (before May 2005)")
    )
  ) |>
  ggplot(aes(own_reform, mean, colour = own_leave)) +
  zero_line +
  geom_pointrange(
    aes(ymin = q2.5, ymax = q97.5), position = position_dodge(0.5)
  ) +
  scale_colour_manual(values = c("#D55E00", "#009E73", "grey50")) +
  # legend title above the keys so that the legend fits the figure width
  guides(colour = guide_legend(title.position = "top", title.hjust = 0.5)) +
  labs(
    x = "Policy period at the previous birth", y = ylab_ace,
    colour = "Own quota use at the previous birth"
  )
p
save_fig(p, "supp_exp_peer_effect_by_own_previous")

# Peers within the whole workplace --------------------------------------------
main_wp <- list("Workplace x occupation" = main, "Workplace" = wp)

p <- plot_time(main_wp, by_education = TRUE)
p
save_fig(p, "supp_wp_peer_effect_by_education_and_time", height = 6)

p <- plot_past_leaves(main_wp)
p
save_fig(p, "supp_wp_peer_effect_by_past_leaves")

# Refitted model using timegap restriction compared to the main model ---------
refits <- list(
  "Main analysis, all births" = main,
  "Main analysis, age gap over 8 months" = main_gap8,
  "Re-estimated, age gap over 8 months" = gap8
)

p <- plot_time(refits, by_education = TRUE)
p
save_fig(p, "supp_gap8_peer_effect_by_education_and_time", height = 6.5)

p <- plot_past_leaves(refits)
p
save_fig(p, "supp_gap8_peer_effect_by_past_leaves", height = 4.5)

# Refitted model using births from the 2010 policy period onwards -------------
p <- plot_past_leaves_history(list("Main analysis" = main, "Re-estimated, 2010 onwards" = r2010))
p
save_fig(p, "supp_r2010_peer_effect_by_past_leaves")
