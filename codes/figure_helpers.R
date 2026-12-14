library(dplyr)
library(ggplot2)
theme_set(theme_minimal(base_size = 12))
theme_update(
  axis.text = element_text(size = 12), 
  legend.text = element_text(size = 12),
  strip.text = element_text(size = 12),
  legend.position = "bottom", legend.key.width = unit(1.5, "line")
)
alpha <- 0.2
cols <- c("#0072B2", "#E69F00", "#009E73", "#CC79A7")

ylab_ace <- "Peer effect"
ace_only <- \(x) filter(x$groups, quantity == "ace")
gap_x <- \(x, gap_means) {
  x |> filter(timegap != "120+") |>
    left_join(gap_means, by = "timegap")
}
gap_axis <- scale_x_continuous(
  "Age gap (months)",
  breaks = seq(0, 120, by = 12), minor_breaks = seq(0, 120, by = 6)
)
reform_lines <- geom_vline(
  xintercept = as.Date(c("2010-01-01", "2013-01-01")), 
  linetype = "dashed", linewidth = 0.3, alpha = 0.5
)
zero_line <- geom_hline(
  yintercept = 0, linetype = "dashed", linewidth = 0.3, alpha = 0.5
)
date_axis <- scale_x_date(
  "Time of birth", date_breaks = "2 years", date_labels = "%Y",
  date_minor_breaks = "1 year"
)
quarter_date <- \(x) mutate(
  x, time = as.Date(paste(year, 3 * quarter - 2, 1, sep = "-"))
)
month_date <- \(x) mutate(
  x, time = as.Date(paste(year, month, 1, sep = "-"))
)

reform_labels <- \(x) mutate(
  x,
  reform = factor(reform, labels = c("2007-2009", "2010-2012", "2013-2021"))
)
save_fig <- function(p, file, height = 4, width = 6.5) {
  ggsave(
    file.path("figures", paste0(file, ".png")), p, 
    width = width, height = height, dpi = 300, 
    bg = "white"
  )
}

# ACE of one element from several models, with a model column
ace_by_model <- function(models, element) {
  lapply(names(models), \(m) {
    models[[m]][[element]]$groups |>
      filter(quantity == "ace") |>
      mutate(model = m)
  }) |>
    bind_rows() |>
    mutate(model = factor(model, levels = names(models)))
}

# Peer effect over time by model, monthly (overall) or quarterly (education)
legend_layout <- function(models) {
  if (length(models) <= 2) return(NULL)
  guides(colour = guide_legend(ncol = 1), fill = guide_legend(ncol = 1))
}

plot_time <- function(models, by_education = FALSE) {
  d <- if (by_education) {
    ace_by_model(models, "education_quarter") |> quarter_date()
  } else {
    ace_by_model(models, "time") |> month_date()
  }
  p <- ggplot(d, aes(time, mean)) +
    reform_lines +
    zero_line +
    geom_ribbon(aes(ymin = q2.5, ymax = q97.5, fill = model), alpha = alpha) +
    geom_line(aes(colour = model), linewidth = 0.8) +
    scale_colour_manual(NULL, values = cols) +
    scale_fill_manual(NULL, values = cols) +
    date_axis +
    ylab(ylab_ace) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  if (by_education) p <- p + facet_wrap(~ education)
  p + legend_layout(models)
}

# Peer effect by earlier quota users by model
# Peer effect by prior leave-taking by model, with the zero category split by
# whether there were earlier fathers in the workplace context
plot_past_leaves_history <- function(models) {
  ace_by_model(models, "history_past_leaves") |>
    mutate(
      category = if_else(
        history == "no", "0\n(no prior\nfathers)",
        if_else(past_leaves == "0", "0\n(only\nnon-users)", as.character(past_leaves))
      ),
      category = factor(category, levels = c(
        "0\n(no prior\nfathers)", "0\n(only\nnon-users)", "1", "2", "3", "4", "5+"
      ))
    ) |>
    ggplot(aes(category, mean)) +
    zero_line +
    geom_pointrange(
      aes(ymin = q2.5, ymax = q97.5, colour = model),
      position = position_dodge(0.5)
    ) +
    scale_colour_manual(NULL, values = cols) +
    labs(x = "Number of prior quota users", y = ylab_ace) +
    legend_layout(models)
}

plot_past_leaves <- function(models) {
  ace_by_model(models, "past_leaves") |>
    ggplot(aes(past_leaves, mean)) +
    zero_line +
    geom_pointrange(
      aes(ymin = q2.5, ymax = q97.5, colour = model), 
      position = position_dodge(0.5)
    ) +
    scale_colour_manual(NULL, values = cols) +
    labs(x = "Number of prior quota users", y = ylab_ace) +
    legend_layout(models)
}
