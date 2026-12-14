# Helpers for the results tables of rev_supplement.qmd, computed from the
# causal effect summaries (causal_effects_*.rds).
# The column names do0, do1, ace, pct_increase, n, group_a, group_b, quantity,
# estimate and prob_greater are relabelled in rev_supplement.qmd.
library(dplyr)

period_labels <- c(
  "Before 2010" = "2007-2009", "2010" = "2010-2012", "2013" = "2013-2021"
)
occupation_labels <- c(
  "1" = "Managers",
  "2" = "Professionals",
  "3" = "Technicians",
  "4" = "Clerical support",
  "5" = "Service and sales",
  "6" = "Skilled agricultural",
  "7" = "Craft and trades",
  "8" = "Machine operators",
  "9" = "Elementary"
)
industry_labels <- c(
  A = "A Agriculture",
  B = "B Mining",
  C = "C Manufacturing",
  D = "D Energy",
  E = "E Water and waste",
  F = "F Construction",
  G = "G Trade",
  H = "H Transport",
  I = "I Accommodation and food",
  J = "J Information and communication",
  K = "K Finance",
  L = "L Real estate",
  M = "M Professional and scientific",
  N = "N Administrative services",
  O = "O Public administration",
  P = "P Education",
  Q = "Q Health and social work",
  R = "R Arts and recreation",
  S = "S Other services"
)
history_labels <- c(no = "No earlier fathers", yes = "Earlier fathers")
key_labels <- c(
  education = "Education", edu2 = "Education", reform = "Policy period",
  reform2013 = "Policy period", year = "Year", past_leaves = "Prior leave-taking",
  history = "Earlier fathers in the workplace context",
  timegap2 = "Age gap (months)",
  timegap3 = "Age gap (months)",
  size = "Employees", overlap = "Overlap", sector = "Sector",
  occupation = "Occupation", industry = "Industry",
  peer_relative_edu = "Peer's education relative to focal father",
  peer_first_birth = "Peer's first birth",
  peer_relative_occ = "Peer's occupation",
  own_leave_lag = "Own quota use at previous birth",
  own_peer_gap = "Months between own previous birth and peer's birth"
)

# relabel values of known key columns
relabel_values <- function(x, group_labels = NULL) {
  relab <- \(v, lab) ifelse(v %in% names(lab), lab[as.character(v)], as.character(v))
  if ("reform" %in% names(x)) x$reform <- relab(x$reform, period_labels)
  if ("history" %in% names(x)) x$history <- relab(x$history, history_labels)
  if ("occupation" %in% names(x)) x$occupation <- relab(x$occupation, occupation_labels)
  if ("industry" %in% names(x)) x$industry <- relab(x$industry, industry_labels)
  # group_a and group_b are relabelled only when asked, as e.g. years also
  # have values "2010" and "2013"
  if (!is.null(group_labels)) {
    x$group_a <- relab(x$group_a, group_labels)
    x$group_b <- relab(x$group_b, group_labels)
  }
  x
}
# rename known key columns for display
rename_keys <- function(x) {
  nm <- names(x)
  names(x) <- ifelse(nm %in% names(key_labels), key_labels[nm], nm)
  x
}

# "5.8 [5.1, 6.6]"
fmt <- function(mean, lo, hi, scale = 100, digits = 1) {
  r <- \(v) {
    v <- round(scale * v, digits)
    v[v == 0] <- 0 # avoid "-0.0"
    formatC(v, format = "f", digits = digits)
  }
  paste0(r(mean), " [", r(lo), ", ", r(hi), "]")
}
fmt_prob <- function(p) {
  case_when(
    p > 0.99 ~ "> 0.99",
    p < 0.01 ~ "< 0.01",
    TRUE ~ formatC(p, format = "f", digits = 2)
  )
}

# group-specific estimates, one row per group, one column per quantity
group_table <- function(
    x, quantities = c("do0", "do1", "ace", "pct_increase")) {
  g <- if (is.data.frame(x)) x else x$groups
  keys <- names(g)[seq_len(which(names(g) == "quantity") - 1)]
  keys <- setdiff(keys, "all")
  g <- g |>
    filter(quantity %in% quantities) |>
    mutate(
      estimate = fmt(
        mean, q2.5, q97.5,
        scale = if_else(quantity == "pct_increase", 1, 100)
      )
    )
  out <- g |> distinct(across(all_of(c(keys, "n"))))
  for (q in quantities) {
    out <- out |> left_join(
      g |> filter(quantity == q) |> select(all_of(c(keys, "n")), !!q := estimate),
      by = c(keys, "n")
    )
  }
  out |>
    relocate(n, .after = last_col()) |>
    relabel_values() |>
    rename_keys()
}

# pairwise comparisons, one row per comparison: differences (a - b) in the
# peer effect (pp) and in the relative increase (pp), each with the posterior
# probability that the difference is positive
comparison_table <- function(
    x, quantities = c("ace_diff", "rr_diff"), group_labels = NULL) {
  cmp <- x$comparisons
  keys <- names(cmp)[seq_len(which(names(cmp) == "group_a") - 1)]
  labels <- c(ace_diff = "Peer effect", rr_diff = "Relative increase")
  cmp <- cmp |>
    filter(quantity %in% quantities) |>
    relabel_values(group_labels) |>
    mutate(
      Comparison = paste(group_a, "vs", group_b),
      estimate = fmt(mean, q2.5, q97.5),
      prob = fmt_prob(prob_greater)
    )
  out <- cmp |> distinct(across(all_of(c(keys, "Comparison"))))
  for (q in quantities) {
    # the trailing spaces keep the probability column names unique
    prob_name <- paste0("P(> 0)", strrep(" ", match(q, quantities) - 1))
    out <- out |> left_join(
      cmp |>
        filter(quantity == q) |>
        select(
          all_of(c(keys, "Comparison")),
          !!paste0("Difference in ", tolower(labels[[q]]), " (pp)") := estimate,
          !!prob_name := prob
        ),
      by = c(keys, "Comparison")
    )
  }
  out |>
    relabel_values() |>
    rename_keys()
}

# difference in differences (pp), from an element with $gaps and $did
did_table <- function(x, group_labels = NULL) {
  x$did |>
    filter(scale == "ace") |>
    mutate(
      estimate = fmt(mean, q2.5, q97.5),
      prob_greater = fmt_prob(prob_greater)
    ) |>
    relabel_values(group_labels) |>
    transmute(
      Comparison = paste(group_a, "vs", group_b),
      "Difference (pp)" = estimate,
      "P(> 0)" = prob_greater
    )
}
# the differences that are compared in did_table
gap_table <- function(x) {
  x$gaps |>
    filter(scale == "ace") |>
    mutate(estimate = fmt(mean, q2.5, q97.5)) |>
    select(group, estimate)
}

# estimates of one element from several models side by side
ace_table_by_model <- function(models, element) {
  x <- lapply(names(models), \(m) {
    models[[m]][[element]]$groups |>
      filter(quantity == "ace") |>
      mutate(model = m, estimate = fmt(mean, q2.5, q97.5))
  }) |>
    bind_rows() |>
    select(-c(quantity, mean, sd, q2.5, q25, q50, q75, q97.5, n))
  keys <- setdiff(names(x), c("model", "estimate"))
  out <- x |> distinct(across(all_of(keys)))
  for (m in names(models)) {
    out <- out |> left_join(
      x |> filter(model == m) |> select(all_of(keys), !!m := estimate),
      by = keys
    )
  }
  out |>
    select(-any_of("all")) |>
    relabel_values() |>
    rename_keys()
}
# overall and by education, from several models
ace_table_by_model_education <- function(models) {
  bind_rows(
    ace_table_by_model(models, "all") |> mutate(Education = "All", .before = 1),
    ace_table_by_model(models, "education")
  )
}

# slopes of the linear trends over the whole period (pp per year)
trends_table <- function(file) {
  readRDS(file)$slope_summary |>
    transmute(
      Group = case,
      estimate = fmt(mean, q2.5, q97.5, scale = 1, digits = 2),
      `P(slope < 0)` = fmt_prob(prob_negative)
    )
}

# change in the peer effect between periods compared between education levels
did_education_period_table <- function(x) {
  did_periods <- c(
    did_education_reform_2010 = "2010-2012 vs 2007-2009",
    did_education_reform_2013 = "2013-2021 vs 2010-2012",
    did_education_reform = "2013-2021 vs 2007-2009"
  )
  lapply(names(did_periods), \(k) {
    did_table(x[[k]]) |> mutate(Change = did_periods[[k]], .before = 1)
  }) |>
    bind_rows()
}

# peer effect by several effect modifiers stacked
modifiers_table <- function(x) {
  modifiers <- c(
    size = "Employees",
    sector = "Sector",
    overlap = "Overlap",
    peer_relative_edu = "Peer's education relative to focal father",
    peer_first_birth = "Peer's first birth"
  )
  lapply(names(modifiers), \(k) {
    y <- group_table(x[[k]])
    names(y)[1] <- "Level"
    y |> mutate(Level = as.character(Level), Modifier = modifiers[[k]], .before = 1)
  }) |>
    bind_rows()
}
did_education_modifiers_table <- function(x) {
  bind_rows(
    did_table(x$did_education_overlap) |>
      mutate(Modifier = "Overlap (yes - no)", .before = 1),
    did_table(x$did_education_size) |>
      mutate(Modifier = "Employees (1-10 vs 51-100)", .before = 1)
  )
}

# Sensitivity analysis, file: result of fb_confounder_sensitivity.R
sensitivity_table <- function(file) {
  sens <- readRDS(file)$aces |> mutate(gamma = round(gamma, 2))
  grid <- sens |> filter(type == "approx") |> arrange(gamma)
  # the approximation at the refitted values of gamma, interpolated over the
  # grid where needed (gamma = 1.15)
  at <- \(v, g) approx(grid$gamma, grid[[v]], xout = g)$y
  sens |>
    filter(type == "exact") |>
    arrange(gamma) |>
    transmute(
      "γ" = gamma,
      "δ (pp)" = round(100 * delta, 1),
      Approximation = fmt(at("mean", gamma), at("q2.5", gamma), at("q97.5", gamma)),
      Refitted = fmt(mean, q2.5, q97.5)
    )
}
# delta at which the posterior mean or the lower limit of the 95% interval
# reaches zero, by linear interpolation over the grid of the approximation,
# and the benchmarks
tipping_table <- function(file) {
  sens <- readRDS(file)
  grid <- sens$aces |> filter(type == "approx") |> arrange(gamma)
  cross_zero <- \(y) approx(y, grid$delta, xout = 0)$y
  tibble(
    Quantity = c(
      "Posterior mean of the peer effect reaches zero",
      "Lower limit of the 95% interval reaches zero",
      paste("Benchmark:", sens$benchmark_values$label)
    ),
    "δ (pp)" = round(
      100 * c(
        cross_zero(grid$mean), 
        cross_zero(grid$q2.5), 
        sens$benchmark_values$delta
      ),
      1
    )
  )
}

# own quota use at the previous birth, experienced fathers
own_leave_contrasts_table <- function(x) {
  bind_rows(
    comparison_table(x$own_leave) |>
      mutate(`Months between own previous birth and peer's birth` = "All", .before = 1),
    comparison_table(x$own_leave_gap)
  )
}

# experienced fathers: peer effect by own quota use and policy period at the
# previous birth, and the difference (no - yes) within each period; previous
# births before 2007 are omitted as quota use is observed only from May 2005
own_prev_table <- function(x) {
  prev_periods <- c("2007" = "2007-2009", "2010" = "2010-2012", "2013" = "2013-2021")
  ace <- x$own_prev$groups |>
    filter(quantity == "ace") |>
    mutate(
      own = sub(":.*", "", own_prev), period = sub(".*:", "", own_prev),
      estimate = fmt(mean, q2.5, q97.5)
    ) |>
    filter(own %in% c("no", "yes"), period %in% names(prev_periods))
  diffs <- x$own_prev$comparisons |>
    filter(
      quantity == "ace_diff",
      sub(":.*", "", group_a) == "no", sub(":.*", "", group_b) == "yes",
      sub(".*:", "", group_a) == sub(".*:", "", group_b),
      sub(".*:", "", group_a) %in% names(prev_periods)
    ) |>
    transmute(
      period = sub(".*:", "", group_a),
      `Difference (pp)` = fmt(mean, q2.5, q97.5),
      `P(no > yes)` = fmt_prob(prob_greater)
    )
  # all previous births with observed quota use; comparison is stored as yes - no
  all_ace <- x$own_leave$groups |>
    filter(quantity == "ace", own_leave_lag %in% c("no", "yes"))
  all_diff <- x$own_leave$comparisons |>
    filter(quantity == "ace_diff", group_a == "yes", group_b == "no")
  overall <- tibble(
    period = "All",
    `Used quota` = with(filter(all_ace, own_leave_lag == "yes"), fmt(mean, q2.5, q97.5)),
    `Did not use quota` = with(filter(all_ace, own_leave_lag == "no"), fmt(mean, q2.5, q97.5)),
    `Difference (pp)` = with(all_diff, fmt(-mean, -q97.5, -q2.5)),
    `P(no > yes)` = fmt_prob(1 - all_diff$prob_greater)
  )
  tibble(period = names(prev_periods)) |>
    left_join(ace |> filter(own == "yes") |> select(period, `Used quota` = estimate), by = "period") |>
    left_join(ace |> filter(own == "no") |> select(period, `Did not use quota` = estimate), by = "period") |>
    left_join(diffs, by = "period") |>
    mutate(period = prev_periods[period]) |>
    bind_rows(overall, x = _) |>
    rename(`Policy period at the previous birth` = period)
}
