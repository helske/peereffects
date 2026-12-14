library(dplyr)
library(posterior)
setwd("W:/JouniH/peer_effects_rev/occ")

source("functions.R")

cases <- c("fb", "exp", "gap", "2010", "wp_only")
for (case in cases) {
  if (case != "wp_only") {
    p <- qs2::qs_read(paste0("posterior_probs_wp_occ_", case, ".qs2"))
    
    if (case != "exp") {
      d <- readRDS("data_wp_occ_first_births.rds")
    } else {
      d <- readRDS("data_wp_occ_experienced.rds")
    }
    if (case == "gap") {
      d <- d  |>
        filter(peer_timegap > (30.4375 * 8))
      
    }
    if (case == "2010") {
      d <- d |>
        filter(birth_date >= as.Date("2010-01-01") & reform2010 == 1) |>
        mutate(time = time - min(time) + 1) |>
        droplevels()
    }
    
  } else {
    p <- qs2::qs_read("posterior_probs_wp_fb.qs2")
    d <- readRDS("data_wp_first_births.rds")
  }
  gc()
  # run line below if log-ORs are of interest
  #p$log_or <- log(p$p1 * (1 - p$p0) / (p$p0 * (1 - p$p1)))
  
  d <- d |> 
    mutate(
      size = cut(
        n_emp, 
        breaks = c(0, 10, 25, 50, 100),
        labels = c("1-10", "11-25", "26-50", "51-100")
      ),
      overlap = factor(
        peer_birth_overlap, levels = c(FALSE, TRUE), labels = c("no", "yes")
      ),
      quarter = data.table::quarter(birth_date),
      history = factor(no_history, levels = c(TRUE, FALSE), labels = c("no", "yes")),
      timegap = timegap_months,
      timegap2 = cut(
        peer_timegap / 30.4375, 
        breaks = c(0, 6, 12, 18, 24, 48, Inf), 
        labels = c("0-6", "6-12", "12-18", "18-24", "24-48", "48+"),
        right = FALSE
      ),
      timegap3 = cut(
        peer_timegap / 30.4375, 
        breaks = c(0, 8, 15, 27, 36, 48, Inf), 
        labels = c("0-8", "8-15", "15-27", "27-36", "36-48", "48+"),
        right = FALSE
      ),
      reform_2013 = factor(reform2013, labels = c("2007-2012", "2013-2021")),
      past_leaves_2013 =
        if_else(reform == "2013" & history == "yes", past_leaves, NA)
    )
  if (case != "wp_only") {
    d <- d |> 
      mutate(
        history_oo = factor(no_history_oo, levels = c(TRUE, FALSE), labels = c("no", "yes"))
      )
  }
  if (case == "exp") {
    d <- d |>
      mutate(
        own_peer_gap = cut(
          (own_timegap - peer_timegap) / 30.4375,
          c(-Inf, 12, 24, Inf),
          right = FALSE, 
          labels = c("< 12", "12-24", "24+")
        )
      )
  }
  
  summary_sets <- list(
    all = list(by = character(0)),
    year = list(by = "year", compare = "year"),
    time = list(by = c("year", "month")),
    overlap = list(by = "overlap", compare = "overlap"),
    size = list(by = "size", compare = "size"),
    size_past_leaves = list(
      by = c("past_leaves", "size"), compare = "size"
    ),
    size_overlap = list(
      by = c("size", "overlap"), compare = "overlap"
    ),
    occupation = list(by = "occupation", compare = "occupation"),
    peer_first_birth = list(
      by = "peer_first_birth", compare = "peer_first_birth", ref = "0"
    ),
    timegap = list(by = "timegap"),
    timegap2 = list(by = "timegap2", compare = "timegap2", ref = "0-6"),
    timegap2 = list(by = "timegap3", compare = "timegap3", ref = "15-27"),
    industry = list(by = "industry", compare = "industry"),
    sector = list(by = "sector", compare = "sector"),
    region = list(by = "region", compare = "region"),
    history = list(by = "history", compare = "history"),
    
    history_past_leaves = list(
      by = c("history", "past_leaves"), compare = "history", ref = "yes"
    ),
    # comparisons wrt reform
    reform = list(by = "reform", compare = "reform"),
    reform_2013 = list(by = "reform_2013", compare = "reform_2013"),
    reform_education = list(
      by = c("reform", "education"), compare = "reform"
    ),
    reform_past_leaves = list(
      by = c("reform", "past_leaves"), compare = "reform"
    ),
    reform_past_leaves_education = list(
      by = c("reform", "past_leaves", "education"), 
      compare = "reform", ref = "Before 2010"
    ),
    reform_past_leaves_history_education = list(
      by = c("reform", "past_leaves", "history", "education"), compare = "reform"
    ),
    reform_2013_edu = list(
      by = c("reform_2013", "education"), compare = "reform_2013", ref = "2007-2012"
    ),
    education = list(by = "education", compare = "education"),
    education_year = list(
      by = c("education", "year"), compare = "education"
    ),
    education_quarter = list(
      by = c("education", "year", "quarter"), compare = "education"
    ),
    education_reform = list(
      by = c("education", "reform"), compare = "education"
    ),
    education_past_leaves = list(
      by = c("education", "past_leaves"), compare = "education"
    ),
    education_past_leaves_history = list(
      by = c("education", "past_leaves", "history"), compare = "education"
    ),
    education_overlap = list(
      by = c("education", "overlap"), compare = "education"
    ),
    peer_relative_edu = list(
      by = "peer_relative_edu", compare = "peer_relative_edu"
    ),
    past_leaves = list(by = "past_leaves", compare = "past_leaves"),
    past_leaves_reform = list(
      by = c("past_leaves", "reform"), compare = "past_leaves"
    ),
    past_leaves_education = list(
      by = c("past_leaves", "education"), compare = "past_leaves", ref = "0"
    ),
    past_leaves_size = list(
      by = c("past_leaves", "size"), compare = "past_leaves", ref = "0"
    ),
    past_leaves_timegap = list(
      by = c("past_leaves", "timegap"), compare = "past_leaves", ref = "0"
    ),
    past_leaves_history = list(
      by = c("past_leaves", "history"), compare = "past_leaves", ref = "0"
    )
  )
  
  
  if (case == "exp") {
    summary_sets$own_leave <- list(
      by = "own_leave_lag", compare = "own_leave_lag", ref = "no"
    )
    summary_sets$own_leave_gap <- list(
      by = c("own_leave_lag", "own_peer_gap"),
      compare = "own_leave_lag", ref = "no"
    )
    summary_sets$regime_change <- list(by = "regime_change")
    summary_sets$own_prev <- list(by = "own_prev", compare = "own_prev")
  }
  if (case == "wp_only") {
    summary_sets$peer_rel_occupation <- list(
      by = "peer_relative_occ", 
      compare = "peer_relative_occ", ref = "different"
    )
  } else {
    summary_sets$history_oo <- list(by = "history_oo", compare = "history_oo")
    summary_sets$histories <- list(by = c("history", "history_oo"), compare = "history")
  }
  results <- setNames(vector("list", length = length(summary_sets)), names(summary_sets))
  for (i in names(summary_sets)) {
    x <- summary_sets[[i]]
    print(i)
    results[[i]] <- effect_summaries(
      p, d, by = x$by, compare = x$compare, ref = x$ref
    )
  }
  # DiDs
  results$did_education_overlap <- did_effects(
    p, d, group = "education", modifier = "overlap",
    mod_levels = c("yes", "no")
  )
  results$did_education_size <- did_effects(
    p, d, group = "education", modifier = "size",
    mod_levels = c("1-10", "51-100")
  )
  
  if (case %in% c("fb", "exp")) {
    results$did_education_reform <- did_effects(
      p, d, group = "education", modifier = "reform",
      mod_levels = c("2013", "Before 2010")
    )
    results$did_education_reform_2010 <- did_effects(
      p, d, group = "education", modifier = "reform",
      mod_levels = c("2010", "Before 2010")
    )
    results$did_education_reform_2013 <- did_effects(
      p, d, group = "education", modifier = "reform",
      mod_levels = c("2013", "2010")
    )
    results$did_past_leaves_size <- did_effects(
      p, d, group = "size", modifier = "past_leaves",
      mod_levels = c("5+", "0")
    )
  }
  if (case == "exp") {
    results$did_own_leave_gap <- did_effects(
      p, d, group = "own_peer_gap", modifier = "own_leave_lag",
      mod_levels = c("yes", "no")
    )
  }
  results$gap_means <- d |>
    summarise(gap_mean = mean(peer_timegap) / 30.4375, .by = timegap)
  
  if (case != "wp_only") {
    saveRDS(results, file = paste0("causal_effects_wp_occ_", case, ".rds"))
  } else {
    saveRDS(results, file = "causal_effects_wp_fb.rds")
  }
  
  if (case == "fb") {
    ## for comparing with results when small timegaps are excluded
    
    keep <- which(d$peer_timegap > 8 * 30.4375)
    p_sub <- lapply(p, \(x) x[, keep])
    d_sub <- d[keep, ]
    
    results_gap <- lapply(summary_sets, \(x) {
      print(paste(x$by))
      effect_summaries(p_sub, d_sub, by = x$by, compare = x$compare, ref = x$ref)
    }
    )
    results_gap$gap_means <- d_sub |>
      summarise(gap_mean = mean(peer_timegap) / 30.4375, .by = timegap)
    saveRDS(results_gap, file = "causal_effects_wp_occ_fb_main_gap8.rds")
    rm(p_sub)
  }
  
  
  # posterior predictive checks
  if (case == "fb") {
    ppc <- list(
      year = ppc_peer_gap(p, d, by = "year"),
      edu = ppc_peer_gap(p, d, by = "education"),
      year_edu = ppc_peer_gap(p, d, by = c("year", "education"))
    )
    saveRDS(ppc, file = paste0("ppc_wp_occ_", case, ".rds"))
  }
  
  # yearly trends
  edu <- levels(d$education)
  idx2010 <- which(d$birth_date >= as.Date("2010-01-01") & d$reform2010 == 1)
  out <- c(
    list(All = time_trend(p, d)),
    list(`All, 2010-2021` = time_trend(p, d, idx2010)),
    setNames(
      lapply(edu, \(e) time_trend(p, d, which(d$education == e))), 
      edu
    )
  )
  trends <- list(
    fit = bind_rows(lapply(out, \(x) x$fit), .id = "case"),
    slope = setNames(do.call(c, lapply(out, \(x) x$slope)), names(out))
  )
  
  trends$slope_summary <- tibble(
    case = names(trends$slope),
    bind_rows(
      lapply(seq_along(trends$slope), \(i) summarise_est(trends$slope[i]))
    ),
    prob_negative = Pr(trends$slope < 0)
  )
  
  if (case != "wp_only") {
    saveRDS(trends, file = paste0("trends_wp_occ_", case, ".rds"))
  } else {
    saveRDS(trends, file = "trends_wp_fb.rds")
  }
  rm(p, d);gc();
}
