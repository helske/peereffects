#### Functions for model construction ####

# Mundlak terms for the year-by-group effects:
# mean peer leave in year random-effect cells, excluding the focal
# father's own workplace (no adjustment with post-treatment)
add_mundlak <- function(d, cells = c("year_industry", "year_region")) {
  for (v in cells) {
    d[, `:=`(.s = sum(peer_leave), .n = .N), by = v]
    d[, `:=`(.sw = sum(peer_leave), .nw = .N), by = c(v, "workplace_id")]
    d[, (paste0("pl_mean_", v)) := (.s - .sw) / (.n - .nw)]
    d[, c(".s", ".n", ".sw", ".nw") := NULL]
  }
  invisible(d)
}

# Predictor matrices for Stan, controls X + modifiers Z
# Also included on the Stan side:
# time-varying intercept, monthly effects, timegap, random effects
# effect modification by timegap and past leaves
create_XZ <- function(d, experienced = FALSE, wp_only = FALSE, 
                      from_2010 = FALSE) {
  xz_formula <- ~ 
    # workplace at focal and peer birth years
    sector + sexratio_c + log_emp_c + wp_prior_years +
    peer_sexratio_c + peer_log_emp_c + 
    industry * time_c + 
    # father and partner
    region * time_c + occupation * time_c +
    age_c * partner_age_c +
    education * (partner_education + reform + time_c) +
    income_decile + partner_income_decile + partner_higher_income +
    # reforms as separate terms to avoid extra collinear term here
    no_income : (reform2010 + reform2013 + time_c) +
    income_rank : (reform2010 + reform2013 + time_c) +
    # group context by past leave takers
    past_leaves * (education + time_c + log_emp_c) + no_history + 
    past_leaves_oo + no_history_oo + 
    # peer characteristics and exposure
    peer_birth_overlap + peer_education + peer_first_birth + peer_timegap + 
    # main effects for the effect modifiers
    education * (log_emp_c + peer_birth_overlap) +
    # Mundlak terms for the year-by-group random effects
    pl_mean_year_industry + pl_mean_year_region +
    # peer effect and its modifiers
    peer_leave * (
      peer_relative_edu + peer_first_birth + 
        peer_birth_overlap + no_history +
        occupation + education +
        sector + sexratio_c + log_emp_c + reform + time_c
    ) +
    # education-specific modifications of the peer effect
    peer_leave : education : (time_c + reform + peer_birth_overlap + log_emp_c)
  if (wp_only) {
    xz_formula <- update(
      xz_formula, ~ . 
      + peer_relative_occ + peer_leave:peer_relative_occ 
      - past_leaves_oo - no_history_oo
    )
  }
  if (experienced) {
    xz_formula <- update(
      xz_formula, ~ . + 
        # father's own previous child
        own_prev + regime_change + peer_leave:own_leave_lag
    )
  }
  X <- model.matrix(xz_formula, data = d)
  a <- attr(X, "assign")
  # drop intercept as it is modelled as time-varying in Stan
  keep <- colnames(X) != "(Intercept)"
  if (from_2010) {
    keep <- keep & !grepl("reform2010", colnames(X))
  }
  X <- X[, keep]
  a <- a[keep]
  # terms involving peer_leave go to Z, which decays by timegap
  factors <- attr(terms(xz_formula), "factors")
  is_peer_term <- factors["peer_leave", ] > 0
  in_Z <- is_peer_term[a]
  list(X = X[, !in_Z, drop = FALSE], Z = X[, in_Z, drop = FALSE])
}


# build a cubic spline with RW2 prior on the spline coefficients
# constraint the spline to have zero mean and zero linear trend
# (these are modelled separately)

build_spline_matrix <- function(T_, knot_spacing = 365.25/4) {
  
  n <- ceiling((T_ - 1) / knot_spacing)
  knots <- 1 + knot_spacing * seq(-3, n + 3)
  B <- splines::splineDesign(knots, seq_len(T_), ord = 4)
  L <- lower.tri( diag(ncol(B)), diag = TRUE)
  BLL <- B %*% L %*% L
  trend <- (seq_len(T_) - 0.5 * (T_ + 1)) / T_
  x <- cbind(1, trend)
  A <- BLL[, -(1:2)]
  A <- A - x %*% solve(crossprod(x), crossprod(x, A))
  scale <- sqrt(exp(mean(log(rowSums(A^2)))))
  A <- A / scale
  A
}


qr_R <- function(X) {
  Xc <- sweep(X, 2, colMeans(X))
  q <- qr(Xc)
  stopifnot(identical(q$pivot, seq_len(ncol(X))))
  R <- qr.R(q)
  R * sign(diag(R)) / sqrt(nrow(X) - 1)
}

# rotate the spline basis matrix for mixed centered and noncentered parameterization
# n_mu_c and n_kappa_c give the number of rotated components in fit
rotate_A <- function(fit, n_mu_c = 0, n_kappa_c = 0) {
  rot <- \(par, sigma, n_c) {
    e <- eigen(cov(std_draws(fit, par, sigma, n_c)), symmetric = TRUE)
    list(V = e$vectors[, ncol(e$vectors):1], lambda = rev(e$values))
  }
  mu <- rot("omega", "sigma_mu", n_mu_c)
  gap <- rot("omega_kappa", "sigma_kappa", n_kappa_c)
  list(
    V_mu = mu$V, lambda_mu = mu$lambda, V_gap = gap$V, lambda_gap = gap$lambda
  )
}
rotate_omega <- function(omega, sigma, n_c_old, n_c_new, V) {
  omega[seq_len(n_c_old)] <- omega[seq_len(n_c_old)] / sigma
  z <- drop(crossprod(V, omega))
  z[seq_len(n_c_new)] <- z[seq_len(n_c_new)] * sigma
  z
}

std_draws <- function(fit, par, sigma, n_c) {
  om <- as.matrix(fit, pars = par)
  s <- as.matrix(fit, pars = sigma)[, 1]
  i <- seq_len(n_c)
  om[, i] <- om[, i] / s
  om
}

# standata: stan data input of the new fit
# n_c_old: n_mu_c and n_kappa_c from old fit
# rot: output of rotate_A(fit, n_c_old["mu"], n_c_old["kappa])
inits_from_fit <- function(fit, standata, n_chains,
                           n_c_old = c(mu = 0L, kappa = 0L), 
                           rot = NULL, pars = NULL) {
  
  # check if subsample of workplaces
  subsample <- fit@par_dims$u_raw != standata$J && is.null(pars)
  
  if (is.null(pars)) {
    pars <- c(
      if (subsample) {
        c("alpha", "beta", "beta_peer")
      } else {
        c("a", "u_raw", "b_z", "b_x")
      },
      "sigma_u", 
      "omega", "sigma_mu", 
      "b_month",
      "b_yi", "b_yr",
      "sigma_yi", "sigma_yr", 
      "b_past_edu", "b_past_emp", "b_past_time",
      "zeta_past", 
      "sigma_kappa", "omega_kappa", "b_kappa"
    )
  }
  last <- lapply(pars, \(p) {
    tail(as.array(fit, pars = p), 1)
  }) |> setNames(pars)
  inits <- lapply(seq_len(n_chains), \(i) {
    lapply(
      last, \(x) drop(
        posterior::draws_of(
          posterior::subset_draws(
            posterior::as_draws_rvars(x), chain = i
          )[[1]]
        )
      )
    )
  })
  if (subsample) {
    Rx <- qr_R(standata$X)
    Rz <- qr_R(standata$Z)
    xm <- colMeans(standata$X)
    zm <- colMeans(standata$Z)
  }
  lapply(inits, \(x) {
    if (subsample) {
      x$b_x <- drop(Rx %*% x$beta)
      x$b_z <- drop(Rz %*% x$beta_peer)
      x$a <- x$alpha + sum(xm * x$beta) + sum(zm * x$beta_peer)
      x[c("alpha", "beta", "beta_peer")] <- NULL
    }
    if (!is.null(rot)) {
      x$omega <- rotate_omega(
        x$omega, x$sigma_mu, 
        n_c_old[["mu"]], standata$n_mu_c, rot$V_mu
      )
      x$omega_kappa <- rotate_omega(
        x$omega_kappa, x$sigma_kappa, 
        n_c_old[["kappa"]], standata$n_kappa_c, rot$V_gap
      )
    }
    x
  })
}

create_standata <- function(d, experienced = FALSE, wp_only = FALSE, 
                            from_2010 = FALSE) {
  # create design matrices
  XZ <- create_XZ(d, experienced, wp_only, from_2010)
  X <- XZ$X
  K <- ncol(X)
  Z <- XZ$Z
  M <- ncol(Z)
  stopifnot(K == qr(X)$rank)
  stopifnot(M == qr(Z)$rank)
  
  N <- nrow(X)
  leave <- d$leave
  
  workplace <- as.integer(d$workplace_id)
  J <- max(workplace)
  
  month_t <- as.integer(
    format(seq.Date(min(d$birth_date), max(d$birth_date), by = "day"), "%m")
  )
  
  yi <- as.integer(d$year_industry)
  n_yi <- max(yi)
  yr <- as.integer(d$year_region)
  n_yr <- max(yr)
  edu <- as.integer(d$education)
  n_e <- max(edu)
  past <- as.integer(d$past_leaves)
  n_past <- max(past)
  log_emp_c <- d$log_emp_c
  
  time_index <- d$time
  T_ <- max(time_index)
  A_mu <- build_spline_matrix(T_)
  D_mu <- ncol(A_mu)
  
  L <- 3653 # cap at 120 months
  timegap <- pmin(as.integer(d$peer_timegap), L)
  
  A_gap <- build_spline_matrix(L)
  D_gap <- ncol(A_gap)
  # anchor spline so that mean of log(kappa) is zero over fathers
  A_gap <- sweep(A_gap, 2, colMeans(A_gap[timegap, ]))
  # rescale 
  c_gap <- sqrt(exp(mean(log(rowSums(A_gap^2)))))
  A_gap <- A_gap / c_gap
  trend_gap <- 2 * (seq_len(L) - 1) / (L - 1)
  trend_gap <- trend_gap - mean(trend_gap[timegap])
  
  tibble::lst(
    T = T_, N, J, K, M,
    n_yi, n_yr, leave,
    X, Z, workplace, time_index, month_t, 
    yi, yr, D_mu, A_mu,
    edu, n_e, log_emp_c, n_past, past,
    peer_leave = d$peer_leave,
    L, timegap, A_gap, D_gap, 
    trend_gap, n_mu_c = 0, n_kappa_c = 0, 
    time_c = d$time_c
  )
}

#### Functions for computing causal effects ####

inv_logit <- \(x) 1 / (1 + exp(-x))

summarise_est <- \(x) {
  q <- unname(quantile(x, c(0.025, 0.25, 0.5, 0.75, 0.975)))
  tibble(
    mean = mean(x), sd = sd(x),
    q2.5 = q[1], q25 = q[2], q50 = q[3], q75 = q[4], q97.5 = q[5]
  )
}

posterior_probs <- function(s, d, Z1) {
  eta0 <- linpred_base(s, d)
  list(
    p0 = inv_logit(eta0),
    p1 = inv_logit(eta0 + linpred_peer(s, d, Z1))
  )
}
# linear predictor without the peer_leave part 
# (or under do(peer_leave = 0))
# s is list of posterior samples
# d is standata (argument data of sampling())
linpred_base <- function(s, d) {
  s$alpha[, 1, drop = TRUE] +
    s$u[, d$workplace, drop = FALSE] +
    s$mu[, d$time_index, drop = FALSE] +
    s$beta_month[, d$month_t[d$time_index], drop = FALSE] +
    s$beta_year_industry[, d$yi, drop = FALSE] +
    s$beta_year_region[, d$yr, drop = FALSE] +
    as.matrix(tcrossprod(s$beta, Matrix::Matrix(d$X)))
  
}
# peer part of the linear predictor for a given Z or Z(peer_leave = 1)
linpred_peer <- function(s, d, Z1 = NULL) {
  past <- (
    s$b_past_edu[, d$edu, drop = FALSE] + 
      tcrossprod(s$b_past_emp[, 1], d$log_emp_c) +
      tcrossprod(s$b_past_time[, 1], d$time_c)
  ) * s$mo_past[, d$past, drop = FALSE]
  if (is.null(Z1)) {
    eta <- as.matrix(tcrossprod(s$beta_peer, Matrix::Matrix(d$Z))) + 
      sweep(past, 2, d$peer_leave, "*")
  } else {
    eta <- as.matrix(tcrossprod(s$beta_peer, Matrix::Matrix(Z1))) + past
  }
  eta * s$kappa[, d$timegap, drop = TRUE]
}

posterior_ace_draws <- function(p, data, by = character(0)) {
  n_draws <- nrow(p$p0)
  n <- ncol(p$p0)
  stopifnot(nrow(data) == n)
  if (length(by) > 0) {
    keys <- as.data.frame(as.list(data)[by])
    idx_list <- split(seq_len(n), keys, drop = TRUE, lex.order = TRUE)
  } else {
    keys <- data.frame(all = rep("all", n))
    idx_list <- list(seq_len(n))
  }
  
  n_used <- sum(lengths(idx_list))
  if (n_used < n) {
    na_by <- by[vapply(keys, anyNA, logical(1))]
    warning(
      n - n_used, " births dropped due to NA in: ",
      paste(na_by, collapse = ", "),
      call. = FALSE
    )
  }
  group_means <- \(x) vapply(idx_list, \(idx) {
    .rowMeans(x[, idx, drop = FALSE], n_draws, length(idx))
  }, numeric(n_draws))
  
  first <- vapply(idx_list, \(idx) idx[1L], integer(1))
  list(
    groups = tibble(keys[first, , drop = FALSE], n = lengths(idx_list)),
    do0 = group_means(p$p0),
    do1 = group_means(p$p1),
    log_or = if(!is.null(p$log_or)) group_means(p$log_or)
  )
}

effect_summaries <- function(p, data, by = character(0), compare = NULL, ref = NULL) {
  dr <- posterior_ace_draws(p, data, by)
  key_cols <- setdiff(names(dr$groups), "n")
  ace <- dr$do1 - dr$do0
  rr <- dr$do1 / dr$do0
  odds <- !is.null(dr$log_or)
  if (odds) {
    log_or <- dr$log_or
    draws <- list(
      do0 = dr$do0, 
      do1 = dr$do1, 
      ace = ace, 
      rr = rr, 
      pct_increase = 100 * (rr - 1),
      log_or = log_or,
      or = exp(log_or)
    )
  } else {
    draws <- list(
      do0 = dr$do0, 
      do1 = dr$do1, 
      ace = ace, 
      rr = rr, 
      pct_increase = 100 * (rr - 1)
    )
  }
  qtys <- names(draws)
  n <- length(qtys)
  groups <- lapply(seq_len(nrow(dr$groups)), \(j) {
    tibble(
      dr$groups[rep(j, n), key_cols, drop = FALSE],
      quantity = qtys,
      bind_rows(lapply(draws, \(x) summarise_est(x[, j]))),
      n = dr$groups$n[j]
    )
  }) |>
    bind_rows()
  comparisons <- NULL
  if (!is.null(compare)) {
    stopifnot(length(compare) == 1L, compare %in% by)
    strata_cols <- setdiff(by, compare)
    lev <- as.character(dr$groups[[compare]])
    strata <- if (length(strata_cols) > 0) {
      interaction(dr$groups[strata_cols], drop = TRUE, lex.order = TRUE)
    } else {
      factor(rep("all", nrow(dr$groups)))
    }
    qty_comparisons <- c("ace_diff", "rr_diff", "rr_ratio")
    if (odds) qty_comparisons <- c(qty_comparisons, "log_or_diff", "or_ratio")
    comparisons <- lapply(split(seq_len(nrow(dr$groups)), strata), \(js) {
      if (is.null(ref)) {
        if (length(js) < 2L) return(NULL)
        pairs <- combn(js, 2L)
      } else {
        r <- js[lev[js] == as.character(ref)]
        others <- setdiff(js, r)
        if (length(r) != 1L || length(others) == 0L) return(NULL)
        pairs <- rbind(others, rep(r, length(others)))
      }
      lapply(seq_len(ncol(pairs)), \(k) {
        a <- pairs[1L, k]
        b <- pairs[2L, k]
        tibble(
          dr$groups[rep(a, length(qty_comparisons)), strata_cols, drop = FALSE],
          group_a = lev[a],
          group_b = lev[b],
          quantity = qty_comparisons,
          bind_rows(
            summarise_est(ace[, a] - ace[, b]),
            summarise_est(rr[, a] - rr[, b]),
            summarise_est(rr[, a] / rr[, b]),
            if (odds) summarise_est(log_or[, a] - log_or[, b]),
            if (odds) summarise_est(exp(log_or[, a] - log_or[, b]))
          ),
          prob_greater = c(
            mean(ace[, a] > ace[, b]), 
            rep(mean(rr[, a] > rr[, b]), 2L),
            # exp(log_or) average conditional or, exp(log_or_diff) ratio of those
            if (odds) rep(mean(log_or[, a] > log_or[, b]), 2L)
          )
        )
      }) |>
        bind_rows()
    }) |>
      bind_rows()
  }
  list(groups = groups, comparisons = comparisons)
}

# DiD
did_effects <- function(p, data, group, modifier, mod_levels) {
  # gap effect at mode_levels[1] - effect at mod_levels[2] within each group
  dr <- posterior_ace_draws(p, data, by = c(group, modifier))
  g <- dr$groups
  if (is.null(dr$log_or)) {
    scales <- list(
      ace = dr$do1 - dr$do0
    )
  } else {
    scales <- list(
      ace = dr$do1 - dr$do0, 
      log_or = dr$log_or
    )
  }
  
  grp <- unique(as.character(g[[group]]))
  col <- \(gr, m) which(as.character(g[[group]]) == gr & as.character(g[[modifier]]) == m)
  mod_levels <- as.character(mod_levels)
  pairs <- combn(grp, 2L)
  res <- lapply(names(scales), \(s) {
    x <- scales[[s]]
    gap <- vapply(grp, \(gr) x[, col(gr, mod_levels[1])] - x[, col(gr,mod_levels[[2]])],
                  numeric(nrow(x)))
    list(
      gaps = bind_rows(lapply(grp, \(gr) {
        tibble(scale = s, group = gr, summarise_est(gap[, gr]))
      })),
      did = bind_rows(lapply(seq_len(ncol(pairs)), \(k) {
        a <- pairs[1L, k]
        b <- pairs[2L, k]
        tibble(
          scale = s, group_a = a, group_b = b,
          summarise_est(gap[, a] - gap[, b]),
          prob_greater = mean(gap[, a] > gap[, b]))
      }))
    )
  })
  list(
    gaps = bind_rows(lapply(res, `[[`, "gaps")),
    did = bind_rows(lapply(res, `[[`, "did"))
  )
}


# Yearly ACE and its linear trend
time_trend <- function(p, d, idx = seq_len(nrow(d))) {
  n <- length(idx)
  time <- as.integer(d$birth_date)[idx] / 365.25
  tc <- time - mean(time)
  W <- cbind(1 / n, tc / sum(tc^2)) # intercept and slope
  ab <- 100 * (
    p$p1[, idx, drop = FALSE] %*% W - p$p0[, idx, drop = FALSE] %*% W
  )
  grid <- seq(min(time), max(time), length = 100)
  fit <- ab[, 1] + outer(ab[, 2], grid - mean(time))
  list(
    slope = rvar(ab[, 2]),
    fit = tibble(
      time = as.Date(grid * 365.25),
      bind_rows(lapply(seq_along(grid), \(i) summarise_est(fit[, i])))
    )
  )
}

#### For sensitivity analysis with U ####

# P(U = 1 | observed peer leave, year)
# For each year, find theta_t with
# q * plogis(theta_t + lambda) + (1 - q) * plogis(theta_t) = r_t,
# so that P(L_p = 1 | U, year) = plogis(theta_t + lambda * U) = r_t
P_u <- function(lambda, peer_leave, year, q = 0.5, both = FALSE) {
  years <- sort(unique(year))
  r_t <- tapply(peer_leave, year, mean)
  pi0 <- pi1 <- numeric(length(years))
  for (i in seq_along(years)) {
    f <- \(theta) q * plogis(theta + lambda) + (1 - q) * plogis(theta) - r_t[i]
    theta <- uniroot(f, c(-30, 30), tol = 1e-12)$root
    p1 <- plogis(theta + lambda) # P(peer_leave = 1 | U = 1)
    pi0[i] <- q * (1 - p1) / (1 - r_t[i]) # P(U = 1 | peer_leave = 0)
    pi1[i] <- q * p1 / r_t[i] # P(U = 1 | peer_leave = 1)
  }
  k <- match(year, years)
  if (both) {
    list(pi0 = pi0[k], pi1 = pi1[k])
  } else {
    ifelse(peer_leave == 1, pi1[k], pi0[k])
  }
}

ace_u_approx <- function(p, gamma, peer_leave, peer_year) {
  pu <- P_u(gamma, peer_leave, peer_year, both = TRUE)
  imbalance <- pu$pi1 - pu$pi0 # E(U | L_p = 1) - E(U | L_p = 0)
  effect_u <- plogis(qlogis(p$p0) + gamma) - p$p0
  (rowMeans(p$p1) - rowMeans(p$p0)) - drop(effect_u %*% imbalance) / ncol(p$p0)
}


# Posterior predictive check

ppc_peer_gap <- function(p, data, by) {
  dr <- posterior_ace_draws(p, data, by = c(by, "peer_leave"))
  g <- dr$groups
  pred <- dr$do0 # predicted leave rate at the observed peer leave
  is1 <- g$peer_leave == 1
  pred[, is1] <- dr$do1[, is1]
  rep <- vapply(seq_len(ncol(pred)), \(j) {
    rbinom(nrow(pred), g$n[j], pred[, j]) / g$n[j]
  }, numeric(nrow(pred)))
  obs <- data |>
    summarise(obs = mean(leave), .by = all_of(c(by, "peer_leave")))
  g <- left_join(g, obs, by = c(by, "peer_leave"))
  strata <- interaction(g[by], drop = TRUE, lex.order = TRUE)
  lapply(split(seq_len(nrow(g)), strata), \(js) {
    j1 <- js[g$peer_leave[js] == 1]
    j0 <- js[g$peer_leave[js] == 0]
    if (length(j1) != 1L || length(j0) != 1L) return(NULL)
    obs_gap <- g$obs[j1] - g$obs[j0]
    pred_gap <- pred[,j1] - pred[, j0]
    rep_gap <- rep[, j1] - rep[, j0]
    q <- quantile(rep_gap, c(0.025, 0.975))
    tibble(
      g[j1, by, drop = FALSE],
      n0 = g$n[j0], n1 = g$n[j1],
      obs_gap = obs_gap,
      pred_gap = mean(pred_gap),
      rep_q2.5 = q[1], rep_q97.5 = q[2],
      ppp = mean(rep_gap > obs_gap)
    )
  }) |>
    bind_rows()
}
