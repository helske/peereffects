library(rstan)
library(dplyr)
rstan_options(auto_write = TRUE)
setwd("peer_effects_rev/occ")
n_samples <- 1000
n_warmup <- 500
n_chains <- 2
n_cores <- 2
# initial values from the posterior of main model to make sampling more efficient
load("inits_and_standata_for_wp_occ_fb.rda", verbose = TRUE)
A_mu <- standata$A_mu
n_mu_c <- standata$n_mu_c

source("functions.R")
# Drop focals with timegap less 8 months
# convert workplace_id to factor so later we get proper indexing without gaps
d <- readRDS("data_wp_occ_first_births.rds") |>
  filter(peer_timegap > (30.4375 * 8))
standata <- create_standata(d)
# use spline matrix from main model
standata$A_mu <- A_mu
standata$n_mu_c <- n_mu_c
# create new A_gap on the restricted range
offset <- min(d$peer_timegap) - 1L
L_gap <- standata$L - offset
timegap <- pmin(d$peer_timegap, standata$L) - offset
A_gap <- build_spline_matrix(L_gap)
# anchor spline so that mean of log(kappa) is zero over fathers
A_gap <- sweep(A_gap, 2, colMeans(A_gap[timegap, ]))
c_gap <- sqrt(exp(mean(log(rowSums(A_gap^2)))))
A_gap <- A_gap / c_gap
D_gap <- ncol(A_gap)
trend_gap <- 2 * (seq_len(L_gap) - 1 + offset) / (standata$L - 1)
trend_gap <- trend_gap - mean(trend_gap[timegap])
standata$timegap <- timegap
standata$L <- L_gap
standata$A_gap <- A_gap
standata$D_gap <- D_gap
standata$trend_gap <- trend_gap
standata$n_kappa_c <- 0L

for (i in seq_len(n_chains)) {
  inits[[i]]$omega_kappa <- rnorm(D_gap, 0, 0.05)
}

save(inits, standata, file = "inits_and_standata_for_wp_occ_fb_gap.rda")
model <- stan_model("model.stan", allow_optimizations = TRUE)
rm(d);gc()
fit <- sampling(
  model, 
  init = inits[seq_len(n_chains)],
  data = standata,
  chains = n_chains, cores = n_cores,
  iter = n_samples + n_warmup, warmup = n_warmup,
  refresh = 10, save_warmup = FALSE, seed = 633
)
saveRDS(fit, file = "fit_wp_occ_fb_gap_restriction.rds")
check_hmc_diagnostics(fit)
get_elapsed_time(fit)
