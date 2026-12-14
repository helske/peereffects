library(rstan)
library(dplyr)
rstan_options(auto_write = TRUE)
setwd("peer_effects_rev/occ")

source("functions.R")
model <- stan_model("model.stan", allow_optimizations = TRUE)
n_samples <- 1000
n_warmup <- 500
n_chains <- 4
n_cores <- 4
d <- readRDS("data_wp_occ_first_births.rds")
standata <- create_standata(d)

# subsample for the pilot run to get reasonable initial values

drop_degenerate <- function(X) {
  Xc <- sweep(X, 2, colMeans(X))
  q <- qr(Xc)
  X[, sort(q$pivot[seq_len(q$rank)]), drop = FALSE]
}

set.seed(235)
wp_all <- unique(standata$workplace)
n <- 10000
wp_pilot <- sample(wp_all, n)
keep <- standata$workplace %in% wp_pilot

per_birth <- c(
  "leave", "peer_leave", "time_index",
  "yi", "yr", "edu", "past", "log_emp_c", "time_c",
  "timegap"
)
standata_pilot <- standata
for (v in per_birth) standata_pilot[[v]] <- standata[[v]][keep]
standata_pilot$N <- sum(keep)
wp <- standata$workplace[keep]
standata_pilot$workplace <- as.integer(factor(standata$workplace[keep]))
standata_pilot$J <- n
standata_pilot$X <- drop_degenerate(standata$X[keep, , drop = FALSE])
standata_pilot$Z <- drop_degenerate(standata$Z[keep, , drop = FALSE])
# no columns dropped
setdiff(colnames(standata$X), colnames(standata_pilot$X))
setdiff(colnames(standata$Z), colnames(standata_pilot$Z))
standata_pilot$K <- ncol(standata_pilot$X)
standata_pilot$M <- ncol(standata_pilot$Z)

gc()
saveRDS(standata_pilot, file = "standata_wp_occ_fb_pilot.rds")

rm(d);gc()

# around values from earlier pilot run
set.seed(3778)
inits <- replicate(
  n_chains,
  list(
    a = rnorm(1, -0.15, 0.05),
    u_raw = rep(0, standata_pilot$J),
    sigma_u = abs(rnorm(1, 0.35, 0.05)),
    sigma_mu = abs(rnorm(1, 0.2, 0.05)),
    sigma_kappa = abs(rnorm(1, 0.1, 0.05)),
    sigma_yi = abs(rnorm(1, 0.05, 0.01)),
    sigma_yr = abs(rnorm(1, 0.05, 0.01)),
    omega = rnorm(standata_pilot$D_mu, 0, 0.05),
    omega_kappa = rnorm(standata_pilot$D_gap, 0, 0.05),
    b_kappa = -abs(rnorm(1, 0.2, 0.1)),
    b_past_edu = rnorm(standata_pilot$n_e, 0, 0.1),
    b_past_emp = rnorm(1, 0.1, 0.1),
    b_past_time = rnorm(1, 0, 0.01),
    zeta_past = rnorm(standata_pilot$n_past - 2, 0, 0.05),
    b_month = rnorm(11, 0, 0.05),
    b_z = rnorm(standata_pilot$M, 0, 0.05),
    b_x = rnorm(standata_pilot$K, 0, 0.05),
    b_yi = rep(0, standata_pilot$n_yi),
    b_yr = rep(0, standata_pilot$n_yr)
  ),
  simplify = FALSE)

fit <- sampling(
  model, 
  init = inits,
  data = standata_pilot,
  chains = n_chains, cores = n_cores,
  iter = n_samples + n_warmup, warmup = n_warmup,
  refresh = 10, save_warmup = FALSE, seed = 633,
  control = list(max_treedepth = 8)
)
saveRDS(fit, file = "fit_wp_occ_fb_pilot.rds")
check_hmc_diagnostics(fit)
get_elapsed_time(fit)

sp <- get_sampler_params(fit, inc_warmup = FALSE)
lapply(sp, summary)

# orthogonal rotation of the spline basis matrices 
# keeps the model statistically equivalent but improves sampling efficiency
rot <- rotate_A(fit)
# approximate the number of well informed directions 
f <- standata_pilot$N / standata$N
lambda_full <- \(lambda) 1 / (1 + (1 / lambda - 1) / f)
round(lambda_full(rot$lambda_mu), 2)
round(lambda_full(rot$lambda_gap), 2)
standata$A_mu <- standata_pilot$A_mu %*% rot$V_mu
standata$n_mu_c <- 10L
standata$A_gap <- standata_pilot$A_gap %*% rot$V_gap
standata$n_kappa_c <- 0L # keep fully noncentered as sigma_kappa tends to 0

set.seed(3435)
inits <- inits_from_fit(fit, standata, n_chains, rot = rot)

save(inits, standata, file = "inits_and_standata_for_wp_occ_fb.rda")

n_warmup <- 500
n_samples <- 1000
fit <- sampling(
  model, 
  init = inits,
  data = standata,
  chains = n_chains, cores = n_cores,
  iter = n_samples + n_warmup, warmup = n_warmup,
  refresh = 10, save_warmup = FALSE, seed = 633,
  control = list(max_treedepth = 8)
)
saveRDS(fit, file = "fit_wp_occ_fb.rds")
check_hmc_diagnostics(fit)
get_elapsed_time(fit)

