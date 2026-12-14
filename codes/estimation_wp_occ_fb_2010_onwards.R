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

source("functions.R")
# Drop focals with with birth date before 2010
# convert workplace_id to factor so later we get proper indexing without gaps
d <- readRDS("data_wp_occ_first_births.rds") |>
  filter(birth_date >= as.Date("2010-01-01") & reform2010 == 1) |>
  mutate(time = time - min(time) + 1) |>
  droplevels()
standata <- create_standata(d, from_2010 = TRUE)

for (i in seq_len(n_chains)) {
  inits[[i]]$omega <- rnorm(standata$D_mu, 0, 0.05)
  inits[[i]]$omega_kappa <- rnorm(standata$D_gap, 0, 0.05)
  inits[[i]]$b_x <- rnorm(standata$K, 0, 0.05)
  inits[[i]]$b_z <- rnorm(standata$M, 0, 0.05)
  inits[[i]]$b_yi <- rnorm(standata$n_yi, 0, 0.01)
  inits[[i]]$b_yr <- rnorm(standata$n_yr, 0, 0.01)
}

save(inits, standata, file = "inits_and_standata_for_wp_occ_fb_2010.rda")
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
saveRDS(fit, file = "fit_wp_occ_fb_2010.rds")
check_hmc_diagnostics(fit)
get_elapsed_time(fit)

