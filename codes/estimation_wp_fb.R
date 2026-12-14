library(rstan)
library(dplyr)
rstan_options(auto_write = TRUE)
setwd("peer_effects_rev/occ")

source("functions.R")
model <- stan_model("model.stan", allow_optimizations = TRUE)
n_samples <- 1000
n_warmup <- 500
n_chains <- 2
n_cores <- 2
# initial values and rotation from main wp_occ model
load("inits_and_standata_for_wp_occ_fb.rda", verbose = TRUE)
A_mu <- standata$A_mu
n_mu_c <- standata$n_mu_c
A_gap <- standata$A_gap
n_kappa_c <- standata$n_kappa_c

d <- readRDS("data_wp_first_births.rds")
standata <- create_standata(d, wp_only = TRUE)
standata$A_mu <- A_mu
standata$n_mu_c <- n_mu_c
standata$A_gap <- A_gap
standata$n_kappa_c <- n_kappa_c

for (i in seq_len(n_chains)) {
  inits[[i]]$b_x <- rnorm(standata$K, 0, 0.1)
  inits[[i]]$b_z <- rnorm(standata$M, 0, 0.1)
  inits[[i]]$u_raw <- rnorm(standata$J, 0, 0.1)
}

save(inits, standata, file = "inits_and_standata_wp_fb.rda")

rm(d);gc()

fit <- sampling(
  model, 
  init = inits,
  data = standata,
  chains = n_chains, cores = n_cores,
  iter = n_samples + n_warmup, warmup = n_warmup,
  refresh = 10, save_warmup = FALSE, seed = 633
)
saveRDS(fit, file = "fit_wp_fb.rds")
check_hmc_diagnostics(fit)
get_elapsed_time(fit)
