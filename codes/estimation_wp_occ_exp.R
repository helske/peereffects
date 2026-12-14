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

d <- readRDS("data_wp_occ_experienced.rds")
# initial values from the posterior of main model to make sampling more efficient
load("inits_and_standata_for_wp_occ_fb.rda", verbose = TRUE)
standata_fb <- standata
standata <- create_standata(d, experienced = TRUE)
rm(d);gc()
standata[c("A_mu", "A_gap", "n_mu_c", "n_kappa_c")] <- 
  standata_fb[c("A_mu", "A_gap", "n_mu_c", "n_kappa_c")]
rm(standata_fb)
save(standata, file = "inits_and_standata_for_wp_occ_exp.rda")
inits <- lapply(inits, \(x) {
  x$a <- 0
  x$b_x <- rnorm(standata$K, 0, 0.1)
  x$b_z <- rnorm(standata$M, 0, 0.1)
  x
})
fit <- sampling(
  model, 
  init = inits[seq_len(n_chains)],
  data = standata,
  chains = n_chains, cores = n_cores,
  iter = n_samples + n_warmup, warmup = n_warmup,
  refresh = 10, save_warmup = FALSE, seed = 633,
  control = list(max_treedepth = 8)
)
saveRDS(fit, file = "fit_wp_occ_exp.rds")
check_hmc_diagnostics(fit)
get_elapsed_time(fit)
