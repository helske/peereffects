library(rstan)
library(dplyr)
rstan_options(auto_write = TRUE)
source("functions.R")

# initial values from the posterior of main model to make sampling more efficient
load("inits_and_standata_for_wp_occ_fb.rda", verbose = TRUE)
d <- readRDS("data_wp_occ_first_births.rds")
Z1 <- create_XZ(d |> dplyr::mutate(peer_leave = 1))$Z
model <- stan_model("model_u.stan", allow_optimizations = TRUE)

years <- sort(unique(d$year))
year_idx <- match(d$year, years)

standata <- c(
  standata,
  tibble::lst(
    Z1,
    n_year = length(years),
    year_idx
  )
)

peer_leave <- d$peer_leave
peer_year <- as.numeric(format(d$peer_birth_date, "%Y"))
q <- 0.5 # P(U) ~ Bernoulli(0.5) (marginally)
# lambda: log-odds effect of U on peer's leave
# gamma: log-odds effect of U on focal's leave
# assume lambda = gamma, as both treatment and outcome measure same thing
p_u_1.5 <- P_u(lambda = 1.5, peer_leave, peer_year, q)
p_u_1.15 <- P_u(lambda = 1.15, peer_leave, peer_year, q)
p_u_1 <- P_u(lambda = 1, peer_leave, peer_year, q)
p_u_0.5 <- P_u(lambda = 0.5, peer_leave, peer_year, q)
rm(d, Z1);gc()

n_samples <- 500
n_warmup <- 500
n_chains <- 2
n_cores <- 2

standata$p_u <- p_u_0.5
standata$gamma_u <- 0.5

fit <- sampling(
  model, 
  init = inits[seq_len(n_chains)],
  data = standata,
  chains = n_chains, cores = n_cores,
  iter = n_samples + n_warmup, warmup = n_warmup,
  refresh = 10, save_warmup = FALSE, seed = 3536,
  control = list(max_treedepth = 8)
)
saveRDS(fit, file = "fit_fb_sensitivity_gamma_0.5.rds")
rstan::check_hmc_diagnostics(fit)
rstan::get_elapsed_time(fit)
rm(fit);gc()

standata$p_u <- p_u_1
standata$gamma_u <- 1

fit <- sampling(
  model, 
  init = inits[seq_len(n_chains)],
  data = standata,
  chains = n_chains, cores = n_cores,
  iter = n_samples + n_warmup, warmup = n_warmup,
  refresh = 10, save_warmup = FALSE, seed = 3536,
  control = list(max_treedepth = 8)
)
saveRDS(fit, file = "fit_fb_sensitivity_gamma_1.rds")
rstan::check_hmc_diagnostics(fit)
rstan::get_elapsed_time(fit)
rm(fit);gc()


standata$p_u <- p_u_1.15
standata$gamma_u <- 1.15

fit <- sampling(
  model, 
  init = inits[seq_len(n_chains)],
  data = standata,
  chains = n_chains, cores = n_cores,
  iter = n_samples + n_warmup, warmup = n_warmup,
  refresh = 10, save_warmup = FALSE, seed = 3536,
  control = list(max_treedepth = 8)
)
saveRDS(fit, file = "fit_fb_sensitivity_gamma_1.15.rds")
rstan::check_hmc_diagnostics(fit)
rstan::get_elapsed_time(fit)
rm(fit);gc()

standata$p_u <- p_u_1.5
standata$gamma_u <- 1.5

fit <- sampling(
  model, 
  init = inits[seq_len(n_chains)],
  data = standata,
  chains = n_chains, cores = n_cores,
  iter = n_samples + n_warmup, warmup = n_warmup,
  refresh = 10, save_warmup = FALSE, seed = 3536,
  control = list(max_treedepth = 8)
)
saveRDS(fit, file = "fit_fb_sensitivity_gamma_1.5.rds")
rstan::check_hmc_diagnostics(fit)
rstan::get_elapsed_time(fit)
rm(fit);gc()
