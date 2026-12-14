library(rstan)
library(dplyr)
library(posterior)
library(ggplot2)
setwd("peer_effects_rev/occ")

summarise_draws95 <- function(draws) {
  posterior::summarise_draws(
    draws,
    "mean", "median", "sd",
    ~posterior::quantile2(.x, probs = c(0.025, 0.25, 0.75, 0.975)),
    posterior::default_convergence_measures()
  )
}
# case <- "fb"
case <- "exp"

fit <- readRDS(paste0("fit_wp_occ_", case, ".rds"))
load(paste0("inits_and_standata_for_wp_occ_", case, ".rda"), verbose = TRUE)

sumr_sigmas <- as.array(
  fit, 
  pars = c(
    "sigma_u", "sigma_mu", "sigma_kappa","sigma_yi", "sigma_yr"
  )
) |>
  summarise_draws95()

sumr_misc <- as.array(
  fit, 
  pars = c(
    "alpha",  "b_kappa", "b_past_edu", "b_past_emp", "b_past_time", "mo_past"
  )
) |>
  summarise_draws95()

sumr_kappa <- as.array(fit, pars = "kappa") |>
  summarise_draws95()
sumr_kappa$timegap <- seq_len(nrow(sumr_kappa))
ggplot(sumr_kappa, aes(timegap / 30.4375, mean)) +
  geom_ribbon(aes(ymin = q2.5, ymax = q97.5), alpha = 0.5) +
  geom_line() +
  theme_minimal()

sumr_mu <- as.array(fit, pars = "mu") |> 
  summarise_draws95()
sumr_mu$time <- seq.Date(as.Date("2007-02-01"), as.Date("2021-12-31"), by = "day") 
ggplot(sumr_mu, aes(time, mean)) +
  geom_ribbon(aes(ymin = q2.5, ymax = q97.5), alpha = 0.5) +
  geom_line() +
  theme_minimal()

sumr_beta_x <- as.array(fit, "beta") |>
  summarise_draws95()
sumr_beta_x$variable <- colnames(standata$X)
sumr_beta_x |> select(variable, mean, q2.5, q97.5) |> print(n=1000)

sumr_beta_z <- as.array(fit, "beta_peer") |>
  summarise_draws95()
sumr_beta_z$variable <- colnames(standata$Z)
sumr_beta_z |> select(variable, mean, q2.5, q97.5) |> print(n=1000)

rm(fit)
gc()

save(
  sumr_mu, sumr_kappa, sumr_beta_x, sumr_beta_z, sumr_sigmas, sumr_misc,
  file = paste0("parameter_summaries_wp_occ_", case, ".rda")
)
