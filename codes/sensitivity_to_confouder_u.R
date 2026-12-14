library(rstan)
library(dplyr)
setwd("peer_effects_rev/occ")
source("functions.R")
d <- readRDS("data_wp_occ_first_births.rds")

peer_leave <- d$peer_leave
peer_year <- as.numeric(format(d$peer_birth_date, "%Y"))

fit <- readRDS("fit_fb_sensitivity_gamma_0.5.rds")
ace_g0.5 <- summarise_est(as.matrix(fit, pars = "ace"))
fit <- readRDS("fit_fb_sensitivity_gamma_1.rds")
ace_g1 <- summarise_est(as.matrix(fit, pars = "ace"))
fit <- readRDS("fit_fb_sensitivity_gamma_1.15.rds")
ace_g1.15 <- summarise_est(as.matrix(fit, pars = "ace"))
fit <- readRDS("fit_fb_sensitivity_gamma_1.5.rds")
ace_g1.5 <- summarise_est(as.matrix(fit, pars = "ace"))
main_results <- readRDS("causal_effects_wp_occ_fb.rds")$all$groups
ace_main <- main_results |> filter(quantity == "ace") |> 
  select(-all, - quantity, -n)

rm(fit)
p <- qs2::qs_read("posterior_probs_wp_occ_fb.qs2")
# subset draws for faster computation without any practical loss of accuracy
dim(p$p0)
p$p0 <- p$p0[seq(1, nrow(p$p0), by = 4), ]
p$p1 <- p$p1[seq(1, nrow(p$p0), by = 4), ]
gammas <- seq(0, 1.7, by = 0.1)
res <- lapply(gammas, \(g) summarise_est(ace_u_approx(p, g, peer_leave, peer_year))) |>
  bind_rows()
aces_u <- bind_rows(
    ace_main, ace_g0.5, ace_g1, ace_g1.15, ace_g1.5, res
  )
aces_u$gamma <- c(0, 0.5, 1, 1.15, 1.5, gammas)
aces_u$type <- c(rep("exact", 5), rep("approx", length(gammas)))
aces_u <- aces_u |> arrange(desc(type), gamma)

# fitted P(leave | observed peer leave and other covariates)
p_obs <- p$p0
p_obs[, which(peer_leave == 1)] <- p$p1[, which(peer_leave == 1)]
eta_obs <- qlogis(p_obs)
# average effect of U per draw
delta_u <- \(g) rowMeans(plogis(eta_obs + g) - p_obs)
aces_u <- aces_u |>
  mutate(delta = vapply(gamma, \(g) mean(delta_u(g)), numeric(1)))

# benchmarks
load("parameter_summaries_wp_occ_fb.rda")
main <- sumr_beta_x |> filter(variable %in% paste0("industry", levels(d$industry)))
int <-  sumr_beta_x |> filter(variable %in% paste0("industry", levels(d$industry), ":time_c"))
log_odds_industry <- setNames(c(0, main$mean + mean(d$time_c) * int$mean), levels(d$industry))

# Education is smallest, Information and communication largest
round(log_odds_industry, 2) 

benchmarks <- tibble(
  label = c("Workplace (\u00B1 1 SD)", "Industry range"),
  gamma = c(
    2 * sumr_sigmas$mean[sumr_sigmas$variable == "sigma_u"], 
    diff(range(log_odds_industry))
  )
) |> 
  mutate(delta = vapply(gamma, \(g) mean(delta_u(g)), numeric(1)))


saveRDS(
  list(benchmark_values = benchmarks, aces = aces_u),
  file = "sensitivity_confounder_u_wp_occ_fb.rds"
)
