library(rstan)
library(dplyr)
library(posterior)
setwd("peer_effects_rev/occ")

source("functions.R")


# case <- "fb" # first births
# case <- "exp" # experienced
# case <- "gap"
# case <- "2010"
# case <- "wp_only"
if (case == "fb") {
  d <- readRDS("data_wp_occ_first_births.rds")
  fit <- readRDS("fit_wp_occ_fb.rds")
  load("inits_and_standata_for_wp_occ_fb.rda")
  stopifnot(standata$Z == create_XZ(d)$Z)
  stopifnot(standata$X == create_XZ(d)$X)
  Z1 <- create_XZ(d |> dplyr::mutate(peer_leave = 1))$Z
} 
if (case == "exp") {
  d <- readRDS("data_wp_occ_experienced.rds")
  fit <- readRDS("fit_wp_occ_exp.rds")
  load("inits_and_standata_for_wp_occ_exp.rda")
  stopifnot(standata$Z == create_XZ(d, experienced = TRUE)$Z)
  stopifnot(standata$X == create_XZ(d, experienced = TRUE)$X)
  Z1 <- create_XZ(d |> dplyr::mutate(peer_leave = 1), experienced = TRUE)$Z
}
if (case == "gap") {
  d <- readRDS("data_wp_occ_first_births.rds") |>
    filter(peer_timegap > (30.4375 * 8))
  fit <- readRDS("fit_wp_occ_fb_gap_restriction.rds")
  load("inits_and_standata_for_wp_occ_fb_gap.rda")
  stopifnot(standata$Z == create_XZ(d)$Z)
  stopifnot(standata$X == create_XZ(d)$X)
  Z1 <- create_XZ(d |> dplyr::mutate(peer_leave = 1))$Z
}
if (case == "2010") {
  d <- readRDS("data_wp_occ_first_births.rds") |>
    filter(birth_date >= as.Date("2010-01-01") & reform2010 == 1) |>
    mutate(time = time - min(time) + 1) |>
    droplevels()
  fit <- readRDS("fit_wp_occ_fb_2010.rds")
  load("inits_and_standata_for_wp_occ_fb_2010.rda")
  stopifnot(standata$Z == create_XZ(d, from_2010 = TRUE)$Z)
  stopifnot(standata$X == create_XZ(d, from_2010 = TRUE)$X)
  Z1 <- create_XZ(d |> dplyr::mutate(peer_leave = 1), from_2010 = TRUE)$Z
}
if (case == "wp_only") {
  d <- readRDS("data_wp_first_births.rds")
  fit <- readRDS("fit_wp_fb.rds")
  load("inits_and_standata_for_wp_fb.rda")
  stopifnot(standata$Z == create_XZ(d, wp_only = TRUE)$Z)
  stopifnot(standata$X == create_XZ(d, wp_only = TRUE)$X)
  Z1 <- create_XZ(d |> dplyr::mutate(peer_leave = 1), wp_only = TRUE)$Z
}
rm(inits)

rm(d);gc()
samples <- lapply(
  as_draws_rvars(as.matrix(fit, pars = c(
    "alpha", "u", "mu", "beta_month", 
    "beta_year_industry", "beta_year_region",
    "beta", "beta_peer", "kappa", 
    "b_past_edu", "b_past_emp", "b_past_time", "mo_past"
  ))), draws_of
)
rm(fit);gc()
p <- posterior_probs(samples, standata, Z1)
rm(samples)
if (case != "wp_only") {
  qs2::qs_save(p, file = paste0("posterior_probs_wp_occ_", case, ".qs2"), nthreads = 1)
} else {
  qs2::qs_save(p, file = "posterior_probs_wp_fb.qs2", nthreads = 1)  
}
gc()


