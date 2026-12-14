## Creation of the analysis data for first-time fathers and experienced fathers
# Main analysis uses workplace x occupation grouping
grouping <- "wp_occ"
# supplement case using only grouping by workplace
# grouping <- "wp"

n_cases <- \(d) data.table(
  births = nrow(d), 
  fathers = length(unique(d$father_id)),
  groups = if (!is.null(d$group_id)) length(unique(d$group_id)),
  workplaces = length(unique(d$workplace_id))
)

# coerser occupation classification
reclassify_occup <- function(x) {
  x[is.na(x)] <- "XXXXX"
  substr(as.character(x), 1, 1)
}

# function to compute variables related to peer and past leaves
# peer defined as previous father having a child in the same 
# workplace & occupation group as focal
# if there are duplicate birth dates, those fathers are excluded from focals
# and also father who would have one of these as a peer is excluded
peer_variables <- function(
    n_birth_date, father_id, birth_date, first_birth, leave, time, 
    education, occupation, log_emp, sexratio, job_start
) {
  
  n <- length(father_id)
  peer_id <- peer_first_birth <- peer_leave <- peer_timegap <- 
    peer_education <- peer_log_emp <- peer_sexratio <- rep(NA_integer_, n)
  peer_occupation <- occupation
  peer_occupation[] <- NA
  peer_birth_date <- as.Date(rep(NA, n))
  n_past_leaves <- n_past_fathers <- integer(n)
  peer_birth_overlap <- rep(NA, n)
  
  if (n > 1) {
    for (i in 2:n) { # from second father onwards
      current_father <- father_id[i]
      different_father <- father_id[1:(i - 1)] != current_father
      idx <- which(different_father)
      k <- length(idx)
      if (k > 0) {
        j <- idx[k]
        peer_father <- father_id[j]
        # peer is defined only if the order of births is unambiguous:
        # both focal birth_date and peer birth_date are unique within the group
        if (n_birth_date[i] == 1L && n_birth_date[j] == 1L) {
          peer_id[i] <- peer_father
          peer_birth_date[i] <- birth_date[j]
          peer_first_birth[i] <- first_birth[j]
          peer_leave[i] <- leave[j]
          peer_timegap[i] <- time[i] - time[j]
          peer_education[i] <- education[j]
          peer_occupation[i] <- occupation[j]
          peer_log_emp[i] <- log_emp[j]
          peer_sexratio[i] <- sexratio[j]
          peer_birth_overlap[i] <- job_start[i] <= birth_date[j]
        }
        # number of unique fathers who took leave and are not current or peer
        if (k > 1) {
          x <- father_id[idx]
          other_fathers <- !(x %in% c(current_father, peer_father))
          if (any(other_fathers)) {
            n_past_fathers[i] <- length(unique(x[other_fathers]))
            y <- leave[idx]
            tmp <- x[y & other_fathers]
            if (length(tmp) > 0) {
              n_past_leaves[i] <- length(unique(tmp))
            }
          }
        }
      }
    }
  }
  data.table(
    peer_id, peer_birth_date, peer_first_birth, peer_leave, peer_timegap, 
    peer_birth_overlap, peer_education, peer_occupation, 
    peer_log_emp, peer_sexratio, n_past_leaves, n_past_fathers
  )
}
# fathers in other occupation groups of the same workplace whose births
# were before the peer's birth (excluding the peer and the focal father)
other_occupation_variables <- function(
    father_id, birth_date, occupation, leave, peer_id, peer_birth_date) {
  n <- length(father_id)
  n_past_fathers_oo <- n_past_leaves_oo <- integer(n)
  for (i in seq_len(n)) {
    if (is.na(peer_birth_date[i])) next
    idx <- which(
      birth_date < peer_birth_date[i] & 
        occupation != occupation[i] &
        !(father_id %in% c(father_id[i], peer_id[i]))
    )
    if (length(idx) > 0) {
      n_past_fathers_oo[i] <- length(unique(father_id[idx]))
      n_past_leaves_oo[i] <- length(unique(father_id[idx][leave[idx] == 1]))
    }
  }
  list(n_past_leaves_oo, n_past_fathers_oo)
}
## Create data for peer effects models
library(data.table)
setwd("peer_effects_rev/occ")
#### Load data ####
d <- readRDS("../peer_effects_full_data_Nov26_fixed.rds")

# select only relevant variables
d <- d[, .(
  hid_e,
  workplaceID,
  industry = indust_letter,
  sector,
  n_emp = numEmp,
  log_emp = log(rollNumMean), # 3-year rolling mean before birth year
  sexratio = rollSR,          # same for sex ratio
  job_start = jobStart_fixed,
  birth_date = birDate,
  birth_year = vuosi,
  birth_month = birMon,
  first_birth = firstBir, # birth register
  first_birth2 = firstBir2, # parent-child linkage
  leave_start = start2,
  leave_length = leave, 
  prev_birth_date = as.Date(prev_child_dob_2),
  own_leave_lag = as.integer(prev_child_leave > 18),
  own_reform2007_lag = prev_child_reform2007,
  own_reform2010_lag = prev_child_reform2010,
  own_reform2013_lag = prev_child_reform2013,
  prev_birth_year = prev_child_yr,
  prev_birth_month = prev_child_month,
  occupation = occup, 
  region = mkunta, 
  age = ika, 
  education = highEdu2, 
  log_income = log(wage1), 
  partner_age = pAge, 
  partner_education = pEdu, 
  partner_log_income = log(pWage), 
  wp_prior_years = roll_wp_obs,  # years used for rolling means, 0=current (new workplace)
  spec_mat, # special maternity leave
  not_focal # mother did not take leave or took after the father
)
]

d[, occupation := factor(reclassify_occup(occupation), levels = c(0:9, "X"))]
d[, father_id := .GRP, by = hid_e]
d[, workplace_id := .GRP, by = workplaceID]
if (grouping == "wp_occ") {
  # birth sequence per occupation group within a workplace
  d[, group_id := .GRP, by = .(workplace_id, occupation)]
} else {
  # birth sequence per workplace
  d[, group_id := workplace_id]
}
setkey(d, workplace_id, group_id, birth_date)
# Data correction: 
# there should be no fathers with multiple records with same birth date
# as multiples are merged, there's two, remove the latter
dup <- duplicated(d, by = c("father_id", "birth_date"))
sum(dup)
d <- d[!dup]

#
# define the the start date of (potential) leave for defining reform eligibility
# which is based on the first payment of parental leave which is for mother
# in almost all cases. If not, those are dropped from focal fathers later as
# otherwise father's leave taking -> reform and not the other way around
d[, 
  `:=`(
    reform2013 = as.integer(leave_start >= as.Date("2013-01-01")),
    reform2010 = as.integer(leave_start >= as.Date("2010-01-01")),
    reform2007 = as.integer(leave_start >= as.Date("2007-01-01")),
    leave = as.integer(leave_length > 18),
    birth_year = factor(birth_year),
    birth_month = factor(as.integer(birth_month), levels = 1:12),
    time = as.integer(birth_date - as.Date("2007-02-01")) + 1L
  )
]

# if birth-register is missing a birth (has NA), child was born abroad,
# these are excluded later from focals
d[, born_abroad := is.na(first_birth)]
# defining first-time father
# using parent-child linkage (includes those born abroad or before 2005)
# Some missing values (~100), use birth register for those
table(d$first_birth, d$first_birth2, useNA = "ifany")
d[, first_birth := fcoalesce(first_birth2, first_birth)]
d[, first_birth2 := NULL]

# number of births with same birth date per group
d[, n_birth_date := .N, by = .(group_id, birth_date)]
mean(d$n_birth_date > 1) # 0.5% (wp_occ) / 0.1% (wp)
cnames <- c(
  "peer_id", 
  "peer_birth_date",
  "peer_first_birth",
  "peer_leave", 
  "peer_timegap", 
  "peer_birth_overlap", 
  "peer_education",
  "peer_occupation",
  "peer_log_emp", 
  "peer_sexratio",
  "n_past_leaves", 
  "n_past_fathers"
)
d[, 
  (cnames) := 
    peer_variables(
      n_birth_date, father_id, birth_date, first_birth, leave, time, 
      education, occupation, log_emp, sexratio, job_start
    ), 
  by = group_id
]


d[, no_history := n_past_fathers == 0]

# categorize past leaves
d[, past_leaves := cut(
  n_past_leaves, c(0:5, max(n_past_leaves)), 
  right = FALSE, include.lowest = TRUE,
  labels = c(0:4, "5+")
)
]
if (grouping == "wp_occ") {
  d[, c("n_past_leaves_oo", "n_past_fathers_oo") := 
      other_occupation_variables(
        father_id, birth_date, occupation, leave, peer_id, peer_birth_date
      ), by = workplace_id
  ]
  d[, no_history_oo := n_past_fathers_oo == 0]
  
  d[, past_leaves_oo := cut(
    n_past_leaves_oo, c(0:5, max(n_past_leaves_oo)), 
    right = FALSE, include.lowest = TRUE,
    labels = c(0:4, "5+")
  )
  ]
} else {
  d[, peer_relative_occ := factor(
    fcase(
      occupation == "X" | peer_occupation == "X", "unknown",
      occupation == peer_occupation, "same",
      default = "different"
    ), 
    levels = c("different", "same", "unknown")
  )
  ]
}

# additional variables

edulevels <- c("Basic", "Upper secondary", "Lower tertiary", "Higher tertiary")
d[, 
  `:=`(
    partner_higher_income = factor(
      partner_log_income > log_income, 
      levels = c(FALSE, TRUE), 
      labels = c("lower", "higher")
    ),
    peer_relative_edu = factor(
      fcase(
        education > peer_education, "lower",
        education == peer_education, "same",
        education < peer_education, "higher"
      ),
      levels = c("lower", "same", "higher")
    ),
    education = factor(
      education, levels = 1:4, labels = edulevels
    ),
    partner_education = factor(
      partner_education, levels = 1:4, labels = edulevels
    ),
    peer_education = factor(
      peer_education, levels = 1:4, labels = edulevels
    )
  )
]
# bin the timegap between peer and focal father
breaks_m <- c(seq(0, 120, by = 3), Inf)
labels_m <- c(
  paste0(head(breaks_m, -2), "-", breaks_m[-c(1, length(breaks_m))]),
  paste0(breaks_m[length(breaks_m) - 1], "+")
)
breaks_m <- 30.4375 * breaks_m
d[, timegap_months := cut(
  peer_timegap,
  include.lowest = TRUE,
  breaks = breaks_m,
  labels = labels_m
)
]
# reform period as a single factor
d[, reform := factor(
  reform2010 + reform2013, 
  levels = 0:2, 
  labels = c("Before 2010", "2010", "2013")
)]
d[, industry := factor(industry)]
d[, region := factor(region)]
d[, sector := factor(sector, labels = c("private", "public"))]
d[, wp_prior_years := factor(wp_prior_years, 
                             levels = 0:3, labels = c(0:2, "3+"))
]
# remove workplaces with unknown industry (3 workplaces)
d[, uniqueN(workplace_id), by = industry][order(V1)]
d <- d[, if (!any(industry == "X")) .SD, by = workplace_id]

# missing values regarding previous birth for the focal father
idx <- d[, first_birth == 0 & is.na(prev_birth_date) & !is.na(prev_birth_year)]
d[idx, prev_birth_date := as.Date(
  sprintf("%04d-%02d-01",
          as.integer(prev_birth_year),
          fcoalesce(as.integer(prev_birth_month), 1L)
  ))]
d[, 
  `:=`(
    # for those cases where parental leave information is missing, use birth date
    own_reform2013_lag = fcoalesce(
      own_reform2013_lag, 
      as.integer(prev_birth_date >= as.Date("2013-01-01"))
    ),
    own_reform2010_lag = fcoalesce(
      own_reform2010_lag, 
      as.integer(prev_birth_date >= as.Date("2010-01-01"))
    ),
    own_reform2007_lag = fcoalesce(
      own_reform2007_lag, 
      as.integer(prev_birth_date >= as.Date("2007-01-01"))
    ),
    # no leave data for 2003 reform, use birth date for all
    own_reform2003_lag = as.integer(prev_birth_date >= as.Date("2003-01-01")),
    own_timegap = as.integer(birth_date - prev_birth_date) + 1L
  )
]
d[first_birth == 0 & !is.na(prev_birth_date),
  own_reform_lag := factor(
    fcase(
      own_reform2013_lag == 1, "2013",
      own_reform2010_lag == 1, "2010",
      own_reform2007_lag == 1, "2007",
      own_reform2003_lag == 1, "2003",
      default = "Before 2003"
    ),
    levels = c("Before 2003", "2003", "2007", "2010", "2013")
  )
]

d[first_birth == 0,
  regime_change := as.integer(
    as.character(own_reform_lag) != fifelse(
      reform == "Before 2010", "2007", 
      as.character(reform)
    )
  )]
d[first_birth == 0 & is.na(own_leave_lag) & !is.na(prev_birth_date),
  own_leave_lag := fifelse(prev_birth_date >= as.Date("2005-05-01"), 2L, 3L)
]
d[, own_leave_lag := factor(
  own_leave_lag, levels = 0:3, labels = c("no", "yes", "unknown", "pre-2005")
)]

# total births:
n_cases(d)
# births    fathers workplaces 
# 507698     317177      73366  

saveRDS(d, file = paste0(grouping, "_data_before_focalization.rds"))

flow <- list()
log_step <- \(d, label) {
  flow[[length(flow) + 1L]] <<- cbind(step = label, n_cases(d))
  d
}

# Focal fathers as fathers who
#   birth date after Jan 2007 (birth_date > 2007-02-01)
#   eligible for 2007 reform (reform2007 = 1)
#   father lives in mainland Finland (region != 21)
#   child born in Finland (born_abroad = 0)
#   whose workplace had max 100 workers at the year of birth (n_emp <= 100)
#   mother did not have special maternity leave (spec_mat is NA)
#   mother took leave, and before father's potential leave (not_focal is NA)
#   not in small or unknown categories, and with known earnings
#   have at least one peer (peer_leave not NA), with known overlap
# The peer requirement comes after the population and data-quality restrictions 
# so that that row in the flow shows how many otherwise eligible births the 
# design excludes. Overlap is defined only when there is a peer,
# so its missingness is checked together with the peer requirement.

d <- log_step(d, "All births with a workplace with size <= 100 2005-2021")
d <- d[birth_date >= as.Date("2007-02-01")] |> log_step("Born 1 Feb 2007 or later")
d <- d[reform2007 == 1] |> log_step("Eligible for the 2007 reform")
d <- d[region != 21] |> log_step("Lives in mainland Finland")
d <- d[born_abroad == FALSE] |> log_step("Born in Finland")
d <- d[n_emp <= 100] |> log_step("Workplace at most 100 employees")
d <- d[is.na(spec_mat)] |> log_step("No special materinity leave")
d <- d[is.na(not_focal)] |> log_step("Mother took leave, before father")
d <- d[occupation != "0"] |> log_step("Not in occupation 0 (armed forces)")
d <- d[occupation != "X"] |> log_step("Not in occupation X (unknown)")
d <- d[!(industry %in% c("T", "U"))] |> log_step("Small industries T and U removed")
d <- d[!is.na(partner_higher_income)] |> log_step("Known earnings")
d <- d[!is.na(peer_leave) & !is.na(peer_birth_overlap)] |> 
  log_step("Has a peer, known overlap")
d <- d[first_birth == 1 | (first_birth == 0 & !is.na(own_timegap))] |> 
  log_step("Missing birth date of previous child")
d <- d[first_birth == 1 | (first_birth == 0 & own_timegap > peer_timegap)] |> 
  log_step("Own previous child before peer")
invisible(log_step(d[first_birth == 1], "First-time fathers"))
invisible(log_step(d[first_birth == 0], "Experienced fathers"))

rbindlist(lapply(flow, as.data.table))

#                                                    step births fathers groups workplaces
#  All births with a workplace with size <= 100 2005-2021 507698  317177 153509      73366
#                                Born 1 Feb 2007 or later 450154  288083 143472      71970
#                            Eligible for the 2007 reform 448133  286937 143119      71910
#                               Lives in mainland Finland 445764  285381 142296      71512
#                                         Born in Finland 445764  285381 142296      71512
#                         Workplace at most 100 employees 359136  234618 135914      70819
#                             No special materinity leave 357600  233812 135625      70767
#                        Mother took leave, before father 356360  233053 135395      70740
#                      Not in occupation 0 (armed forces) 355874  232695 135239      70713
#                           Not in occupation X (unknown) 348264  228714 129759      70470
#                        Small industries T and U removed 348229  228695 129732      70452
#                                          Known earnings 346068  227320 129247      70394
#                               Has a peer, known overlap 212762  153183  62874      46952
#                    Missing birth date of previous child 211432  152080  62636      46801
#                          Own previous child before peer 185025  144442  57733      44139
#                                      First-time fathers  86825   86825  43156      34681
#                                     Experienced fathers  98200   82361  38293      30736

# Workplace-only grouping:
#                                                    step births fathers groups workplaces
#  All births with a workplace with size <= 100 2005-2021 507698  317177  73366      73366
#                                Born 1 Feb 2007 or later 450154  288083  71970      71970
#                            Eligible for the 2007 reform 448133  286937  71910      71910
#                               Lives in mainland Finland 445764  285381  71512      71512
#                                         Born in Finland 445764  285381  71512      71512
#                         Workplace at most 100 employees 359136  234618  70819      70819
#                             No special materinity leave 357600  233812  70767      70767
#                        Mother took leave, before father 356360  233053  70740      70740
#                      Not in occupation 0 (armed forces) 355874  232695  70713      70713
#                           Not in occupation X (unknown) 348264  228714  70470      70470
#                        Small industries T and U removed 348229  228695  70452      70452
#                                          Known earnings 346068  227320  70394      70394
#                               Has a peer, known overlap 278545  192873  58136      58136
#                    Missing birth date of previous child 276814  191476  57974      57974
#                          Own previous child before peer 252264  185963  55150      55150
#                                      First-time fathers 112909  112909  43738      43738
#                                     Experienced fathers 139355  113042  39778      39778
d[, c(
  "spec_mat",
  "not_focal", 
  "job_start",
  "born_abroad", 
  "reform2007",
  "n_birth_date") := NULL
]

# create income decile variables for each year
# no income as own category (1.3% of fathers and 14.5% of partners)
# define deciles without these, zero income as own category
make_decile <- \(x) {
  pos <- is.finite(x)
  qs <- quantile(x[pos], seq(0, 1, by = 0.1))
  out <- as.integer(cut(x, qs, labels = FALSE, include.lowest = TRUE))
  out[!is.na(x) & !pos] <- 0L
  out
}
d[, 
  income_decile := make_decile(log_income),
  by = birth_year
]
d[, 
  partner_income_decile := make_decile(partner_log_income),
  by = birth_year
]
d[, income_decile := factor(income_decile, levels = 0:10)]
d[, partner_income_decile := factor(partner_income_decile, levels = 0:10)]
d[, log_income := NULL]
d[, partner_log_income := NULL]
# income: no-income indicator and linear rank of yearly deciles
d[, no_income := as.integer(income_decile == "0")]
d[, income_rank := as.integer(as.character(income_decile))] # 0 for no income

# create additional variables for modelling
d[, year_industry := interaction(birth_year, industry, drop = TRUE)]
d[, year_region := interaction(birth_year, region, drop = TRUE)]
d[, year_education := interaction(birth_year, education, drop = TRUE)]
d[, log_emp_c := (log_emp - log(20))] # relative to 20 employees, (~ mean size)
d[, peer_log_emp_c := (peer_log_emp - log(20))]
d[, sexratio_c := sexratio - 0.5]
d[, peer_sexratio_c := peer_sexratio - 0.5]
d[, time_c := (time - 2162) / 3652.5] # 2162 is 2013-01-01
d[, age_c := (age - 30)]
d[, partner_age_c := (partner_age - 30)]
setnames(d, old = c("birth_month", "birth_year"), new = c("month", "year"))
setdroplevels(d)
# check
d[, identical(seq_len(.N), order(workplace_id, group_id, birth_date))]
saveRDS(d, file = paste0(grouping, "_analysis_data_both_groups.rds"))

source("functions.R")

# First-time fathers
d_fb <- d[first_birth == 1]
d_fb[, workplace_id := .GRP, by = workplace_id]
d_fb[, group_id := .GRP, by = group_id]
d_fb[, father_id := .GRP, by = father_id]
setdroplevels(d_fb)
add_mundlak(d_fb)

d_fb[, c(
  "own_reform_lag",
  "own_reform2003_lag",
  "own_timegap", 
  "regime_change"
) := NULL
]

saveRDS(d_fb, file = paste0("data_", grouping, "_first_births.rds"))

# Experienced fathers:
# those births which are not first, and whose own previous child was born 
# before peer's child
d_exp <- d[first_birth == 0]
# add additional combined variable regarding own previous child
d_exp[ , own_prev := interaction(own_leave_lag, own_reform_lag, drop = TRUE, sep = ":")]
levels(d_exp$own_prev)[startsWith(levels(d_exp$own_prev), "unknown")] <- "unknown"
d_exp[, own_prev := relevel(own_prev, ref = "no:2013")]
d_exp[, own_leave_yes := as.integer(own_leave_lag == "yes")]
d_exp[, own_peer_gap24 := as.integer((own_timegap - peer_timegap) / 30.4375 < 24)]

d_exp[, workplace_id := .GRP, by = workplace_id]
d_exp[, group_id := .GRP, by = group_id]
d_exp[, father_id := .GRP, by = father_id]
setdroplevels(d_exp)
add_mundlak(d_exp)

saveRDS(d_exp, file = paste0("data_", grouping, "_experienced.rds"))

