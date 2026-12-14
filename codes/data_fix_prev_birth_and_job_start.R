#Peers effects experienced fathers addition

library(data.table)

brtemp <- readRDS("temp_birthreg.rds")
setDT(brtemp)
birthReg <- readRDS("birthRegPL_hca_Aug26.rds")
setDT(birthReg)

birthReg <- birthReg[order(birth_date)]
brtemp[, birDate := as.Date(paste0(birYear, "-", birMon, "-", birDay), format = "%Y-%m-%d")]
brtemp <- brtemp[order(birDate)]
birthReg[brtemp, on = .(hid_e_lapsi), birth_order_f := i.birth_order_f]
#USE TO FIX ALL DATA BIRTH_ORDER_F

#father birth order
birthReg[, birth_order_f2 := (birth_order_f + 1)]
brtemp[, birth_order_f2 := (birth_order_f + 1)]

#leave categorisation, simple
birthReg[leave_f == 0, leaveCat := "a.none"]
birthReg[leave_f <= 18 & leave_f != 0, leaveCat := "b.leave"]
birthReg[leave_f > 18, leaveCat := "c.quota+"]

#reform eligibility
birthReg[, `:=` 
         (reform2013 = as.integer(leave_start >= as.Date("2013-01-01")),
           reform2010 = as.integer(leave_start >= as.Date("2010-01-01")),
           reform2007 = as.integer(leave_start >= as.Date("2007-01-01")))]


# Merge to this
df <- readRDS("reform2006_longformat_Nov26.rds")
setDT(df)


birthReg[, `:=` 
         (prev_child_reform2013 = shift(reform2013, 1),
           prev_child_reform2010 = shift(reform2010, 1),
           prev_child_reform2007 = shift(reform2007, 1),
           prev_child_dob = shift(birth_date, 1),
           prev_child_leave = shift(leave_f, 1),
           prev_child_leavecat = shift(leaveCat, 1),
           prev_aiti = shift(hid_e_aiti, 1)), by = .(hid_e_isi)]

birthReg[prev_aiti != hid_e_aiti & is.na(prev_aiti) == FALSE, otheraiti1 := 1]

#merging across date of birth, leave, leave cat, reform eligibility for previous child; only applicable if focal is not first birth
df[birthReg, on = .(hid_e = hid_e_isi, birDate = birth_date), 
   c("prev_child_dob", "prev_child_leave", "prev_child_leavecat",
     "prev_child_reform2013", "prev_child_reform2010", "prev_child_reform2007", "otheraiti_1") := 
     .(i.prev_child_dob, i.prev_child_leave, i.prev_child_leavecat,
       i.prev_child_reform2013, i.prev_child_reform2010, i.prev_child_reform2007, i.otheraiti1)]


#if missing from birthReg, use: 
brtemp <- brtemp[,.SD[1], by = .(birDate, hid_e_isi)]
brtemp[, birDate2 := shift(birDate, 1), by = .(hid_e_isi)]
brtemp[, aiti2 := shift(hid_e_aiti, 1), by = .(hid_e_isi)]
brtemp[aiti2 != hid_e_aiti & is.na(aiti2) == FALSE, otheraiti2 := 1]

df[brtemp, on = .(birDate = birDate, hid_e = hid_e_isi), c("numBirth", "prev_child_dob_2", "otheraiti_2") := .(i.birth_order_f, i.birDate2, i.otheraiti2)]

#if still missing:
kidtemp <- readRDS("temp_kidlink.rds")
setDT(kidtemp)

kidtemp <- kidtemp[order(hid_e_f, syntyv, syntkk)]
kidtemp <- kidtemp[, .SD[1], by = .(hid_e_f, syntyv, syntkk)]
kidtemp[, prev_child_year := shift(syntyv, 1), by = .(hid_e_f)]
kidtemp[, prev_child_month := shift(syntkk, 1), by = .(hid_e_f)]
kidtemp[, prev_aiti := shift(hid_e_m, 1), by = .(hid_e_f)]
kidtemp[prev_aiti != hid_e_m & is.na(prev_aiti) == FALSE, otheraiti_3 := 1]

df[kidtemp, on = .(hid_e = hid_e_f, vuosi = syntyv),
   c("prev_child_yr", "prev_child_month", "otheraiti_3") := .(i.prev_child_year, i.prev_child_month, i.otheraiti_3)]

#checking leave?
df[firstBir2 == 0 & is.na(prev_child_dob_2) == FALSE & is.na(prev_child_leave) == TRUE, .N, by = .(year(prev_child_dob_2))]



#### Fix job start ####
rm(kidtemp, birthReg, brtemp)
gc()

library(haven)
source("folk_load.R")

# read employment
employment <- folk_load(
  "D:/ready-made/CONTINUOUS/FOLK_TKT_C", "FOLK_TKT", 
  2005, 2021, cols = c("hid_e", "vuosi", "alkupvm1", "alkupvm2", "ykstun_s", "yrtun_s", "ykstun2_s", "yrtun2_s"))

# df is the Nov26 data after fixing the birth dates for second births
# df <- readRDS("full_data_27_11_2026.rds")

emp <- employment[hid_e %in% unique(df$hid_e)]
rm(employment)

# check:
chk <- emp[unique(df[, .(hid_e, vuosi, workplaceID, jobStart2)]),
           on = .(hid_e, vuosi)]
chk[, wp1 := fifelse(is.na(ykstun_s), yrtun_s, ykstun_s)]
chk[, wp2 := fifelse(is.na(ykstun2_s), yrtun2_s, ykstun2_s)]
chk[, .(n = .N, 
        match_wp1 = mean(wp1 == workplaceID, na.rm = TRUE),
        match_wp2 = mean(wp2 == workplaceID, na.rm = TRUE),
        match_start = mean(alkupvm1 == jobStart2, na.rm = TRUE)
),
keyby = vuosi]

emp[, wp := fifelse(is.na(ykstun_s), yrtun_s, ykstun_s)]
setorder(emp, hid_e, vuosi)
emp[, new_spell := fcoalesce(vuosi != shift(vuosi) + 1L | wp != shift(wp), TRUE), by = hid_e]
emp[, spell := cumsum(new_spell), by = hid_e]
emp[, spell_start := as.IDate(cummin(as.integer(alkupvm1))), by = .(hid_e, spell)]

emp[, .(
  n = .N,
  same_wp_prev_year = mean(!new_spell),
  changed = mean(spell_start < alkupvm1, na.rm = TRUE)
),
keyby = vuosi
]

df[emp, on = .(hid_e, vuosi, workplaceID = wp), spell_start := as.Date(i.spell_start)]
df[, jobStart_fixed := fifelse(!is.na(spell_start), spell_start, jobStart2)]

# check
df[!is.na(jobStart_fixed),
  .(n_fixed = sum(jobStart_fixed < jobStart2, na.rm = TRUE),
    n_error = sum(jobStart_fixed > jobStart2, na.rm = TRUE),
    share_jan1_before = mean(jobStart2 == as.Date(paste0(vuosi, "-01-01")), na.rm =TRUE),
    share_jan1_after = mean(jobStart_fixed == as.Date(paste0(vuosi, "-01-01")))),
  keyby = vuosi]

left <- df[vuosi %in% 2019:2020 & jobStart_fixed == as.Date(paste0(vuosi, "-01-01")),
          .(hid_e, vuosi, workplaceID)]
prev <- emp[, .(hid_e, vuosi = vuosi + 1L, wp_prev = wp, enterprise_prev = yrtun_s)]
left <- prev[left, on = .(hid_e, vuosi)]
emp_now <- emp[, .(hid_e, vuosi, enterprise_now = yrtun_s)]
left <- emp_now[left, on = .(hid_e, vuosi)]
left[, .(n = .N,
         no_prev_record = sum(is.na(wp_prev)),
         same_enterprise_other_wp = sum(!is.na(wp_prev) & enterprise_prev == enterprise_now)),
     keyby = vuosi]

rm(chk)
rm(emp)
rm(emp_now)
rm(left)
rm(prev)
saveRDS(df, file = "peer_effects_full_data_Nov26_fixed.rds")
