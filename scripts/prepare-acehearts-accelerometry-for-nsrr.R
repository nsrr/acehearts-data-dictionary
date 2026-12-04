ver <- "0.1.0.pre"

library(readr)
library(dplyr)

out_dir <- file.path("/Volumes/BWH-SLEEPEPI-NSRR-STAGING/20261117-schmickl-acehearts/nsrr-prep/_releases", ver)

data <- read_csv("/Volumes/BWH-SLEEPEPI-NSRR-STAGING/20261117-schmickl-acehearts/nsrr-prep/source/01_dataset/acehearts-dataset-0.1.0.csv",
                 na = c("", "NA"), show_col_types = FALSE)

data <- data %>%
  rename_with(tolower) %>%
  mutate(visit = 0) %>%
  relocate(record_id, visit)

write_csv(data,
          file.path(out_dir, paste0("acehearts-dataset-", ver, ".csv")),
          na = "")

######################################harmonized dataset##########################
#   BMI : in-office BMI at screening (bmi_d1)
#   BP  : mean of evening + morning office BP at n1 and n2 (up to 4 readings)
#   PSG : mean of the n1 and n2 PSG values (either night alone if one is missing)

# mean of the available values in each row; NA if none are available
avg_available <- function(...) {
  m <- rowMeans(cbind(...), na.rm = TRUE)
  m[is.nan(m)] <- NA
  m
}

harmonized_data <- data[, c("record_id", "visit", "age", "sex", "race", "hispanic", "smoking", "bmi_d1",
                            "avg_sbp_pm_n1", "avg_sbp_am_n1", "avg_sbp_pm_n2", "avg_sbp_am_n2",
                            "avg_dbp_pm_n1", "avg_dbp_am_n1", "avg_dbp_pm_n2", "avg_dbp_am_n2",
                            "ahi_n1", "ahi_n2", "ahi4_n1", "ahi4_n2",
                            "spo2mean_n1", "spo2mean_n2", "spo2nadir_n1", "spo2nadir_n2",
                            "odi3_n1", "odi3_n2", "odi4_n1", "odi4_n2", "t90_n1", "t90_n2",
                            "tst_n1", "tst_n2", "waso_n1", "waso_n2",
                            "fn1_n1", "fn1_n2", "fn2_n1", "fn2_n2", "fn3_n1", "fn3_n2",
                            "frem_n1", "frem_n2", "ari_n1", "ari_n2",
                            "eventdurationmean4_n1", "eventdurationmean4_n2")] %>%
  mutate(nsrrid = record_id,
                nsrr_age = age,
                # TODO: replace the placeholder codes with the sex domain values
                nsrr_sex = case_when(
                  sex == "Male" ~ "male",
                  sex == "Female" ~ "female",
                  TRUE ~ "not reported"
                ),
                nsrr_race = case_when(
                  race == "White" ~ "white",
                  race == "Black or African American" ~ "black or african american",
                  race == "Asian" ~ "asian",
                  race == "More Than One Race" ~ "multiple",
                  TRUE ~ "not reported"
                ),
                nsrr_ethnicity = case_when(
                  hispanic == 1 ~ "hispanic or latino",
                  hispanic == 0 ~ "not hispanic or latino",
                  TRUE ~ "not reported"
                ),
                nsrr_ever_smoker = case_when(
                  smoking %in% c("Former", "Current") ~ "yes",
                  smoking == "Never" ~ "no",
                  TRUE ~ "not reported"
                ),
                nsrr_current_smoker = case_when(
                  smoking == "Current" ~ "yes",
                  smoking %in% c("Former", "Never") ~ "no",
                  TRUE ~ "not reported"
                ),
                nsrr_bmi = bmi_d1,
                nsrr_bp_systolic = avg_available(avg_sbp_pm_n1, avg_sbp_am_n1, avg_sbp_pm_n2, avg_sbp_am_n2),
                nsrr_bp_diastolic = avg_available(avg_dbp_pm_n1, avg_dbp_am_n1, avg_dbp_pm_n2, avg_dbp_am_n2),
                nsrr_ahi_hp3r_aasm15 = avg_available(ahi_n1, ahi_n2),     # >=30% flow, >=3% desat or arousal
                nsrr_ahi_hp4u_aasm15 = avg_available(ahi4_n1, ahi4_n2),   # >=30% flow, >=4% desat
                nsrr_avglvlsa = avg_available(spo2mean_n1, spo2mean_n2),
                nsrr_minlvlsa = avg_available(spo2nadir_n1, spo2nadir_n2),
                nsrr_odi_dsge3 = avg_available(odi3_n1, odi3_n2),
                nsrr_odi_dsge4 = avg_available(odi4_n1, odi4_n2),
                nsrr_pctdursp_salt90 = avg_available(t90_n1, t90_n2),
                nsrr_tst_f1 = avg_available(tst_n1, tst_n2),
                nsrr_waso_f1 = avg_available(waso_n1, waso_n2),
                nsrr_pctdursp_s1 = avg_available(fn1_n1, fn1_n2) * 100,   # source is a fraction (0-1)
                nsrr_pctdursp_s2 = avg_available(fn2_n1, fn2_n2) * 100,
                nsrr_pctdursp_s3 = avg_available(fn3_n1, fn3_n2) * 100,
                nsrr_pctdursp_sr = avg_available(frem_n1, frem_n2) * 100,
                nsrr_phrnumar_f1 = avg_available(ari_n1, ari_n2),
                nsrr_avgdurah_hp4u = avg_available(eventdurationmean4_n1, eventdurationmean4_n2)
  ) %>%
  select(nsrrid, visit, nsrr_age, nsrr_race, nsrr_sex, nsrr_ethnicity,
                nsrr_ever_smoker, nsrr_current_smoker, nsrr_bmi,
                nsrr_bp_systolic, nsrr_bp_diastolic,
                nsrr_ahi_hp3r_aasm15, nsrr_ahi_hp4u_aasm15,
                nsrr_avglvlsa, nsrr_minlvlsa, nsrr_odi_dsge3, nsrr_odi_dsge4,
                nsrr_pctdursp_salt90, nsrr_tst_f1, nsrr_waso_f1,
                nsrr_pctdursp_s1, nsrr_pctdursp_s2, nsrr_pctdursp_s3, nsrr_pctdursp_sr,
                nsrr_phrnumar_f1, nsrr_avgdurah_hp4u)

write_csv(harmonized_data,
          file.path(out_dir, paste0("acehearts-harmonized-dataset-", ver, ".csv")),
          na = "")