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
# mean of the available values in each row; NA if none are available
avg_available <- function(...) {
  m <- rowMeans(cbind(...), na.rm = TRUE)
  m[is.nan(m)] <- NA
  m
}

# night-specific variables: each has an _n1 and _n2 version
night_vars <- c("avg_sbp_pm", "avg_sbp_am", "avg_dbp_pm", "avg_dbp_am",
                "ahi", "ahi4", "spo2mean", "spo2nadir", "odi3", "odi4", "t90",
                "tst", "waso", "fn1", "fn2", "fn3", "frem", "ari", "eventdurationmean4")

# visit 1 = screening: participant-level and Day 1 values
harmonized_screening <- data[, c("record_id", "age", "sex", "race", "hispanic", "smoking", "bmi_d1")] %>%
  mutate(nsrrid = record_id,
         visit = 1L,
         nsrr_age = age,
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
         nsrr_bmi = bmi_d1
  )

# visit 2 = PSG night 1 (_n1), visit 3 = PSG night 2 (_n2)
harmonized_nights <- data[, c("record_id", paste0(rep(night_vars, each = 2), c("_n1", "_n2")))] %>%
  tidyr::pivot_longer(cols = dplyr::matches("_n[12]$"),
                      names_to = c(".value", "night"),
                      names_pattern = "^(.*)_n([12])$") %>%
  mutate(nsrrid = record_id,
         visit = as.integer(night) + 1L,                              # night 1 -> 2, night 2 -> 3
         nsrr_bp_systolic = avg_available(avg_sbp_pm, avg_sbp_am),    # evening before + morning after that night
         nsrr_bp_diastolic = avg_available(avg_dbp_pm, avg_dbp_am),
         nsrr_ahi_hp3r_aasm15 = ahi,                                  # >=30% flow, >=3% desat or arousal
         nsrr_ahi_hp4u_aasm15 = ahi4,                                 # >=30% flow, >=4% desat
         nsrr_avglvlsa = spo2mean,
         nsrr_minlvlsa = spo2nadir,
         nsrr_odi_dsge3 = odi3,
         nsrr_odi_dsge4 = odi4,
         nsrr_pctdursp_salt90 = t90,
         nsrr_tst_f1 = tst,
         nsrr_waso_f1 = waso,
         nsrr_pctdursp_s1 = fn1 * 100,                                # source is a fraction (0-1)
         nsrr_pctdursp_s2 = fn2 * 100,
         nsrr_pctdursp_s3 = fn3 * 100,
         nsrr_pctdursp_sr = frem * 100,
         nsrr_phrnumar_f1 = ari,
         nsrr_avgdurah_hp4u = eventdurationmean4
  )

harmonized_data <- bind_rows(harmonized_screening, harmonized_nights) %>%
  arrange(nsrrid, visit) %>%
  select(nsrrid, visit, nsrr_age, nsrr_race, nsrr_sex, nsrr_ethnicity,
         nsrr_ever_smoker, nsrr_current_smoker, nsrr_bmi,
         nsrr_bp_systolic, nsrr_bp_diastolic,
         nsrr_ahi_hp3r_aasm15, nsrr_ahi_hp4u_aasm15,
         nsrr_avglvlsa, nsrr_minlvlsa, nsrr_odi_dsge3, nsrr_odi_dsge4,
         nsrr_pctdursp_salt90, nsrr_tst_f1, nsrr_waso_f1,
         nsrr_pctdursp_s1, nsrr_pctdursp_s2, nsrr_pctdursp_s3, nsrr_pctdursp_sr,
         nsrr_phrnumar_f1, nsrr_avgdurah_hp4u) %>%
  # round all numeric values to 1 decimal
  mutate(across(where(is.numeric) & !c(nsrrid, visit), ~ round(.x, 1))) %>%
  # drop rows with no values other than the keys (e.g., a missed PSG night)
  filter(if_any(-c(nsrrid, visit), ~ !is.na(.x) & trimws(as.character(.x)) != ""))

write_csv(harmonized_data,
          file.path(out_dir, paste0("acehearts-harmonized-dataset-", ver, ".csv")),
          na = "")