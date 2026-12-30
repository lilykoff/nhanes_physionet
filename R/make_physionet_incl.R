library(tidyverse) 

# download covars from github
if (!file.exists(here::here("data", "covariates_accel_mortality_df.rds"))) {
  url = "https://github.com/lilykoff/nhanes_steps_mortality/raw/refs/heads/main/data/covariates_accel_mortality_df.rds"
  download.file(url, here::here("data", "covariates_accel_mortality_df.rds"))
}

if (!file.exists(here::here("data", "nhanes_PAXPREDM.csv.xz"))) {
  url = "https://physionet.org/files/minute-level-step-count-nhanes/1.0.3/csv/nhanes_1440_PAXPREDM.csv.xz?download"
  download.file(url, here::here("data", "nhanes_PAXPREDM.csv.xz"))
}

if (!file.exists(here::here("data", "nhanes_PAXMTSM.csv.xz"))) {
  url = "https://physionet.org/files/minute-level-step-count-nhanes/1.0.3/csv/nhanes_1440_PAXMTSM.csv.xz?download"
  download.file(url, here::here("data", "nhanes_PAXMTSM.csv.xz"))
}


if (!file.exists(here::here("data", "nhanes_flags.csv.xz"))) {
  url = "https://physionet.org/files/minute-level-step-count-nhanes/1.0.3/csv/nhanes_1440_PAXFLGSM.csv.xz?download"
  download.file(url, here::here("data", "nhanes_flags.csv.xz"))
}


paxpred = read_csv(here::here("data", "nhanes_PAXPREDM.csv.xz"))
paxmtsm = read_csv(here::here("data", "nhanes_PAXMTSM.csv.xz"))
flags = read_csv(here::here("data", "nhanes_flags.csv.xz"))

stopifnot(all.equal(paxpred$SEQN, paxmtsm$SEQN))
stopifnot(all.equal(paxpred$SEQN, flags$SEQN))
stopifnot(all.equal(paxpred$PAXDAYM, paxmtsm$PAXDAYM))
stopifnot(all.equal(paxpred$PAXDAYM, flags$PAXDAYM))


mims_mat = paxmtsm |> select(starts_with("min")) |> as.matrix()
flag_mat = flags |> select(starts_with("min")) |> as.matrix()

stopifnot(is.logical(flag_mat))


pred_mat = paxpred |> select(starts_with("min")) |> as.matrix()

# flag mat is TRUE for flags; remove flags from pred and MIMS mat 
mims_mat[flag_mat] <- NA
pred_mat[flag_mat] <- NA
# remove nonwear MIMS
mims_mat[pred_mat == 3] <- NA
# remove negative MIMS 
mims_mat[mims_mat < 0] <- NA

wake = rowSums(pred_mat == 1, na.rm = TRUE)
sleep = rowSums(pred_mat == 2, na.rm = TRUE)
nonwear = rowSums(pred_mat == 3, na.rm = TRUE)
unknown = rowSums(pred_mat == 4, na.rm = TRUE)
flagged = rowSums(flag_mat, na.rm = TRUE)
nonzero_mims = rowSums(mims_mat > 0, na.rm = TRUE)

final_df = 
  paxpred |> 
  select(SEQN, starts_with("PAX")) |> 
  bind_cols(wakewear_min = wake, sleepwear_min = sleep, nonwear_min = nonwear, unknown_min = unknown, 
            flagged_min = flagged, nonzeromims_min = nonzero_mims) |> 
  mutate(wear_min = wakewear_min + sleepwear_min + unknown_min)


final_df

write_csv(final_df, here::here("data", "nhanes_wear_summaries.csv"))


#### make covars

inclusion_df = 
  final_df |> 
  mutate(include_day = wear_min >= 1368 & nonzeromims_min >= 420 & wakewear_min >= 420)

inclusion_sub = 
  inclusion_df |> 
  group_by(SEQN) |> 
  summarize(n_valid_days = sum(include_day), .groups = "drop")

covars = read_rds(here::here("data", "covariates_accel_mortality_df.rds"))

covars_small = 
  covars |> 
  left_join(inclusion_sub |> 
              mutate(SEQN = as.character(SEQN)), by = join_by(SEQN)) |> 
  select(SEQN, data_release_cycle, 
                contains("_weight"), contains("masked"),
                has_accel,
                n_valid_days,
                six_month_time_period,
                gender,
         age_in_years_at_screening,
         age_in_months_at_screening_0_to_24_mos,
         race_hispanic_origin,
         education_level_adults_20,
         weight_kg,
         standing_height_cm,
         body_mass_index_kg_m_2,
         cat_alcohol,
         cat_smoke,
         annual_household_income,
         diabetes,
         mobilityproblem = bin_mobilityproblem,
         cancer,
         stroke,
         chf,
         chd,
         angina,
         heartattack,
         general_health_condition,
         days_physically_active_at_least_60_min,
         minutes_sedentary_activity,
         minutes_walk_bicycle_for_transportation,
         any_physical_activities_past_7_days,
         need_special_equipment_to_walk,
         cat_mort_eligibility = cat_eligibility,
         cat_cod,
         mortstat,
         permth_int,
         permth_exm) 


covars_small |> 
  glimpse()


write_csv(covars_small, here::here("data", "nhanes_covariates_physionet.csv"))
