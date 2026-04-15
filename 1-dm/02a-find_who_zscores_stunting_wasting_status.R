################################################################################
# @Description - This file calculates WHO child growth standard z-scores
#   (LAZ, WLZ, WAZ), categorizes stunting/wasting status, aggregates
#   measurements monthly and quarterly, and identifies missing/withdrawn IDs.
# @Inputs - 0-config.R (sources configuration, file paths, and helper functions)
#   - individual_data_filepath (.dta, individual-level data)
#   - visits_data_filepath (.dta, visit-level growth measurements)
# @Outputs - data/all_growth_measures_with_zscores.RDS (all raw measures with z-scores)
#   - data/all_monthly_growth_measures.RDS (monthly aggregated measures)
#   - data/all_quarterly_growth_measures.RDS (quarterly aggregated measures)
#   - data/routine_growth_measures_with_zscores.RDS (routine monthly measures)
#   - data/routine_quarterly_growth_measures.RDS (routine quarterly measures)
#   - data/missing_data_ids.RDS (IDs of withdrawn or missing-visit participants)
################################################################################
rm(list = ls())
source(here::here("0-config.R"))

# Save individual-level covariates ----
individual_df = read_dta(individual_data_filepath) %>% 
  as.data.frame() 

# Combine all growth measurements, estimate z-scores ----
# Load measurements at birth
birth_measures = individual_df %>% 
  mutate(visittype = -1, 
         date = dob,
         birthweight = birthweight / 1000) %>% 
  select(id, gender, visittype, date, weight = birthweight, length) %>% 
  distinct() %>% 
  mutate(age_in_weeks = 0, 
         age_in_months = 0,
         age_in_days = 0)

# Load measurements at visits
growth_measures = read_dta(visits_data_filepath) %>% 
  as.data.frame() %>% 
  mutate(age_in_days = as.numeric(date - dob),
         age_in_months = round(age_in_days / (365/12)),
          age_in_months = 
            case_when(age_in_months == 1 ~ age_in_months, 
                      age_in_months == lag(age_in_months) & lead(age_in_months) > age_in_months + 1 ~ age_in_months + 1,
                      age_in_months == lead(age_in_months) & lag(age_in_months) < age_in_months - 1 ~ age_in_months - 1, 
                      T ~ age_in_months)) %>% 
  select(id, gender, visittype, date, weight, length = height, 
         age_in_weeks = AGE, age_in_months, age_in_days)

# Combine all measurements
all_measures = birth_measures %>% 
  bind_rows(growth_measures)

# Calculate LAZ/WLZ for each measurement
laz_wlz_df = 
  anthro_zscores(sex = all_measures$gender,
                 age = all_measures$age_in_days,
                 weight = all_measures$weight,
                 lenhei = all_measures$length) %>%
  select(laz = zlen, wlz = zwfl, waz = zwei) 

n_extreme_laz = laz_wlz_df %>% filter(abs(laz) > 6) %>% nrow()
n_extreme_wlz = laz_wlz_df %>% filter(abs(wlz) > 6) %>% nrow()
n_extreme_waz = laz_wlz_df %>% filter(abs(waz) > 6) %>% nrow()

print(glue::glue("{n_extreme_laz} LAZ values with absolute value over 6"))
print(glue::glue("{n_extreme_wlz} WLZ values with absolute value over 6"))
print(glue::glue("{n_extreme_waz} WAZ values with absolute value over 6"))

# Remove any LAZ or WLZ values with absolute value above 6
laz_wlz_df = laz_wlz_df %>% 
  mutate(unreasonable_laz = abs(laz) > 6, 
         unreasonable_wlz = abs(wlz) > 6, , 
         across(c(laz, wlz, waz), 
                ~ifelse(abs(.x) > 6, NA, .x), 
                .names = "{.col}")) 

# Merge z-scores with measurements, estimate stunting/wasting status
all_measures_with_zscores_raw = all_measures %>% 
  bind_cols(laz_wlz_df) %>% 
  mutate(incalc_wlz = length < 45,
         wlz = if_else(length < 45, NA, wlz)) 

saveRDS(all_measures_with_zscores_raw, here::here("data", "all_growth_measures_with_zscores.RDS"))

all_measures_with_zscores = all_measures_with_zscores_raw %>% 
  arrange(id, age_in_days) %>% 
  categorize_stunting_status() %>% 
  categorize_wasting_status() 

# Clean data from all growth measurements ----
# Aggregate measurements by month
monthly_measures_with_zscores = all_measures_with_zscores %>%
  group_by(id, age_in_months) %>% 
  summarize(date = min(date), 
            weight = mean(weight, na.rm = T),
            length = mean(length, na.rm = T),
            laz = mean(laz, na.rm = T), 
            waz = mean(waz, na.rm = T),
            wlz = mean(wlz, na.rm = T),
            incalc_wlz = sum(incalc_wlz, na.rm = T) > 0,
            unreasonable_laz = sum(unreasonable_laz, na.rm = T) > 0,
            unreasonable_wlz = sum(unreasonable_wlz, na.rm = T) > 0,
            
            across(c(stunted, severely_stunted, wasted_last_60d, severely_wasted_last_60d,
                     first_stunted, at_risk_first_stunted,
                     first_stunted_reversal, at_risk_first_stunted_reversal,
                     stunted_relapse, at_risk_stunted_relapse,
                     first_severely_stunted, at_risk_first_severely_stunted,
                     first_severely_stunted_reversal, at_risk_first_severely_stunted_reversal,
                     severely_stunted_relapse, at_risk_severely_stunted_relapse,
                     wasted_onset, at_risk_wasted_onset,
                     wasted_recovery_onset, at_risk_wasted_recovery_onset,
                     severely_wasted_onset, at_risk_severely_wasted_onset, 
                     severely_wasted_recovery_onset, at_risk_severely_wasted_recovery_onset),
                   ~sum(.x, na.rm = TRUE) > 0)) %>% 
  arrange(id, age_in_months) %>% 
  group_by(id) %>% 
  mutate(
    meas_month = format(date, "%b %Y")
  )

saveRDS(monthly_measures_with_zscores, here::here("data", "all_monthly_growth_measures.RDS"))

quarterly_aggregated_measurements = monthly_measures_with_zscores %>% 
  mutate(age_groups = case_when(age_in_months == 0 ~ "Birth", 
                                age_in_months <= 3 ~ "1-3 months", 
                                age_in_months <= 6 ~ "4-6 months", 
                                age_in_months <= 9 ~ "7-9 months", 
                                T ~ "10-12 months"), 
         age_groups = factor(age_groups, levels = c("Birth", "1-3 months", "4-6 months", "7-9 months", "10-12 months"))) %>% 
  group_by(id, age_groups)  %>% 
  summarize(date = min(date), 
            weight = mean(weight, na.rm = T),
            length = mean(length, na.rm = T),
            laz = mean(laz, na.rm = T),
            waz = mean(waz, na.rm = T),
            wlz = mean(wlz, na.rm = T),
            incalc_wlz = sum(incalc_wlz, na.rm = T) > 0,
            unreasonable_laz = sum(unreasonable_laz, na.rm = T) > 0,
            unreasonable_wlz = sum(unreasonable_wlz, na.rm = T) > 0,
            
            across(c(stunted, severely_stunted,wasted_last_60d, severely_wasted_last_60d,
                     first_stunted, at_risk_first_stunted,
                     first_stunted_reversal, at_risk_first_stunted_reversal,
                     stunted_relapse, at_risk_stunted_relapse,
                     first_severely_stunted, at_risk_first_severely_stunted,
                     first_severely_stunted_reversal, at_risk_first_severely_stunted_reversal,
                     severely_stunted_relapse, at_risk_severely_stunted_relapse,
                     wasted_onset, at_risk_wasted_onset,
                     wasted_recovery_onset, at_risk_wasted_recovery_onset,
                     severely_wasted_onset, at_risk_severely_wasted_onset, 
                     severely_wasted_recovery_onset, at_risk_severely_wasted_recovery_onset),
                   ~sum(.x, na.rm = TRUE) > 0)) 


saveRDS(quarterly_aggregated_measurements, here::here("data", "all_quarterly_growth_measures.RDS"))

# Clean data from only routine measurements ----
# Aggregate measurements by month, only keeping routine 
routine_measures_with_zscores = all_measures_with_zscores_raw %>%
  filter(visittype != 2) %>% 
  group_by(id, age_in_months) %>% 
  summarize(n_meas = n(), 
            date = min(date), 
            weight = mean(weight, na.rm = T),
            length = mean(length, na.rm = T),
            laz = mean(laz, na.rm = T), 
            waz = mean(waz, na.rm = T),
            wlz = mean(wlz, na.rm = T), 
            incalc_wlz = sum(incalc_wlz, na.rm = T) > 0, 
            unreasonable_laz = sum(unreasonable_laz, na.rm = T) > 0,
            unreasonable_wlz = sum(unreasonable_wlz, na.rm = T) > 0,
            
            length = mean(length, na.rm = T)) %>%
  arrange(id, age_in_months) %>% 
  categorize_stunting_status() %>% 
  categorize_wasting_status() %>% 
  select(-n_meas) %>% 
  arrange(id, age_in_months) %>% 
  group_by(id) %>% 
  mutate(
    meas_month = format(date, "%b %Y")
  )

saveRDS(routine_measures_with_zscores, here::here("data", "routine_growth_measures_with_zscores.RDS"))

quarterly_routine_aggregated_measurements = routine_measures_with_zscores %>% 
  mutate(age_groups = case_when(age_in_months == 0 ~ "Birth", 
                                age_in_months <= 3 ~ "1-3 months", 
                                age_in_months <= 6 ~ "4-6 months", 
                                age_in_months <= 9 ~ "7-9 months", 
                                T ~ "10-12 months"), 
         age_groups = factor(age_groups, levels = c("Birth", "1-3 months", "4-6 months", "7-9 months", "10-12 months"))) %>% 
  group_by(id, age_groups) %>% 
  summarize(date = min(date), 
            weight = mean(weight, na.rm = T),
            length = mean(length, na.rm = T),
            laz = mean(laz, na.rm = T), 
            waz = mean(waz, na.rm = T),
            wlz = mean(wlz, na.rm = T),
            incalc_wlz = sum(incalc_wlz, na.rm = T) > 0,
            unreasonable_laz = sum(unreasonable_laz, na.rm = T) > 0,
            unreasonable_wlz = sum(unreasonable_wlz, na.rm = T) > 0,
            
            across(c(stunted, severely_stunted, wasted_last_60d, severely_wasted_last_60d,
                     first_stunted, at_risk_first_stunted,
                     first_stunted_reversal, at_risk_first_stunted_reversal,
                     stunted_relapse, at_risk_stunted_relapse,
                     first_severely_stunted, at_risk_first_severely_stunted,
                     first_severely_stunted_reversal, at_risk_first_severely_stunted_reversal,
                     severely_stunted_relapse, at_risk_severely_stunted_relapse,
                     wasted_onset, at_risk_wasted_onset,
                     wasted_recovery_onset, at_risk_wasted_recovery_onset,
                     severely_wasted_onset, at_risk_severely_wasted_onset, 
                     severely_wasted_recovery_onset, at_risk_severely_wasted_recovery_onset),
                   ~sum(.x, na.rm = TRUE) > 0)) 

saveRDS(quarterly_routine_aggregated_measurements, here::here("data", "routine_quarterly_growth_measures.RDS"))


# Get IDs of participants who dropped-out or are missing measurements ----
# Filter out children who completed study
withdrew_ids = individual_df %>% 
  filter(withdrawalreason != 9) %>% 
  select(id) 

# Get IDs of kids missing a routine visit month
ids = all_measures_with_zscores_raw %>% pull(id) %>% unique()

id_month_measurements = all_measures_with_zscores_raw %>%
  filter(visittype != 2, visittype != -1) %>% 
  group_by(id, age_in_months) %>% 
  summarize(n_meas = n())

missing_vals_ids = 
  expand.grid(id = ids, 
              age_in_months = 1:12) %>%
  left_join(id_month_measurements, by = c("id", "age_in_months")) %>% 
  mutate(n_meas = if_else(is.na(n_meas), 0, n_meas)) %>% 
  group_by(id) %>% 
  arrange(age_in_months) %>% 
  mutate(missing = case_when(n_meas > 0 ~ F, 
                             lag(n_meas) >= 2 | lead(n_meas) >= 2  ~ F, 
                             T ~ T)) %>% 
  filter(missing) %>% 
  select(id) %>% 
  distinct()

missing_vals_ids_not_withdrawn = missing_vals_ids %>% anti_join(withdrew_ids, by = 'id')

# Print number of withdrawals and missing values
print(glue::glue("# withdrawn = {nrow(withdrew_ids)}"))
print(glue::glue("# missing routine visits = {nrow(missing_vals_ids_not_withdrawn)}"))

# Combine IDs of withdrawals and missing values, save results
missing_data_ids = 
  bind_rows(missing_vals_ids_not_withdrawn %>% mutate(missing_reason = "missing routine visit"),
            withdrew_ids  %>% mutate(missing_reason = "withdrawn from study"))

saveRDS(missing_data_ids, here::here("data", "missing_data_ids.RDS"))

