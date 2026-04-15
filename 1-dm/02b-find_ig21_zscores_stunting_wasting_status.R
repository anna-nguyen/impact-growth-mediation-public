################################################################################
# @Description - This file calculates INTERGROWTH-21st z-scores (LAZ, WLZ)
#   using gestational age-adjusted postnatal age, categorizes stunting/wasting
#   status, and aggregates routine measurements monthly and quarterly.
# @Inputs - 0-config.R (sources configuration, file paths, and helper functions)
#   - individual_data_filepath (.dta, individual-level data with gestational age)
#   - visits_data_filepath (.dta, visit-level growth measurements)
# @Outputs - data/ig_routine_growth_measures_with_zscores.RDS (IG-21st routine monthly)
#   - data/ig_routine_quarterly_growth_measures.RDS (IG-21st routine quarterly)
################################################################################
rm(list = ls())
source(here::here("0-config.R"))

# Save individual-level covariates ----
individual_df = read_dta(individual_data_filepath) %>% 
  as.data.frame() 

gest_age = individual_df %>% select(id, GAcomputed)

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
         age_in_days = 0,
         sex = if_else(gender == 1, "M", "F"))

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
         age_in_weeks = AGE, age_in_months, age_in_days) %>% 
  mutate(sex = if_else(gender == 1, "M", "F"))

# Combine all measurements
all_measures = birth_measures %>% 
  bind_rows(growth_measures) %>% 
  left_join(gest_age, by = "id") %>% 
  mutate(ga_age_in_weeks = age_in_weeks + GAcomputed) %>% 
  filter(ga_age_in_weeks <= 64)

# Calculate LAZ/WLZ for each measurement

all_ig_wlz_df =
  data.frame(wlz =
               sapply(1:nrow(all_measures),
                      function(i)
                        value2zscore(y = all_measures$weight[i],
                                     x = all_measures$length[i],
                                     sex = all_measures$sex[i],
                                     family = "ig_png", acronym = "wfl")))

all_ig_laz_df =
  data.frame(laz =
               sapply(1:nrow(all_measures),
                      function(i)
                        value2zscore(y = all_measures$length[i],
                                     x = all_measures$ga_age_in_weeks[i],
                                     sex = all_measures$sex[i],
                                     family = "ig_png", acronym = "lfa")))


laz_wlz_df = all_ig_wlz_df %>% bind_cols(all_ig_laz_df)
n_extreme_laz = laz_wlz_df %>% filter(abs(wlz) > 6) %>% nrow()
n_extreme_wlz = laz_wlz_df %>% filter(abs(laz) > 6) %>% nrow()

print(glue::glue("{n_extreme_laz} LAZ values with absolute value over 6"))
print(glue::glue("{n_extreme_wlz} WLZ values with absolute value over 6"))

# Remove any LAZ or WLZ values with absolute value above 6
laz_wlz_df = laz_wlz_df %>% 
  mutate(unreasonable_laz = abs(laz) > 6, 
         unreasonable_wlz = abs(wlz) > 6, , 
         across(c(laz, wlz), 
                ~ifelse(abs(.x) > 6, NA, .x), 
                .names = "{.col}")) 

# Merge z-scores with measurements, estimate stunting/wasting status
all_measures_with_zscores_raw = all_measures %>% 
  bind_cols(laz_wlz_df) 

all_measures_with_zscores = all_measures_with_zscores_raw %>% 
  arrange(id, age_in_days) %>% 
  categorize_stunting_status() %>% 
  categorize_wasting_status() 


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
            wlz = mean(wlz, na.rm = T), 
            length = mean(length, na.rm = T)) %>%
  arrange(id, age_in_months) %>% 
  categorize_stunting_status() %>% 
  categorize_wasting_status() %>% 
  select(-n_meas) %>% 
  arrange(id, age_in_months) 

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
            wlz = mean(wlz, na.rm = T),
            
            across(c(first_stunted, at_risk_first_stunted,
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


saveRDS(routine_measures_with_zscores, here::here("data", "ig_routine_growth_measures_with_zscores.RDS"))
saveRDS(quarterly_routine_aggregated_measurements, here::here("data", "ig_routine_quarterly_growth_measures.RDS"))



