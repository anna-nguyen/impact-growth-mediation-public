################################################################################
# @Description - This file merges all mediator, covariate, and growth datasets
#   into analysis-ready data frames (monthly and quarterly, WHO and IG-21st).
# @Inputs - 0-config.R (sources configuration and file paths)
#   - individual_data_filepath (.dta, individual-level data with treatment arm)
#   - data/missing_data_ids.RDS, data/indiv_covars.RDS
#   - data/pregnancy_birth_mediators.RDS, data/pregnancy_medication_mediators.RDS
#   - data/child_anemia.RDS, data/child_malaria_quarterly.RDS
#   - data/child_parasitemia_quarterly.RDS, data/child_medication_mediators_quarterly.RDS
#   - data/child_malaria_incidence_quarterly.RDS
#   - data/routine_growth_measures_with_zscores.RDS
#   - data/routine_quarterly_growth_measures.RDS
#   - data/ig_routine_growth_measures_with_zscores.RDS
#   - data/ig_routine_quarterly_growth_measures.RDS
# @Outputs - analysis_data/analysis_df_routine_monthly.RDS
#   - analysis_data/analysis_df_routine_quarterly.RDS
#   - analysis_data/ig_analysis_df_routine_monthly.RDS
#   - analysis_data/ig_analysis_df_routine_quarterly.RDS
################################################################################
rm(list = ls())
source(here::here("0-config.R"))

if (!(dir.exists(here::here("analysis_data")))) {
  dir.create(here::here("analysis_data"), showWarnings = FALSE)
}

# Load participant characteristics, covariates
individual_df = read_dta(individual_data_filepath) %>% select(id, MaternalID, DPSPtreatmentarm)
missing_data_ids = readRDS(here::here("data", "missing_data_ids.RDS"))
covars = readRDS(here::here("data", "indiv_covars.RDS"))

# Load mediator data
pregnancy_birth_mediators = readRDS(here("data", "pregnancy_birth_mediators.RDS"))
maternal_med_use = readRDS(here("data", "pregnancy_medication_mediators.RDS"))

mat_preg_med_dfs = list(pregnancy_birth_mediators, maternal_med_use) 
mat_preg_mediators = reduce(mat_preg_med_dfs, dplyr::left_join, by = 'MaternalID')

child_anemia = readRDS(here("data", "child_anemia.RDS"))
child_malaria_quarterly = readRDS(here("data", "child_malaria_quarterly.RDS"))
child_parasitemia_quarterly = readRDS(here("data", "child_parasitemia_quarterly.RDS"))
child_med_use_quarterly = readRDS(here("data", "child_medication_mediators_quarterly.RDS"))
child_malaria_incidence_quarterly = readRDS(here("data", "child_malaria_incidence_quarterly.RDS"))

child_med_dfs = list(child_anemia, child_malaria_quarterly, 
                     child_parasitemia_quarterly,
                     child_med_use_quarterly,
                     child_malaria_incidence_quarterly) 
child_mediators = reduce(child_med_dfs, dplyr::full_join, by = 'id')

# Load growth data
routine_measures_with_zscores = readRDS(here::here("data", "routine_growth_measures_with_zscores.RDS"))
quarterly_routine_aggregated_measurements = readRDS(here::here("data", "routine_quarterly_growth_measures.RDS"))
ig_routine_measures_with_zscores = readRDS(here::here("data", "ig_routine_growth_measures_with_zscores.RDS"))
ig_quarterly_routine_aggregated_measurements = readRDS(here::here("data", "ig_routine_quarterly_growth_measures.RDS"))

# Merge datasets to generate analysis data frames
merge_datasets = function(growth_data) {
  growth_data %>%
    left_join(individual_df, by = "id") %>% 
    anti_join(missing_data_ids, by = "id") %>% 
    left_join(covars, by = "id") %>%
    left_join(mat_preg_mediators, by = "MaternalID") %>%
    left_join(child_mediators, by = "id") %>% 
    mutate(DPSPtreatmentarm = case_when(DPSPtreatmentarm == 1 ~ "SP", 
                                        DPSPtreatmentarm == 2 ~ "DP",
                                        DPSPtreatmentarm == 3 ~ "DP+SP"), 
           DPSPtreatmentarm = factor(DPSPtreatmentarm, levels = c("SP", "DP", "DP+SP")),
           graviddich = ifelse(graviddich == 1, "Primigravida", "Multigravida"),
           graviddich = factor(graviddich, levels = c("Primigravida", "Multigravida")),
           gender = ifelse(gender == 1, "Male", "Female"),
           gender = factor(gender, levels = c("Male", "Female")),
           lbw = if_else(lbw == 2, NA, as.numeric(lbw)),
           anyHP = as.numeric(anyHP)) %>% 
    ungroup()
}

routine_measures_with_zscores %>% 
  merge_datasets() %>% 
  saveRDS(here::here("analysis_data", "analysis_df_routine_monthly.RDS"))

quarterly_routine_aggregated_measurements %>% 
  merge_datasets() %>% 
  saveRDS(here::here("analysis_data", "analysis_df_routine_quarterly.RDS"))

ig_routine_measures_with_zscores %>% 
  merge_datasets() %>% 
  saveRDS(here::here("analysis_data", "ig_analysis_df_routine_monthly.RDS"))

ig_quarterly_routine_aggregated_measurements %>% 
  merge_datasets() %>% 
  saveRDS(here::here("analysis_data", "ig_analysis_df_routine_quarterly.RDS"))


