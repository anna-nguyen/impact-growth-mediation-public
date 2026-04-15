################################################################################
# @Description - Computes CONSORT diagram values: sample sizes by treatment
#   arm and counts of excluded participants by missing data reason
# @Inputs - analysis_data/analysis_df_routine_quarterly.RDS (quarterly analysis data)
#   individual_data_filepath (Stata .dta file via read_dta; path set in config)
#   data/missing_data_ids.RDS (IDs and reasons for missing data)
# @Outputs - None (prints summary tables to console)
################################################################################

analysis_df = readRDS(here::here("analysis_data", "analysis_df_routine_quarterly.RDS")) %>% 
  select(id, DPSPtreatmentarm) %>% 
  distinct()

tr_assign = read_dta(individual_data_filepath) %>% 
  select(id, MaternalID, DPSPtreatmentarm) %>% 
  distinct()


missing_data_ids = readRDS(here::here("data", "missing_data_ids.RDS"))

missing_data_ids %>% 
  left_join(tr_assign, by = "id") %>%
  group_by(missing_reason, DPSPtreatmentarm) %>%
  summarise(n = n())

analysis_df %>%
  group_by(DPSPtreatmentarm) %>% 
  count()

