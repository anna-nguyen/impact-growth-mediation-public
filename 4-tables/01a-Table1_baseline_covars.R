################################################################################
# @Description - Creates Table 1 of baseline covariates summarized by
#   treatment arm (DP+SP, DP, SP) with means/SDs for continuous variables
#   and counts/percentages for categorical variables
# @Inputs - 0-config.R (sourced for global settings and covar_list)
#   analysis_data/analysis_df_routine_quarterly.RDS (main analysis dataset)
#   individual_data_filepath (Stata file, path defined in 0-config.R)
# @Outputs - data/impact_table1_df.RDS (processed Table 1 data frame)
#   tables/main/Table1.csv (formatted Table 1)
################################################################################
rm(list = ls())
source(here::here("0-config.R"))

birth_measurements = readRDS(here::here("analysis_data", "analysis_df_routine_quarterly.RDS"))  %>% 
  filter(age_groups == "Birth") %>% 
  select(id, birth_weight = weight, birth_length = length, birth_laz = laz, birth_wlz = wlz)

individual_df = read_dta(individual_data_filepath) %>% 
  select(id, ageatenrollment)

raw_df = readRDS(here::here("analysis_data", "analysis_df_routine_quarterly.RDS")) %>% 
  mutate(wealthcat = case_when(wealthcat == 1 ~ "Poorest", 
                               wealthcat == 2 ~ "Middle", 
                               wealthcat == 3 ~ "Least Poor"), 
         watercat = case_when(watercat == 0 ~ "Unimproved", 
                              watercat == 1 ~ "Improved"), 
         sanitationcat = case_when(sanitationcat == 0 ~ "Uncovered Pit Latrine or No Facility", 
                                   sanitationcat == 1 ~ "Flush Toliet, Ventilated Improved Pit Latrine, or Covered Pit Latrine"),
         housetype = case_when(housetype == 0 ~ "Traditional",
                               housetype == 1 ~ "Modern"), 
         sickletr = case_when(sickletr == 1 ~ "HbAA", 
                              sickletr == 2 ~ "HbAS", 
                              sickletr == 3 ~ "HbSS"), 
         across(c(preterm, lbw, sga), ~factor(., levels = c(0, 1)))) %>% 
  select(id, DPSPtreatmentarm, all_of(covar_list), gwg_per_week, sickletr, preterm, lbw, sga) %>% 
  distinct() %>% 
  left_join(birth_measurements, by="id") %>% 
  left_join(individual_df, by = "id") %>% 
  select(-id)

saveRDS(raw_df, here("data", "impact_table1_df.RDS"))

n_table1 = raw_df %>% 
  group_by(DPSPtreatmentarm) %>% 
  count() %>%
  mutate(n = glue("{n}")) %>% 
  pivot_wider(names_from = DPSPtreatmentarm, values_from = n) %>% 
  mutate(variable = "n")

numerical_table1 = raw_df %>% 
  group_by(DPSPtreatmentarm) %>% 
  summarize(across(is.numeric, 
                   .fns = list(mean = ~mean(., na.rm=TRUE), sd = ~sd(., na.rm=TRUE)), 
                   .names = "{.col}_{.fn}")) %>% 
  pivot_longer(cols = -DPSPtreatmentarm, names_to = "variable", values_to = "value") %>% 
  mutate(val_type =  sub(".*_(mean|sd)$", "\\1", variable),
         variable = sub("_(mean|sd)$", "", variable)) %>% 
  pivot_wider(names_from = val_type, values_from = value) %>% 
  mutate(est = glue("{sprintf('%.1f', mean)} ({sprintf('%.1f', sd)})")) %>% 
  select(-mean, -sd) %>% 
  pivot_wider(names_from = DPSPtreatmentarm, values_from = est)

cat_table1 = 
  raw_df %>% 
  select(DPSPtreatmentarm, !is.numeric) %>% 
  pivot_longer(cols = -DPSPtreatmentarm, names_to = "variable", values_to = "value") %>%
  group_by(DPSPtreatmentarm, variable, value) %>%
  summarise(n = n()) %>%
  mutate(p = n / sum(n) * 100, 
         p = sprintf("%.1f", p), 
         est = glue("{n} ({p}%)")) %>% 
  select(-n, -p) %>% 
  pivot_wider(names_from = DPSPtreatmentarm, values_from = est) %>% 
  mutate(value = if_else(is.na(value), "Unknown", value))

variable_order = c("n", "ageatenrollment", 
                   "gender", "sickletr", "birth_year", "birth_quarter",
                   "birth_weight",  "birth_length", "birth_laz", "birth_wlz",
                   "preterm", "lbw", "sga",
                   "graviddich", "maternal_age", "maternal_height", "maternal_weight", "gwg_per_week","maternal_educ", 
                   "wealthcat", "watercat", "sanitationcat", "housetype")

value_order = c(NA, 
                "0", "1",
                "None", "Primary", "Secondary", "Higher",
                "Poorest", "Middle", "Least Poor",
                "Unimproved", "Improved", 
                "Uncovered Pit Latrine or No Facility", "Flush Toliet, Ventilated Improved Pit Latrine, or Covered Pit Latrine", 
                "Traditional", "Modern",
                "Male", "Female", 
                "2021", "2022", "2023", "2024", 
                "Jan-Mar", "Apr-Jun", "Jul-Sep", "Oct-Dec", 
                "Primigravida", "Multigravida",
                "HbAA", "HbAS", "HbSS",
                "Unknown")

cat_table1 %>% 
  bind_rows(numerical_table1) %>% 
  bind_rows(n_table1) %>% 
  filter(!(variable %in% c("lbw", "preterm", "sga") & value == "0")) %>% 
  mutate(value = if_else(variable %in% c("lbw", "preterm", "sga"), NA, value),
         variable = factor(variable, levels = variable_order),
         value = factor(value, levels = value_order)) %>% 
  arrange(variable, value) %>% 
  select(variable, value, `DP+SP`, `DP`, `SP`) %>% 
  mutate(variable = case_when(variable == "n" ~ "N",
                              variable == "ageatenrollment" ~ "Age at Enrollment",
                              variable == "maternal_age" ~ "Maternal age (at birth)", 
                              variable == "maternal_height" ~ "Maternal height at enrollment (cm)", 
                              variable == "maternal_weight" ~ "Maternal weight at enrollment (kg)", 
                              variable == "gwg_per_week" ~ "Maternal gestational weight gain per week (kg/week)", 
                              variable == "sickletr" ~ "Sickle cell trait",
                              variable == "preterm" ~ "Born preterm", 
                              variable == "lbw" ~ "Low birth weight", 
                              variable == "sga" ~ "Small-for-gestational age",
                              variable == "maternal_educ" ~ "Maternal education level", 
                              variable == "wealthcat" ~ "Household wealth", 
                              variable == "watercat" ~ "Household drinking water source", 
                              variable == "sanitationcat" ~ "Household sanitation facility", 
                              variable == "housetype" ~ "Housing construction", 
                              variable == "graviddich" ~ "Gravidity", 
                              variable == "gender" ~ "Child gender", 
                              variable == "birth_year" ~ "Birth year", 
                              variable == "birth_quarter" ~ "Birth season",
                              variable == "birth_weight" ~ "Birth weight (kg)",  
                              variable == "birth_length" ~ "Birth length (cm)", 
                              variable == "birth_laz" ~ "Birth length-for-age z-score", 
                              variable == "birth_wlz" ~ "Birth weight-for-length z-score")) %>% 
  write.csv(here("tables", "main", "Table1.csv"), row.names = F)





