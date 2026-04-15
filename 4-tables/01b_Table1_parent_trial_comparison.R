################################################################################
# @Description - Creates a comparison Table 1 of baseline covariates between
#   the DPSP and IMPACT studies, with p-values for between-study differences
#   within each treatment arm
# @Inputs - 0-config.R (sourced for global settings and DPSP data filepaths)
#   dpsp_tr_assignment_filepath (Stata, treatment assignments)
#   dpsp_delivery_data_filepath (Stata, delivery/birth data)
#   dpsp_visits_data_filepath (Stata, study visit data)
#   dpsp_hh_data_filepath (Stata, household characteristics)
#   dpsp_enrollment_data_filepath (Stata, maternal enrollment data)
#   data/impact_table1_df.RDS (IMPACT Table 1 data from 01 script)
# @Outputs - tables/DPSPvsIMPACT_table1_comparison.csv
################################################################################
rm(list = ls())
source(here::here("0-config.R"))

tr_assignment = read_dta(dpsp_tr_assignment_filepath) %>% 
  mutate(treatmentarm = case_when(treatmentarm == 1 ~ "SP", 
                                  treatmentarm == 2 ~ "DP", 
                                  treatmentarm == 3 ~ "DP+SP")) %>% 
  select(DPSPtreatmentarm = treatmentarm, MaternalID = id)

birth_measurements = read_dta(dpsp_delivery_data_filepath)  %>% 
  filter(infstatus == 1) %>% 
  mutate(birth_weight = weight / 1000, 
         birth_year = year(dod),
         birth_year = as.factor(birth_year),
         birth_month = month(dod),
         birth_quarter = case_when(birth_month <= 3 ~ "Jan-Mar", 
                                   birth_month <= 6 ~ "Apr-Jun",
                                   birth_month <= 9 ~ "Jul-Sep",
                                   birth_month <= 12 ~ "Oct-Dec"), 
         birth_quarter = factor(birth_quarter, levels = c("Jan-Mar", "Apr-Jun", "Jul-Sep", "Oct-Dec"))) %>% 
  select(MaternalID = id, dod, gender, birth_weight, birth_length = length, birth_year, birth_quarter, preterm, lbw = LBWdich, sga = SGA) %>% 
  mutate(across(c(preterm, lbw, sga), ~factor(., levels = c(0, 1))))
  

dpsp_visits_df = read_dta(dpsp_visits_data_filepath) %>% 
  filter(visittype <= 5) %>% 
  mutate(any_parasitemia = case_when(is.na(BSdich) & is.na(qPCRdich) ~ NA, 
                                     BSdich == 1 | qPCRdich == 1 ~ 1, 
                                     T ~ 0))

corrected_weights = dpsp_visits_df %>%
  filter(visittype %in% c(0, 1)) %>% 
  group_by(id) %>% 
  mutate(diff_gw = weight - lag(weight), 
         diff_weeks = gestwkscomp - lag(gestwkscomp), 
         diff_gw_rate = diff_gw / diff_weeks) %>% 
  select(id, gestwkscomp, weight, diff_gw, diff_weeks, diff_gw_rate) %>% 
  mutate(sign_change = sign(diff_gw_rate) != sign(lead(diff_gw_rate)), 
         large_change = diff_gw_rate > 2 | diff_gw_rate < -1, 
         unrealistic_change = sign_change & large_change & lead(large_change), 
         weight = case_when(unrealistic_change ~ lag(weight) + diff_weeks * (lead(weight) - lag(weight)) / (lead(gestwkscomp) - lag(gestwkscomp)),
                            !unrealistic_change ~ weight,
                            is.na(unrealistic_change) ~ weight)) %>% 
  select(id, gestwkscomp, weight)

mat_weight_gain = corrected_weights %>% 
  group_by(id) %>% 
  filter(gestwkscomp %in% c(20, max(gestwkscomp))) %>%
  summarize(diff_gestwks = max(gestwkscomp) - min(gestwkscomp),
            diff_weight = weight[gestwkscomp == max(gestwkscomp)] - weight[gestwkscomp == min(gestwkscomp)]) %>% 
  mutate(gwg_per_week = diff_weight / diff_gestwks) %>% 
  select(MaternalID = id, gwg_per_week)

# Calculate LAZ/WLZ for each measurement
laz_wlz_df = 
  anthro_zscores(sex = birth_measurements$gender,
                 age = 0, 
                 weight = birth_measurements$birth_weight,
                 lenhei = birth_measurements$birth_length) %>%
  select(birth_laz = zlen, birth_wlz = zwfl) 

birth_measurements = birth_measurements %>% bind_cols(laz_wlz_df) %>% 
  mutate(gender = if_else(gender == 1, "Male", "Female"))

dpsp_hh_df = read_dta(dpsp_hh_data_filepath) %>%  
  mutate(
    wealthcat = case_when(wealthcat == 1 ~ "Poorest", 
                          wealthcat == 2 ~ "Middle", 
                          wealthcat == 3 ~ "Least Poor"), 
    watercat = case_when(watercat == 0 ~ "Unimproved", 
                         watercat == 1 ~ "Improved"), 
    sanitationcat = case_when(sanitationcat == 0 ~ "Uncovered Pit Latrine or No Facility", 
                              sanitationcat == 1 ~ "Flush Toliet, Ventilated Improved Pit Latrine, or Covered Pit Latrine"),
    housetype = case_when(housetype == 0 ~ "Traditional",
                          housetype == 1 ~ "Modern")
  ) %>% 
  select(MaternalID = id, wealthcat, watercat, sanitationcat, housetype)

mat_enrollment_data = read_dta(dpsp_enrollment_data_filepath) %>% 
  mutate(graviddich = if_else(gravid == 1, "Primigravida", "Multigravida"), 
         maternal_educ = case_when(educ == 0 ~ "None",
                                   educ == 1 ~ "Primary",
                                   educ == 2 | educ == 3 ~ "Secondary",
                                   educ == 4 | educ == 5 ~ "Higher"),
         maternal_educ = factor(maternal_educ, levels = c("None", "Primary", "Secondary", "Higher"))) %>% 
  select(MaternalID = id, graviddich, maternal_age = AGE, maternal_educ, 
         maternal_height = height, maternal_weight = weight, dob) %>% 
  distinct() 

dpsp_raw_df = birth_measurements %>% 
  left_join(mat_enrollment_data, by="MaternalID") %>% 
  left_join(dpsp_hh_df, by = "MaternalID") %>% 
  left_join(tr_assignment, by = "MaternalID") %>% 
  left_join(mat_weight_gain, by = "MaternalID") %>% 
  select(-MaternalID) %>% 
  mutate(study = "DPSP",
         maternal_age = round((dod - dob)/365, 2),
         maternal_age = as.numeric(maternal_age)) %>% 
  select(-dod, -dob)

impact_raw_df = readRDS(here("data", "impact_table1_df.RDS")) %>% 
  mutate(study = "IMPACT")

raw_df = impact_raw_df %>% 
  bind_rows(dpsp_raw_df) %>%
  mutate(study_DPSPtreatmentarm = paste(study, DPSPtreatmentarm), 
         preterm = as.character(preterm), 
         lbw = as.character(lbw),
         sga = as.character(sga))

n_table1 = raw_df %>% 
  group_by(study_DPSPtreatmentarm) %>% 
  count() %>%
  mutate(n = glue("{n}")) %>% 
  pivot_wider(names_from = study_DPSPtreatmentarm, values_from = n) %>% 
  mutate(variable = "n")

numerical_table1 = raw_df %>% 
  group_by(study_DPSPtreatmentarm) %>% 
  summarize(across(is.numeric, 
                   .fns = list(mean = ~mean(., na.rm=TRUE), sd = ~sd(., na.rm=TRUE)), 
                   .names = "{.col}_{.fn}")) %>% 
  pivot_longer(cols = -study_DPSPtreatmentarm, names_to = "variable", values_to = "value") %>% 
  mutate(val_type =  sub(".*_(mean|sd)$", "\\1", variable),
         variable = sub("_(mean|sd)$", "", variable)) %>% 
  pivot_wider(names_from = val_type, values_from = value) %>% 
  mutate(est = glue("{sprintf('%.1f', mean)} ({sprintf('%.1f', sd)})")) %>% 
  select(-mean, -sd) %>% 
  pivot_wider(names_from = study_DPSPtreatmentarm, values_from = est)

cont_pvalues = raw_df %>%
  select(DPSPtreatmentarm, study, where(is.numeric)) %>%
  pivot_longer(cols = -c(study, DPSPtreatmentarm), names_to = "variable", values_to = "val") %>%
  filter(!is.na(val)) %>%
  group_by(DPSPtreatmentarm, variable) %>%
  filter(n_distinct(study) == 2) %>%
  summarize(p_value = t.test(val ~ study)$p.value) %>%
  mutate(p_value = sprintf("%.2f", p_value)) %>% 
  pivot_wider(names_from = DPSPtreatmentarm, values_from = p_value, names_prefix = "p_")

numerical_table1 = numerical_table1 %>% 
  left_join(cont_pvalues, by = "variable")

cat_table1 = 
  raw_df %>% 
  select(study_DPSPtreatmentarm, !is.numeric) %>% 
  pivot_longer(cols = -study_DPSPtreatmentarm, names_to = "variable", values_to = "value") %>%
  group_by(study_DPSPtreatmentarm, variable, value) %>%
  summarise(n = n()) %>%
  mutate(p = n / sum(n) * 100, 
         p = sprintf("%.1f", p), 
         est = glue("{n} ({p}%)")) %>% 
  select(-n, -p) %>% 
  pivot_wider(names_from = study_DPSPtreatmentarm, values_from = est) %>% 
  mutate(value = if_else(is.na(value), "Unknown", value))

cat_pvalues = raw_df %>%
  select(DPSPtreatmentarm, study, !where(is.numeric)) %>%
  pivot_longer(cols = -c(study, DPSPtreatmentarm), names_to = "variable", values_to = "val") %>%
  group_by(DPSPtreatmentarm, variable) %>%
  summarize(p_value = chisq.test(table(study, val))$p.value) %>%
  mutate(p_value = sprintf("%.2f", p_value)) %>% 
  pivot_wider(names_from = DPSPtreatmentarm, values_from = p_value, names_prefix = "p_") 

cat_table1 = cat_table1  %>% 
  left_join(cat_pvalues, by = "variable") %>% 
  filter(!(variable %in% c("DPSPtreatmentarm", "study"))) 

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

combined_table1 = cat_table1 %>% 
  bind_rows(numerical_table1) %>% 
  bind_rows(n_table1) %>% 
  filter(!(variable %in% c("lbw", "preterm", "sga") & value != "1")) %>% 
  mutate(value = if_else(variable %in% c("lbw", "preterm", "sga"), NA, value),
         variable = factor(variable, levels = variable_order),
         value = factor(value, levels = value_order)) %>% 
  arrange(variable, value) %>% 
  filter(!(variable %in% c("ageatenrollment", "sickletr"))) %>% 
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
  select(variable, value, `DPSP SP`, `IMPACT SP`, p_SP, `DPSP DP`, `IMPACT DP`, p_DP, `DPSP DP+SP`, `IMPACT DP+SP`, `p_DP+SP`) 
  
write.csv(combined_table1, here("tables", "DPSPvsIMPACT_table1_comparison.csv"), row.names = F)




