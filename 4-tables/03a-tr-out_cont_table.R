################################################################################
# @Description - Creates treatment-outcome tables for continuous outcomes
#   (WLZ and LAZ) with mean/SD by arm and pairwise contrast estimates,
#   stratified by overall, gravidity, and gender
# @Inputs - 0-config.R (sourced for global settings)
#   analysis_data/analysis_df_routine_quarterly.RDS (main analysis dataset)
#   results/cont_outcome_diff_by_age.RDS (pairwise mean differences)
# @Outputs - tables/wlz_total_effect_tbl.csv (WLZ total effects table)
#   tables/laz_total_effect_tbl.csv (LAZ total effects table)
################################################################################
rm(list = ls())
source(here::here("0-config.R"))

raw_df = readRDS(here::here("analysis_data", "analysis_df_routine_quarterly.RDS")) 
mean_diffs = readRDS(here::here("results", "cont_outcome_diff_by_age.RDS")) %>% 
  mutate(across(where(is.numeric), sprintf, fmt = "%.2f"), 
         est_formatted = glue("{est} ({ci_lb}, {ci_ub})"), 
         est_formatted = if_else(sig_diff, paste0("*", est_formatted), est_formatted)) %>% 
  select(age, outcome, contrast, gravidity, gender, est_formatted) %>% 
  pivot_wider(names_from = contrast, values_from = est_formatted)

all_mean_diff = 
  raw_df %>% 
    group_by(age_groups, DPSPtreatmentarm) %>% 
    summarize(mean_laz = mean(laz, na.rm = T),
              sd_laz = sd(laz, na.rm = T),
              mean_wlz = mean(wlz, na.rm = T),
              sd_wlz = sd(wlz, na.rm = T)) %>% 
    mutate(across(where(is.numeric), sprintf, fmt = "%.2f"), 
           laz = glue("{mean_laz} ({sd_laz})"),
           wlz = glue("{mean_wlz} ({sd_wlz})")) %>% 
    select(-ends_with("_wlz"), -ends_with("_laz")) %>% 
    pivot_longer(cols = c("laz", "wlz"), names_to = "outcome", values_to = "mean_sd") %>% 
    pivot_wider(names_from = DPSPtreatmentarm, values_from = mean_sd) %>% 
  mutate(gravidity = "All", gender = "All") %>% 
  rename(age = age_groups)

gravid_mean_diff = 
  raw_df %>% 
  group_by(age_groups, DPSPtreatmentarm, graviddich) %>% 
  summarize(mean_laz = mean(laz, na.rm = T),
            sd_laz = sd(laz, na.rm = T),
            mean_wlz = mean(wlz, na.rm = T),
            sd_wlz = sd(wlz, na.rm = T)) %>% 
  mutate(across(where(is.numeric), sprintf, fmt = "%.2f"), 
         laz = glue("{mean_laz} ({sd_laz})"),
         wlz = glue("{mean_wlz} ({sd_wlz})")) %>% 
  select(-ends_with("_wlz"), -ends_with("_laz")) %>% 
  pivot_longer(cols = c("laz", "wlz"), names_to = "outcome", values_to = "mean_sd") %>% 
  pivot_wider(names_from = DPSPtreatmentarm, values_from = mean_sd) %>% 
  mutate(gender = "All") %>% 
  rename(age = age_groups,gravidity = graviddich)

gender_mean_diff = 
  raw_df %>% 
  group_by(age_groups, DPSPtreatmentarm, gender) %>% 
  summarize(mean_laz = mean(laz, na.rm = T),
            sd_laz = sd(laz, na.rm = T),
            mean_wlz = mean(wlz, na.rm = T),
            sd_wlz = sd(wlz, na.rm = T)) %>% 
  mutate(across(where(is.numeric), sprintf, fmt = "%.2f"), 
         laz = glue("{mean_laz} ({sd_laz})"),
         wlz = glue("{mean_wlz} ({sd_wlz})")) %>% 
  select(-ends_with("_wlz"), -ends_with("_laz")) %>% 
  pivot_longer(cols = c("laz", "wlz"), names_to = "outcome", values_to = "mean_sd") %>% 
  pivot_wider(names_from = DPSPtreatmentarm, values_from = mean_sd) %>% 
  mutate(gravidity = "All") %>% 
  rename(age = age_groups)

total_effect_tbl = all_mean_diff %>% 
  bind_rows(gender_mean_diff) %>% 
  bind_rows(gravid_mean_diff) %>% 
  left_join(mean_diffs, by = c("age", "outcome", "gravidity", "gender")) %>% 
  mutate(gravidity = factor(gravidity, levels = c("All", "Primigravida", "Multigravida")), 
         strat_level = case_when(gravidity == "All" & gender == "All" ~ "Overall", 
                                 gravidity != "All" ~ gravidity,
                                 gender != "All" ~ gender), 
         strat_level = factor(strat_level, levels = c("Overall", "Primigravida", "Multigravida", "Female", "Male"))) %>% 
  select(strat_level, outcome, age, `DP+SP`, DP, SP, `DP+SP vs SP`, `DP+SP vs DP`, `DP vs SP`) %>% 
  arrange(outcome, strat_level)

write_csv(total_effect_tbl %>% filter(outcome == "wlz"), here("tables", "wlz_total_effect_tbl.csv"))
write_csv(total_effect_tbl %>% filter(outcome == "laz"), here("tables", "laz_total_effect_tbl.csv"))



