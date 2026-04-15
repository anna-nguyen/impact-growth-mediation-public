################################################################################
# @Description - Creates tables of individual mediated (indirect) effects
#   for categorical outcomes (stunting and wasting)
# @Inputs - 0-config.R (sourced for global settings and label_mediators)
#   results/vars_for_cat_mediation.RDS (filtered mediator-outcome pairs)
#   results/cat-mediation/all_categorical_mediation_results.RDS
# @Outputs - tables/stunting_cat_mediated_effects.csv
#   tables/wasting_cat_mediated_effects.csv
################################################################################
rm(list = ls())
source("0-config.R")

cat_filtered_df = readRDS(here("results", "vars_for_cat_mediation.RDS")) %>% 
  mutate(out = if_else(str_detect(out, "stunted"), "first_stunted", "wasted_onset")) %>% 
  select(mediator = med, contrast, outcome = out) %>% 
  distinct() %>%
  mutate(keep = T)

mediated_effects = readRDS(here("results", "cat-mediation", "all_categorical_mediation_results.RDS")) %>% 
  left_join(cat_filtered_df, by = c("mediator", "contrast", "outcome")) %>% 
  filter(keep) %>% 
  mutate(sig = ci_lb > 0 | ci_ub < 0)

cat_mediation_results = mediated_effects %>% 
  label_mediators(med_var = "mediator") %>% 
  rename(mediator = original) %>% 
  mutate(age = factor(age, levels = c("Birth", "1-3 months", "4-6 months", "7-9 months", "10-12 months"))) %>% 
  filter(age != "Birth", mediator != "total") %>% 
  mutate(across(c("est", "ci_lb", "ci_ub"), ~sprintf("%.2f", .)),
         formatted_est = glue("{est} ({ci_lb}, {ci_ub})"), 
         formatted_est = if_else(sig, paste0("*", formatted_est), formatted_est)) %>% 
  select(outcome, contrast, mediator_formatted_label,  age, formatted_est) %>% 
  distinct() %>% 
  pivot_wider(names_from = contrast, values_from = formatted_est) %>% 
  arrange(outcome, mediator_formatted_label, age) %>% 
  select(outcome, mediator_formatted_label, age, `DP+SP vs SP`, `DP+SP vs DP`, `DP vs SP`)

write_csv(cat_mediation_results %>% filter(outcome == "first_stunted", age != "7-9 months", age != "10-12 months"), here("tables", "stunting_cat_mediated_effects.csv"))
write_csv(cat_mediation_results %>% filter(outcome == "wasted_onset"), here("tables", "wasting_cat_mediated_effects.csv"))



