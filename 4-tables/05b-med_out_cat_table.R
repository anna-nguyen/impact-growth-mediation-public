################################################################################
# @Description - Creates mediator-outcome tables for categorical outcomes
#   (stunting and wasting) with effect estimates across outcome age periods
# @Inputs - 0-config.R (sourced for global settings and
#   format_mediators_for_plots)
#   results/filtered_mediators_by_prev.RDS (mediators filtered by prevalence)
#   results/cat_med_out_results.RDS (categorical mediator-outcome estimates)
# @Outputs - tables/stunting_med_out_table.csv
#   tables/wasting_med_out_table.csv
################################################################################
source(here::here("0-config.R"))

filtered_mediators = readRDS(here("results", "filtered_mediators_by_prev.RDS")) %>% 
  rename(x = med) %>% 
  select(-contrast) %>% 
  distinct()

cat_med_out_results = readRDS("results/cat_med_out_results.RDS") %>% 
  rename(out_age = curr_age) %>% 
  inner_join(filtered_mediators, by = c("x", "gravidity", "gender")) %>% 
  format_mediators_for_plots(mediator_colname = "x", mediator_label_source = "mediator_label") %>% 
  mutate(gravidity = factor(gravidity, levels = c("All", "Primigravida", "Multigravida")), 
         gender = factor(gender, levels = c("All", "Female", "Male"))) %>% 
  mutate(across(c("est", "ci_lb", "ci_ub"), ~sprintf("%.2f", .)),
         est_formatted = glue("{est} ({ci_lb}, {ci_ub})"), 
         est_formatted = if_else(sig, paste0("*", est_formatted), est_formatted),
         strat = case_when(gender == "All" & gravidity == "All" ~ "Overall",
                           gender != "All" ~ gender, 
                           gravidity != "All" ~ gravidity),
         strat = factor(strat, levels = c("Overall", "Female", "Male", "Primigravida", "Multigravida"))) %>% 
  arrange(strat, mediator_formatted_label, mediator_age) %>% 
  filter(!is.na(est_formatted), gender == "All", gravidity == "All") %>% 
  select(strat, outcome = y, mediator_formatted_label, mediator_age = age, out_age, est_formatted) %>% 
  pivot_wider(names_from = out_age, values_from = est_formatted) 

  

stunting_med_out_results = cat_med_out_results %>% 
  filter(outcome == "first_stunted") %>% 
  select(-outcome)

write_csv(stunting_med_out_results, here("tables", "stunting_med_out_table.csv"))

wasting_med_out_results = cat_med_out_results %>% 
  filter(outcome == "wasted_onset") %>% 
  select(-outcome) 

write_csv(wasting_med_out_results, here("tables", "wasting_med_out_table.csv"))




