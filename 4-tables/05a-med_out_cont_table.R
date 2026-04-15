################################################################################
# @Description - Creates mediator-outcome tables for continuous outcomes
#   (WLZ and LAZ) with effect estimates across outcome age periods,
#   stratified by overall, gravidity, and gender
# @Inputs - 0-config.R (sourced for global settings and
#   format_mediators_for_plots)
#   results/filtered_mediators_by_prev.RDS (mediators filtered by prevalence)
#   results/cont_med_out_results.RDS (continuous mediator-outcome estimates)
# @Outputs - tables/laz_med_out_table.csv (LAZ mediator-outcome table)
#   tables/wlz_med_out_table.csv (WLZ mediator-outcome table)
################################################################################
rm(list = ls())
source(here::here("0-config.R"))

filtered_mediators = readRDS(here("results", "filtered_mediators_by_prev.RDS")) %>% 
  rename(x = med) %>% 
  select(-contrast) %>% 
  distinct()

med_out_results = readRDS(here("results", "cont_med_out_results.RDS")) %>% 
  rename(out_age = age) %>% 
  inner_join(filtered_mediators, by = c("x", "gravidity", "gender")) %>% 
  format_mediators_for_plots(mediator_colname = "x", mediator_label_source = "mediator_label") %>%
  #rename(mediator = original) %>% 
  mutate(gravidity = factor(gravidity, levels = c("All", "Primigravida", "Multigravida")), 
         gender = factor(gender, levels = c("All", "Female", "Male"))) %>% 
  filter(!(mediator %in% c("mat_n_ferrous", "gwg_per_week", "mat_ferrous")),
         !(mediator_age %in% paste0(1:13, " months") & !str_detect(mediator, "child_anemia")),
         out_age != "Birth", 
         abs(est) < 10 | is.na(est), 
         !str_detect(y, "_velo")) %>% 
  mutate(sig = ci_lb > 0 | ci_ub < 0, 
         across(c("est", "ci_lb", "ci_ub"), ~sprintf("%.2f", .)),
         est_formatted = glue("{est} ({ci_lb}, {ci_ub})"), 
         est_formatted = if_else(sig, paste0("*", est_formatted), est_formatted),
         strat = case_when(gender == "All" & gravidity == "All" ~ "Overall",
                           gender != "All" ~ gender, 
                           gravidity != "All" ~ gravidity),
         strat = factor(strat, levels = c("Overall", "Female", "Male", "Primigravida", "Multigravida"))) %>% 
  arrange(strat, mediator_formatted_label, mediator_age) %>% 
  select(strat, outcome = y, mediator_formatted_label, mediator_age = age, out_age, est_formatted) %>% 
  pivot_wider(names_from = out_age, values_from = est_formatted)

laz_med_out_results = med_out_results %>% 
  filter(outcome == "laz") %>% 
  select(-outcome)
  
write_csv(laz_med_out_results, here("tables", "laz_med_out_table.csv"))

wlz_med_out_results = med_out_results %>% 
  filter(outcome == "wlz") %>% 
  select(-outcome)

write_csv(wlz_med_out_results, here("tables", "wlz_med_out_table.csv"))





