################################################################################
# @Description - Creates tables of individual and composite mediated
#   (indirect) effects for continuous outcomes (WLZ and LAZ), pooled by
#   anticipated positive/negative indirect effect direction
# @Inputs - 0-config.R (sourced for global settings, mediator_labels_df,
#   and label_mediators)
#   results/expected_iie_direction.RDS (anticipated indirect effect directions)
#   results/vars_for_cont_mediation.RDS (filtered mediator-outcome pairs)
#   results/cont-mediation-composite/all_continuous_mediation_results.RDS
#   results/cont-mediation/all_continuous_mediation_results.RDS
# @Outputs - tables/laz_cont_mediated_effects.csv
#   tables/wlz_cont_mediated_effects.csv
################################################################################
rm(list = ls())
source("0-config.R")

iie_direction = readRDS(here("results", "expected_iie_direction.RDS"))

cont_filtered_df = readRDS(here("results", "vars_for_cont_mediation.RDS")) %>% 
  select(mediator = med, contrast, outcome = out, gravidity, gender) %>% 
  distinct() %>%
  mutate(keep = T)

composite_mediated_effects = readRDS(here("results", "cont-mediation-composite", "all_continuous_mediation_results.RDS")) %>% 
  left_join(cont_filtered_df, by = c("mediator", "contrast", "outcome", "gravidity", "gender")) %>% 
  filter(iie_direction != "all", 
         str_detect(mediator, ", ")) %>% 
  mutate(mediator_formatted_label = paste0("Pooled by Anticipated ", str_to_title(iie_direction), " Indirect Effect"))

composite_mediated_effects$mediator = 
  lapply(composite_mediated_effects$mediator, 
         function(med) {
           lapply(str_split(med, ", ")[[1]], 
                  function(x) 
                    mediator_labels_df %>% 
                    filter(original == x) %>% 
                    pull(mediator_formatted_label)) %>% 
             unlist() %>% 
             paste0(collapse = ", ")
         }) %>% 
  unlist()

composite_mediated_effects = 
  composite_mediated_effects %>% 
  select(outcome, age, mediator_formatted_label, mediator_group = mediator, contrast, gravidity, gender,
         est = ie_est, ci_lb = ie_ci_lb, ci_ub = ie_ci_ub, sig = ie_sig, 
         iie_direction) %>% 
  mutate(mediator = "pooled")

mediated_effects= readRDS(here("results", "cont-mediation", "all_continuous_mediation_results.RDS")) %>% 
  left_join(cont_filtered_df, by = c("mediator", "contrast", "outcome", "gravidity", "gender")) 

cont_mediation_results = mediated_effects %>% 
  # left_join(iie_direction %>% select(med, contrast, gravidity, gender, out, age, iie_direction), 
  #           by = c("mediator" = "med", "contrast", "gravidity", "gender", "outcome" = "out", "age")) %>% 
  label_mediators(med_var = "mediator") %>% 
  rename(mediator = original) %>% 
  bind_rows(composite_mediated_effects) %>% 
  mutate(age = factor(age, levels = c("Birth", "1-3 months", "4-6 months", "7-9 months", "10-12 months"))) %>% 
  mutate(gravidity = factor(gravidity, levels = rev(c("Multigravida", "Primigravida", "All")))) %>% 
  filter(age != "Birth", mediator != "total") %>% 
  mutate(across(c("est", "ci_lb", "ci_ub"), ~sprintf("%.2f", .)),
         formatted_est = glue("{est} ({ci_lb}, {ci_ub})"), 
         formatted_est = if_else(sig, paste0("*", formatted_est), formatted_est),
         strat = case_when(gravidity == "All" & gender == "All" ~ "Overall", 
                           gravidity != "All" ~ gravidity, 
                           gender != "All" ~ gender), 
         strat = factor(strat, levels = c("Overall", "Primigravida", "Multigravida", "Female", "Male")), 
         mediator_formatted_label = factor(mediator_formatted_label, 
                                           levels = c("Pooled by Anticipated Positive Indirect Effect", 
                                                      "Pooled by Anticipated Negative Indirect Effect", 
                                                      mediator_labels_df$mediator_formatted_label))) %>% 
  select(outcome, strat, contrast, mediator_formatted_label, mediator_group, age, formatted_est) %>% 
  distinct() %>%
  pivot_wider(names_from = contrast, values_from = formatted_est) %>% 
  arrange(outcome, strat, mediator_formatted_label, age) %>%
  select(outcome, strat, mediator_formatted_label, mediator_group, age, `DP+SP vs SP`, `DP+SP vs DP`, `DP vs SP`)

write_csv(cont_mediation_results %>% filter(outcome == "laz"), here("tables", "laz_cont_mediated_effects.csv"))
write_csv(cont_mediation_results %>% filter(outcome == "wlz"), here("tables", "wlz_cont_mediated_effects.csv"))



