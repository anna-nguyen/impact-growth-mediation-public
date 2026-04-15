################################################################################
# @Description - Creates Table 2 combining total treatment effects and
#   composite mediated indirect effects for WLZ and LAZ outcomes
# @Inputs - 0-config.R (sourced for global settings and mediator_labels_df)
#   results/cont-mediation-composite/all_continuous_mediation_results.RDS
#   tables/wlz_total_effect_tbl.csv (from 03a script)
#   tables/laz_total_effect_tbl.csv (from 03a script)
# @Outputs - tables/main/Table2.csv (formatted Table 2)
################################################################################
rm(list = ls())
source(here::here("0-config.R"))

all_mediation_results = readRDS(here("results", "cont-mediation-composite", "all_continuous_mediation_results.RDS"))

all_mediation_results = all_mediation_results %>% 
  mutate(age = factor(age, levels = c("1-3 months", "4-6 months", "7-9 months", "10-12 months")), 
         gravidity = factor(gravidity, levels = rev(c("All", "Primigravida", "Multigravida"))))

indirect_effects = all_mediation_results %>% 
  select(gravidity, gender, outcome, age, contrast, iie_direction, mediator, est = ie_est, ci_lb = ie_ci_lb, ci_ub = ie_ci_ub, sig = ie_sig) %>% 
  mutate(across(where(is.numeric), sprintf, fmt = "%.2f"), 
         indirect = glue("{est} ({ci_lb}, {ci_ub})"), 
         indirect = if_else(sig, paste0("*", indirect), indirect)) %>% 
  select(-c(est, ci_lb, ci_ub, sig)) %>% 
  filter(gravidity == "All", gender == "All")

total_effects_wlz = read_csv(here("tables", "wlz_total_effect_tbl.csv")) %>% 
  select(strat_level, outcome, age, 
         `DP vs SP`, 
         `DP+SP vs SP`, 
         `DP+SP vs DP`) %>% 
  pivot_longer(cols = c(`DP vs SP`, `DP+SP vs SP`, `DP+SP vs DP`), 
               names_to = "contrast", values_to = "total") 

total_effects_laz = read_csv(here("tables", "laz_total_effect_tbl.csv")) %>% 
  select(strat_level, outcome, age, 
         `DP vs SP`, 
         `DP+SP vs SP`, 
         `DP+SP vs DP`)%>% 
  pivot_longer(cols = c(`DP vs SP`, `DP+SP vs SP`, `DP+SP vs DP`), 
               names_to = "contrast", values_to = "total") 

all_total_and_indirect_effects = 
  total_effects_wlz %>% 
  bind_rows(total_effects_laz) %>% 
  filter(strat_level == "Overall") %>% 
  left_join(indirect_effects, by = c("contrast", "outcome", "age")) %>% 
  filter(age != "Birth") %>% 
  select(outcome, contrast, gravidity, gender, age, total, indirect, iie_direction, mediator) %>% 
  mutate(age = factor(age, levels = c("1-3 months", "4-6 months", "7-9 months", "10-12 months")), 
         outcome = factor(outcome, levels = c("wlz", "laz")),
         contrast = factor(contrast, levels = c("DP+SP vs SP", "DP+SP vs DP", "DP vs SP")),
         iie_direction = case_when(iie_direction == "all" ~ "All",
                                   iie_direction == "negative" ~ "Negative",
                                   iie_direction == "positive" ~ "Positive"),
         iie_direction = factor(iie_direction, levels = c("All", "Positive", "Negative"))) %>% 
  arrange(outcome, contrast, age, iie_direction) %>% 
  select(-gravidity, -gender) 

all_total_and_indirect_effects$mediator = 
  lapply(all_total_and_indirect_effects$mediator, 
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

write_csv(all_total_and_indirect_effects, here("tables", "main", "Table2.csv"))




