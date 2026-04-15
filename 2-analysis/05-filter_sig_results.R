################################################################################
# @Description - Filters treatment-mediator and mediator-outcome results to
#   identify mediator-outcome pairs with meaningful effect sizes or statistical
#   significance, and determines expected indirect effect directions for use
#   in mediation analysis. Processes both WHO and IG-21 results.
# @Inputs - 0-config.R
#   results/filtered_mediators_by_prev.RDS
#   results/cat_tr_med_results.RDS
#   results/cat_med_out_results.RDS
#   results/cont_med_out_results.RDS
#   ig_results/cat_med_out_results.RDS
#   ig_results/cont_med_out_results.RDS
# @Outputs - results/vars_for_cat_mediation.RDS
#   results/vars_for_cont_mediation.RDS
#   results/expected_iie_direction.RDS
#   results/cat_expected_iie_direction.RDS
#   ig_results/vars_for_cat_mediation.RDS
#   ig_results/vars_for_cont_mediation.RDS
################################################################################
rm(list = ls())
source(here::here("0-config.R"))

filtered_mediators = readRDS(here("results", "filtered_mediators_by_prev.RDS"))

tr_med_results = readRDS(here("results", "cat_tr_med_results.RDS")) %>% 
  mutate(keep_tr_med = est > 1.1 | est < 0.9 | sig)

med_out_results = readRDS(here("results", "cat_med_out_results.RDS")) %>% 
  mutate(keep_med_out = est > 1.1 | est < 0.9 | sig,
         curr_age = str_replace(curr_age, " months", "m"), 
         out = paste0(y, "_", curr_age))
  
cont_med_out_results = readRDS(here("results", "cont_med_out_results.RDS")) %>% 
  mutate(keep_cont_med_out = abs(est) > 0.5 | sig) 

cat_med_out_results = readRDS(here("results", "cat_med_out_results.RDS")) %>% 
  mutate(keep_cat_med_out = abs(1-est) > 0.1 | sig) 


cat_filtered_df = tr_med_results %>% select(tr = x, med = y, keep_tr_med, contrast, gravidity, gender) %>% 
  inner_join(med_out_results %>% select(age = curr_age, med = x, out, keep_med_out, gravidity, gender), 
             by = c("med", "gravidity", "gender")) %>% 
  inner_join(filtered_mediators, by = c("med", "gravidity", "gender", "contrast")) %>% 
  filter(keep_tr_med & keep_med_out) %>% 
  arrange(out) %>% 
  distinct() %>% 
  filter(gravidity == "All", gender == "All")

cont_filtered_df = tr_med_results %>% select(tr = x, med = y, keep_tr_med, contrast, gravidity, gender) %>% 
  inner_join(cont_med_out_results %>% select(age, med = x, out = y, keep_cont_med_out, gravidity, gender), 
             by = c("med", "gravidity", "gender")) %>% 
  inner_join(filtered_mediators, by = c("med", "gravidity", "gender", "contrast")) %>% 
  filter(keep_tr_med & keep_cont_med_out) %>% 
  arrange(out) %>% 
  distinct() %>% 
  filter(age != "Birth")

saveRDS(cat_filtered_df, here("results", "vars_for_cat_mediation.RDS"))
saveRDS(cont_filtered_df, here("results", "vars_for_cont_mediation.RDS"))


expected_iie_direction = 
  tr_med_results %>% 
  mutate(tr_med_direction = if_else(est > 1, "positive", "negative")) %>% 
  select(tr = x, med = y, keep_tr_med, contrast, gravidity, gender, tr_med_direction) %>% 
  inner_join(cont_med_out_results %>% 
               mutate(med_out_direction = if_else(est > 0, "positive", "negative")) %>% 
               select(age, med = x, out = y, keep_cont_med_out, gravidity, gender, med_out_direction), 
             by = c("med", "gravidity", "gender")) %>% 
  inner_join(filtered_mediators, by = c("med", "gravidity", "gender", "contrast")) %>% 
  filter(keep_tr_med & keep_cont_med_out) %>% 
  arrange(out) %>% 
  distinct() %>% 
  filter(age != "Birth") %>% 
  mutate(iie_direction = 
           case_when(tr_med_direction == "positive" & med_out_direction == "positive" ~ "positive", 
                     tr_med_direction == "negative" & med_out_direction == "negative" ~ "positive",
                     tr_med_direction == "negative" & med_out_direction == "positive" ~ "negative", 
                     tr_med_direction == "positive" & med_out_direction == "negative" ~ "negative"))

saveRDS(expected_iie_direction, here("results", "expected_iie_direction.RDS"))

cat_expected_iie_direction = 
  tr_med_results %>% 
  mutate(tr_med_direction = if_else(est > 1, "increase", "decrease")) %>% 
  select(tr = x, med = y, keep_tr_med, contrast, gravidity, gender, tr_med_direction) %>% 
  inner_join(cat_med_out_results %>% 
               mutate(med_out_direction = if_else(est > 1, "negative", "positive")) %>% 
               select(age = curr_age, med = x, out = y, keep_cat_med_out, gravidity, gender, med_out_direction), 
             by = c("med", "gravidity", "gender")) %>% 
  inner_join(filtered_mediators, by = c("med", "gravidity", "gender", "contrast")) %>% 
  filter(keep_tr_med & keep_cat_med_out) %>% 
  arrange(out) %>% 
  distinct() %>% 
  filter(age != "Birth") %>% 
  mutate(iie_direction = 
           case_when(tr_med_direction == "increase" & med_out_direction == "positive" ~ "positive", 
                     tr_med_direction == "decrease" & med_out_direction == "negative" ~ "positive",
                     tr_med_direction == "decrease" & med_out_direction == "positive" ~ "negative", 
                     tr_med_direction == "increase" & med_out_direction == "negative" ~ "negative"))

saveRDS(cat_expected_iie_direction, here("results", "cat_expected_iie_direction.RDS"))

################################################################
# Filter for INTERGROWTH-21 results
################################################################

tr_med_results = readRDS(here("results", "cat_tr_med_results.RDS")) %>% 
  mutate(keep_tr_med = est > 1.1 | est < 0.9 | sig)

med_out_results = readRDS(here("ig_results", "cat_med_out_results.RDS")) %>% 
  mutate(keep_med_out = est > 1.1 | est < 0.9 | sig,
         curr_age = str_replace(curr_age, " months", "m"), 
         out = paste0(y, "_", curr_age))

cont_med_out_results = readRDS(here("ig_results", "cont_med_out_results.RDS")) %>% 
  mutate(keep_cont_med_out = abs(est) > 0.5 | sig) 


cat_filtered_df = tr_med_results %>% select(tr = x, med = y, keep_tr_med, contrast, gravidity, gender) %>% 
  inner_join(med_out_results %>% select(age = curr_age, med = x, out, keep_med_out, gravidity, gender), 
             by = c("med", "gravidity", "gender")) %>% 
  inner_join(filtered_mediators, by = c("med", "gravidity", "gender", "contrast")) %>% 
  filter(keep_tr_med & keep_med_out) %>% 
  arrange(out) %>% 
  distinct() %>% 
  filter(gravidity == "All", gender == "All")

cont_filtered_df = tr_med_results %>% select(tr = x, med = y, keep_tr_med, contrast, gravidity, gender) %>% 
  inner_join(cont_med_out_results %>% select(age, med = x, out = y, keep_cont_med_out, gravidity, gender), 
             by = c("med", "gravidity", "gender")) %>% 
  inner_join(filtered_mediators, by = c("med", "gravidity", "gender", "contrast")) %>% 
  filter(keep_tr_med & keep_cont_med_out) %>% 
  arrange(out) %>% 
  distinct() %>% 
  filter(age != "Birth")

saveRDS(cat_filtered_df %>% distinct(), here("ig_results", "vars_for_cat_mediation.RDS"))
saveRDS(cont_filtered_df %>% distinct(), here("ig_results", "vars_for_cont_mediation.RDS"))




