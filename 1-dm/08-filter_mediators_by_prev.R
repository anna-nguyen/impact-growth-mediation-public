################################################################################
# @Description - This file filters mediators by prevalence, removing those
#   with fewer than 20 cases per treatment contrast and stratification group.
# @Inputs - 0-config.R (sources configuration, file paths, and mediator_list)
#   - analysis_data/analysis_df_routine_quarterly.RDS (analysis data frame)
# @Outputs - results/mediators_filtered_for_low_prev.csv (excluded mediators)
#   - results/filtered_mediators_by_prev.RDS (retained mediators by contrast)
################################################################################
rm(list = ls())
source(here::here("0-config.R"))

# Filter for low mediator prevalence
mediator_df = readRDS(here::here("analysis_data", "analysis_df_routine_quarterly.RDS")) %>% 
  mutate(age = age_groups) %>% 
  ungroup() %>% 
  select(id, DPSPtreatmentarm, gravidity = graviddich, gender, any_of(mediator_list)) %>% 
  distinct() %>% 
  select(-id) 

find_contrast_prev = function(contrast) {
  print(contrast)
  mediator_df_filtered = mediator_df %>% filter(DPSPtreatmentarm %in% contrast)
  overall_n = mediator_df_filtered %>%
    select(any_of(mediator_list)) %>% 
    colSums(na.rm = T) 
  overall_n = data.frame(med = names(overall_n), n = as.numeric(overall_n)) %>% 
    mutate(gravidity = "All", gender = "All") %>% 
    select(med, gravidity, gender, n)
  
  gender_n = mediator_df_filtered %>% 
    select(-c(DPSPtreatmentarm, gravidity)) %>%
    group_by(gender) %>% 
    summarize_all(~sum(., na.rm = T)) %>% 
    pivot_longer(-gender, names_to = "med", values_to = "n") %>% 
    mutate(gravidity = "All") %>% 
    select(med, gravidity, gender, n)
  
  gravidity_n = mediator_df_filtered %>% 
    select(-c(DPSPtreatmentarm, gender)) %>%
    group_by(gravidity) %>% 
    summarize_all(~sum(., na.rm = T)) %>% 
    pivot_longer(-gravidity, names_to = "med", values_to = "n") %>% 
    mutate(gender = "All") %>% 
    select(med, gravidity, gender, n)
  
  all_mediator_ns = overall_n %>% 
    bind_rows(gender_n) %>% 
    bind_rows(gravidity_n) %>% 
    mutate(keep = n >= 20, 
           contrast = glue("{contrast[1]} vs {contrast[2]}")) %>% 
    select(contrast, everything())
  
  return(all_mediator_ns)
}

mediator_ns_by_contrast = 
  lapply(list(c("DP", "SP"), c("DP+SP", "SP"), c("DP+SP", "DP")),
         find_contrast_prev) %>% 
  bind_rows()

write.csv(mediator_ns_by_contrast %>% filter(!keep), here("results", "mediators_filtered_for_low_prev.csv"))

filtered_mediators = mediator_ns_by_contrast %>% filter(keep) %>% select(-n, -keep)
saveRDS(filtered_mediators, here("results", "filtered_mediators_by_prev.RDS"))
