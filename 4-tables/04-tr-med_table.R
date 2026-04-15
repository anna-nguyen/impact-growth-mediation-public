################################################################################
# @Description - Creates treatment-mediator effects table with prevalence
#   counts/percentages by arm and pairwise risk ratio estimates for
#   categorical mediators, stratified by overall, gravidity, and gender
# @Inputs - 0-config.R (sourced for global settings, mediator_list, and
#   mediator_labels_df)
#   results/filtered_mediators_by_prev.RDS (mediators filtered by prevalence)
#   results/cat_tr_med_results.RDS (treatment-mediator effect estimates)
#   analysis_data/analysis_df_routine_quarterly.RDS (main analysis dataset)
# @Outputs - tables/tr_med_effects_table.csv
################################################################################

rm(list = ls())
source(here::here("0-config.R"))

filtered_mediators = readRDS(here("results", "filtered_mediators_by_prev.RDS"))

tr_med_results = readRDS(here("results", "cat_tr_med_results.RDS")) %>% 
  format_mediators_for_plots(mediator_colname = "y") %>% 
  inner_join(filtered_mediators %>% rename(mediator = med), by = c("mediator", "gravidity", "gender", "contrast")) %>% 
  mutate(gravidity = factor(gravidity, levels = c("All", "Primigravida", "Multigravida")), 
         age = case_when(!str_detect(mediator, "child_anemia") ~ age, 
                         age == "2 months" ~ "1-3 months",
                         age == "6 months" ~ "4-6 months",
                         age == "13 months" ~ "10-12 months")) %>%
  filter(!(age %in% paste0(1:13, " months"))) %>% 
  mutate(age = str_replace(age, " months", "m"), 
         age = factor(age, levels = c("All", "1-3m", "4-6m", "7-9m", "10-12m")),
         across(where(is.numeric), sprintf, fmt = "%.2f"),
         est_formatted = glue("{est} ({ci_lb}, {ci_ub})"), 
         est_formatted = if_else(sig, paste0("*", est_formatted), est_formatted)) %>% 
  select(gravidity, gender, contrast, mediator, mediator_label = mediator_formatted_label, mediator_age, est_formatted) %>% 
  pivot_wider(names_from = contrast, values_from = est_formatted) %>% 
  arrange(gravidity, gender, mediator_label)

routine_measurements = readRDS(here::here("analysis_data", "analysis_df_routine_quarterly.RDS")) %>% 
  rename(gravidity = graviddich) %>% 
  select(id, DPSPtreatmentarm, gravidity, gender, all_of(mediator_list)) %>% 
  distinct()

format_tr_med_table = function(strat_var = "overall") {
  if(strat_var == "overall"){
    filtered_tr_med_effects = tr_med_results %>% filter(gender == "All", gravidity == "All")
  } else if (strat_var == "gravidity") {
    filtered_tr_med_effects = tr_med_results %>% filter(gender == "All", gravidity != "All")
  } else if (strat_var == "gender") { 
    filtered_tr_med_effects = tr_med_results %>% filter(gender != "All", gravidity == "All")
  }
  
  if (strat_var == "overall") {
    filter_by_n = routine_measurements %>% 
      group_by(DPSPtreatmentarm) %>% 
      summarize(across(all_of(mediator_list), sum, na.rm = T)) %>% 
      pivot_longer(cols = mediator_list, 
                   names_to = "mediator", 
                   values_to = "n") %>%
      pivot_wider(names_from = DPSPtreatmentarm, 
                  values_from = n) %>% 
      arrange(mediator) %>% 
      mutate(keep_dp_vs_sp = DP + SP >= 20, 
             keep_dpsp_vs_sp = `DP+SP` + SP >= 20,
             keep_dpsp_vs_dp = `DP+SP` + DP >= 20) %>% 
      select(mediator, starts_with("keep"))
    
    n_by_group = routine_measurements %>% 
      group_by(DPSPtreatmentarm) %>% 
      summarize(across(all_of(mediator_list), list(sum, mean), na.rm = T)) %>%
      mutate(across(ends_with("_2"), ~sprintf("%.1f", . * 100)))
    
    for (med in mediator_list) {
      n_by_group = n_by_group %>% 
        mutate(!!med := glue("{get(paste0(med, '_1'))} ({get(paste0(med, '_2'))}%)")) %>% 
        select(-all_of(paste0(med, "_1")), -all_of(paste0(med, "_2")))
    }
  
    n_by_group = n_by_group %>% 
      select(DPSPtreatmentarm, all_of(mediator_list)) %>% 
      pivot_longer(cols = mediator_list, 
                   names_to = "mediator", 
                   values_to = "cases_n_pct") %>%
      pivot_wider(names_from = DPSPtreatmentarm, 
                  values_from = cases_n_pct) %>% 
      mutate(mediator = factor(mediator, levels = mediator_labels_df %>% pull(original))) %>% 
      arrange(mediator)
    
    tr_med_effects = filtered_tr_med_effects %>% 
      full_join(filter_by_n, by = "mediator") %>% 
      mutate(`DP vs SP` = if_else(!keep_dp_vs_sp, NA, `DP vs SP`),
             `DP+SP vs SP` = if_else(!keep_dpsp_vs_sp, NA, `DP+SP vs SP`),
             `DP+SP vs DP` = if_else(!keep_dpsp_vs_dp, NA, `DP+SP vs DP`)) %>%
      arrange(mediator) %>% 
      select(-starts_with("keep"))
    
    return(n_by_group %>% full_join(tr_med_effects, by = c("mediator")) %>% 
             mutate(strat = "Overall") %>% 
             select(strat, mediator_label, mediator, mediator_age, everything(), -gravidity, -gender) %>%
             label_mediators(med_var = "mediator") %>%
             mutate(mediator_label = mediator_formatted_label) %>%
             select(-mediator_formatted_label, -original))
  } else {
    filter_by_n = routine_measurements %>% 
      group_by(DPSPtreatmentarm, !!sym(strat_var)) %>% 
      summarize(across(all_of(mediator_list), sum, na.rm = T)) %>% 
      pivot_longer(cols = mediator_list, 
                   names_to = "mediator", 
                   values_to = "n") %>%
      pivot_wider(names_from = DPSPtreatmentarm, 
                  values_from = n) %>% 
      arrange(mediator) %>% 
      mutate(keep_dp_vs_sp = DP + SP >= 20, 
             keep_dpsp_vs_sp = `DP+SP` + SP >= 20,
             keep_dpsp_vs_dp = `DP+SP` + DP >= 20) %>% 
      select(strat = !!sym(strat_var), mediator, starts_with("keep"))
    
    n_by_group = routine_measurements %>% 
      group_by(DPSPtreatmentarm, !!sym(strat_var)) %>% 
      summarize(across(all_of(mediator_list), list(sum, mean), na.rm = T)) %>%
      mutate(across(ends_with("_2"), ~sprintf("%.1f", . * 100)),
             strat = !!sym(strat_var))
    
    for (med in mediator_list) {
      n_by_group = n_by_group %>% 
        mutate(!!med := glue("{get(paste0(med, '_1'))} ({get(paste0(med, '_2'))}%)")) %>% 
        select(-all_of(paste0(med, "_1")), -all_of(paste0(med, "_2")))
    }
    
    n_by_group = n_by_group %>% 
      select(DPSPtreatmentarm, strat, all_of(mediator_list)) %>% 
      pivot_longer(cols = mediator_list, 
                   names_to = "mediator", 
                   values_to = "cases_n_pct") %>%
      pivot_wider(names_from = DPSPtreatmentarm, 
                  values_from = cases_n_pct) %>% 
      mutate(mediator = factor(mediator, levels = mediator_labels_df %>% pull(original))) %>% 
      arrange(mediator)
    
    tr_med_effects = filtered_tr_med_effects %>% 
      mutate(strat = !!sym(strat_var)) %>% 
      full_join(filter_by_n, by = c("mediator", "strat")) %>% 
      mutate(`DP vs SP` = if_else(!keep_dp_vs_sp, NA, `DP vs SP`),
             `DP+SP vs SP` = if_else(!keep_dpsp_vs_sp, NA, `DP+SP vs SP`),
             `DP+SP vs DP` = if_else(!keep_dpsp_vs_dp, NA, `DP+SP vs DP`)) %>%
      arrange(strat, mediator) %>% 
      select(-starts_with("keep"))
    

    
    return (
      n_by_group %>% 
        full_join(tr_med_effects, by = c("mediator", "strat")) %>%
        select(strat, mediator, mediator_label, mediator_age, everything(), -gravidity, -gender) %>%
        label_mediators(med_var = "mediator") %>%
        mutate(mediator_label = mediator_formatted_label) %>%
        select(-mediator_formatted_label, -original)
      )
  }
  
}

age_levels = c(NA, "", "1-3 months", "4-6 months" , "7-9 months", "10-12 months", "2 months", "6 months", "13 months")
strat_levels = c("Overall", "Primigravida", "Multigravida", "Female", "Male")

all_tr_med_est = lapply(c("overall", "gravidity", "gender"), format_tr_med_table) %>% 
  bind_rows() %>% 
  mutate(mediator_age = if_else(mediator_age == "All", "", mediator_age), 
         mediator_age = if_else(is.na(mediator_age), str_extract(mediator_label, "\\(([^)]+)\\)") %>% str_remove("\\(") %>% str_remove("\\)"), mediator_age), 
         mediator_age = if_else(is.na(mediator_age), "", mediator_age), 
         mediator_age = factor(mediator_age, levels = age_levels), 
         strat = factor(strat, levels = strat_levels)) %>% 
  filter(mediator_age != "10-12 months") %>% 
  arrange(strat, mediator_label, mediator_age) %>% 
  mutate(mediator_label = str_remove(mediator_label, "\\(.+\\)")) %>% 
  select(strat, mediator_label, mediator_age, `DP+SP`, DP, SP, `DP+SP vs SP`, `DP+SP vs DP`, `DP vs SP`) 
  

write_csv(all_tr_med_est, here("tables", "tr_med_effects_table.csv"))
