################################################################################
# @Description - Creates treatment-outcome tables for categorical outcomes
#   (wasting onset and first stunting) with incidence counts/percentages
#   by arm and pairwise risk ratio estimates, stratified by overall,
#   gravidity, and gender
# @Inputs - analysis_data/analysis_df_routine_quarterly.RDS (main analysis dataset)
#   results/cat_tr_out_results.RDS (categorical treatment-outcome results)
# @Outputs - results/wasting_cat_tr_out_effects_table.csv
#   results/stunting_cat_tr_out_effects_table.csv
################################################################################

routine_measurements = readRDS(here::here("analysis_data", "analysis_df_routine_quarterly.RDS")) %>% 
  rename(gravidity = graviddich)
cat_tr_out_effects = readRDS("results/cat_tr_out_results.RDS")

format_cat_tr_out_table = function(strat_var = "overall") {
  if(strat_var == "overall"){
    filtered_cat_tr_out_effects = cat_tr_out_effects %>% filter(gender == "All", gravidity == "All")
  } else if (strat_var == "gravidity") {
    filtered_cat_tr_out_effects = cat_tr_out_effects %>% filter(gender == "All", gravidity != "All")
  } else if (strat_var == "gender") { 
    filtered_cat_tr_out_effects = cat_tr_out_effects %>% filter(gender != "All", gravidity == "All")
  }
  
  if (strat_var == "overall") {
    filter_by_n = routine_measurements %>% 
      group_by(DPSPtreatmentarm, age_groups) %>% 
      summarize(wasted_onset = sum(wasted_onset, na.rm = T),
                first_stunted = sum(first_stunted, na.rm = T)) %>% 
      pivot_longer(cols = c(wasted_onset, first_stunted), 
                   names_to = "outcome", 
                   values_to = "n") %>%
      pivot_wider(names_from = DPSPtreatmentarm, 
                  values_from = n) %>% 
      arrange(outcome) %>% 
      mutate(keep_dp_vs_sp = DP + SP >= 20, 
             keep_dpsp_vs_sp = `DP+SP` + SP >= 20,
             keep_dpsp_vs_dp = `DP+SP` + DP >= 20) %>% 
      select(age_groups, outcome, starts_with("keep"))
    
    n_by_group = routine_measurements %>% 
      group_by(DPSPtreatmentarm, age_groups) %>% 
      summarize(n_wasted = sum(wasted_onset, na.rm = T),
                n_at_risk_wasted = sum(at_risk_wasted_onset, na.rm = T),
                n_stunted = sum(first_stunted, na.rm = T),
                n_at_risk_stunted = sum(at_risk_first_stunted, na.rm = T)) %>%
      mutate(inc_wasted = n_wasted / n_at_risk_wasted * 100,
             inc_stunted = n_stunted / n_at_risk_stunted * 100, 
             across(starts_with("inc_"), sprintf, fmt = "%.1f"), 
             first_stunted = glue("{n_stunted} ({inc_stunted}%)"),
             wasted_onset = glue("{n_wasted} ({inc_wasted}%)")) %>% 
      select(DPSPtreatmentarm, age_groups, wasted_onset, first_stunted) %>% 
      pivot_longer(cols = c(wasted_onset, first_stunted), 
                   names_to = "outcome", 
                   values_to = "cases_n_pct") %>%
      pivot_wider(names_from = DPSPtreatmentarm, 
                  values_from = cases_n_pct) %>% 
      arrange(outcome)
    
    tr_out_effects = filtered_cat_tr_out_effects %>% 
      mutate(across(where(is.numeric), ~ sprintf("%.2f", .)), 
             est = glue("{est} ({ci_lb}, {ci_ub})"), 
             est = if_else(sig, paste0("*", est), est)) %>% 
      select(outcome = y, contrast, est, age_groups = age) %>%
      pivot_wider(names_from = contrast, 
                  values_from = est) %>% 
      full_join(filter_by_n, by = c("age_groups", "outcome")) %>% 
      mutate(`DP vs SP` = if_else(!keep_dp_vs_sp, NA, `DP vs SP`),
             `DP+SP vs SP` = if_else(!keep_dpsp_vs_sp, NA, `DP+SP vs SP`),
             `DP+SP vs DP` = if_else(!keep_dpsp_vs_dp, NA, `DP+SP vs DP`)) %>%
      arrange(outcome) %>% 
      select(-starts_with("keep"))
    
    return(n_by_group %>% full_join(tr_out_effects, by = c("age_groups", "outcome")) %>% 
             mutate(strat = "Overall") %>% 
             select(strat, everything())
           )
  } else {
    filter_by_n = routine_measurements %>% 
      group_by(DPSPtreatmentarm, age_groups, !!sym(strat_var)) %>% 
      summarize(wasted_onset = sum(wasted_onset, na.rm = T),
                first_stunted = sum(first_stunted, na.rm = T)) %>% 
      pivot_longer(cols = c(wasted_onset, first_stunted), 
                   names_to = "outcome", 
                   values_to = "n") %>%
      pivot_wider(names_from = DPSPtreatmentarm, 
                  values_from = n) %>% 
      arrange(outcome) %>% 
      mutate(keep_dp_vs_sp = DP + SP >= 20, 
             keep_dpsp_vs_sp = `DP+SP` + SP >= 20,
             keep_dpsp_vs_dp = `DP+SP` + DP >= 20) %>% 
      select(age_groups, strat = !!sym(strat_var), outcome, starts_with("keep"))
    
    n_by_group = routine_measurements %>% 
      group_by(DPSPtreatmentarm, age_groups, !!sym(strat_var)) %>% 
      summarize(n_wasted = sum(wasted_onset, na.rm = T),
                n_at_risk_wasted = sum(at_risk_wasted_onset, na.rm = T),
                n_stunted = sum(first_stunted, na.rm = T),
                n_at_risk_stunted = sum(at_risk_first_stunted, na.rm = T)) %>%
      mutate(inc_wasted = n_wasted / n_at_risk_wasted * 100,
             inc_stunted = n_stunted / n_at_risk_stunted * 100, 
             across(starts_with("inc_"), sprintf, fmt = "%.1f"), 
             first_stunted = glue("{n_stunted} ({inc_stunted}%)"),
             wasted_onset = glue("{n_wasted} ({inc_wasted}%)")) %>% 
      select(DPSPtreatmentarm, strat = !!sym(strat_var), age_groups, wasted_onset, first_stunted) %>% 
      pivot_longer(cols = c(wasted_onset, first_stunted), 
                   names_to = "outcome", 
                   values_to = "cases_n_pct") %>%
      pivot_wider(names_from = DPSPtreatmentarm, 
                  values_from = cases_n_pct) %>% 
      arrange(outcome, strat)
    
    tr_out_effects = filtered_cat_tr_out_effects %>% 
      mutate(across(where(is.numeric), ~ sprintf("%.2f", .)), 
             est = glue("{est} ({ci_lb}, {ci_ub})"), 
             est = if_else(sig, paste0("*", est), est)) %>% 
      select(outcome = y, contrast, est, age_groups = age, strat = !!sym(strat_var)) %>%
      pivot_wider(names_from = contrast, 
                  values_from = est) %>% 
      full_join(filter_by_n, by = c("age_groups", "outcome", "strat")) %>% 
      mutate(`DP vs SP` = if_else(!keep_dp_vs_sp, NA, `DP vs SP`),
             `DP+SP vs SP` = if_else(!keep_dpsp_vs_sp, NA, `DP+SP vs SP`),
             `DP+SP vs DP` = if_else(!keep_dpsp_vs_dp, NA, `DP+SP vs DP`)) %>%
      arrange(outcome, strat) %>% 
      select(-starts_with("keep"))
    
    return(n_by_group %>% full_join(tr_out_effects, by = c("age_groups", "outcome", "strat")))
  }

}




all_tr_out_est = lapply(c("overall", "gravidity", "gender"), format_cat_tr_out_table) %>% 
  bind_rows()

write_csv(all_tr_out_est %>% filter(outcome == "wasted_onset") %>% select(-outcome), "results/wasting_cat_tr_out_effects_table.csv")
write_csv(all_tr_out_est %>% filter(outcome == "first_stunted") %>% select(-outcome), "results/stunting_cat_tr_out_effects_table.csv")

