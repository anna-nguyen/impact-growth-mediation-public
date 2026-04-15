################################################################################
# @Description - Estimates mean LAZ/WLZ trajectories by age using GAM models
#   with bootstrapped confidence intervals, stratified by treatment arm,
#   gravidity, and gender. Runs for both WHO and INTERGROWTH-21 z-scores.
# @Inputs - 0-config.R
#   analysis_data/analysis_df_routine_monthly.RDS (WHO z-scores)
#   analysis_data/ig_analysis_df_routine_monthly.RDS (IG-21 z-scores)
# @Outputs - results/fitted_gams_zscores.RDS (WHO results)
#   ig_results/fitted_gams_zscores.RDS (IG-21 results)
################################################################################
rm(list = ls())
source(here::here("0-config.R"))

for (run_ig21_analysis in c(TRUE, FALSE)) {
  set.seed(0)
  
  if (run_ig21_analysis) {
    growth_df_filename = here::here("analysis_data", "ig_analysis_df_routine_monthly.RDS")
    results_folder = "ig_results"
    yname_list = c("laz")
    gam_k = 6
  } else {
    growth_df_filename = here::here("analysis_data", "analysis_df_routine_monthly.RDS")
    results_folder = "results" 
    yname_list = c("laz", "wlz")
    gam_k = 10
  }
  
  routine_measures_with_zscores = readRDS(growth_df_filename) %>% 
    mutate(age = age_in_months) %>% 
    ungroup() %>% 
    filter(age > 0) %>% 
    mutate(wealthcat = case_when(wealthcat == 1 ~ "Poorest",
                                 wealthcat == 2~ "Middle",
                                 wealthcat == 3 ~ "Least Poor"), 
           watercat = if_else(housetype == 1, "Improved", "Unimproved"), 
           sanitationcat = if_else(housetype == 1, "Improved", "Unimproved"),
           housetype = if_else(housetype == 1, "Modern", "Traditional"), 
           sickletr = case_when(sickletr == 1 ~ "HbAA", 
                                sickletr == 2 ~ "HbAS", 
                                sickletr == 3 ~ "HbSS"))
  
  fit_gam_DPSP = function(data, yname, gravidity_var = "All", gender_var = "All", 
                          seperate_tr_models = TRUE) {
    
    model_covars = covar_list
    
    if (gravidity_var != "All") {
      data = data %>% filter(graviddich == gravidity_var)
      model_covars = model_covars[model_covars != "graviddich"]
    }
    if (gender_var != "All") {
      data = data %>% filter(gender == gender_var)
      model_covars = model_covars[model_covars != "gender"]
    }
    
    fit_tr_specific_gam = function(boot_df, tr_arm) {
      formula_str = glue::glue("{yname} ~ s(age_in_months, k = {gam_k})")
      
      columns_no_var = sapply(colnames(boot_df), function(x) n_distinct(boot_df[x]) == 1)
      model_covars = model_covars[!(model_covars %in% colnames(boot_df)[columns_no_var])]
      
      if (!is.null(model_covars)) {
        formula_str = paste0(formula_str, " + ", paste0(model_covars, collapse = " + "))
      }
      
      formula_gamm4 = as.formula(formula_str)
      
      gam_fit <- mgcv::gam(
        formula_gamm4,
        random = list(id = ~1),
        data = boot_df,
        family = gaussian(),
        method = "REML"
      )
      
      predicted_vals = predict(gam_fit, boot_df)
      
      fitted_values = boot_df %>% 
        select(id, age_in_months) %>% 
        mutate(pred_vals = predicted_vals) %>% 
        group_by(age_in_months) %>% 
        summarize(mean_val = mean(pred_vals)) %>% 
        mutate(tr = tr_arm)
      
      return(fitted_values) 
    }
    
    fit_bootstrap_gams = function(tr_arm){
      
      filtered_df = data %>% filter(DPSPtreatmentarm == tr_arm, !!sym(yname) != -Inf) 
      child_ids = filtered_df %>% select(id) %>% distinct()
      
      boot_results_df = 
        future_map_dfr(
          1:1000,
          ~fit_tr_specific_gam(filtered_df %>%
                                 inner_join(child_ids %>% slice_sample(n = nrow(.), replace = TRUE), by = "id", relationship = "many-to-many"),
                               tr_arm),
          .options = furrr_options(seed = TRUE, 
                                   globals = c("gam_k", "fit_tr_specific_gam", "filtered_df", "yname", "child_ids", "tr_arm", "model_covars"), 
                                   packages = c("tidyverse", "mgcv"))
        )
      
      est_boot_df = boot_results_df %>% 
        group_by(tr, age_in_months) %>% 
        summarize(est = mean(mean_val, na.rm = T), 
                  se = sd(mean_val, na.rm = T)/sqrt(1000),
                  ci_lb = quantile(mean_val, probs = 0.025, na.rm = T), 
                  ci_ub = quantile(mean_val, probs = 0.975, na.rm = T), 
                  .groups = "drop") 
      
      return(est_boot_df)
    }
    
    fitted_values = lapply(c("SP", "DP", "DP+SP"), fit_bootstrap_gams) %>% 
      bind_rows() %>% 
      mutate(gravidity = gravidity_var, gender = gender_var, 
             outcome = yname)
    
    return(fitted_values)
  }
  
  gravidity_list = c("All", routine_measures_with_zscores %>% pull(graviddich) %>% as.character() %>% unique())
  gender_list = c("All", routine_measures_with_zscores %>% pull(gender) %>% as.character() %>% unique())
  
  all_gam_params = expand.grid(yname = yname_list, gravidity = gravidity_list, gender = gender_list) %>%
    mutate_all(~as.character(.)) %>% 
    filter(!(gravidity != "All" & gender != "All"))
  
  tictoc::tic()
  plan(multisession, workers = 6)
  
  full_adj_zscore_gams_estimates = 
    lapply(1:nrow(all_gam_params),
           function(i) {
             print(i)
             fit_gam_DPSP(data = routine_measures_with_zscores, 
                          yname = all_gam_params$yname[i], 
                          gravidity_var = all_gam_params$gravidity[i], 
                          gender_var = all_gam_params$gender[i])}) %>% 
    bind_rows()
  
  tictoc::toc()
  plan(sequential)
  
  saveRDS(full_adj_zscore_gams_estimates, 
          here::here(results_folder, "fitted_gams_zscores.RDS"))
}

  
  
  
