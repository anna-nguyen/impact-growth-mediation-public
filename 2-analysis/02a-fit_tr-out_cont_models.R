################################################################################
# @Description - Fits treatment-outcome GLMs for continuous outcomes (LAZ, WLZ)
#   to estimate mean differences by treatment arm, stratified by gravidity and
#   gender. Runs for both WHO and INTERGROWTH-21 z-scores.
# @Inputs - 0-config.R
#   data/indiv_covars.RDS, data/missing_data_ids.RDS
#   data/routine_growth_measures_with_zscores.RDS (WHO)
#   data/ig_routine_growth_measures_with_zscores.RDS (IG-21)
#   analysis_data/analysis_df_routine_quarterly.RDS (WHO quarterly)
#   analysis_data/analysis_df_routine_monthly.RDS (WHO monthly)
#   analysis_data/ig_analysis_df_routine_quarterly.RDS (IG-21 quarterly)
#   analysis_data/ig_analysis_df_routine_monthly.RDS (IG-21 monthly)
#   model_parameter_grids/cont_tr_out_model_params.RDS
# @Outputs - results/cont_outcome_diff_by_age.RDS (WHO results)
#   ig_results/cont_outcome_diff_by_age.RDS (IG-21 results)
################################################################################
rm(list = ls())
source(here::here("0-config.R"))

indiv_df = readRDS(here::here("data", "indiv_covars.RDS"))
missing_data_ids = readRDS(here::here("data", "missing_data_ids.RDS"))

for (run_ig21_analysis in c(TRUE, FALSE)) {
  if (run_ig21_analysis) {
    routine_measures_with_zscores = readRDS(here::here("data", "ig_routine_growth_measures_with_zscores.RDS")) 
    
    quarterly_data = readRDS(here::here("analysis_data", "ig_analysis_df_routine_quarterly.RDS")) %>% 
      mutate(age = age_groups) %>% 
      ungroup()
    
    monthly_data = readRDS(here::here("analysis_data", "ig_analysis_df_routine_monthly.RDS")) %>% 
      mutate(age = age_in_months) %>% 
      ungroup()
    
    results_folder = "ig_results"
    yname_list = c("laz")
    age_list = c("Birth", "1-3 months", "4-6 months")
  } else {
    routine_measures_with_zscores = readRDS(here::here("data", "routine_growth_measures_with_zscores.RDS")) 
    
    quarterly_data = readRDS(here::here("analysis_data", "analysis_df_routine_quarterly.RDS")) %>% 
      mutate(age = age_groups) %>% 
      ungroup()
    
    monthly_data = readRDS(here::here("analysis_data", "analysis_df_routine_monthly.RDS")) %>% 
      mutate(age = age_in_months) %>% 
      ungroup()
    
    results_folder = "results"
    yname_list = c("laz", "wlz", "laz_velo", "wlz_velo")
    age_list = c("Birth", "1-3 months", "4-6 months", "7-9 months", "10-12 months")
  }
  
  fit_glm = function(curr_age, cadence, y_var, x_var = "DPSPtreatmentarm", gravidity_var = "All", gender_var = "All", contrast1, contrast2) { 
    if (cadence == "quarterly"){
      data = quarterly_data
    } else {
      data = monthly_data
    }
    
    data = data %>% filter(DPSPtreatmentarm %in% c(contrast1, contrast2), age == curr_age) %>% droplevels()
    model_covars = covar_list
    
    if (gravidity_var != "All") {
      data = data %>% filter(graviddich == as.character(gravidity_var))
      model_covars = model_covars[model_covars != "graviddich"]
  
    } 
    if (gender_var != "All") {
      data = data %>% filter(gender == as.character(gender_var))
      model_covars = model_covars[model_covars != "gender"]
      
    }
    
    formula_string = glue::glue("{y_var} ~ {x_var} + {paste0(model_covars, collapse = ' + ')}")
    
    glm_fit = glm(as.formula(formula_string),
                  data = data,
                  family = gaussian)
    
    est = coef(glm_fit)[2] %>% as.numeric()
    ci = confint(glm_fit)[2, ] %>% as.numeric()
    
    # Treatment effect at specific time
    mean_diffs = 
      data.frame(est = est, ci_lb = ci[1], ci_ub = ci[2]) %>% 
      mutate(contrast = glue::glue("{contrast1} vs {contrast2}"), 
             age = curr_age, cadence = cadence,
             outcome = y_var, x_var = x_var, gravidity = gravidity_var, gender = gender_var) %>% 
      select(age, cadence, outcome, x_var, contrast, gravidity, gender, everything())
    
    return(mean_diffs)
  }
  
  filtered_params = readRDS("model_parameter_grids/cont_tr_out_model_params.RDS") %>% 
    mutate(curr_age = if_else(str_detect(curr_age, "-"), paste0(curr_age, " months"), curr_age)) %>% 
    filter(!(str_detect(y_var, "velo") &(curr_age %in% c("0", "Birth"))), 
           cadence == "quarterly",
           y_var %in% yname_list, curr_age %in% age_list)
  
  mean_diffs = 
    lapply(1:nrow(filtered_params),
           function(i) 
             fit_glm(curr_age = filtered_params$curr_age[i],
                     cadence = filtered_params$cadence[i],
                     y_var = filtered_params$y_var[i],
                     x_var = "DPSPtreatmentarm",
                     contrast1 = filtered_params$contrast1[i],
                     contrast2 = filtered_params$contrast2[i],
                     gravidity_var = filtered_params$gravidity[i], 
                     gender_var = filtered_params$gender[i])) %>% 
    bind_rows() %>% 
    mutate(sig_diff = ci_lb >= 0 | ci_ub <= 0)
  
  saveRDS(mean_diffs, here::here(results_folder, "cont_outcome_diff_by_age.RDS"))
}

