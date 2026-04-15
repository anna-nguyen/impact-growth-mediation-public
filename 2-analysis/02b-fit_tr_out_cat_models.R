################################################################################
# @Description - Fits treatment-outcome models for categorical outcomes
#   (wasting onset, stunting) using negative binomial or robust Poisson
#   regression with sandwich variance, stratified by gravidity and gender.
# @Inputs - 0-config.R
#   analysis_data/analysis_df_routine_quarterly.RDS (WHO)
#   analysis_data/ig_analysis_df_routine_quarterly.RDS (IG-21)
#   model_parameter_grids/cat_tr_out_model_params.RDS
# @Outputs - results/cat_tr_out_results.RDS (WHO results)
#   ig_results/cat_tr_out_results.RDS (IG-21 results)
################################################################################
rm(list = ls())
source(here::here("0-config.R"))

for (run_ig21_analysis in c(TRUE, FALSE)) {
  if (run_ig21_analysis) {
    growth_df_filepath = here::here("analysis_data", "ig_analysis_df_routine_quarterly.RDS")
    results_folder = "ig_results"
    yname_list = c("first_stunted")
    age_list = c("Birth", "1-3", "4-6")
  } else {
    growth_df_filepath = here::here("analysis_data", "analysis_df_routine_quarterly.RDS")
    results_folder = "results"
    yname_list = c("wasted_onset", "first_stunted")
    age_list = c("Birth", "1-3", "4-6", "7-9", "10-12")
  }
  
  
  fit_cat_tr_out_models = function(i) {
    args = cat_tr_out_parameters[i, ]
    curr_age = args[[1]] %>% as.character()
    curr_age = if_else(curr_age != "Birth", paste0(curr_age, " months"), curr_age)
    y_var = args[[3]] %>% as.character()
    gravidity_var = args[[4]] %>% as.character()
    gender_var = args[[5]] %>% as.character()
    contrast1 = args[[6]] %>% as.character()
    contrast2 = args[[7]] %>% as.character()
    x_var = "DPSPtreatmentarm"
    contrast = c(contrast1, contrast2)
    
    at_risk_var = paste0("at_risk_", y_var)
    filtered_data = readRDS(growth_df_filepath) %>% 
      filter(DPSPtreatmentarm %in% contrast, age_groups == curr_age, !!sym(at_risk_var))
    
    model_covars = covar_list
    
    if (gravidity_var != "All") {
      filtered_data = filtered_data %>% filter(graviddich == gravidity_var)
      model_covars = model_covars[model_covars != "graviddich"]
    } else if (gender_var != "All") {
      filtered_data = filtered_data %>% filter(gender == gender_var)
      model_covars = model_covars[model_covars != "gender"]
    } 
    
    formula_string = glue::glue("{y_var} ~ {x_var} + {paste0(model_covars, collapse = ' + ')}")
    
    fitted_model = tryCatch({
      glm.nb(formula = as.formula(formula_string), data = filtered_data)
    },
    error = function(e) {
      message("Negative binomial model failed to converge, attempting to fit robust Poisson")
      tryCatch({
        glm(formula = as.formula(formula_string),
            family = poisson(link = "log"),
            data = filtered_data)
      },
      error = function(e) {
        message("Both negative binomial and robust poisson failed")
        NA
      })
    }
    )
    
    if (length(fitted_model) == 1) {
      model_type = NA
    } else{
      model_type = as.character(fitted_model$call)[1]
      model_type = ifelse(model_type == "glm.nb", "Negative Binomial", "Robust Poisson")
    }
    
    est = tryCatch({est = coef(fitted_model) %>% pluck(glue::glue("DPSPtreatmentarm{contrast1}"))},
                   error = function(e) {NA})
    
    if(is.na(est)) {
      ci = c(NA, NA)
    } else {
      se = sandwich(fitted_model)[glue::glue("DPSPtreatmentarm{contrast1}"), glue::glue("DPSPtreatmentarm{contrast1}")]
      
      ci = est + c(-1, 1) * qnorm(0.975) * sqrt(se)
    }
    
    estimates_df = 
      data.frame(est = est, ci_lb = ci[1], ci_ub = ci[2]) %>% 
      exp() %>% 
      mutate(age = curr_age, x = x_var, y = y_var, gravidity = gravidity_var, gender = gender_var, model = model_type, 
             contrast = glue::glue("{contrast1} vs {contrast2}")) %>%
      select(x, y, contrast, everything())
    
    return(estimates_df)
  }
  
  cat_tr_out_parameters = readRDS(here("model_parameter_grids", "cat_tr_out_model_params.RDS")) %>% 
    select(-ArrayTaskID) %>% 
    filter(y_var %in% yname_list, curr_age %in% age_list)
  
  res = lapply(1:nrow(cat_tr_out_parameters), fit_cat_tr_out_models) %>%
    bind_rows() %>% 
    mutate(sig = ci_lb > 1 | ci_ub < 1) 
  
  saveRDS(res, here::here(results_folder, "cat_tr_out_results.RDS"))
}
