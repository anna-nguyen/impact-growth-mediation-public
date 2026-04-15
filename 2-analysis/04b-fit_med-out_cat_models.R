################################################################################
# @Description - Fits mediator-outcome models for categorical outcomes
#   (wasting onset, stunting) using negative binomial or robust Poisson
#   regression with sandwich variance, adjusting for treatment and covariates.
# @Inputs - 0-config.R
#   analysis_data/analysis_df_routine_quarterly.RDS (WHO)
#   analysis_data/ig_analysis_df_routine_quarterly.RDS (IG-21)
#   model_parameter_grids/cat_med_out_model_params.RDS
# @Outputs - results/cat_med_out_results.RDS (WHO results)
#   ig_results/cat_med_out_results.RDS (IG-21 results)
################################################################################
rm(list = ls())
source(here::here("0-config.R"))

for (run_ig21_analysis in c(TRUE, FALSE)) {
  if (run_ig21_analysis) {
    quarterly_data_filename = "ig_analysis_df_routine_quarterly.RDS"
    monthly_data_filename = "ig_analysis_df_routine_quarterly.RDS"
    
    results_folder = "ig_results"
    yname_list = c("first_stunted")
    age_list = c("Birth", "1-3", "4-6")
  } else {
    quarterly_data_filename = "analysis_df_routine_quarterly.RDS"
    monthly_data_filename = "analysis_df_routine_quarterly.RDS"
    
    
    results_folder = "results"
    yname_list = c("wasted_onset", "first_stunted")
    age_list = c("Birth", "1-3", "4-6", "7-9", "10-12")
  }
  
  fit_adj_cat_med_out_models = function(i) {
    args = cat_med_out_parameters[i, ]
    
    curr_age = args[[1]] %>% as.character()
    curr_age = if_else(str_detect(curr_age, "-"), paste0(curr_age, " months"), curr_age)
    cadence = args[[2]] %>% as.character()
    y_var = args[[3]] %>% as.character()
    x_var = args[[4]] %>% as.character()
    gravidity_var = args[[5]] %>% as.character()
    gender_var = args[[6]] %>% as.character()
  
  
    if (cadence == "quarterly"){
      df = readRDS(here::here("analysis_data", quarterly_data_filename)) %>% 
        mutate(age = age_groups) %>% 
        ungroup()
    } else {
      df = readRDS(here::here("analysis_data", monthly_data_filename)) %>% 
        mutate(age = age_in_months) %>% 
        ungroup()
    }
    
    filtered_data = df %>% filter(!!sym(glue("at_risk_{y_var}")), age == curr_age)
    
    screen_n_events = filtered_data %>% 
      filter(!is.na(!!sym(x_var))) %>% 
      group_by(!!sym(x_var)) %>% 
      summarize(n_events = sum(!!sym(y_var)))
    
    if (min(screen_n_events$n_events) == 0) {
      estimates_df = 
        data.frame(est = NA, ci_lb = NA, ci_ub = NA) %>% 
        exp() %>% 
        mutate(x = x_var, y = y_var, curr_age = curr_age, gravidity = gravidity_var, gender = gender_var, model = NA) %>%
        select(x, y, everything())
      
      return(estimates_df)
    }
    
    model_covars = covar_list[!(covar_list %in% c("gender", "graviddich"))]
    
    model_data = filtered_data %>%
      filter(complete.cases(filtered_data %>% select(DPSPtreatmentarm, x_var, y_var, gender, graviddich, all_of(model_covars)))) %>% 
      select(y_var, x_var, DPSPtreatmentarm, gender, graviddich, all_of(model_covars)) 
    
    columns_no_var = sapply(colnames(model_data), function(x) n_distinct(model_data[x]) == 1)
    model_covars = model_covars[!(model_covars %in% colnames(model_data)[columns_no_var])]
    
    formula_string = glue::glue("{y_var} ~ {x_var} + DPSPtreatmentarm + graviddich + gender + {paste0(model_covars, collapse = ' + ')}")
    
    if (gravidity_var != "All") {
      model_data = model_data %>% filter(graviddich == gravidity_var)
      formula_string = glue::glue("{y_var} ~ {x_var} + DPSPtreatmentarm + gender + {paste0(model_covars, collapse = ' + ')}")
    } 
    if (gender_var != "All") {
      model_data = model_data %>% filter(gender == gender_var)
      formula_string = glue::glue("{y_var} ~ {x_var} + DPSPtreatmentarm + graviddich  + {paste0(model_covars, collapse = ' + ')}")
    }
  
    fitted_model = tryCatch({
      glm.nb(formula = as.formula(formula_string), data = model_data)
    },
    error = function(e) {
      message("Negative binomial model failed to converge, attempting to fit robust Poisson")
      tryCatch({
        glm(formula = as.formula(formula_string),
            family = poisson(link = "log"),
            data = model_data)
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
    
    est_index = tryCatch({which(str_detect(names(coef(fitted_model)), x_var))}, 
                         error = function(e) {NA})
    
    est = tryCatch({est = coef(fitted_model)[[est_index]]},
                   error = function(e) {NA})
    
    if(is.na(est)) {
      ci = c(NA, NA)
    } else {
      se = sandwich(fitted_model)[est_index, est_index]
      
      ci = est + c(-1, 1) * qnorm(0.975) * sqrt(se)
    }
    
    estimates_df = 
      data.frame(est = est, ci_lb = ci[1], ci_ub = ci[2]) %>% 
      exp() %>% 
      mutate(x = x_var, y = y_var, curr_age = curr_age, gravidity = gravidity_var, gender = gender_var, model = model_type) %>%
      select(x, y, everything())
    
    return(estimates_df)
  } 
  
  cat_med_out_parameters = readRDS("model_parameter_grids/cat_med_out_model_params.RDS") %>% 
    select(-ArrayTaskID) %>% 
    filter(y_var %in% yname_list, curr_age %in% age_list)
  
  
  cat_med_out_results = lapply(1:nrow(cat_med_out_parameters), function(i) fit_adj_cat_med_out_models(i)) %>%
    bind_rows() %>% 
    mutate(sig = ci_lb > 1 | ci_ub < 1) 
  
  saveRDS(cat_med_out_results, here(results_folder, "cat_med_out_results.RDS"))
}

