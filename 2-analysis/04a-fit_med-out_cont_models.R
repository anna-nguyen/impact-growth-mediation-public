################################################################################
# @Description - Fits mediator-outcome GLMs for continuous outcomes (LAZ, WLZ)
#   to estimate adjusted associations between each mediator and z-score
#   outcomes, controlling for treatment and covariates.
# @Inputs - 0-config.R
#   analysis_data/analysis_df_routine_quarterly.RDS (WHO quarterly)
#   analysis_data/analysis_df_routine_monthly.RDS (WHO monthly)
#   analysis_data/ig_analysis_df_routine_quarterly.RDS (IG-21 quarterly)
#   analysis_data/ig_analysis_df_routine_monthly.RDS (IG-21 monthly)
#   model_parameter_grids/cont_med_out_model_params.RDS
# @Outputs - results/cont_med_out_results.RDS (WHO results)
#   ig_results/cont_med_out_results.RDS (IG-21 results)
################################################################################
rm(list = ls())
source(here::here("0-config.R"))

for (run_ig21_analysis in c(TRUE, FALSE)) {
  if (run_ig21_analysis) {
    quarterly_data_filename = here::here("analysis_data", "ig_analysis_df_routine_quarterly.RDS")
    monthly_data_filename = here::here("analysis_data", "ig_analysis_df_routine_monthly.RDS")
  
    results_folder = "ig_results"
    yname_list = c("laz")
    age_list = c("Birth", "1-3", "4-6")
  } else {
    quarterly_data_filename = here::here("analysis_data", "analysis_df_routine_quarterly.RDS")
    monthly_data_filename = here::here("analysis_data", "analysis_df_routine_monthly.RDS")
    
    results_folder = "results"
    yname_list = c("laz", "wlz")
    age_list = c("Birth", "1-3", "4-6", "7-9", "10-12")
  }
  
  fit_adj_diff_cont_med_out_models = function(i) {
    print(i)
    args = cont_med_out_parameters[i, ]
  
    curr_age = args[[1]]
    curr_age = if_else(str_detect(curr_age, "-"), paste0(curr_age, " months"), curr_age)
    cadence = args[[2]] %>% as.character()
    y_var = args[[3]] %>% as.character()
    x_var = args[[4]] %>% as.character()
    gravidity_var = args[[5]] %>% as.character()
    gender_var = args[[6]] %>% as.character()
  
    if (cadence == "quarterly"){
      data = readRDS(quarterly_data_filename) %>% 
        mutate(age = age_groups) %>% 
        ungroup()
    } else {
      data = readRDS(monthly_data_filename) %>% 
        mutate(age = age_in_months) %>% 
        ungroup()
    }
    
    filtered_data = data %>% filter(age == curr_age) %>% droplevels()
    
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
      formula_string = glue::glue("{y_var} ~ {x_var} + DPSPtreatmentarm + graviddich + {paste0(model_covars, collapse = ' + ')}")
    }
    
    glm_fit = glm(as.formula(formula_string),
                  data = model_data,
                  family = gaussian)
    
    est = coef(glm_fit)[2] %>% as.numeric()
    ci = confint(glm_fit)[2, ] %>% as.numeric()
    
    # Treatment effect at specific time
    mean_diffs = 
      data.frame(est = est, ci_lb = ci[1], ci_ub = ci[2]) %>% 
      mutate(age = curr_age, cadence = cadence,
             y = y_var, x = x_var, gravidity = gravidity_var, gender = gender_var) %>% 
      select(age, cadence, y, x, gravidity, gender, everything())
      
    return(mean_diffs)
  }
  
  
  cont_med_out_parameters = readRDS("model_parameter_grids/cont_med_out_model_params.RDS") %>% 
    select(-ArrayTaskID) %>% 
    filter(y_var %in% yname_list, curr_age %in% age_list)
  
  cont_med_out_results = lapply(1:nrow(cont_med_out_parameters),
                        function(i) fit_adj_diff_cont_med_out_models(i)) %>%
    bind_rows() %>% 
    mutate(sig = ci_lb > 0 | ci_ub < 0) 
  
  saveRDS(cont_med_out_results, here(results_folder, "cont_med_out_results.RDS"))
}

