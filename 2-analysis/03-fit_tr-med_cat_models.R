################################################################################
# @Description - Fits treatment-mediator models using negative binomial or
#   robust Poisson regression with sandwich variance to estimate the effect
#   of treatment arms on each mediator, stratified by gravidity and gender.
# @Inputs - 0-config.R
#   model_parameter_grids/cat_tr_med_model_params.RDS
#   analysis_data/analysis_df_routine_quarterly.RDS
# @Outputs - results/cat_tr_med_results.RDS
################################################################################
rm(list = ls())
source(here::here("0-config.R"))

cat_tr_med_parameters = readRDS(here("model_parameter_grids", "cat_tr_med_model_params.RDS")) %>% 
  select(-ArrayTaskID) 

fit_tr_med_models = function(i) {
  args = cat_tr_med_parameters[i, ]
  y_var = args[[1]] %>% as.character()
  gravidity_var = args[[2]] %>% as.character()
  gender_var = args[[3]] %>% as.character()
  contrast1 = args[[4]] %>% as.character()
  contrast2 = args[[5]] %>% as.character()
  x_var = "DPSPtreatmentarm"
  contrast = c(contrast1, contrast2)
  
  filtered_data = readRDS(here::here("analysis_data", "analysis_df_routine_quarterly.RDS")) %>% 
    filter(DPSPtreatmentarm %in% contrast) 

  if (gravidity_var != "All") {
    filtered_data = filtered_data %>% filter(graviddich == gravidity_var)
    formula_string = glue::glue("{y_var} ~ {x_var} + gender")
  } else if (gender_var != "All") {
    filtered_data = filtered_data %>% filter(gender == gender_var)
    formula_string = glue::glue("{y_var} ~ {x_var} + graviddich")
  } else {
    formula_string = glue::glue("{y_var} ~ {x_var} + graviddich + gender")
  }
  

  model_covars = covar_list[!(covar_list %in% c("gender", "graviddich"))]

  if (!is.null(model_covars)) {
    formula_string = paste0(formula_string, " + ", paste0(model_covars, collapse = " + "))
  }
  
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
      mutate(x = x_var, y = y_var, gravidity = gravidity_var, gender = gender_var, model = model_type, 
             contrast = glue::glue("{contrast1} vs {contrast2}")) %>%
      select(x, y, contrast, everything())
  
  return(estimates_df)
}

cat_tr_med_res = lapply(1:nrow(cat_tr_med_parameters), fit_tr_med_models) %>%
  bind_rows() %>% 
  mutate(sig = ci_lb > 1 | ci_ub < 1) 

saveRDS(cat_tr_med_res, "results/cat_tr_med_results.RDS")
