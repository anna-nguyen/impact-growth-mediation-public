################################################################################
# @Description - Estimates individual indirect effects for continuous outcomes
#   (LAZ, WLZ) via causal mediation analysis using the crumble package with
#   an ensemble of machine learning learners. Runs in parallel for each
#   mediator-outcome pair, for both WHO and IG-21 z-scores.
# @Inputs - 0-config.R
#   analysis_data/analysis_df_routine_quarterly.RDS (WHO)
#   analysis_data/ig_analysis_df_routine_quarterly.RDS (IG-21)
#   results/vars_for_cont_mediation.RDS (WHO filtered mediator-outcome pairs)
#   ig_results/vars_for_cont_mediation.RDS (IG-21 filtered pairs)
# @Outputs - results/cont-mediation/cont_mediation_effects_task_{i}.RDS
#   results/cont-mediation/all_continuous_mediation_results.RDS
#   ig_results/cont-mediation/cont_mediation_effects_task_{i}.RDS
#   ig_results/cont-mediation/all_continuous_mediation_results.RDS
################################################################################
rm(list = ls())
source("0-config.R")

n_cores = parallel::detectCores() - 4
cont_med_dir = "cont-mediation"

for (run_ig21_analysis in c(TRUE, FALSE)){
  cl = makeCluster(n_cores)
  registerDoParallel(cl)
  
  if (run_ig21_analysis) {
    data_file = "ig_analysis_df_routine_quarterly.RDS"
    results_dir = "ig_results"
  } else {
    data_file = "analysis_df_routine_quarterly.RDS"
    results_dir = "results"
  }
  
  raw_df = readRDS(here::here("analysis_data", data_file)) %>% 
    mutate(age = age_groups, 
           age = str_replace(age, " months", "m"),
           age = str_replace(age, "-", "to")) %>% 
    ungroup()
  
  zscores_by_age = raw_df %>% 
    select(id, age_groups, wlz, laz) %>% 
    mutate(age_groups = case_when(age_groups == "Birth" ~ "birth",
                                  age_groups == "1-3 months" ~ "1to3m",
                                  age_groups == "4-6 months" ~ "4to6m",
                                  age_groups == "7-9 months" ~ "7to9m",
                                  age_groups == "10-12 months" ~ "10to12m")) %>% 
    pivot_wider(names_from = age_groups, values_from = c(wlz, laz))
  
  raw_df = raw_df %>% 
    left_join(zscores_by_age, by = "id")
  
  filtered_vars_for_mediation = readRDS(here(results_dir, "vars_for_cont_mediation.RDS")) %>% 
    distinct()
  
  if (run_ig21_analysis) {
    filtered_vars_for_mediation = filtered_vars_for_mediation %>%
      filter(out == "laz")
  } else {
    filtered_vars_for_mediation = filtered_vars_for_mediation %>%
      filter(!str_detect(out, "_velo"))
  }
  
  # Create output directory if it doesn't exist
  if (!dir.exists(here(results_dir, cont_med_dir))) {
    dir.create(here(results_dir, cont_med_dir), recursive = TRUE)
  } 
  
  estimate_mediated_effects = function (i, return_df = FALSE) {
    set.seed(0)
    
    output_file = here(results_dir, cont_med_dir, paste0("cont_mediation_effects_task_", i, ".RDS"))
    
    if (file.exists(output_file)) {
      if(return_df) {
        return(readRDS(output_file))
      } else {
        return(NULL)
      }
    }
    
    out_label = filtered_vars_for_mediation$out[i]
    age_label = filtered_vars_for_mediation$age[i]
    contrast_label = filtered_vars_for_mediation$contrast[i]
    contrast1 = str_split(contrast_label, " vs ") [[1]][1]
    contrast2 = str_split(contrast_label, " vs ") [[1]][2]
    gravidity_str = filtered_vars_for_mediation$gravidity[i]
    gender_str = filtered_vars_for_mediation$gender[i]
    
    med_label = filtered_vars_for_mediation$med[i]
    
    mediation_df = raw_df
    
    mocs = med_out_confounders_list[[med_label]]
    baseline_covars = covar_list
    
    if (gravidity_str != "All") {
      mediation_df = mediation_df %>% filter(graviddich == gravidity_str)
      baseline_covars = baseline_covars[baseline_covars != "gender"]
    } else if (gender_str != "All") {
      mediation_df = mediation_df %>% filter(gender == gender_str)
      baseline_covars = baseline_covars[baseline_covars != "graviddich"]
    } 
    
    mediation_df = mediation_df %>% 
      filter(age_groups == age_label, DPSPtreatmentarm %in% c(contrast1, contrast2)) %>% 
      select(DPSPtreatmentarm, !!sym(out_label), !!sym(med_label), all_of(baseline_covars), all_of(mocs)) %>% 
      mutate(DPSPtreatmentarm = if_else(DPSPtreatmentarm == contrast2, 0, 1),
             across(is.labelled, as.factor), 
             across(is.factor, as.numeric),
             across(is.logical, as.numeric)) 
    
    mediation_df = mediation_df[complete.cases(mediation_df), ]
    
    constant_vars = sapply(colnames(mediation_df), function(x) length(unique(mediation_df[[x]])) == 1)
    mocs = mocs[!(mocs %in% names(constant_vars[constant_vars]))]
    
    crumble_fit = 
      crumble::crumble(
        data = mediation_df,
        trt = "DPSPtreatmentarm",
        outcome = out_label,
        covar = baseline_covars, 
        mediators = med_label,
        moc = mocs,
        d0 = function(df, trt) rep(0, nrow(df)),
        d1 = function(df, trt) rep(1, nrow(df)),
        effect = "RI",
        learners = list("mean", "gam", "glm", "cv_glmnet", "ranger", "nnet", "xgboost", "svm", "bart"),
        nn_module = sequential_module(layers = 2, hidden = 10, dropout = 0.1),
        control = crumble_control(crossfit_folds = 1L, epochs = 100L, learning_rate = 0.01, batch_size = 64L)
      )
    
    indirect_effect = crumble_fit$estimates$riie
    ie_est = indirect_effect@x
    ie_ci = indirect_effect@conf_int
    
    ie_df = data.frame(outcome = out_label, age = age_label, mediator = med_label, contrast = contrast_label,
                       gravidity = gravidity_str, gender = gender_str,
                       ie_est = ie_est, ie_ci_lower = ie_ci[1], ie_ci_upper = ie_ci[2])
    
    
    saveRDS(ie_df, output_file)
    
    if(return_df) {
      return(ie_df)
    }
  }
  
  # Run the analysis for all tasks in parallel
  all_mediation_results = 
    foreach::foreach(i = 1:nrow(filtered_vars_for_mediation), .combine = 'rbind',
                     .export = c("estimate_mediated_effects", "filtered_vars_for_mediation",
                                 "raw_df", "covar_list", "med_out_confounders_list",
                                 "results_dir", "cont_med_dir"),
                     .packages = c("dplyr", "here", "crumble", "rlang", "labelled", "stringr", "tidyverse", "mlr3misc", "mlr3extralearners")) %dopar% {
                       print(i)
                       estimate_mediated_effects(i, return_df = TRUE)
                     }
  
  # Stop the parallel cluster
  stopCluster(cl)
  
  # Save the combined results
  if (!exists("all_mediation_results")) {
    res_files = list.files(here(results_dir, cont_med_dir))
    res_files = res_files[!(str_detect(res_files, "all_"))]
    all_mediation_results = 
      lapply(res_files,
             function(x) readRDS(here(results_dir, cont_med_dir, x)) %>% rename(est = ie_est, ci_lb = ie_ci_lower, ci_ub = ie_ci_upper)) %>% 
      bind_rows()
  }
  
  all_mediation_results = all_mediation_results %>% 
    mutate(sig = ci_lb > 0 | ci_ub < 0) 
  
  saveRDS(all_mediation_results, here(results_dir, cont_med_dir, "all_continuous_mediation_results.RDS"))
}

