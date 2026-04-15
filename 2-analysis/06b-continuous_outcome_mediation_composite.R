################################################################################
# @Description - Estimates composite (joint) indirect effects for continuous
#   outcomes by grouping mediators with the same expected indirect effect
#   direction and running causal mediation analysis via the crumble package
#   with an ensemble of learners.
# @Inputs - 0-config.R
#   analysis_data/analysis_df_routine_quarterly.RDS
#   results/expected_iie_direction.RDS
#   results/vars_for_cont_mediation.RDS
# @Outputs - results/cont-mediation-composite/cont_mediation_effects_task_{i}.RDS
#   results/cont-mediation-composite/all_continuous_mediation_results.RDS
################################################################################
rm(list = ls())
source("0-config.R")

# Set up parallel backend
n_cores <- parallel::detectCores() - 3   # Leave one core free
cl <- makeCluster(n_cores)
registerDoParallel(cl)

raw_df = readRDS(here::here("analysis_data", "analysis_df_routine_quarterly.RDS")) %>% 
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

cont_mediation_results = readRDS(here("results", "expected_iie_direction.RDS")) %>% 
  select(contrast, age, out, med, gravidity, gender, iie_direction)

filtered_vars_for_mediation =  readRDS(here("results", "vars_for_cont_mediation.RDS")) %>% 
  left_join(cont_mediation_results, by = c("contrast", "age", "out", "med", "gravidity", "gender")) %>% 
  group_by(contrast, age, out, gravidity, gender, iie_direction) %>% 
  summarize(med_list = paste0(med, collapse = ", "))

if (!dir.exists(here("results", "cont-mediation-composite"))) {
  dir.create(here("results", "cont-mediation-composite"), recursive = TRUE)
} 

estimate_mediated_effects = function (i, return_df = FALSE) {
  set.seed(0)
  
  output_file = here("results", "cont-mediation-composite", paste0("cont_mediation_effects_task_", i, ".RDS"))
  
  if (file.exists(output_file)) {
    if(return_df) {
      return(readRDS(output_file))
    } else {
      return(NULL)
    }
  }
  
  out_label = filtered_vars_for_mediation$out[i] %>% as.character()
  age_label = filtered_vars_for_mediation$age[i]
  contrast_label = filtered_vars_for_mediation$contrast[i]
  contrast1 = str_split(contrast_label, " vs ") [[1]][1]
  contrast2 = str_split(contrast_label, " vs ") [[1]][2]
  gravidity_str = filtered_vars_for_mediation$gravidity[i] %>% as.character()
  gender_str = filtered_vars_for_mediation$gender[i] %>% as.character()
  iie_direction_str = filtered_vars_for_mediation$iie_direction[i] %>% as.character()
  
  med_label = filtered_vars_for_mediation$med_list[i]
  med_list = str_split(med_label, ", ")[[1]]
  mediation_df = raw_df
  
  mocs = sapply(med_list, function(med) med_out_confounders_list[[med]]) %>% unlist() %>% as.character() %>% unique()
  mocs = mocs[!(mocs %in% med_list)]
  
  baseline_covars = covar_list
  
  if (gravidity_str != "All") {
    mediation_df = mediation_df %>% filter(graviddich == gravidity_str)
    baseline_covars = baseline_covars[baseline_covars != "graviddich"]
  } else if (gender_str != "All") {
    mediation_df = mediation_df %>% filter(gender == gender_str)
    baseline_covars = baseline_covars[baseline_covars != "gender"]
  } 
  
  mediation_df = mediation_df %>% 
    filter(age_groups == age_label, DPSPtreatmentarm %in% c(contrast1, contrast2)) %>% 
    select(id, DPSPtreatmentarm, !!sym(out_label), all_of(med_list), all_of(baseline_covars), all_of(mocs)) %>% 
    mutate(DPSPtreatmentarm = if_else(DPSPtreatmentarm == contrast2, 0, 1),
           across(is.labelled, as.factor), 
           across(is.factor, as.numeric),
           across(is.logical, as.numeric)) 
  
  mediation_df = mediation_df[complete.cases(mediation_df), ]
  constant_vars = sapply(colnames(mediation_df), function(x) length(unique(mediation_df[[x]])) == 1)
  mediation_df = mediation_df[, !constant_vars]
  
  med_list = med_list[!(med_list %in% names(constant_vars[constant_vars]))]
  mocs = mocs[!(mocs %in% names(constant_vars[constant_vars]))]
  
  effect_type = if_else(length(mocs) > 0, "RI", "N")
  id_var = NULL
  if (length(mocs) == 0){
    mocs = NULL
    id_var = "id"
  }
  
  crumble_fit = 
    crumble::crumble(
      data = mediation_df,
      trt = "DPSPtreatmentarm",
      outcome = out_label,
      covar = baseline_covars, 
      mediators = med_list,
      moc = mocs,
      d0 = function(df, trt) rep(0, nrow(df)),
      d1 = function(df, trt) rep(1, nrow(df)),
      effect = effect_type,
      id = id_var,
      learners = list("mean", "gam", "glm", "cv_glmnet", "ranger", "nnet", "xgboost", "bart"), #svm
      nn_module = sequential_module(layers = 2, hidden = 10, dropout = 0.1),
      control = crumble_control(crossfit_folds = 1L, epochs = 100L, learning_rate = 0.01, batch_size = 64L)
    )
  
  if (effect_type == "RI") {
    direct_effect = crumble_fit$estimates$ride
    indirect_effect = crumble_fit$estimates$riie
  } 
  
  if (effect_type == "N") {
    direct_effect = crumble_fit$estimates$direct
    indirect_effect = crumble_fit$estimates$indirect
  }
  de_est = direct_effect@x
  de_ci = direct_effect@conf_int
  
  ie_est = indirect_effect@x
  ie_ci = indirect_effect@conf_int
  
  mediated_effect_df = data.frame(outcome = out_label, age = age_label, mediator = med_label, contrast = contrast_label,
                                  gravidity = gravidity_str, gender = gender_str,
                                  iie_direction = iie_direction_str,
                                  de_est = de_est, de_ci_lb = de_ci[1], de_ci_ub = de_ci[2],
                                  ie_est = ie_est, ie_ci_lb = ie_ci[1], ie_ci_ub = ie_ci[2])
  
  saveRDS(mediated_effect_df, output_file)
  
  if(return_df) {
    return(mediated_effect_df)
  }
}

# Run the analysis for all tasks in parallel
all_mediation_results = 
  foreach::foreach(i = 1:nrow(filtered_vars_for_mediation), .combine = 'rbind',
                   .export = c("estimate_mediated_effects", "filtered_vars_for_mediation",
                               "raw_df", "covar_list", "med_out_confounders_list"),
                   .packages = c("dplyr", "here", "crumble", "rlang", "labelled", "stringr", "tidyverse", "mlr3misc", "mlr3extralearners")) %dopar% {
                     estimate_mediated_effects(i, return_df = TRUE)
                   }

# Stop the parallel cluster
stopCluster(cl)

# Save the combined results
if (!exists("all_mediation_results")) {
  res_files = list.files(here("results", "cont-mediation-composite"))
  res_files = res_files[!(str_detect(res_files, "all_"))]
  all_mediation_results = 
    lapply(res_files,
           function(x) readRDS(here("results", "cont-mediation-composite", x)) %>% rename(ie_est = ie_est, ie_ci_lb = ie_ci_lb, ie_ci_ub = ie_ci_ub)) %>% 
    bind_rows()
}

all_mediation_results = all_mediation_results %>% 
  mutate(de_sig = de_ci_lb > 0 | de_ci_ub < 0,
         ie_sig = ie_ci_lb > 0 | ie_ci_ub < 0) 

saveRDS(all_mediation_results, here("results", "cont-mediation-composite", "all_continuous_mediation_results.RDS"))

