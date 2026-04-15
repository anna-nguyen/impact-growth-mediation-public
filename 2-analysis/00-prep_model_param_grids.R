################################################################################
# @Description - Generates parameter grids for all model-fitting steps
#   (treatment-outcome, treatment-mediator, mediator-outcome) by expanding
#   combinations of ages, outcomes, mediators, contrasts, and strata.
# @Inputs - 0-config.R (sources variable lists: outcome_list, contrasts,
#   child_mediator_list, mat_birth_mediator_list, etc.)
# @Outputs - model_parameter_grids/cont_tr_out_model_params.RDS
#   model_parameter_grids/cat_tr_out_model_params.RDS
#   model_parameter_grids/cat_tr_med_model_params.RDS
#   model_parameter_grids/cat_med_out_model_params.RDS
#   model_parameter_grids/cont_med_out_model_params.RDS
################################################################################
rm(list = ls()) 
source(here::here("0-config.R"))

if(!(dir.exists(here("model_parameter_grids")))) {
  dir.create(here("model_parameter_grids"))
}

x_vars = c("DPSPtreatmentarm", child_mediator_list, mat_birth_mediator_list)

all_parameters_df = 
  expand.grid(curr_age = c("Birth", child_ages), 
              cadence = c("quarterly"),
              y_var = outcome_list,
              contrast = contrasts, 
              x_var = x_vars,
              gravidity = c("All", "Primigravida", "Multigravida"), 
              gender = c("All", "Male", "Female")) %>% 
  mutate(contrast1 = str_extract(contrast, "^(.*?) vs"),
         contrast1 = str_remove(contrast1, " vs"), 
         contrast2 = str_extract(contrast, "(?<= vs ).*$")) %>% 
  select(-contrast) %>% 
  mutate(y_min_age = case_when(curr_age == "Birth" ~ "0", 
                               cadence == "quarterly" ~ str_extract(curr_age, "\\d+(?=to)"), 
                               T ~ curr_age),
         # Extract age that mediators are measured, mark as "0" if not specified (ie treatment indicator, maternal/birth mediators)
         x_age = str_extract(x_var, "\\d+(?:to\\d+)?"),
         x_max_age = if_else(str_detect(x_age, "to"), str_extract(x_age, "\\d+$"), x_age), 
         x_max_age = ifelse(is.na(x_max_age) | str_detect(x_var, "mat_"), 0, x_max_age)) %>% 
  # Only keep mediators that are measured before outcomes 
  filter(as.numeric(x_max_age) <= as.numeric(y_min_age)) %>% 
  select(-y_min_age, -x_age, -x_max_age) %>% 
  mutate(curr_age = if_else(str_detect(curr_age, "to"), paste0(curr_age, " months"), curr_age),
         curr_age = curr_age %>% str_replace("to", "-") %>% str_remove(" months"), 
         curr_age = if_else(cadence == "monthly" & curr_age == "Birth", "0", curr_age)) %>% 
  # Only allow for one stratified variable at a time
  filter(!(gravidity != "All" & gender != "All"))

##################################
# Treatment-Outcome Models
##################################

# Config for tr-out models, for differences in continuous outcomes
cont_tr_out_parameters = all_parameters_df %>% 
  filter(!(gravidity != "All" & gender != "All"),
         x_var == "DPSPtreatmentarm", 
         y_var %in% continuous_outcome_list) %>% 
  select(-x_var) %>% 
  mutate(ArrayTaskID = 1:nrow(.)) %>% 
  select(ArrayTaskID, everything()) 

saveRDS(cont_tr_out_parameters, "model_parameter_grids/cont_tr_out_model_params.RDS")

# Config for tr-out models, for categorical outcomes
cat_tr_out_parameters = all_parameters_df %>% 
  filter(!(gravidity != "All" & gender != "All"),
         x_var == "DPSPtreatmentarm", 
         y_var %in% categorical_outcome_list,
         cadence == "quarterly") %>% 
  select(-x_var) %>% 
  mutate(ArrayTaskID = 1:nrow(.)) %>% 
  select(ArrayTaskID, everything()) 

saveRDS(cat_tr_out_parameters, "model_parameter_grids/cat_tr_out_model_params.RDS")

##################################
# Treatment-Mediator Models
##################################
# Config for tr-med models
cat_tr_med_parameters = 
  expand.grid(y_var = x_vars[x_vars != "DPSPtreatmentarm"],
              contrast = contrasts, 
              x_var = "DPSPtreatmentarm",
              gravidity = c("All", "Primigravida", "Multigravida"), 
              gender = c("All", "Male", "Female")) %>% 
  mutate(contrast1 = str_extract(contrast, "^(.*?) vs"),
         contrast1 = str_remove(contrast1, " vs"), 
         contrast2 = str_extract(contrast, "(?<= vs ).*$")) %>% 
  select(-contrast, -x_var) %>% 
  # Only allow for one stratified variable at a time
  filter(!(gravidity != "All" & gender != "All")) %>% 
  mutate(ArrayTaskID = 1:nrow(.)) %>% 
  select(ArrayTaskID, everything()) 

saveRDS(cat_tr_med_parameters, "model_parameter_grids/cat_tr_med_model_params.RDS")

##################################
# Mediator-Outcome Models
##################################

# Config for med-out models, for categorical outcomes
cat_med_out_parameters = all_parameters_df %>% 
  filter(!(gravidity != "All" & gender != "All"),
         x_var != "DPSPtreatmentarm", 
         y_var %in% categorical_outcome_list,
         cadence == "quarterly") %>% 
  select(-starts_with("contrast")) %>% 
  distinct() %>% 
  mutate(ArrayTaskID = 1:nrow(.)) %>% 
  select(ArrayTaskID, everything()) 

saveRDS(cat_med_out_parameters, "model_parameter_grids/cat_med_out_model_params.RDS")

# Config for med-out models, for differences in continuous outcomes
cont_med_out_parameters = all_parameters_df %>% 
  filter(!(gravidity != "All" & gender != "All"),
         x_var != "DPSPtreatmentarm", 
         y_var %in% continuous_outcome_list, 
         cadence == "quarterly") %>% 
  select(-starts_with("contrast")) %>% 
  distinct() %>% 
  mutate(ArrayTaskID = 1:nrow(.)) %>% 
  select(ArrayTaskID, everything()) 

saveRDS(cont_med_out_parameters, "model_parameter_grids/cont_med_out_model_params.RDS")


