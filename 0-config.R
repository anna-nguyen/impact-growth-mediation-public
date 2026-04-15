################################################################################
# @Description - Central configuration file: loads required libraries, defines
#   file paths to Box Sync data, outcome/mediator/covariate variable lists,
#   color palettes, and sources all utility functions from 0-base-functions/.
# @Inputs - .dta data filepaths via Box Sync (visits, expanded, individual,
#   screening, repeated measures, parasitemia, DPSP databases); all R scripts
#   in 0-base-functions/ (sourced automatically)
# @Outputs - None (defines global variables, file paths, and sources utilities
#   for use by downstream scripts)
################################################################################
library(tidyverse)
library(here)
library(haven)
library(labelled)
library(glue)
library(anthro)
library(gigs)
library(mgcv)
library(MASS)
library(sandwich)
library(fastR2)
library(ggpubr)
library(gridExtra)
library(cowplot)
library(parallel)
library(doParallel)
library(foreach)
library(future)
library(furrr)
library(crumble)
library(fastDummies)
library(mlr3misc)
library(mlr3extralearners)

select = dplyr::select

#--------------------------------------------
# File paths
# NOTE: Update box_path below to match your local Box Sync directory
#--------------------------------------------
if(Sys.getenv("LOGNAME")=="annanguyen"){
  box_path = "/Users/annanguyen/Box Sync/"
}

box_data_folder = paste0(box_path, "IMPACT Study (Busia)/Files for main study manuscript/IMPACT plus MIC_DroP combined databases/")

visits_data_filepath = paste0(box_data_folder, "IMPACT Plus all visits database_FINAL.dta")
expanded_data_filepath = paste0(box_data_folder, "IMPACT Plus expanded database_FINAL.dta")
individual_data_filepath = paste0(box_data_folder, "IMPACT Plus individual level database_FINAL.dta")
screening_data_filepath = paste0(box_data_folder, "IMPACT Plus screening database_FINAL.dta")
repeated_measures_data_filepath = paste0(box_data_folder, "IMPACT Plus repeated measures database_FINAL.dta")
parasitemia_data_filepath = paste0(box_data_folder, "IMPACT Plus parasitemia database collapsed by routine visits_FINAL.dta")

box_data_folder_dpsp = paste0(box_path, "MIC_DroP IPTc Study/Data/FINAL DPSP Databases/")

dpsp_tr_assignment_filepath = paste0(box_data_folder_dpsp, "DPSP treatment allocation_FINAL.dta") 
dpsp_enrollment_data_filepath = paste0(box_data_folder_dpsp, "DPSP enrollment database_FINAL.dta")
dpsp_hh_data_filepath = paste0(box_data_folder, "DPSP household survey_FINAL.dta")
dpsp_visits_data_filepath = paste0(box_data_folder_dpsp, "DPSP all visits database_FINAL.dta")
dpsp_rep_measures_data_filepath = paste0(box_data_folder_dpsp, "DPSP repeated measures efficacy analysis database_FINAL.dta")
dpsp_delivery_data_filepath = paste0(box_data_folder_dpsp, "DPSP delivery analysis database_FINAL.dta")


main_table_dir = here("tables", "main")
supp_table_dir = here("tables", "supp")
ig21_table_dir = here("tables", "ig21")

main_figure_dir = here("figures", "main")
supp_figure_dir = here("figures", "supp")
ig21_figure_dir = here("figures", "ig21")
dir_list = c(main_table_dir, supp_table_dir, ig21_table_dir,
             main_figure_dir, supp_figure_dir, ig21_figure_dir)
#Create directory if doesn't exist 
for (dir in dir_list){
  if (!dir.exists(dir)){
    dir.create(dir, recursive = TRUE)
  }
}

#--------------------------------------------
# Variable lists
#--------------------------------------------

contrasts = c("DP vs SP", "DP+SP vs SP", "DP+SP vs DP")

outcome_list = c("laz", "wlz", 
                 "first_stunted",
                 "wasted_onset")

continuous_outcome_list = c("laz", "wlz")
categorical_outcome_list = outcome_list[!(outcome_list %in% continuous_outcome_list)]

mat_birth_mediator_list = 
  c("mat_any_anemia", 
    "mat_any_sev_anemia", 
    "mat_any_parasitemia", 

    "mat_any_uncomp_malaria", 
    "mat_any_comp_malaria",
    
    "any_PM", "past_PM", "active_PM", "highgrade_past_PM",
    "gwg_per_week_below_med", "preterm", "lbw", "sga",
    "mat_azithro", "mat_tetracycline", "mat_doxycycline", "mat_metronidazole", "mat_ferrous")


child_ages = c("1to3", "4to6", "7to9", "10to12")
child_mediator_list = 
  c("child_anemia_2m", "child_anemia_6m", "child_anemia_13m", 
    "child_sev_anemia_2m", "child_sev_anemia_6m", "child_sev_anemia_13m",
    glue("child_antimalarial_{child_ages}m"), 
    glue("child_antiparasitic_{child_ages}m"),
    glue("child_antiviral_{child_ages}m"),
    glue("child_betalactams_{child_ages}m"),
    glue("child_fluoroquinolones_{child_ages}m"),
    glue("child_sulfonamides_{child_ages}m"),
    glue("child_antibacterial_{child_ages}m"),
    glue("child_other_antibacterial_{child_ages}m"),
    
    glue("child_uncomp_malaria_{child_ages}m"), 
    glue("child_comp_malaria_{child_ages}m"),
    glue("child_any_parasitemia_{child_ages}m")
  )
    
mediator_list = c(mat_birth_mediator_list, child_mediator_list)
covar_list = c("gender", "graviddich", "birth_year", "birth_quarter", "sickletr",
               "maternal_age", "maternal_educ", "maternal_height", "maternal_weight",
               "wealthcat", "watercat", "sanitationcat", "housetype")

tr_color_pal = c("SP" = "#E2856E", "DP" = "#7AAEBD", "DP+SP" = "#7774A0")
contrast_color_pal = c("DP vs SP" = "#E6A337", "DP+SP vs SP" = "#56876D", "DP+SP vs DP" = "#1D3557")
#--------------------------------------------
# Load base functions
#--------------------------------------------
util_functions = list.files(paste0(here::here(), "/0-base-functions/"), pattern = "*.R")
for (util in util_functions) {
  source(paste0(here::here(), "/0-base-functions/", util))
} 

set.seed(0)

