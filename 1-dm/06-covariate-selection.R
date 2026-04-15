################################################################################
# @Description - This file selects and cleans individual-level covariates
#   for analysis, merging child, maternal, and household characteristics.
# @Inputs - 0-config.R (sources configuration and file paths)
#   - visits_data_filepath (.dta, child visit data)
#   - individual_data_filepath (.dta, individual-level data)
#   - dpsp_enrollment_data_filepath (.dta, maternal enrollment data)
#   - dpsp_hh_data_filepath (.dta, household-level data)
# @Outputs - data/indiv_covars.RDS (merged individual-level covariates)
################################################################################
rm(list = ls())
source(here::here("0-config.R"))

all_visits = read_dta(visits_data_filepath)

individual_df = read_dta(individual_data_filepath) %>% 
  mutate(birth_year = year(dob),
         birth_year = as.factor(birth_year),
         birth_month = month(dob),
         birth_quarter = case_when(birth_month <= 3 ~ "Jan-Mar", 
                                   birth_month <= 6 ~ "Apr-Jun",
                                   birth_month <= 9 ~ "Jul-Sep",
                                   birth_month <= 12 ~ "Oct-Dec"), 
         birth_quarter = factor(birth_quarter, levels = c("Jan-Mar", "Apr-Jun", "Jul-Sep", "Oct-Dec"))) %>% 
  select(id, MaternalID, dob, gender, GAcomputed, graviddich, sickletr, birth_year, birth_quarter)

dpsp_enroll_df = read_dta(dpsp_enrollment_data_filepath) %>% 
  mutate(educ = case_when(educ == 0 ~ "None", 
                          educ == 1 ~ "Primary", 
                          educ == 2 | educ == 3 ~ "Secondary",
                          educ == 4 | educ == 5 ~ "Higher"),
         educ = factor(educ, levels = c("None", "Primary", "Secondary", "Higher"))) %>% 
  select(MaternalID = id, maternal_dob = dob, maternal_educ = educ, maternal_height = height, maternal_weight = weight)

dpsp_hh_df = read_dta(dpsp_hh_data_filepath)%>% 
  select(MaternalID = id, wealthcat, watercat, sanitationcat, anyLLIN, housetype)

covars = individual_df %>% 
  left_join(dpsp_enroll_df, by = "MaternalID") %>% 
  left_join(dpsp_hh_df, by = "MaternalID") %>% 
  mutate(maternal_age = round((dob - maternal_dob)/365, 2),
         maternal_age = as.numeric(maternal_age)) %>% 
  select(-maternal_dob, -MaternalID)

saveRDS(covars, here::here("data", "indiv_covars.RDS"))







