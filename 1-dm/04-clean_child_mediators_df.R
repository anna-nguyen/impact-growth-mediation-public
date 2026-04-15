################################################################################
# @Description - This file cleans and compiles child mediator variables
#   including child anemia, malaria (clinical and incidence), and parasitemia,
#   aggregated monthly and quarterly.
# @Inputs - 0-config.R (sources configuration and file paths)
#   - visits_data_filepath (.dta, child visit-level data)
# @Outputs - data/child_anemia.RDS (child anemia at 2, 6, 13 months)
#   - data/child_malaria_quarterly.RDS (quarterly child malaria status)
#   - data/child_malaria_incidence_quarterly.RDS (quarterly first malaria incidence)
#   - data/child_parasitemia_quarterly.RDS (quarterly child parasitemia)
################################################################################
rm(list = ls())
source(here::here("0-config.R"))

impact_visits = read_dta(visits_data_filepath) %>% 
  mutate(age_in_days = as.numeric(date - dob),
         age_in_months = round(age_in_days / (365/12)),
         age_in_months = 
           case_when(age_in_months == 1 ~ age_in_months, 
                     age_in_months == lag(age_in_months) & lead(age_in_months) > age_in_months + 1 ~ age_in_months + 1,
                     age_in_months == lead(age_in_months) & lag(age_in_months) < age_in_months - 1 ~ age_in_months - 1, 
                     T ~ age_in_months)) 

# Anemia
child_anemia = impact_visits %>% 
  filter(!is.na(hb), visittype == 1) %>% 
  mutate(age_diff_8 = abs(ageinwks - 8),
         age_diff_24 = abs(ageinwks - 24), 
         age_diff_52 = abs(ageinwks - 52)) %>% 
  group_by(id) %>% 
  summarize(hb8 = mean(hb[age_diff_8 == min(age_diff_8)], na.rm = T), 
            hb24 = mean(hb[age_diff_24 == min(age_diff_24)], na.rm = T), 
            hb52 = mean(hb[age_diff_52 == min(age_diff_52)], na.rm = T)) %>% 
  mutate(child_anemia_2m = hb8 < 11, 
         child_sev_anemia_2m = hb8 < 8,
         child_anemia_6m = hb24 < 11, 
         child_sev_anemia_6m = hb24 < 8,
         child_anemia_13m = hb52 < 11, 
         child_sev_anemia_13m = hb52 < 8) %>% 
  select(id, starts_with("child_"))
  
saveRDS(child_anemia, here("data", "child_anemia.RDS"))

# Malaria
malaria = impact_visits %>%
  mutate(child_uncomp_malaria = mstatus == 1, 
         child_comp_malaria = mstatus == 2)

child_malaria_monthly = malaria %>% 
  group_by(id, age_in_months) %>% 
  summarize(across(child_uncomp_malaria:child_comp_malaria, ~sum(.x, na.rm = TRUE) > 0, .names = "{.col}")) %>% 
  ungroup()
    
child_malaria_quarterly = child_malaria_monthly %>% 
  mutate(age_groups = case_when(age_in_months <= 3 ~ "1to3m", 
                                age_in_months <= 6 ~ "4to6m", 
                                age_in_months <= 9 ~ "7to9m", 
                                T ~ "10to12m"), 
         age_groups = factor(age_groups, levels = c("1to3m", "4to6m", "7to9m", "10to12m"))) %>% 
  select(-age_in_months) %>% 
  group_by(id, age_groups) %>% 
  summarize_all(~sum(.) > 0) %>% 
  ungroup() %>% 
  pivot_longer(cols = child_uncomp_malaria:child_comp_malaria, 
               names_to = "measure", 
               values_to = "value") %>%
  mutate(measure = glue("{measure}_{age_groups}")) %>% 
  select(-age_groups) %>% 
  pivot_wider(names_from = measure, values_from = value)


saveRDS(child_malaria_quarterly, here("data", "child_malaria_quarterly.RDS"))

malaria_incidence_quarterly = impact_visits %>% 
  mutate(age_groups = case_when(age_in_months <= 3 ~ "1to3m", 
                                age_in_months <= 6 ~ "4to6m", 
                                age_in_months <= 9 ~ "7to9m", 
                                T ~ "10to12m"), 
         age_groups = factor(age_groups, levels = c("1to3m", "4to6m", "7to9m", "10to12m"))) %>% 
  group_by(id, age_groups) %>% 
  summarize(mstatus = max(mstatus) > 0) %>% 
  group_by(id) %>%
  mutate(malaria_episode = cumsum(mstatus), 
         at_risk_malaria = lag(malaria_episode, 1, default = 0) == 0, 
         incident_malaria = case_when(!at_risk_malaria ~ NA,
                                      malaria_episode == 0 ~ FALSE,
                                      malaria_episode == 1 ~ TRUE))  %>%
  mutate(measure = glue("child_first_malaria_{age_groups}")) %>% 
  select(-age_groups) %>% 
  pivot_wider(id_cols = id, names_from = measure, values_from = incident_malaria)

saveRDS(malaria_incidence_quarterly, here("data", "child_malaria_incidence_quarterly.RDS"))

# Parasitemia
child_parasitemia_monthly = impact_visits %>% 
  mutate(any_parasitemia = case_when(is.na(BSdich) & is.na(qPCRdich) ~ NA, 
                                     BSdich == 1 | qPCRdich == 1 ~ 1, 
                                     T ~ 0),
         symp_parasitemia = any_parasitemia == 1 & mstatus > 0,
         asymp_parasitemia = any_parasitemia == 1 & mstatus == 0) %>%
  group_by(id, age_in_months) %>% 
  summarize(any_parasitemia = sum(any_parasitemia, na.rm = T) > 0,
            any_symp_parasitemia = sum(symp_parasitemia, na.rm = T) > 0,
            any_asymp_parasitemia = sum(asymp_parasitemia, na.rm = T) > 0)

child_parasitemia_quarterly = child_parasitemia_monthly %>% 
  mutate(age_groups = case_when(age_in_months <= 3 ~ "1to3m", 
                                age_in_months <= 6 ~ "4to6m", 
                                age_in_months <= 9 ~ "7to9m", 
                                T ~ "10to12m"), 
         age_groups = factor(age_groups, levels = c("1to3m", "4to6m", "7to9m", "10to12m"))) %>% 
  select(-age_in_months) %>% 
  group_by(id, age_groups) %>% 
  summarize_all(~sum(., na.rm = T) > 0) %>% 
  ungroup() %>% 
  pivot_longer(cols = any_parasitemia:any_asymp_parasitemia, names_to = "measure", values_to = "value") %>% 
  mutate(measure = glue("child_{measure}_{age_groups}")) %>% 
  select(-age_groups) %>% 
  pivot_wider(names_from = measure, values_from = value) 

saveRDS(child_parasitemia_quarterly, here("data", "child_parasitemia_quarterly.RDS"))

