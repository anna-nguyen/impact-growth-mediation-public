################################################################################
# @Description - This file cleans and compiles pregnancy and birth mediator
#   variables including maternal anemia, parasitemia, malaria, gestational
#   weight gain, and placental malaria/birth outcomes.
# @Inputs - 0-config.R (sources configuration and file paths)
#   - dpsp_visits_data_filepath (.dta, DPSP maternal visit data)
#   - dpsp_rep_measures_data_filepath (.dta, DPSP repeated measures)
#   - dpsp_delivery_data_filepath (.dta, DPSP delivery/birth data)
# @Outputs - data/pregnancy_birth_mediators.RDS (merged pregnancy and birth mediators)
################################################################################
rm(list = ls())
source(here::here("0-config.R"))

dpsp_visits_df = read_dta(dpsp_visits_data_filepath) %>% 
  filter(visittype <= 5) %>% 
  mutate(any_parasitemia = case_when(is.na(BSdich) & is.na(qPCRdich) ~ NA, 
                                     BSdich == 1 | qPCRdich == 1 ~ 1, 
                                     T ~ 0))

dpsp_rep_measures_df = read_dta(dpsp_rep_measures_data_filepath)
dpsp_delivery_data = read_dta(dpsp_delivery_data_filepath)


# Maternal anemia
mat_anemia = dpsp_rep_measures_df %>% 
  select(id, gestwks, anemia = hb11, sev_anemia = hb8) %>% 
  filter(gestwks %in% c(20, 28, 36)) %>% 
  pivot_longer(cols = anemia:sev_anemia, names_to = "measure", values_to = "value") %>% 
  mutate(measure = glue("mat_{measure}_{gestwks}w")) %>% 
  select(-gestwks) %>% 
  pivot_wider(names_from = measure, values_from = value) %>% 
  mutate(mat_any_anemia = rowSums(across(starts_with("mat_anemia_")), na.rm = TRUE) > 0,
         mat_any_sev_anemia = rowSums(across(starts_with("mat_sev_anemia_")), na.rm = TRUE) > 0)

# Maternal parasitemia
mat_parasitemia = dpsp_visits_df %>% 
  select(id, gestwkscomp, visittype, any_parasitemia) %>% 
  pivot_longer(cols = any_parasitemia, names_to = "measure", values_to = "value") %>% 
  mutate(tri_label = case_when(gestwkscomp <= 12 ~ "tri1", 
                               gestwkscomp <= 28 ~ "tri2",
                               gestwkscomp > 28 ~ "tri3",
                               visittype == 3 ~ "delivery"),
         measure = glue("mat_{measure}_{tri_label}")) %>% 
  group_by(id, measure) %>% 
  summarize(any = sum(value, na.rm = TRUE) > 0) %>% 
  pivot_wider(names_from = measure, values_from = any) %>% 
  mutate(mat_any_parasitemia = rowSums(across(starts_with("mat_any_parasitemia")), na.rm = TRUE) > 0)

mat_parasitemia_type = dpsp_visits_df %>% 
  mutate(symp_parasitemia = any_parasitemia == 1 & mstatus > 0,
         asymp_parasitemia = any_parasitemia == 1 & mstatus == 0) %>% 
  pivot_longer(cols = symp_parasitemia:asymp_parasitemia, names_to = "measure", values_to = "value") %>% 
  mutate(tri_label = case_when(gestwkscomp <= 12 ~ "tri1", 
                               gestwkscomp <= 28 ~ "tri2",
                               gestwkscomp > 28 ~ "tri3",
                               visittype == 3 ~ "delivery"),
         measure = glue("mat_{measure}_{tri_label}")) %>% 
  group_by(id, measure) %>% 
  summarize(any = sum(value, na.rm = TRUE) > 0) %>% 
  pivot_wider(names_from = measure, values_from = any) %>% 
  mutate(mat_any_asymp_parasitemia = rowSums(across(starts_with("mat_asymp_parasitemia")), na.rm = TRUE) > 0,
         mat_any_symp_parasitemia = rowSums(across(starts_with("mat_symp_parasitemia")), na.rm = TRUE) > 0)

# Maternal malaria
mat_malaria = dpsp_visits_df %>% 
  mutate(uncomp_malaria = mstatus == 1,
         comp_malaria = mstatus == 2) %>% 
  select(id, uniqueid, visittype, gestwkscomp, uncomp_malaria, comp_malaria) %>% 
  pivot_longer(cols = uncomp_malaria:comp_malaria, names_to = "measure", values_to = "value") %>% 
  mutate(tri_label = case_when(gestwkscomp <= 12 ~ "tri1", 
                               gestwkscomp <= 28 ~ "tri2",
                               gestwkscomp > 28 ~ "tri3",
                               visittype == 3 ~ "delivery"),
         measure = glue("mat_{measure}_{tri_label}")) %>% 
  group_by(id, measure) %>% 
  summarize(any = sum(value, na.rm = TRUE) > 0) %>% 
  pivot_wider(names_from = measure, values_from = any) %>% 
  mutate(mat_any_uncomp_malaria = rowSums(across(starts_with("mat_uncomp_malaria")), na.rm = TRUE) > 0,
         mat_any_comp_malaria = rowSums(across(starts_with("mat_comp_malaria")), na.rm = TRUE) > 0) %>% 
  select(-mat_comp_malaria_tri1, -mat_uncomp_malaria_tri1)
  
# Gestational weight gain 

corrected_weights = dpsp_visits_df %>%
  filter(visittype %in% c(0, 1)) %>% 
  group_by(id) %>% 
  mutate(diff_gw = weight - lag(weight), 
         diff_weeks = gestwkscomp - lag(gestwkscomp), 
         diff_gw_rate = diff_gw / diff_weeks) %>% 
  select(id, gestwkscomp, weight, diff_gw, diff_weeks, diff_gw_rate) %>% 
  mutate(sign_change = sign(diff_gw_rate) != sign(lead(diff_gw_rate)), 
         large_change = diff_gw_rate > 2 | diff_gw_rate < -1, 
         unrealistic_change = sign_change & large_change & lead(large_change), 
         weight = case_when(unrealistic_change ~ lag(weight) + diff_weeks * (lead(weight) - lag(weight)) / (lead(gestwkscomp) - lag(gestwkscomp)),
                            !unrealistic_change ~ weight,
                            is.na(unrealistic_change) ~ weight)) %>% 
  select(id, gestwkscomp, weight)

mat_weight_gain = corrected_weights %>% 
  group_by(id) %>% 
  filter(gestwkscomp %in% c(20, max(gestwkscomp))) %>%
  summarize(diff_gestwks = max(gestwkscomp) - min(gestwkscomp),
            diff_weight = weight[gestwkscomp == max(gestwkscomp)] - weight[gestwkscomp == min(gestwkscomp)]) %>% 
  mutate(gwg_per_week = diff_weight / diff_gestwks) %>% 
  select(id, gwg_per_week)
  
median_gwg = median(mat_weight_gain$gwg_per_week, na.rm = T)
mat_weight_gain = mat_weight_gain %>% 
  mutate(gwg_per_week_below_med = gwg_per_week < median_gwg)

# Placental Malaria, preterm, low birth weight
birth_mediators = dpsp_delivery_data %>% 
  mutate(any_PM = rogerson != 0,
         past_PM = case_when(is.na(rogerson) ~ NA,
                             rogerson %in% c(2, 3, 4) ~ TRUE,
                             T ~ FALSE), 
         active_PM = case_when(is.na(rogerson) ~ NA,
                               rogerson %in% c(1, 2, 3) ~ TRUE,
                               T ~ FALSE), 
         highgrade_past_PM = propfibrin >= 0.3) %>% 
  select(id, anyHP, any_PM, past_PM, active_PM, highgrade_past_PM, preterm, lbw = LBWdich, sga = SGA)

##########################################
# Merge all mediator data
##########################################
pregnancy_birth_mediators = mat_anemia %>% 
  full_join(mat_parasitemia, by = "id") %>% 
  full_join(mat_malaria, by = "id") %>% 
  full_join(mat_weight_gain, by = "id") %>% 
  full_join(birth_mediators, by = "id") %>% 
  full_join(mat_parasitemia_type, by = "id") %>% 
  rename(MaternalID = id)

saveRDS(pregnancy_birth_mediators, here("data", "pregnancy_birth_mediators.RDS"))
