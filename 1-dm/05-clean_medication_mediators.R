################################################################################
# @Description - This file cleans maternal and child medication use data,
#   classifying prescriptions by drug class (antibacterials, antimalarials, etc.)
#   and aggregating child medication use quarterly.
# @Inputs - 0-config.R (sources configuration and file paths)
#   - dpsp_visits_data_filepath (.dta, maternal visit medication data)
#   - visits_data_filepath (.dta, child visit medication data)
# @Outputs - data/pregnancy_medication_mediators.RDS (maternal medication use by class)
#   - data/child_medication_mediators_quarterly.RDS (quarterly child medication use)
################################################################################
rm(list = ls())
source(here::here("0-config.R"))

medication_codes_list = 
  list(betalactams = c(8, 9, 285, 11, 12, 13, 47, 48, 49, 19, 21, 16, 17, 182, 276, 253, 32, 33), 
       fluoroquinolones = c(43, 184, 195),
       sulfonamides = c(52, 53, 54, 72),
       other_antibacterial = c(35, 36, 37, 38, 44, 77, 78, 70, 71, 150),
       antimalarial = c(50, 183, 40, 41, 72, 124, 125, 255, 137),
       antiparasitic = c(96), 
       antiviral = c(1, 3),
       azithro = c(18),
       metronidazole = c(98, 99, 199, 274),
       tetracycline = c(133, 134),
       doxycycline = c(217),
       ferrous = c(73, 214)
  )

medication_codes_list[["antibacterial"]] = 
  lapply(c("betalactams", "fluoroquinolones", "sulfonamides", "other_antibacterial",
           "azithro", "metronidazole", "tetracycline", "doxycycline"),
         function(x) medication_codes_list[[x]]) %>%
  unlist()

medication_codes_df = 
  lapply(names(medication_codes_list), 
         function(x) data.frame(med_class = x, med_code = medication_codes_list[[x]])) %>% 
  bind_rows()

# Maternal Medication Use
maternal_med_use = read_dta(dpsp_visits_data_filepath) %>% 
  select(id, starts_with("nmed"), starts_with("med")) %>% 
  pivot_longer(cols = starts_with("med") | starts_with("nmed"), values_to = "med_code") %>% 
  filter(!is.na(med_code)) %>% 
  right_join(medication_codes_df, by = "med_code", relationship = "many-to-many")  %>% 
  group_by(id, med_class) %>% 
  summarize(prescribed = n() > 0) %>% 
  mutate(med_class = paste0("mat_", med_class)) %>% 
  pivot_wider(names_from = med_class, values_from = prescribed, values_fill = FALSE) %>% 
  rename(MaternalID = id)

n_ferrous = read_dta(dpsp_visits_data_filepath) %>% 
  select(id, starts_with("nmed"), starts_with("med")) %>% 
  pivot_longer(cols = starts_with("med") | starts_with("nmed"), values_to = "med_code") %>% 
  filter(med_code %in% medication_codes_list[["ferrous"]]) %>% 
  group_by(id) %>% 
  summarize(mat_n_ferrous = n()) %>% 
  rename(MaternalID = id)

maternal_med_use = maternal_med_use %>% left_join(n_ferrous, by = "MaternalID") %>% 
  mutate(mat_n_ferrous = replace_na(mat_n_ferrous, 0))

saveRDS(maternal_med_use, here("data", "pregnancy_medication_mediators.RDS"))

# Child Medication Use
child_visits = read_dta(visits_data_filepath) %>% 
  mutate(age_in_days = as.numeric(date - dob),
         age_in_months = round(age_in_days / (365/12)),
         age_in_months = 
           case_when(age_in_months == 1 ~ age_in_months, 
                     age_in_months == lag(age_in_months) & lead(age_in_months) > age_in_months + 1 ~ age_in_months + 1,
                     age_in_months == lead(age_in_months) & lag(age_in_months) < age_in_months - 1 ~ age_in_months - 1, 
                     T ~ age_in_months)) 

child_med_use_monthly = child_visits %>% 
  select(id, age_in_months, starts_with("nmed"), starts_with("med")) %>% 
  pivot_longer(cols = starts_with("med") | starts_with("nmed"), values_to = "med_code") %>% 
  filter(!is.na(med_code)) %>% 
  right_join(medication_codes_df, by = "med_code", relationship = "many-to-many") %>% 
  group_by(id, med_class, age_in_months) %>% 
  summarize(prescribed = n() > 0) %>% 
  mutate(med_class = paste0("child_", med_class)) %>% 
  pivot_wider(names_from = med_class, values_from = prescribed, values_fill = FALSE)

all_months = expand.grid(id = unique(child_med_use_monthly$id), age_in_months = 1:12) %>% 
  arrange(id)

missing_months = all_months %>% anti_join(child_visits, by = c("id", "age_in_months"))

child_med_use_monthly = child_med_use_monthly %>% 
  full_join(all_months, by = c("id", "age_in_months")) %>% 
  arrange(id, age_in_months) %>% 
  mutate(across(paste0("child_", names(medication_codes_list)), ~replace_na(., FALSE))) %>% 
  anti_join(missing_months, by = c("id", "age_in_months")) %>% 
  filter(!is.na(age_in_months))

child_med_use_quarterly = child_med_use_monthly %>% 
  mutate(age_groups = case_when(age_in_months <= 3 ~ "1to3m", 
                                age_in_months <= 6 ~ "4to6m", 
                                age_in_months <= 9 ~ "7to9m", 
                                T ~ "10to12m"), 
         age_groups = factor(age_groups, levels = c("1to3m", "4to6m", "7to9m", "10to12m"))) %>% 
  select(-age_in_months) %>% 
  group_by(id, age_groups) %>% 
  summarize_all(~sum(.) > 0) %>% 
  pivot_longer(cols = paste0("child_", names(medication_codes_list)), 
               names_to = "measure", 
               values_to = "value") %>%
  mutate(measure = glue("{measure}_{age_groups}")) %>% 
  select(-age_groups) %>% 
  pivot_wider(names_from = measure, values_from = value)

saveRDS(child_med_use_quarterly, here("data", "child_medication_mediators_quarterly.RDS"))

  