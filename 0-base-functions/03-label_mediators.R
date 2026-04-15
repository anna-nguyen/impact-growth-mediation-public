################################################################################
# @Description - Defines mediator display label mappings, factor level
#   orderings, and formatting functions for presenting mediator names in
#   plots and tables.
################################################################################
mediator_labels = 
  c("total" = "Total Effect",
    
    "all" = "Any Screened Mediator",
    "birth_period" = "Birth Year",
    
    "laz_birth" = "LAZ (Birth)",
    "laz_1to3m" = "LAZ (1-3 months)",
    "laz_4to6m" = "LAZ (4-6 months)",
    "laz_7to9m" = "LAZ (7-9 months)",
    
    "wlz_birth" = "WLZ (Birth)",
    "wlz_1to3m" = "WLZ (1-3 months)",
    "wlz_4to6m" = "WLZ (4-6 months)",
    "wlz_7to9m" = "WLZ (7-9 months)",
    
    "wasted_onset_Birth" = "Wasting Onset (Birth)",
    "wasted_onset_1to3m" = "Wasting Onset (1-3 months)",
    "wasted_onset_4to6m" = "Wasting Onset (4-6 months)",
    "wasted_onset_7to10m" = "Wasting Onset (7-10 months)",
    
    "mat_any_anemia" = "Any anemia during pregnancy", 
    "mat_any_sev_anemia" = "Any severe anemia during pregnancy", 
    
    "mat_any_parasitemia_tri2" = "Any parasitemia during pregnancy (2nd trimester)", 
    "mat_any_parasitemia_tri3" = "Any parasitemia during pregnancy (3rd trimester)", 
    "mat_any_parasitemia_delivery" = "Any parasitemia at delivery",
    "mat_any_parasitemia" = "Any parasitemia during pregnancy", 
    
    "mat_asymp_parasitemia_tri2" = "Asymptomatic parasitemia during pregnancy (2nd trimester)", 
    "mat_asymp_parasitemia_tri3" = "Asymptomatic parasitemia during pregnancy (3rd trimester)", 
    "mat_asymp_parasitemia_delivery" = "Asymptomatic parasitemia at delivery",
    "mat_any_asymp_parasitemia" = "Any asymptomatic parasitemia during pregnancy", 
    
    "mat_symp_parasitemia_tri2" = "Symptomatic parasitemia during pregnancy (2nd trimester)", 
    "mat_symp_parasitemia_tri3" = "Symptomatic parasitemia during pregnancy (3rd trimester)", 
    "mat_symp_parasitemia_delivery" = "Symptomatic parasitemia at delivery",
    "mat_any_symp_parasitemia" = "Any symptomatic parasitemia during pregnancy", 
    
    "mat_comp_malaria_tri2" = "Any severe malaria during pregnancy (2nd trimester)", 
    "mat_comp_malaria_tri3" = "Any severe malaria during pregnancy (3rd trimester)", 
    "mat_uncomp_malaria_tri2" = "Any uncomplicated malaria during pregnancy (2nd trimester)",
    "mat_uncomp_malaria_tri3" = "Any uncomplicated malaria during pregnancy (3rd trimester)", 
    "mat_uncomp_malaria_delivery" = "Any uncomplicated malaria at delivery",
    "mat_any_uncomp_malaria" = "Any uncomplicated malaria during pregnancy", 
    "mat_any_comp_malaria" = "Any complicated malaria during pregnancy", 
    "gwg_per_week" = "Gestational weight gain per week",
    "gwg_per_week_below_med" = "Below median gestational weight gain per week",
    "anyHP" = "Any placental malaria by histopathology",
    "any_PM" = "Any placental malaria", 
    "past_PM" = "Past placental malaria",
    "active_PM" = "Active placental malaria",
    "highgrade_past_PM" = "High-grade past placental malaria",
    "preterm" = "Preterm birth", 
    "lbw" = "Low birth weight", 
    "sga" = "Small for gestational age",
    "mat_azithro" = "Azithromycin use during pregnancy",
    "mat_tetracycline" = "Tetracycline use during pregnancy", 
    "mat_doxycycline" = "Doxycycline use during pregnancy",
    "mat_metronidazole" = "Metronidazole use during pregnancy",
    "mat_ferrous" = "Ferrous use during pregnancy", 
    "mat_n_ferrous" = "Number of ferrous prescriptions during pregnancy",
    
    "child_anemia" = "Child anemia", 
    "child_anemia_2m" = "Child anemia (2 months)", 
    "child_anemia_6m" = "Child anemia (6 months)", 
    "child_anemia_13m" = "Child anemia (13 months)",
    
    "child_sev_anemia" = "Child severe anemia", 
    "child_sev_anemia_2m" = "Child severe anemia (2 months)", 
    "child_sev_anemia_6m" = "Child severe anemia (6 months)", 
    "child_sev_anemia_13m" = "Child severe anemia (13 months)", 
    
    "child_antimalarial" = "Child antimalarial use", 
    "child_antimalarial_1m" = "Child antimalarial use (1 month)", 
    "child_antimalarial_2m" = "Child antimalarial use (2 months)", 
    "child_antimalarial_3m" = "Child antimalarial use (3 months)", 
    "child_antimalarial_4m" = "Child antimalarial use (4 months)", 
    "child_antimalarial_5m" = "Child antimalarial use (5 months)", 
    "child_antimalarial_6m" = "Child antimalarial use (6 months)", 
    "child_antimalarial_7m" = "Child antimalarial use (7 months)", 
    "child_antimalarial_8m" = "Child antimalarial use (8 months)", 
    "child_antimalarial_9m" = "Child antimalarial use (9 months)", 
    "child_antimalarial_10m" = "Child antimalarial use (10 months)", 
    "child_antimalarial_11m" = "Child antimalarial use (11 months)", 
    "child_antimalarial_12m" = "Child antimalarial use (12 months)", 
    "child_antimalarial_13m" = "Child antimalarial use (13 months)", 
    "child_antimalarial_1to3m" = "Child antimalarial use (1-3 months)", 
    "child_antimalarial_4to6m" = "Child antimalarial use (4-6 months)", 
    "child_antimalarial_7to9m" = "Child antimalarial use (7-9 months)", 
    "child_antimalarial_10to12m" = "Child antimalarial use (10-12 months)", 
    
    "child_antiparasitic" = "Child antiparasitic use", 
    "child_antiparasitic_1m" = "Child antiparasitic use (1 month)", 
    "child_antiparasitic_2m" = "Child antiparasitic use (2 months)", 
    "child_antiparasitic_3m" = "Child antiparasitic use (3 months)", 
    "child_antiparasitic_4m" = "Child antiparasitic use (4 months)", 
    "child_antiparasitic_5m" = "Child antiparasitic use (5 months)", 
    "child_antiparasitic_6m" = "Child antiparasitic use (6 months)", 
    "child_antiparasitic_7m" = "Child antiparasitic use (7 months)", 
    "child_antiparasitic_8m" = "Child antiparasitic use (8 months)", 
    "child_antiparasitic_9m" = "Child antiparasitic use (9 months)", 
    "child_antiparasitic_10m" = "Child antiparasitic use (10 months)", 
    "child_antiparasitic_11m" = "Child antiparasitic use (11 months)", 
    "child_antiparasitic_12m" = "Child antiparasitic use (12 months)", 
    "child_antiparasitic_13m" = "Child antiparasitic use (13 months)", 
    "child_antiparasitic_1to3m" = "Child antiparasitic use (1-3 months)", 
    "child_antiparasitic_4to6m" = "Child antiparasitic use (4-6 months)", 
    "child_antiparasitic_7to9m" = "Child antiparasitic use (7-9 months)", 
    "child_antiparasitic_10to12m" = "Child antiparasitic use (10-12 months)", 

    "child_antiviral" = "Child antiviral use", 
    "child_antiviral_1m" = "Child antiviral use (1 month)", 
    "child_antiviral_2m" = "Child antiviral use (2 months)", 
    "child_antiviral_3m" = "Child antiviral use (3 months)", 
    "child_antiviral_4m" = "Child antiviral use (4 months)", 
    "child_antiviral_5m" = "Child antiviral use (5 months)", 
    "child_antiviral_6m" = "Child antiviral use (6 months)", 
    "child_antiviral_7m" = "Child antiviral use (7 months)", 
    "child_antiviral_8m" = "Child antiviral use (8 months)", 
    "child_antiviral_9m" = "Child antiviral use (9 months)", 
    "child_antiviral_10m" = "Child antiviral use (10 months)", 
    "child_antiviral_11m" = "Child antiviral use (11 months)", 
    "child_antiviral_12m" = "Child antiviral use (12 months)", 
    "child_antiviral_13m" = "Child antiviral use (13 months)", 
    "child_antiviral_1to3m" = "Child antiviral use (1-3 months)", 
    "child_antiviral_4to6m" = "Child antiviral use (4-6 months)", 
    "child_antiviral_7to9m" = "Child antiviral use (7-9 months)", 
    "child_antiviral_10to12m" = "Child antiviral use (10-12 months)", 
    
    "child_betalactams" = "Child beta-lactam use", 
    "child_betalactams_1m" = "Child beta-lactam use (1 month)", 
    "child_betalactams_2m" = "Child beta-lactam use (2 months)", 
    "child_betalactams_3m" = "Child beta-lactam use (3 months)", 
    "child_betalactams_4m" = "Child beta-lactam use (4 months)", 
    "child_betalactams_5m" = "Child beta-lactam use (5 months)", 
    "child_betalactams_6m" = "Child beta-lactam use (6 months)", 
    "child_betalactams_7m" = "Child beta-lactam use (7 months)", 
    "child_betalactams_8m" = "Child beta-lactam use (8 months)", 
    "child_betalactams_9m" = "Child beta-lactam use (9 months)", 
    "child_betalactams_10m" = "Child beta-lactam use (10 months)", 
    "child_betalactams_11m" = "Child beta-lactam use (11 months)", 
    "child_betalactams_12m" = "Child beta-lactam use (12 months)", 
    "child_betalactams_13m" = "Child beta-lactam use (13 months)", 
    "child_betalactams_1to3m" = "Child beta-lactam use (1-3 months)", 
    "child_betalactams_4to6m" = "Child beta-lactam use (4-6 months)", 
    "child_betalactams_7to9m" = "Child beta-lactam use (7-9 months)", 
    "child_betalactams_10to12m" = "Child beta-lactam use (10-12 months)", 
    
    
    "child_fluoroquinolones" = "Child fluoroquinolone use", 
    "child_fluoroquinolones_1m" = "Child fluoroquinolone use (1 month)", 
    "child_fluoroquinolones_2m" = "Child fluoroquinolone use (2 months)", 
    "child_fluoroquinolones_3m" = "Child fluoroquinolone use (3 months)", 
    "child_fluoroquinolones_4m" = "Child fluoroquinolone use (4 months)", 
    "child_fluoroquinolones_5m" = "Child fluoroquinolone use (5 months)", 
    "child_fluoroquinolones_6m" = "Child fluoroquinolone use (6 months)", 
    "child_fluoroquinolones_7m" = "Child fluoroquinolone use (7 months)", 
    "child_fluoroquinolones_8m" = "Child fluoroquinolone use (8 months)", 
    "child_fluoroquinolones_9m" = "Child fluoroquinolone use (9 months)", 
    "child_fluoroquinolones_10m" = "Child fluoroquinolone use (10 months)", 
    "child_fluoroquinolones_11m" = "Child fluoroquinolone use (11 months)", 
    "child_fluoroquinolones_12m" = "Child fluoroquinolone use (12 months)", 
    "child_fluoroquinolones_13m" = "Child fluoroquinolone use (13 months)", 
    "child_fluoroquinolones_1to3m" = "Child fluoroquinolone use (1-3 months)", 
    "child_fluoroquinolones_4to6m" = "Child fluoroquinolone use (4-6 months)", 
    "child_fluoroquinolones_7to9m" = "Child fluoroquinolone use (7-9 months)", 
    "child_fluoroquinolones_10to12m" = "Child fluoroquinolone use (10-12 months)", 
    
    "child_sulfonamides" = "Child sulfonamide use", 
    "child_sulfonamides_1m" = "Child sulfonamide use (1 month)", 
    "child_sulfonamides_2m" = "Child sulfonamide use (2 months)", 
    "child_sulfonamides_3m" = "Child sulfonamide use (3 months)", 
    "child_sulfonamides_4m" = "Child sulfonamide use (4 months)", 
    "child_sulfonamides_5m" = "Child sulfonamide use (5 months)", 
    "child_sulfonamides_6m" = "Child sulfonamide use (6 months)", 
    "child_sulfonamides_7m" = "Child sulfonamide use (7 months)", 
    "child_sulfonamides_8m" = "Child sulfonamide use (8 months)", 
    "child_sulfonamides_9m" = "Child sulfonamide use (9 months)", 
    "child_sulfonamides_10m" = "Child sulfonamide use (10 months)", 
    "child_sulfonamides_11m" = "Child sulfonamide use (11 months)", 
    "child_sulfonamides_12m" = "Child sulfonamide use (12 months)", 
    "child_sulfonamides_13m" = "Child sulfonamide use (13 months)", 
    "child_sulfonamides_1to3m" = "Child sulfonamide use (1-3 months)", 
    "child_sulfonamides_4to6m" = "Child sulfonamide use (4-6 months)", 
    "child_sulfonamides_7to9m" = "Child sulfonamide use (7-9 months)", 
    "child_sulfonamides_10to12m" = "Child sulfonamide use (10-12 months)", 
    
    "child_antibacterial" = "Child antibacterial use", 
    "child_antibacterial_1m" = "Child antibacterial use (1 month)", 
    "child_antibacterial_2m" = "Child antibacterial use (2 months)", 
    "child_antibacterial_3m" = "Child antibacterial use (3 months)", 
    "child_antibacterial_4m" = "Child antibacterial use (4 months)", 
    "child_antibacterial_5m" = "Child antibacterial use (5 months)", 
    "child_antibacterial_6m" = "Child antibacterial use (6 months)", 
    "child_antibacterial_7m" = "Child antibacterial use (7 months)", 
    "child_antibacterial_8m" = "Child antibacterial use (8 months)", 
    "child_antibacterial_9m" = "Child antibacterial use (9 months)", 
    "child_antibacterial_10m" = "Child antibacterial use (10 months)", 
    "child_antibacterial_11m" = "Child antibacterial use (11 months)", 
    "child_antibacterial_12m" = "Child antibacterial use (12 months)", 
    "child_antibacterial_13m" = "Child antibacterial use (13 months)", 
    "child_antibacterial_1to3m" = "Child antibacterial use (1-3 months)", 
    "child_antibacterial_4to6m" = "Child antibacterial use (4-6 months)", 
    "child_antibacterial_7to9m" = "Child antibacterial use (7-9 months)", 
    "child_antibacterial_10to12m" = "Child antibacterial use (10-12 months)", 
    
    
    "child_other_antibacterial" = "Child other antibacterial use", 
    "child_other_antibacterial_1m" = "Child other antibacterial use (1 month)", 
    "child_other_antibacterial_2m" = "Child other antibacterial use (2 months)", 
    "child_other_antibacterial_3m" = "Child other antibacterial use (3 months)", 
    "child_other_antibacterial_4m" = "Child other antibacterial use (4 months)", 
    "child_other_antibacterial_5m" = "Child other antibacterial use (5 months)", 
    "child_other_antibacterial_6m" = "Child other antibacterial use (6 months)", 
    "child_other_antibacterial_7m" = "Child other antibacterial use (7 months)", 
    "child_other_antibacterial_8m" = "Child other antibacterial use (8 months)", 
    "child_other_antibacterial_9m" = "Child other antibacterial use (9 months)", 
    "child_other_antibacterial_10m" = "Child other antibacterial use (10 months)", 
    "child_other_antibacterial_11m" = "Child other antibacterial use (11 months)", 
    "child_other_antibacterial_12m" = "Child other antibacterial use (12 months)", 
    "child_other_antibacterial_13m" = "Child other antibacterial use (13 months)", 
    "child_other_antibacterial_1to3m" = "Child other antibacterial use (1-3 months)", 
    "child_other_antibacterial_4to6m" = "Child other antibacterial use (4-6 months)", 
    "child_other_antibacterial_7to9m" = "Child other antibacterial use (7-9 months)", 
    "child_other_antibacterial_10to12m" = "Child other antibacterial use (10-12 months)", 
    
    "child_first_malaria" = "First clinical malaria episode", 
    "child_first_malaria_1to3m" = "First clinical malaria episode (1-3 months)", 
    "child_first_malaria_4to6m" = "First clinical malaria episode (4-6 months)", 
    "child_first_malaria_7to9m" = "First clinical malaria episode (7-9 months)", 
    "child_first_malaria_10to12m" = "First clinical malaria episode (10-12 months)", 
    
    "child_uncomp_malaria" = "Child uncomplicated malaria", 
    "child_uncomp_malaria_1m" = "Child uncomplicated malaria (1 month)", 
    "child_uncomp_malaria_2m" = "Child uncomplicated malaria (2 months)", 
    "child_uncomp_malaria_3m" = "Child uncomplicated malaria (3 months)", 
    "child_uncomp_malaria_4m" = "Child uncomplicated malaria (4 months)", 
    "child_uncomp_malaria_5m" = "Child uncomplicated malaria (5 months)", 
    "child_uncomp_malaria_6m" = "Child uncomplicated malaria (6 months)", 
    "child_uncomp_malaria_7m" = "Child uncomplicated malaria (7 months)", 
    "child_uncomp_malaria_8m" = "Child uncomplicated malaria (8 months)", 
    "child_uncomp_malaria_9m" = "Child uncomplicated malaria (9 months)", 
    "child_uncomp_malaria_10m" = "Child uncomplicated malaria (10 months)", 
    "child_uncomp_malaria_11m" = "Child uncomplicated malaria (11 months)", 
    "child_uncomp_malaria_12m" = "Child uncomplicated malaria (12 months)", 
    "child_uncomp_malaria_13m" = "Child uncomplicated malaria (13 months)", 
    "child_uncomp_malaria_1to3m" = "Child uncomplicated malaria (1-3 months)", 
    "child_uncomp_malaria_4to6m" = "Child uncomplicated malaria (4-6 months)", 
    "child_uncomp_malaria_7to9m" = "Child uncomplicated malaria (7-9 months)", 
    "child_uncomp_malaria_10to12m" = "Child uncomplicated malaria (10-12 months)", 
    
    "child_comp_malaria" = "Child complicated malaria", 
    "child_comp_malaria_1m" = "Child complicated malaria (1 month)", 
    "child_comp_malaria_2m" = "Child complicated malaria (2 months)", 
    "child_comp_malaria_3m" = "Child complicated malaria (3 months)", 
    "child_comp_malaria_4m" = "Child complicated malaria (4 months)", 
    "child_comp_malaria_5m" = "Child complicated malaria (5 months)", 
    "child_comp_malaria_6m" = "Child complicated malaria (6 months)", 
    "child_comp_malaria_7m" = "Child complicated malaria (7 months)", 
    "child_comp_malaria_8m" = "Child complicated malaria (8 months)", 
    "child_comp_malaria_9m" = "Child complicated malaria (9 months)", 
    "child_comp_malaria_10m" = "Child complicated malaria (10 months)", 
    "child_comp_malaria_11m" = "Child complicated malaria (11 months)", 
    "child_comp_malaria_12m" = "Child complicated malaria (12 months)", 
    "child_comp_malaria_13m" = "Child complicated malaria (13 months)", 
    "child_comp_malaria_1to3m" = "Child complicated malaria (1-3 months)", 
    "child_comp_malaria_4to6m" = "Child complicated malaria (4-6 months)", 
    "child_comp_malaria_7to9m" = "Child complicated malaria (7-9 months)", 
    "child_comp_malaria_10to12m" = "Child complicated malaria (10-12 months)", 
    
    "child_any_parasitemia" = "Child any parasitemia",
    "child_any_parasitemia_1m" = "Child any parasitemia (1 month)", 
    "child_any_parasitemia_2m" = "Child any parasitemia (2 months)", 
    "child_any_parasitemia_3m" = "Child any parasitemia (3 months)", 
    "child_any_parasitemia_4m" = "Child any parasitemia (4 months)", 
    "child_any_parasitemia_5m" = "Child any parasitemia (5 months)", 
    "child_any_parasitemia_6m" = "Child any parasitemia (6 months)", 
    "child_any_parasitemia_7m" = "Child any parasitemia (7 months)", 
    "child_any_parasitemia_8m" = "Child any parasitemia (8 months)", 
    "child_any_parasitemia_9m" = "Child any parasitemia (9 months)", 
    "child_any_parasitemia_10m" = "Child any parasitemia (10 months)", 
    "child_any_parasitemia_11m" = "Child any parasitemia (11 months)", 
    "child_any_parasitemia_12m" = "Child any parasitemia (12 months)", 
    "child_any_parasitemia_13m" = "Child any parasitemia (13 months)", 
    "child_any_parasitemia_1to3m" = "Child any parasitemia (1-3 months)", 
    "child_any_parasitemia_4to6m" = "Child any parasitemia (4-6 months)", 
    "child_any_parasitemia_7to9m" = "Child any parasitemia (7-9 months)", 
    "child_any_parasitemia_10to12m" = "Child any parasitemia (10-12 months)",
    
    "child_any_asymp_parasitemia_1to3m" = "Child asymptomatic parasitemia (1-3 months)", 
    "child_any_asymp_parasitemia_4to6m" = "Child asymptomatic parasitemia (4-6 months)", 
    "child_any_asymp_parasitemia_7to9m" = "Child asymptomatic parasitemia (7-9 months)", 
    
    "child_any_symp_parasitemia_1to3m" = "Child symptomatic parasitemia (1-3 months)", 
    "child_any_symp_parasitemia_4to6m" = "Child symptomatic parasitemia (4-6 months)", 
    "child_any_symp_parasitemia_7to9m" = "Child symptomatic parasitemia (7-9 months)")

mediator_levels = 
  c("total", "all",
    "birth_period",
    glue('laz_{c("birth", "1to3m", "4to6m", "7to9m")}'),
    glue('wlz_{c("birth", "1to3m", "4to6m", "7to9m")}'),
    glue('wasted_onset_{c("birth", "1to3m", "4to6m", "7to9m")}'),
    "mat_any_uncomp_malaria", "mat_uncomp_malaria_tri2", "mat_uncomp_malaria_tri3", "mat_uncomp_malaria_delivery",  
    "mat_any_comp_malaria","mat_comp_malaria_tri2", "mat_comp_malaria_tri3", "mat_comp_malaria_delivery", 
    
    "mat_any_parasitemia", "mat_any_parasitemia_tri2", "mat_any_parasitemia_tri3", "mat_any_parasitemia_delivery",
    "mat_any_asymp_parasitemia", "mat_asymp_parasitemia_tri2", "mat_asymp_parasitemia_tri3", "mat_asymp_parasitemia_delivery",
    "mat_any_symp_parasitemia", "mat_symp_parasitemia_tri2", "mat_symp_parasitemia_tri3", "mat_symp_parasitemia_delivery",
    
    "anyHP", "any_PM", "past_PM", "active_PM", "highgrade_past_PM",
    
    "mat_any_anemia", "mat_any_sev_anemia",
    "mat_azithro", "mat_tetracycline", "mat_doxycycline", "mat_metronidazole", "mat_ferrous", "mat_n_ferrous",
    
    "gwg_per_week", "gwg_per_week_below_med", "gwg_per_week_binary", "preterm", "lbw", "sga",

    "child_first_malaria", glue("child_first_malaria_{child_ages}m"),
    "child_uncomp_malaria", glue("child_uncomp_malaria_{child_ages}m"),
    "child_comp_malaria", glue("child_comp_malaria_{child_ages}m"),
    "child_any_parasitemia", glue("child_any_parasitemia_{child_ages}m"),
    glue("child_any_asymp_parasitemia_{child_ages}m"),
    glue("child_any_symp_parasitemia_{child_ages}m"),
    "child_anemia", "child_anemia_2m", "child_anemia_6m", "child_anemia_13m",  
    "child_sev_anemia", "child_sev_anemia_2m", "child_sev_anemia_6m", "child_sev_anemia_13m",
    
    "child_antimalarial", glue("child_antimalarial_{child_ages}m"),
    "child_antiparasitic", glue("child_antiparasitic_{child_ages}m"),
    "child_antiviral", glue("child_antiviral_{child_ages}m"),
    "child_antibacterial", glue("child_antibacterial_{child_ages}m"),
    "child_betalactams", glue("child_betalactams_{child_ages}m"),
    "child_fluoroquinolones", glue("child_fluoroquinolones_{child_ages}m"),
    "child_sulfonamides", glue("child_sulfonamides_{child_ages}m"),
    "child_other_antibacterial", glue("child_other_antibacterial_{child_ages}m"))

mediator_labels_df = data.frame(original = names(mediator_labels), mediator_formatted_label = as.character(mediator_labels)) %>% 
  mutate(original = factor(original, levels = mediator_levels)) %>% 
  arrange(original)

#' Join human-readable mediator labels onto a data frame
#'
#' Renames the specified mediator column to "original", joins the global
#' mediator_labels_df lookup table, and returns the data frame with a new
#' mediator_formatted_label factor column.
#'
#' @param df Data frame containing a mediator variable to label.
#' @param med_var Character name of the column holding mediator codes.
#' @return The input data frame with mediator_formatted_label added.
label_mediators = function(df, med_var) {
  df %>%
    rename(original = med_var) %>% 
    left_join(mediator_labels_df, by = "original") %>% 
    mutate(mediator_formatted_label = factor(mediator_formatted_label, levels = mediator_labels_df %>% pull(mediator_formatted_label))) 
}

#' Format mediator variables for heatmap and forest plot display
#'
#' Parses mediator names into a mediator label and age/time period component,
#' adds significance color coding, effect size, maternal/child grouping, and
#' joins formatted labels via label_mediators().
#'
#' @param df Data frame with mediator names, est, sig, and CI columns.
#' @param mediator_colname Character name of the mediator column
#'   (default "mediator").
#' @param mediator_label_source Character name of the column to pass to
#'   label_mediators() (default "mediator_label").
#' @return The input data frame augmented with mediator_age, sig_color,
#'   effect_size, sig_diff, med_group, and mediator_formatted_label columns.
format_mediators_for_plots = function(df, mediator_colname = "mediator", mediator_label_source = "mediator_label") {
  df %>% 
    rename(mediator = !!sym(mediator_colname)) %>% 
    mutate(mediator_age = str_extract(df[[mediator_colname]], "[^_]+m$"),
           mediator_age = if_else(str_detect(mediator, "delivery"), "delivery", mediator_age), 
           mediator_age = if_else(str_detect(mediator, "tri2"), "tri2", mediator_age), 
           mediator_age = if_else(str_detect(mediator, "tri3"), "tri3", mediator_age),
           mediator_label = str_remove(mediator, paste0("_", mediator_age)),
           
           mediator_age = str_replace_all(mediator_age, "m", " months"),
           mediator_age = str_replace_all(mediator_age, "to", "-"),
           mediator_age = if_else(str_detect(mediator, "tri2"), "2nd Trimester", mediator_age), 
           mediator_age = if_else(str_detect(mediator, "tri3"), "3rd Trimester", mediator_age), 
           mediator_age = if_else(str_detect(mediator, "delivery"), "Delivery", mediator_age), 
           mediator_age = if_else(str_detect(mediator, "preterm"), "All", mediator_age), 
           
           mediator_age = if_else(is.na(mediator_age), "All", mediator_age),
           age = factor(mediator_age, levels = c("All", "2nd Trimester", "3rd Trimester", "Delivery", "Birth", paste0(1:13, " months"),
                                                 "1-3 months", "4-6 months", "7-9 months", "10-12 months")), 
           sig_color = case_when(is.na(est) ~ "Not Estimated", 
                                 !sig ~ "Not Significant",
                                 sig & est < 1 ~ "Significantly Lower",
                                 sig & est > 1 ~ "Significantly Higher"),
           sig_color = factor(sig_color, levels = c("Not Estimated", "Significantly Lower", "Not Significant", "Significantly Higher")),
           effect_size = abs(1-est), 
           sig_diff = factor(sig, levels = c(TRUE, FALSE), 
                             labels = c("Significant", "Not significant")), 
           med_group = if_else(mediator %in% mat_birth_mediator_list, "Maternal", "Child"))  %>% 
    label_mediators(med_var = mediator_label_source)
}


