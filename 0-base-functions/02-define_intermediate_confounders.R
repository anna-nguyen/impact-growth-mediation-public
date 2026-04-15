################################################################################
# @Description - Defines lists of intermediate (mediator-outcome) confounders
#   for each mediator-outcome pair in the time-varying mediation analysis,
#   organized by time period and mediator type.
################################################################################
moc_zscores_1to3m = c("laz_birth", "wlz_birth")
moc_zscores_4to6m = c(paste0("wlz_", c("birth", "1to3m")), paste0("laz_", c("birth", "1to3m")))
moc_zscores_7to9m = c(paste0("wlz_", c("birth", "1to3m", "4to6m")), paste0("laz_", c("birth", "1to3m", "4to6m")))

med_out_confounders_list = list(
  "laz_birth" = c("mat_any_anemia", "mat_any_uncomp_malaria", "mat_any_parasitemia", "mat_metronidazole", "any_PM", "active_PM",
                  "gwg_per_week_below_med", "preterm", "lbw"),
  
  "laz_1to3m" = c("mat_any_anemia", "mat_any_uncomp_malaria", "mat_any_parasitemia", "mat_metronidazole", "any_PM", "active_PM",
                  "gwg_per_week_below_med", "preterm", "lbw", 
                  moc_zscores_1to3m),
  
  "laz_4to6m" = c("mat_any_anemia", "mat_any_uncomp_malaria", "mat_any_parasitemia", "mat_metronidazole", "any_PM", "active_PM",
                  "gwg_per_week_below_med", "preterm", "lbw", 
                  moc_zscores_4to6m,
                  paste0("child_antibacterial_", c("1to3m")), 
                  paste0("child_any_parasitemia_", c("1to3m")), 
                  paste0("child_uncomp_malaria_", c("1to3m"))),
  
  "laz_7to9m" = c("mat_any_anemia", "mat_any_uncomp_malaria", "mat_any_parasitemia", "mat_metronidazole", "any_PM", "active_PM",
                  "gwg_per_week_below_med", "preterm", "lbw", 
                  moc_zscores_7to9m,
                  paste0("child_antibacterial_", c("1to3m", "4to6m")), 
                  paste0("child_any_parasitemia_", c("1to3m", "4to6m")), 
                  paste0("child_uncomp_malaria_", c("1to3m", "4to6m"))),
  
  "wlz_birth" = c("mat_any_anemia", "mat_any_uncomp_malaria", "mat_any_parasitemia", "mat_metronidazole", "any_PM", "active_PM",
                  "gwg_per_week_below_med", "preterm", "lbw"),
  
  "wlz_1to3m" = c("mat_any_anemia", "mat_any_uncomp_malaria", "mat_any_parasitemia", "mat_metronidazole", "any_PM", "active_PM",
                  "gwg_per_week_below_med", "preterm", "lbw", 
                  moc_zscores_1to3m),
  
  "wlz_4to6m" = c("mat_any_anemia", "mat_any_uncomp_malaria", "mat_any_parasitemia", "mat_metronidazole", "any_PM", "active_PM",
                  "gwg_per_week_below_med", "preterm", "lbw", 
                  moc_zscores_4to6m,
                  paste0("child_antibacterial_", c("1to3m")), 
                  paste0("child_any_parasitemia_", c("1to3m")), 
                  paste0("child_uncomp_malaria_", c("1to3m"))),
  
  "wlz_7to9m" = c("mat_any_anemia", "mat_any_uncomp_malaria", "mat_any_parasitemia", "mat_metronidazole", "any_PM", "active_PM",
                  "gwg_per_week_below_med", "preterm", "lbw", 
                  moc_zscores_7to9m,
                  paste0("child_antibacterial_", c("1to3m", "4to6m")), 
                  paste0("child_any_parasitemia_", c("1to3m", "4to6m")), 
                  paste0("child_uncomp_malaria_", c("1to3m", "4to6m"))),
  
  "mat_any_uncomp_malaria" = c("mat_any_parasitemia"),    
  "mat_any_parasitemia" = c("mat_any_uncomp_malaria"),
  
  "any_PM" = c("mat_any_uncomp_malaria"),   
  "past_PM" = c("mat_any_uncomp_malaria"),
  "highgrade_past_PM" = c("mat_any_uncomp_malaria"),  
  "active_PM" = c("past_PM"),
  
  "mat_any_anemia" = c("mat_any_uncomp_malaria", "mat_any_parasitemia"),
  "mat_ferrous" = c("mat_any_uncomp_malaria", "mat_any_anemia"),
  "mat_metronidazole" = c("mat_any_uncomp_malaria", "mat_any_parasitemia"),
  
  "gwg_per_week_below_med" = c("mat_any_anemia", "mat_any_uncomp_malaria", "mat_any_parasitemia", "mat_metronidazole", "any_PM", "active_PM"),
  "preterm" = c("gwg_per_week_below_med", "mat_any_anemia", "mat_any_uncomp_malaria", "mat_any_parasitemia", "mat_metronidazole", "any_PM", "active_PM"),
  "lbw" = c("gwg_per_week_below_med", "preterm", "mat_any_anemia", "mat_any_uncomp_malaria", "mat_any_parasitemia", "mat_metronidazole", "any_PM", "active_PM"),
  "sga" = c("gwg_per_week_below_med", "preterm", "mat_any_anemia", "mat_any_uncomp_malaria", "mat_any_parasitemia", "mat_metronidazole", "any_PM", "active_PM"),
  
  
  "child_antibacterial_1to3m" = moc_zscores_1to3m,
  "child_antibacterial_4to6m" = c(moc_zscores_4to6m, "mat_metronidazole", paste0("child_antibacterial_", c("1to3m"))),
  "child_antibacterial_7to9m" = c(moc_zscores_7to9m, "mat_metronidazole", paste0("child_antibacterial_", c("1to3m", "4to6m"))),
  
  "child_betalactams_1to3m" = moc_zscores_1to3m,
  "child_betalactams_4to6m" = c(moc_zscores_4to6m, paste0("child_betalactams_", c("1to3m"))),
  "child_betalactams_7to9m" = c(moc_zscores_7to9m, paste0("child_betalactams_", c("1to3m", "4to6m"))),
  
  "child_any_parasitemia_1to3m" = c(moc_zscores_1to3m, "mat_any_anemia", "mat_any_uncomp_malaria", "mat_any_parasitemia", "any_PM"),
  "child_any_parasitemia_4to6m" = c(moc_zscores_4to6m, "mat_any_anemia", "mat_any_uncomp_malaria", "mat_any_parasitemia", "any_PM", 
                                    paste0("child_any_parasitemia_", c("1to3m"))),
  "child_any_parasitemia_7to9m" = c("mat_any_anemia", "mat_any_uncomp_malaria", "mat_any_parasitemia", "any_PM", 
                                    paste0("child_any_parasitemia_", c("1to3m", "4to6m"))),

  "child_uncomp_malaria_1to3m" = c(moc_zscores_1to3m, "mat_any_anemia", "mat_any_uncomp_malaria", "mat_any_parasitemia", "any_PM"),
  "child_uncomp_malaria_4to6m" = c(moc_zscores_4to6m, "mat_any_anemia", "mat_any_uncomp_malaria", "mat_any_parasitemia", "any_PM", 
                                   paste0("child_uncomp_malaria_", c("1to3m"))),
  "child_uncomp_malaria_7to9m" = c(moc_zscores_7to9m, "mat_any_anemia", "mat_any_uncomp_malaria", "mat_any_parasitemia", "any_PM", 
                                   paste0("child_uncomp_malaria_", c("1to3m", "4to6m"))),

  "child_antimalarial_1to3m" = c(moc_zscores_1to3m, "mat_any_anemia", "mat_any_uncomp_malaria", "mat_any_parasitemia", "any_PM"),
  "child_antimalarial_4to6m" = c(moc_zscores_4to6m, "mat_any_anemia", "mat_any_uncomp_malaria", "mat_any_parasitemia", "any_PM", 
                                 paste0("child_antimalarial_", c("1to3m")), 
                                 paste0("child_any_parasitemia_", c("1to3m")), 
                                 paste0("child_uncomp_malaria_", c("1to3m"))),
  "child_antimalarial_7to9m" = c(moc_zscores_7to9m, 
                                 "mat_any_anemia", "mat_any_uncomp_malaria", "mat_any_parasitemia", "any_PM", 
                                 paste0("child_antimalarial_", c("1to3m", "4to6m")), 
                                 paste0("child_any_parasitemia_", c("1to3m", "4to6m")), 
                                 paste0("child_uncomp_malaria_", c("1to3m", "4to6m"))),
  
  "child_anemia_2m" = c("mat_any_anemia", "mat_any_uncomp_malaria", "mat_any_parasitemia", "any_PM"),
  "child_anemia_6m" = c(moc_zscores_1to3m, "mat_any_anemia", "mat_any_uncomp_malaria", "mat_any_parasitemia", "any_PM", 
                        "child_anemia_2m",
                        paste0("child_any_parasitemia_", c("1to3m")), 
                        paste0("child_uncomp_malaria_", c("1to3m"))),
  
  "child_sev_anemia_2m" = c("mat_any_anemia", "mat_any_uncomp_malaria", "mat_any_parasitemia", "any_PM"),
  "child_sev_anemia_6m" = c(moc_zscores_1to3m, "mat_any_anemia", "mat_any_uncomp_malaria", "mat_any_parasitemia", "any_PM",  
                            "child_anemia_2m",
                            paste0("child_any_parasitemia_", c("1to3m")), 
                            paste0("child_uncomp_malaria_", c("1to3m")))
)

