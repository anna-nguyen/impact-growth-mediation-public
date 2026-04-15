################################################################################
# @Description - Plots continuous mediated effects on LAZ by treatment
#   contrast (overall) for the INTERGROWTH-21st subsample
# @Inputs - 0-config.R (sourced for shared settings and helper functions)
#   ig_results/vars_for_cont_mediation.RDS (IG-21 filtered mediator combos)
#   ig_results/cont-mediation/all_continuous_mediation_results.RDS (IG-21
#     continuous mediation estimates)
# @Outputs - figures/ig21/Supp5F4-laz_mediated_effects_overall.png
################################################################################
rm(list = ls())
source("0-config.R")

cont_filtered_df = readRDS(here("ig_results", "vars_for_cont_mediation.RDS")) %>% 
  select(mediator = med, contrast, outcome = out, gravidity, gender) %>% 
  distinct() %>% 
  mutate(keep = T)

mediated_effects = readRDS(here("ig_results", "cont-mediation", "all_continuous_mediation_results.RDS")) %>% 
  left_join(cont_filtered_df, by = c("mediator", "contrast", "outcome", "gravidity", "gender")) %>% 
  filter(keep)

cont_mediation_results = mediated_effects %>% 
  label_mediators(med_var = "mediator") %>% 
  rename(mediator = original) %>% 
  mutate(age = factor(age, levels = c("Birth", "1-3 months", "4-6 months", "7-9 months", "10-12 months"))) %>% 
  mutate(gravidity = factor(gravidity, levels = (c("Multigravida", "Primigravida", "All")))) %>% 
  filter(age != "Birth", mediator != "total") 

contrasts = 
  unglue::unglue(cont_mediation_results$contrast, "{tr} vs {ref}") %>% 
  bind_rows()

cont_mediation_results = cont_mediation_results %>% 
  bind_cols(contrasts) %>% 
  mutate(color_label = 
           case_when(sig & est<0 ~ glue("Favors {ref}"),
                     sig & est>0 ~ glue("Favors {tr}"),
                     TRUE ~ "No significant difference")) 

color_palette = 
  c("Favors DP+SP" = "#7774A0", 
    "Favors DP" = "#7AAEBD",
    "Favors SP" = "#E2856E",
    "No significant difference" = "darkgray")

strat_color_palette = 
  c("Primigravida" = "#E09BB8", 
    "Multigravida" = "#87BFE7", 
    "Female" = "#E09BB8", 
    "Male"= "#87BFE7")

plot_mediated_effects = function(out_str, contrast_str, gravidity_str = "All", gender_str = "All"){

  mediation_results = 
    cont_mediation_results %>% 
    filter(outcome == out_str, 
           contrast == contrast_str)
  
  if (gravidity_str == "All" & gender_str == "All"){
    mediation_results = mediation_results %>% 
      filter(gender == "All", gravidity == "All")
  } else if (gravidity_str != "All") {
    mediation_results = mediation_results %>% 
      filter(gender == "All", gravidity == gravidity_str) 
  } else if (gender_str != "All"){
    mediation_results = mediation_results %>% 
      filter(gender == gender_str, gravidity == "All") 
  }
  
  plt = 
    ggplot(mediation_results, 
           aes(x = mediator_formatted_label, y = est, color = color_label)) +  
    geom_hline(yintercept = 0, linetype = "dashed") +
    geom_point(position = position_dodge(0.5)) + 
    geom_linerange(aes(ymin = ci_lb, ymax = ci_ub), position = position_dodge(0.5)) + 
    scale_color_manual(values = color_palette, drop = FALSE) +
    facet_wrap(~age, nrow = 1) + 
    coord_flip() +
    theme_minimal() + 
    guides(color = guide_legend(reverse = TRUE))+ 
    scale_x_discrete(limits = rev) +
    xlab("") + 
    ylab(glue("Difference in {toupper(out_str)}")) + 
    ggtitle(contrast_str)  +
    labs(color = "") + 
    theme(plot.title = element_text(hjust = 0.5, face = "bold"), 
          legend.position = "none")
    
  plt
}

# Overall Mediated Effects

laz_overall = 
  plot_grid(plot_mediated_effects("laz", "DP+SP vs SP") + scale_y_continuous(breaks = c(-0.1, 0, 0.1), limits = c(-0.22, 0.2)),
            plot_mediated_effects("laz", "DP vs SP") + scale_y_continuous(breaks = c(-0.1, 0, 0.1), limits = c(-0.22, 0.2)),
            plot_mediated_effects("laz", "DP+SP vs DP") + scale_y_continuous(breaks = c(-0.1, 0, 0.1), limits = c(-0.22, 0.2)),
            ncol = 1, align = "v", 
            rel_heights = c(4.5, 4.5, 3.5))

ggsave(here("figures", "ig21", "Supp5F4-laz_mediated_effects_overall.png"), 
       ggarrange(laz_overall, legend.grob = tr_legend, legend = "bottom"), 
       height = 8, width = 8, bg = "white")



