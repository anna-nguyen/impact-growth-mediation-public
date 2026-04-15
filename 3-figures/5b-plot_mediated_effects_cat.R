################################################################################
# @Description - Plots categorical mediated effects on wasting and stunting
#   incidence by treatment contrast (overall)
# @Inputs - 0-config.R (sourced for shared settings and helper functions)
#   results/vars_for_cat_mediation.RDS (filtered mediator-contrast-outcome combos)
#   results/cat-mediation/all_categorical_mediation_results.RDS (mediation estimates)
# @Outputs - figures/supp/FigureS14-cat_mediation_wasting_overall.png
#   figures/supp/FigureS18-cat_mediation_stunting_overall.png
################################################################################
rm(list = ls())
source("0-config.R")

cat_filtered_df = readRDS(here("results", "vars_for_cat_mediation.RDS")) %>% 
  mutate(out = if_else(str_detect(out, "stunted"), "first_stunted", "wasted_onset")) %>% 
  select(mediator = med, contrast, outcome = out) %>% 
  distinct() %>%
  mutate(keep = T)

mediated_effects = readRDS(here("results", "cat-mediation", "all_categorical_mediation_results.RDS")) %>% 
  left_join(cat_filtered_df, by = c("mediator", "contrast", "outcome")) %>% 
  filter(keep) %>% 
  mutate(sig = ci_lb > 0 | ci_ub < 0) 

cat_mediation_results = mediated_effects %>% 
  label_mediators(med_var = "mediator") %>% 
  rename(mediator = original) %>% 
  mutate(age = factor(age, levels = c("Birth", "1-3 months", "4-6 months", "7-9 months", "10-12 months"))) %>% 
  filter(!(outcome == "first_stunted" & age %in% c("7-9 months", "10-12 months")))

contrasts = 
  unglue::unglue(cat_mediation_results$contrast, "{tr} vs {ref}") %>% 
  bind_rows()

cat_mediation_results = cat_mediation_results %>% 
  bind_cols(contrasts) %>% 
  mutate(color_label = 
           case_when(sig & est>0 ~ glue("Favors {ref}"),
                     sig & est<0 ~ glue("Favors {tr}"),
                     TRUE ~ "No significant difference")) 

color_palette = 
  c("Favors DP+SP" = "#7774A0", 
    "Favors DP" = "#7AAEBD",
    "Favors SP" = "#E2856E",
    "No significant difference" = "darkgray")

plot_mediated_effects = function(out_str, contrast_str){
  
  out_label = if_else(out_str == "first_stunted", "Stunting Incidence (% points)", "Wasting Incidence (% points)")
  mediation_results = 
    cat_mediation_results %>% 
    filter(outcome == out_str, 
           contrast == contrast_str)

  plt = 
    ggplot(mediation_results, 
           aes(x = mediator_formatted_label, y = est, color = color_label)) +  
    geom_hline(yintercept = 0, linetype = "dashed") +
    geom_point(position = position_dodge(0.5)) + 
    geom_linerange(aes(ymin = ci_lb, ymax = ci_ub), position = position_dodge(0.5)) + 
    scale_color_manual(values = color_palette) +
    facet_wrap(~age, nrow = 1) + 
    coord_flip() +
    theme_minimal() + 
    guides(color = guide_legend(reverse = TRUE))+ 
    scale_x_discrete(limits = rev) +
    xlab("") + 
    ylab(glue("Difference in {out_label}")) + 
    ggtitle(contrast_str)  +
    labs(color = "") + 
    theme(plot.title = element_text(hjust = 0.5, face = "bold"), 
          legend.position = "none")
  
  plt
}

wasted_overall = 
  plot_grid(plot_mediated_effects("wasted_onset", "DP+SP vs SP") + scale_y_continuous(limits = c(-7, 7), breaks = c(-5, 0, 5)),
            plot_mediated_effects("wasted_onset", "DP vs SP") + scale_y_continuous(limits = c(-7, 7), breaks = c(-5, 0, 5)),
            plot_mediated_effects("wasted_onset", "DP+SP vs DP") + scale_y_continuous(limits = c(-7, 7), breaks = c(-5, 0, 5)),
            ncol = 1, align = "v", 
            rel_heights = c(4, 4, 4))

ggsave(here("figures", "supp", "FigureS14-cat_mediation_wasting_overall.png"), 
       ggarrange(wasted_overall, 
                 legend.grob = tr_legend, 
                 legend = "bottom"), 
       height = 8, width = 8, bg = "white")


stunted_overall = 
  plot_grid(plot_mediated_effects("first_stunted", "DP+SP vs SP"),
            plot_mediated_effects("first_stunted", "DP vs SP"),
            plot_mediated_effects("first_stunted", "DP+SP vs DP"),
            ncol = 1, align = "v", 
            rel_heights = c(4.5, 4.5, 3.5))

ggsave(here("figures", "supp", "FigureS18-cat_mediation_stunting_overall.png"), 
       ggarrange(stunted_overall, 
                 legend.grob = tr_legend, 
                 legend = "bottom"), 
       height = 8, width = 8, bg = "white")
