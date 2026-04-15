################################################################################
# @Description - Plots heatmaps of treatment-mediator risk ratios for
#   maternal and child mediators, stratified by gravidity and gender
# @Inputs - 0-config.R (sourced for shared settings and helper functions)
#   results/filtered_mediators_by_prev.RDS (prevalence-filtered mediators)
#   results/cat_tr_med_results.RDS (treatment-mediator categorical results)
# @Outputs - figures/main/Figure4-combined_tr_med_heatmaps_by_gravidity.png
#   figures/supp/FigureS6-combined_tr_med_heatmaps_by_gender.png
################################################################################
rm(list = ls())
source(here::here("0-config.R"))
filtered_mediators = readRDS(here("results", "filtered_mediators_by_prev.RDS"))

tr_color_pal = c("SP" = "#E2856E", "DP" = "#7AAEBD", "DP+SP" = "#7774A0")

mediator_subset = c("child_anemia_2m", "child_anemia_6m", 
                    "child_betalactams_1to3m", "child_betalactams_4to6m", "child_betalactams_7to9m",
                    "child_antibacterial_1to3m", "child_antibacterial_4to6m", "child_antibacterial_7to9m",
                    "child_uncomp_malaria_1to3m", "child_uncomp_malaria_4to6m", "child_uncomp_malaria_7to9m",
                    "child_any_parasitemia_1to3m", "child_any_parasitemia_4to6m", "child_any_parasitemia_7to9m",
                    "mat_any_anemia", "any_PM", "active_PM", "mat_any_parasitemia", "mat_any_uncomp_malaria",
                    "gwg_per_week_below_med", "preterm", "lbw", "sga",
                    "mat_metronidazole")

plot_heatmaps = function(med_group_str, contrast_str, strat_var, color_breaks, color_limits, subset = T) {
  
  tr_med_results = readRDS(here("results", "cat_tr_med_results.RDS")) %>% 
    format_mediators_for_plots(mediator_colname = "y") %>% 
    inner_join(filtered_mediators %>% rename(mediator = med), by = c("mediator", "gravidity", "gender", "contrast")) %>% 
    mutate(gravidity = factor(gravidity, levels = c("All", "Primigravida", "Multigravida")), 
           age = case_when(!str_detect(mediator, "child_anemia") ~ age, 
                           age == "2 months" ~ "1-3 months",
                           age == "6 months" ~ "4-6 months",
                           age == "13 months" ~ "10-12 months")) %>%
    filter(!(age %in% paste0(1:13, " months"))) %>% 
    mutate(age = str_replace(age, " months", "m"), 
           age = factor(age, levels = c("All", "1-3m", "4-6m", "7-9m", "10-12m")))
  
  if (subset) {
    tr_med_results = tr_med_results %>% filter(mediator %in% mediator_subset)
  }
  
  plt_df = tr_med_results %>% filter(med_group == med_group_str, contrast == contrast_str)
  
  contrast_groups = str_split(contrast_str, " vs ")[[1]]
  if (strat_var == "gravidity") { 
    plt_df = plt_df %>% filter(gender == "All") %>% mutate(strat = gravidity)
  }
  
  if (strat_var == "gender") { 
    plt_df = plt_df %>% filter(gravidity == "All") %>% mutate(strat = gender)
  }

  plt =   
    ggplot(plt_df %>% filter(contrast == contrast_str) %>% 
             mutate(est_alpha = abs(log(1/est)),
                    est_alpha = (est_alpha - min(est_alpha)) / (max(est_alpha) - min(est_alpha)),
                    est_alpha = if_else(sig | (abs(1-est) > 0.1), 1, est_alpha), 
                    est = if_else(sig | (abs(1-est) > 0.1), est, NA)),
           aes(x = age, y = mediator_formatted_label, fill = est)) +
    geom_tile(aes(alpha = est_alpha), color = "darkgray") +
    geom_point(data = plt_df %>% filter(contrast == contrast_str) %>% filter(sig), color = "black", shape = 8) + 
    scale_y_discrete(limits = rev) +
    scale_fill_gradient2(low = tr_color_pal[[contrast_groups[1]]], 
                         mid = "#FAFAFA", 
                         high = tr_color_pal[[contrast_groups[2]]], 
                         na.value = "darkgray",
                         midpoint = log(1, base = 10),
                         trans = "log10", 
                         breaks = color_breaks, 
                         limits = color_limits) + 
    theme_minimal() +
    facet_wrap(~strat) + 
    theme(legend.position = "bottom",
          plot.title = element_text(hjust = 0.5),
          panel.grid.major = element_blank(),
          panel.grid.minor = element_blank()) + 
    xlab("") + 
    ylab("") + 
    labs(fill = "Risk Ratio") + 
    guides(alpha = "none") +
    ggtitle(contrast_str)
  
  contrast_label = contrast_str %>% str_replace_all(" ", "_") %>% str_remove("\\+")

  return(plt + theme(legend.position = "right"))
}


# Stratified heatmaps by gravidity ----
mat_mediators_by_gravid = 
  ggarrange(
    plot_heatmaps("Maternal", "DP+SP vs SP", "gravidity", color_breaks = c(0.12, 0.25, 0.5, 1, 2), color_limits = c(0.1, 3))+ 
      theme(axis.text.x = element_blank()),
    plot_heatmaps("Maternal", "DP+SP vs DP", "gravidity", color_breaks =  c(0.12, 0.25, 0.5, 1, 2), color_limits = c(0.1, 3)) + 
      theme(axis.text.x = element_blank()),
    plot_heatmaps("Maternal", "DP vs SP", "gravidity", color_breaks = c(0.12, 0.25, 0.5, 1, 2), color_limits = c(0.1, 3))+ 
      theme(axis.text.x = element_blank()),
    ncol = 1
  )

child_mediators_by_gravid = 
  ggarrange(
    plot_heatmaps("Child", "DP+SP vs SP", "gravidity", color_breaks = c(0.5, 1, 2), color_limits = c(0.33, 3.5)),
    plot_heatmaps("Child", "DP+SP vs DP", "gravidity", color_breaks = c(0.5, 1, 2), color_limits = c(0.33, 3.5)),
    plot_heatmaps("Child", "DP vs SP", "gravidity", color_breaks = c(0.5, 1, 2), color_limits = c(0.33, 3.5)),
    ncol = 1
  )

combined_mediators_by_gravid = 
  ggarrange(mat_mediators_by_gravid + theme(plot.margin = margin(t = 0.75, l = 0.15, r = 0, b = 0.15, unit = "cm")) %>% make_legend_bigger(),
            child_mediators_by_gravid + theme(plot.margin = margin(t = 0.75, l = 0, r = 0.15, b = 0.15, unit = "cm")) %>% make_legend_bigger(), 
            label.x = 0.025,
            hjust = 0,
            font.label = list(size = 16),
            labels = c("A) Pregnancy and Birth Factors", "B) Child Factors"),
            legend.grob = tr_legend,
            legend = "bottom")

ggsave(combined_mediators_by_gravid, 
       filename = here("figures", "main", "Figure4-combined_tr_med_heatmaps_by_gravidity.png"),
       height = 6.5, width = 12.5, bg = "white")

# Stratified heatmaps by gender ----
mat_mediators_by_gender = 
  ggarrange(
    plot_heatmaps("Maternal", "DP+SP vs SP", "gender", color_breaks = c(0.12, 0.25, 0.5, 1, 2), color_limits = c(0.1, 3))+ 
      theme(axis.text.x = element_blank()),
    plot_heatmaps("Maternal", "DP vs SP", "gender", color_breaks = c(0.12, 0.25, 0.5, 1, 2), color_limits = c(0.1, 3))+ 
      theme(axis.text.x = element_blank()),
    plot_heatmaps("Maternal", "DP+SP vs DP", "gender", color_breaks = c(0.12, 0.25, 0.5, 1, 2), color_limits = c(0.1, 3)) + 
      theme(axis.text.x = element_blank()),
    ncol = 1
  )

child_mediators_by_gender = 
  ggarrange(
    plot_heatmaps("Child", "DP+SP vs SP", "gender", color_breaks = c(0.5, 1, 2), color_limits = c(0.33, 3)),
    plot_heatmaps("Child", "DP vs SP", "gender", color_breaks = c(0.5, 1, 2), color_limits = c(0.33, 3)),
    plot_heatmaps("Child", "DP+SP vs DP", "gender", color_breaks = c(0.5, 1, 2), color_limits = c(0.45, 2.2)),
    ncol = 1
  )

combined_mediators_by_gender = 
  ggarrange(mat_mediators_by_gender + theme(plot.margin = margin(t = 0.75, l = 0.15, r = 0, b = 0.15, unit = "cm")) %>% make_legend_bigger(),
            child_mediators_by_gender + theme(plot.margin = margin(t = 0.75, l = 0, r = 0.15, b = 0.15, unit = "cm")) %>% make_legend_bigger(), 
            label.x = 0.025,
            hjust = 0,
            font.label = list(size = 16),
            labels = c("A) Pregnancy and Birth Factors", "B) Child Factors"),
            legend.grob = tr_legend,
            legend = "bottom")

ggsave(combined_mediators_by_gender, 
       filename = here("figures", "supp", "FigureS6-combined_tr_med_heatmaps_by_gender.png"),
       height = 6.5, width = 12.5, bg = "white")
