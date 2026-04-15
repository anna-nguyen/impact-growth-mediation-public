################################################################################
# @Description - Plots heatmaps of continuous mediator-outcome effects on
#   WLZ and LAZ, stratified by gravidity and gender
# @Inputs - 0-config.R (sourced for shared settings and helper functions)
#   results/filtered_mediators_by_prev.RDS (prevalence-filtered mediators)
#   results/cont_med_out_results.RDS (continuous mediator-outcome results)
# @Outputs - figures/supp/FigureS7-cont_med_out_effect_heatmaps_gravidity.png
#   figures/supp/FigureS8-cont_med_out_effect_heatmaps_gender.png
################################################################################
rm(list = ls())
source(here::here("0-config.R"))

filtered_mediators = readRDS(here("results", "filtered_mediators_by_prev.RDS")) %>% 
  select(-contrast) %>% 
  distinct() %>% 
  bind_rows()

mediator_subset = c("child_anemia_2m", "child_anemia_6m",
                    "child_betalactams_1to3m", "child_betalactams_4to6m", "child_betalactams_7to9m",
                    "child_antibacterial_1to3m", "child_antibacterial_4to6m", "child_antibacterial_7to9m",
                    "child_uncomp_malaria_1to3m", "child_uncomp_malaria_4to6m", "child_uncomp_malaria_7to9m",
                    "child_any_parasitemia_1to3m", "child_any_parasitemia_4to6m", "child_any_parasitemia_7to9m",
                    "mat_any_anemia", "any_PM", "active_PM", "mat_any_parasitemia", "mat_any_uncomp_malaria",
                    "gwg_per_week_below_med", "preterm", "lbw", "sga",
                    "mat_metronidazole")

missing_df1 = data.frame(
  age = "4-6 months", 
  cadence = "quarterly",
  y = c("wlz", "wlz", "laz", "laz"),
  x = c("child_uncomp_malaria_1to3m", "child_antimalarial_1to3m", "child_uncomp_malaria_1to3m", "child_antimalarial_1to3m"),
  gravidity = "Primigravida",
  gender = "All",
  est = NA, 
  ci_lb = NA, 
  ci_ub = NA, 
  sig = NA
)

missing_df2 = data.frame(
  age = "4-6 months", 
  cadence = "quarterly",
  y = rep(c("wlz", "wlz", "laz", "laz"), 2),
  x = rep(c("child_uncomp_malaria_1to3m", "child_antimalarial_1to3m", "child_uncomp_malaria_1to3m", "child_antimalarial_1to3m"), 2),
  gravidity = "All",
  gender = c(rep("Female", 4), rep("Male", 4)),
  est = NA, 
  ci_lb = NA, 
  ci_ub = NA, 
  sig = NA
)

med_out_results = readRDS(here("results", "cont_med_out_results.RDS")) %>% 
  inner_join(filtered_mediators %>% rename(mediator = med), by = c("x" = "mediator", "gravidity", "gender")) %>% 
  bind_rows(missing_df1) %>%
  bind_rows(missing_df2) %>%
  rename(out_age = age) %>% 
  format_mediators_for_plots(mediator_colname = "x", mediator_label_source = "mediator_label") %>%
  mutate(gravidity = factor(gravidity, levels = c("All", "Primigravida", "Multigravida")), 
         gender = factor(gender, levels = c("All", "Female", "Male")),
         out_age = str_replace(out_age, " months", "m"),
         out_age = factor(out_age, levels = c("Birth", "1-3m", "4-6m", "7-9m", "10-12m"))) %>% 
  filter(!(mediator %in% c("mat_n_ferrous", "gwg_per_week", "mat_ferrous")),
         !(mediator_age %in% paste0(1:13, " months") & !str_detect(mediator, "child_anemia")),
         out_age != "Birth", 
         abs(est) < 10 | is.na(est), 
         !str_detect(y, "_velo")) %>% 
  mutate(sig = ci_lb > 0 | ci_ub < 0) 

plot_heatmaps = function(med_group_str, out_str, strat_var, subset = TRUE) {
  plt_df = med_out_results %>% 
    filter(med_group == med_group_str, y == out_str) %>% 
    distinct()
  
  if (subset) {
    plt_df = plt_df %>% filter(mediator %in% mediator_subset)
  }
  
  if (strat_var == "gravidity") { 
    plt_df = plt_df %>% filter(gender == "All") %>% mutate(strat = gravidity)
  }
  
  if (strat_var == "gender") { 
    plt_df = plt_df %>% filter(gravidity == "All") %>% mutate(strat = gender)
  }
  plt_df = plt_df %>% 
    mutate(est_alpha = abs(est)/2,
           est_alpha = case_when(is.na(est) ~ 0, 
                                 sig | (abs(0-est) > 0.5) ~ 1,
                                 T ~ est_alpha), 
           est = if_else(sig | (abs(0-est) > 0.5), est , NA))
  
  if (med_group_str == "Child") {
    plot_by_strat_level = function(strat_level) {
      
      filtered_strat_df = plt_df %>% filter(strat == strat_level)
      alpha_ub = min(1, max(filtered_strat_df$est_alpha, na.rm = T))
      
      ggplot(filtered_strat_df,
             aes(x = out_age, y = mediator_age, fill = est)) +
        geom_tile(aes(alpha = est_alpha, color = est_alpha)) +
        geom_point(data = plt_df %>% filter(strat == strat_level) %>% filter(sig), color = "black", shape = 8) + 
        scale_y_discrete(limits = rev) + 
        scale_fill_gradient2(low = "red", mid = "#FAFAFA", high = "blue", na.value = "darkgray",
                             midpoint = 0,
                             breaks = c(-2, -1, 0, 0.5), 
                             limits = c(-2, 0.5)) + 
        scale_color_continuous(low = "darkgrey", high = "darkgrey", na.value = "transparent") +
        scale_alpha(range = 0.1 + c(0, alpha_ub), na.value = 0) +      
        theme_minimal() +
        ggforce::facet_col(facets = vars(mediator_formatted_label), 
                           scales = "free_y", 
                           space = "free", strip.position = "left") +
        theme(
          legend.position = "bottom",
          plot.title = element_text(size = 12, hjust = 0.5),
          strip.text = element_text(size = 11, hjust = 1, face = "italic"),
          strip.text.y.left = element_text(angle = 0), 
          strip.placement = "outside",
          panel.grid.major = element_blank(),
          panel.grid.minor = element_blank()
        ) + 
        xlab("") + 
        ylab("") + 
        guides(alpha = "none", color = "none") +
        labs(fill = glue("Difference in {toupper(out_str)}")) +
        ggtitle(strat_level)
    }
    
    strat_levels = levels(plt_df$strat)
    strat_plots = lapply(strat_levels, plot_by_strat_level)
    
    plt = 
      ggarrange(strat_plots[[1]] + theme(plot.margin = margin(r = 0, unit = "cm")),
                strat_plots[[2]] + theme(strip.text.y.left = element_blank(), axis.text.y=element_blank(),
                                         plot.margin = margin(l = 0, r = 0, unit = "cm")),
                strat_plots[[3]] + theme(strip.text.y.left = element_blank(), axis.text.y=element_blank(),
                                         plot.margin = margin(l = 0, unit = "cm")),
                nrow = 1,
                common.legend = TRUE,
                legend = "none",
                widths = c(6.5, 2.5, 2.5))
  } else {
    alpha_ub = min(1, max(plt_df$est_alpha, na.rm = T))
    
    plt =   
      ggplot(plt_df,
             aes(x = out_age, y = mediator_formatted_label, fill = est)) +
      geom_tile(aes(alpha = est_alpha, color = est_alpha)) +
      geom_point(data = plt_df %>% filter(sig), color = "black", shape = 8) + 
      scale_y_discrete(limits = rev) + 
      scale_color_continuous(low = "darkgrey", high = "darkgrey", na.value = "transparent") +
      scale_alpha(range = 0.1 + c(0, alpha_ub), na.value = 0) + 
      scale_fill_gradient2(low = "red", mid = "#FAFAFA", high = "blue",
                           na.value = "darkgray",
                           midpoint = 0, 
                           breaks = c(-2, -1, 0, 0.5), 
                           limits = c(-2, 0.5)) + 
      theme_minimal() +
      facet_wrap(~strat) + 
      theme(#axis.text.x = element_text(angle = 45, hjust = 1), 
        legend.position = "bottom",
        plot.title = element_text(hjust = 0.5, face = "bold"),
        panel.grid.major = element_blank(),
        strip.text = element_text(size = 12, hjust = 0.5),
        panel.grid.minor = element_blank()) + 
      xlab("") + 
      ylab("") + 
      guides(alpha = "none", color = "none") +
      labs(fill = glue("Difference in {toupper(out_str)}")) 
  }

  return(plt)
}

# Plots stratified by gravidity
wlz_gravid_plt = 
  ggarrange(plot_heatmaps("Maternal", "wlz", "gravidity") + theme(plot.margin = margin(t = 0.5, l = 0, r = 0, unit = "cm")),
            plot_heatmaps("Child", "wlz", "gravidity") + theme(plot.margin = margin(t = 0.5, l = 0, r = 0, unit = "cm")),
            labels = c("Pregnancy and Birth Factors", "Child Factors"), 
            label.x = 0.005,
            hjust = 0,
            font.label = list(size = 14, face = "italic"), 
            ncol = 1, 
            common.legend = TRUE, 
            legend = "bottom")

laz_gravid_plt = 
  ggarrange(plot_heatmaps("Maternal", "laz", "gravidity") + theme(plot.margin = margin(t = 0.5, l = 0, r = 0, unit = "cm")),
            plot_heatmaps("Child", "laz", "gravidity") + theme(plot.margin = margin(t = 0.5, l = 0, r = 0, unit = "cm")),
            labels = c("Pregnancy and Birth Factors", "Child Factors"), 
            label.x = 0.005,
            hjust = 0,
            font.label = list(size = 14, face = "italic"), 
            ncol = 1, 
            common.legend = TRUE, 
            legend = "bottom")

combined_gravid_plt = 
  ggarrange(wlz_gravid_plt + theme(plot.margin = margin(t = 0.8, l = 0.1, r = 0, unit = "cm")), 
            laz_gravid_plt+ theme(plot.margin = margin(t = 0.8, l = 0, r = 0.1, unit = "cm")), 
            labels = c("A) Weight-for-Length Z-Score", "B) Length-for-Age Z-Score"), 
            label.x = 0.005,
            hjust = 0,
            font.label = list(size = 16, face = "bold"), 
            ncol = 2)

ggsave(here("figures", "supp", "FigureS7-cont_med_out_effect_heatmaps_gravidity.png"), 
       combined_gravid_plt, 
       height = 7.5, width = 16, bg = "white")

# Plots stratified by gender
wlz_gender_plt = 
  ggarrange(plot_heatmaps("Maternal", "wlz", "gender") + theme(plot.margin = margin(t = 0.5, l = 0, r = 0, unit = "cm")),
            plot_heatmaps("Child", "wlz", "gender") + theme(plot.margin = margin(t = 0.5, l = 0, r = 0, unit = "cm")),
            labels = c("Pregnancy and Birth Factors", "Child Factors"), 
            label.x = 0.005,
            hjust = 0,
            font.label = list(size = 14, face = "italic"), 
            ncol = 1, 
            common.legend = TRUE, 
            legend = "bottom")

laz_gender_plt = 
  ggarrange(plot_heatmaps("Maternal", "laz", "gender") + theme(plot.margin = margin(t = 0.5, l = 0, r = 0, unit = "cm")),
            plot_heatmaps("Child", "laz", "gender") + theme(plot.margin = margin(t = 0.5, l = 0, r = 0, unit = "cm")),
            labels = c("Pregnancy and Birth Factors", "Child Factors"), 
            label.x = 0.005,
            hjust = 0,
            font.label = list(size = 14, face = "italic"), 
            ncol = 1, 
            common.legend = TRUE, 
            legend = "bottom")

combined_gender_plt = 
  ggarrange(wlz_gender_plt + theme(plot.margin = margin(t = 0.8, l = 0.1, r = 0, unit = "cm")),
            laz_gender_plt+ theme(plot.margin = margin(t = 0.8, l = 0, r = 0.1, unit = "cm")), 
            labels = c("A) Weight-for-Length Z-Score", "B) Length-for-Age Z-Score"), 
            label.x = 0.005,
            hjust = 0,
            font.label = list(size = 16, face = "bold"), 
            ncol = 2)

ggsave(here("figures", "supp", "FigureS8-cont_med_out_effect_heatmaps_gender.png"), 
       combined_gender_plt, 
       height = 7.5, width = 16, bg = "white")
