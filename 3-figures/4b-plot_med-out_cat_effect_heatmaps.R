################################################################################
# @Description - Plots heatmaps of categorical mediator-outcome relative
#   risks for wasting onset and incident stunting
# @Inputs - 0-config.R (sourced for shared settings and helper functions)
#   results/filtered_mediators_by_prev.RDS (prevalence-filtered mediators)
#   results/cat_med_out_results.RDS (categorical mediator-outcome results)
# @Outputs - figures/supp/FigureS9-cat_med_out_heatmaps_wasted_onset.png
#   figures/supp/FigureS10-cat_med_out_heatmaps_stunted_onset.png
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


med_out_results = readRDS(here("results", "cat_med_out_results.RDS")) %>% 
  inner_join(filtered_mediators %>% rename(mediator = med), by = c("x" = "mediator", "gravidity", "gender")) %>% 
  filter(gravidity == "All", gender == "All") %>% 
  rename(out_age = curr_age) %>% 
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
  mutate(sig = ci_lb > 1 | ci_ub < 1) 



plot_heatmaps = function(med_group_str, out_str, subset = TRUE) {
  out_label = if_else(out_str == "first_stunted", "Incident Stunting", "Wasting Onset")
  
  plt_df = med_out_results %>% 
    filter(med_group == med_group_str, y == out_str) %>% 
    distinct()
  
  if (subset) {
    plt_df = plt_df %>% filter(mediator %in% mediator_subset)
  }
  
  if(out_str == "first_stunted") {
    plt_df = plt_df %>% filter(out_age %in% c("1-3m", "4-6m"))
  }
  
  plt_df = plt_df %>% 
    mutate(est_alpha = abs(log(1/est)),
           est_alpha = (est_alpha - min(est_alpha, na.rm = T)) / (max(est_alpha, na.rm = T) - min(est_alpha, na.rm = T)),
           est_alpha = case_when(is.na(est) ~ 0,
                                 sig | (abs(1-est) > 0.1) ~ 1,
                                 T ~ est_alpha), 
           est = if_else(sig | (abs(1-est) > 0.1), est, NA))
  
  if (med_group_str == "Child") {
    plt = 
      ggplot(plt_df, aes(x = out_age, y = mediator_age, fill = est)) +
      geom_tile(aes(alpha = est_alpha), color = "darkgrey") +
      geom_point(data = plt_df %>% filter(sig), color = "black", shape = 8) + 
      scale_y_discrete(limits = rev) +
      scale_alpha(range = c(0, 1)) + 
      scale_fill_gradient2(low = "blue", mid = "#FAFAFA", high = "red", na.value = "darkgray",
                           midpoint = log(1, base = 10),
                           trans = "log10",
                           limits = c(0.4, 7.5), 
                           breaks = c(0.5, 1, 2, 4)) + 
      theme_minimal() +
      ggforce::facet_col(facets = vars(mediator_formatted_label), 
                         scales = "free_y", 
                         space = "free", strip.position = "left") +
      theme(
        legend.position = "bottom",
        plot.title = element_text(size = 12, hjust = 0.5, face = "bold"),
        strip.text = element_text(size = 11, hjust = 1, face = "italic"),
        strip.text.y.left = element_text(angle = 0), 
        strip.placement = "outside",
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank()
      ) + 
      xlab("") + 
      ylab("") + 
      guides(alpha = "none") +
      labs(fill = glue("Relative Risk")) 
    
  } else {
    plt =   
      ggplot(plt_df,
             aes(x = out_age, y = mediator_formatted_label, fill = est)) +
      geom_tile(aes(alpha = est_alpha), color = "darkgrey") +
      geom_point(data = plt_df %>% filter(sig), color = "black", shape = 8) + 
      scale_alpha(range = c(0, 1)) +
      scale_y_discrete(limits = rev) + 
      scale_fill_gradient2(low = "blue", mid = "#FAFAFA", high = "red",
                           na.value = "darkgray",
                           midpoint = log(1, base = 10),
                           trans = "log10",
                           limits = c(0.4, 7.5), 
                           breaks = c(0.5, 1, 2, 4)) + 
      theme_minimal() +
      theme(
        legend.position = "bottom",
        plot.title = element_text(hjust = 0.5, face = "bold"),
        panel.grid.major = element_blank(),
        strip.text = element_text(size = 12, hjust = 0.5, face = "bold"),
        panel.grid.minor = element_blank()) + 
      xlab("") + 
      ylab("") + 
      guides(alpha = "none") +
      labs(fill = glue("Relative Risk")) 
  }
  
  return(plt)
}

wasted_combined_plt = 
  ggarrange(plot_heatmaps("Maternal", "wasted_onset") + theme(plot.margin = margin(t = 0.8, l = 0.1, r = 0, unit = "cm")),
            plot_heatmaps("Child", "wasted_onset") + theme(plot.margin = margin(t = 0.8, l = 0, r = 0.1, unit = "cm")), 
            labels = c("A) Pregnancy and Birth Factors", "B) Child Factors"), 
            label.x = 0.005,
            hjust = 0,
            common.legend = T, 
            legend = "bottom",
            font.label = list(size = 16, face = "bold"))

ggsave(here("figures", "supp", "FigureS9-cat_med_out_heatmaps_wasted_onset.png"), 
       wasted_combined_plt,
       height = 5, width = 10, bg = "white")



stunted_combined_plt = 
  ggarrange(plot_heatmaps("Maternal", "first_stunted") + theme(plot.margin = margin(t = 0.8, l = 0.1, r = 0, unit = "cm")),
            plot_heatmaps("Child", "first_stunted") + theme(plot.margin = margin(t = 0.8, l = 0, r = 0.1, unit = "cm")), 
            labels = c("A) Pregnancy and Birth Factors", "B) Child Factors"), 
            label.x = 0.005,
            hjust = 0,
            common.legend = T, 
            legend = "bottom",
            font.label = list(size = 16, face = "bold"))

ggsave(here("figures", "supp", "FigureS10-cat_med_out_heatmaps_stunted_onset.png"), 
       stunted_combined_plt,
       height = 5, width = 10, bg = "white")


