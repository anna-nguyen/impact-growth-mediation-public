################################################################################
# @Description - Plots wasting and stunting incidence proportions and
#   incidence rate ratios (IRR) by treatment arm and age period
# @Inputs - 0-config.R (sourced for shared settings and helper functions)
#   analysis_data/analysis_df_routine_quarterly.RDS (quarterly growth data)
#   results/cat_tr_out_results.RDS (treatment-outcome categorical results)
# @Outputs - figures/supp/FigureS1-wasting_inc_irr_plot.png
#   figures/supp/FigureS5-stunting_inc_irr_plot.png
################################################################################
source(here::here("0-config.R"))

df = readRDS(here::here("analysis_data", "analysis_df_routine_quarterly.RDS")) %>% 
  mutate(age = age_groups,
         age = factor(age, levels = c("Birth", "1-3 months", "4-6 months", "7-9 months", "10-12 months")),
         graviddich = factor(graviddich, levels = c("All", "Primigravida", "Multigravida")), 
         gender = factor(gender, levels = c("All", "Male", "Female")))

all_tr_out_results = readRDS(here("results", "cat_tr_out_results.RDS")) %>% 
  filter(gravidity == "All", gender == "All", !(y == "first_stunted" & age %in% c("7-9 months", "10-12 months"))) %>% 
  mutate(age = factor(age, levels = c("Birth", "1-3 months", "4-6 months", "7-9 months", "10-12 months")), 
         sig_diff = as.character(sig),
         sig_diff = ifelse(is.na(sig_diff), "NA", sig_diff)) 

plot_tr_out_effects = function(outcome_var) {
  plt_title = ifelse(outcome_var == "first_stunted", "Incidence of First-Time Stunting", "Incidence of Wasting Onset")
  
  plot_df = df %>% 
    select(id, age_groups, DPSPtreatmentarm, !!outcome_var) 
  plot_tr_out_results = all_tr_out_results
  
  plt = 
    plot_monthly_props(meas_df = df,
                       irr_df = plot_tr_out_results,
                       var = outcome_var,
                       var_at_risk = paste0("at_risk_", outcome_var),
                       include_legend = T,
                       facet_var = NA,
                       add_sig_marker = TRUE) +
    ggtitle(plt_title) + 
    theme(plot.title = element_text(hjust = 0.5))
  return(plt)
}

irr_stunting = 
  ggplot(all_tr_out_results %>% filter(y == "first_stunted", !(age %in% c("7-9 months", "10-12 months"))), 
       aes(x = age, y = est, color = contrast, group = contrast)) +  
  geom_hline(yintercept = 1, linetype = "dashed") +
  geom_point(position = position_dodge(0.5), size = 2) + 
  geom_linerange(aes(ymin = ci_lb, ymax = ci_ub), position = position_dodge(0.5), linewidth = 1) + 
  scale_color_manual(values = contrast_color_pal) +
  coord_trans(y = "log") +
  scale_y_continuous(breaks = c(0.5, 1, 2)) +
  theme_minimal() + 
  theme(legend.position = "bottom",
        text = element_text(size = 15),
        strip.text = element_text(size = 15)) + 
  labs(x = "", 
       y = "Risk Ratio (95% CI)", 
       color = "")
irr_stunting

irr_wasting = 
  ggplot(all_tr_out_results %>% filter(y == "wasted_onset"),
         aes(x = age, y = est, color = contrast, group = contrast)) +  
  geom_hline(yintercept = 1, linetype = "dashed") +
  geom_point(position = position_dodge(0.5), size = 2) + 
  geom_linerange(aes(ymin = ci_lb, ymax = ci_ub), position = position_dodge(0.5), linewidth = 1) + 
  coord_trans(y = "log") +
  scale_y_continuous(breaks = c(0.5, 1, 2, 4)) +
  scale_color_manual(values = contrast_color_pal) +
  theme_minimal() + 
  theme(legend.position = "bottom",
        text = element_text(size = 15),
        strip.text = element_text(size = 15)) + 
  labs(x = "", 
       y = "Risk Ratio (95% CI)", 
       color = "")
irr_wasting

ggsave(here("figures", "supp", "FigureS1-wasting_inc_irr_plot.png"), 
       grid.arrange(plot_tr_out_effects("wasted_onset") + labs(x = "", color = "", shape = "", fill = ""), irr_wasting, heights = c(6, 5)), 
       height = 7, width = 8)

ggsave(here("figures", "supp", "FigureS5-stunting_inc_irr_plot.png"), 
       grid.arrange(plot_tr_out_effects("first_stunted") + labs(x = "", color = "", shape = "", fill = ""), irr_stunting, heights = c(6, 5)), 
       height = 7, width = 8)





