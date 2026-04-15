################################################################################
# @Description - Plots mean WLZ and LAZ by age with GAM-fitted curves,
#   unadjusted means, and density plots, stratified by gravidity and gender
# @Inputs - 0-config.R (sourced for shared settings and helper functions)
#   analysis_data/analysis_df_routine_quarterly.RDS (quarterly growth data)
#   analysis_data/analysis_df_routine_monthly.RDS (monthly growth data)
#   results/fitted_gams_zscores.RDS (GAM-fitted z-score values)
# @Outputs - figures/main/Figure2-gravidity_mean_wlz.png
#   figures/supp/FigureS2-gender_mean_wlz.png
#   figures/main/Figure3-gravidity_mean_laz.png
#   figures/supp/FigureS4-gender_mean_laz.png
################################################################################
rm(list = ls())
source(here::here("0-config.R"))

df = readRDS(here::here("analysis_data", "analysis_df_routine_quarterly.RDS")) %>% 
  mutate(age = age_groups) %>% 
  ungroup() %>% 
  filter(age != "Birth") %>% 
  rename(gravidity = graviddich) %>% 
  mutate(gravidity = factor(gravidity, levels = c("All", "Primigravida", "Multigravida")),
         gender = factor(gender, levels = c("All","Female", "Male")))

growth_df = readRDS(here::here("analysis_data", "analysis_df_routine_monthly.RDS")) %>% 
  mutate(age = age_in_months) %>% 
  ungroup() %>% 
  filter(age > 0) %>% 
  rename(gravidity = graviddich) %>% 
  mutate(gravidity = factor(gravidity, levels = c("All", "Primigravida", "Multigravida")),
         gender = factor(gender, levels = c("All", "Female", "Male")))

fitted_gams_zscores = readRDS(here::here("results", "fitted_gams_zscores.RDS"))  %>% 
  mutate(gravidity = factor(gravidity, levels = c("All", "Primigravida", "Multigravida")),
         gender = factor(gender, levels = c("All", "Female", "Male")))

figure_directory = ("fitted_gams")

plot_unadj_zscore_means = function(outcome_str, outcome_label, strat_var = NA) {
  plt_df = growth_df
  # mean lazs, wlzs
  if (is.na(strat_var)) {
    mean_lazs_wlz = plt_df %>% 
      group_by(DPSPtreatmentarm, age_in_months) 
  } else {
    overall = plt_df %>% mutate(!!sym(strat_var) := "All")
    plt_df = plt_df %>% bind_rows(overall)
    if (strat_var == "ever_wasted_0to6m") {
      plt_df = plt_df %>% 
        filter(age_in_months > 6) 
    }
    mean_lazs_wlz = plt_df %>% 
      mutate(gravidity = factor(gravidity, levels = c("All", "Primigravida", "Multigravida")),
             gender = factor(gender, levels = c("All", "Female", "Male"))) %>%
      group_by(DPSPtreatmentarm, age_in_months, !!sym(strat_var)) 
  }
  
  mean_lazs_wlz = mean_lazs_wlz %>% 
    summarize(est = mean(!!sym(outcome_str), na.rm = T),
              se = sd(!!sym(outcome_str), na.rm = T) / sqrt(n()), 
              ci_lb = est - qnorm(0.025)  * se,
              ci_ub = est + qnorm(0.025)  * se) 
  
  plt = 
    ggplot(mean_lazs_wlz, aes(x = age_in_months, 
                              y = est, 
                              color = DPSPtreatmentarm, 
                              group = DPSPtreatmentarm, 
                              fill = DPSPtreatmentarm)) + 
    geom_hline(yintercept = 0, color = "gray", linetype = "dashed") +
    #geom_ribbon(aes(ymin = ci_lb, ymax = ci_ub), alpha = 0.07, color = NA) +
    geom_line(lwd=1) + 
    scale_color_manual(name = "Treatment Arm", 
                       values = tr_color_pal,
                       breaks = c("SP", "DP", "DP+SP")) + 
    scale_fill_manual(name = "Treatment Arm", 
                      values = tr_color_pal,
                      breaks = c("SP", "DP", "DP+SP")) +
    scale_x_continuous(breaks = seq(1, 13, by = 2)) +
    theme_minimal() + 
    xlab("Age (Months)") + 
    ylab(outcome_label) +
    labs(color = "Treatment Arm", 
         fill = "Treatment Arm")  +
    theme(legend.position="bottom",
          text = element_text(size = 15),
          strip.text = element_text(size = 24), 
          panel.spacing.x = unit(0.5, "cm"))
  
  if (!(is.na(strat_var))) {
    plt = plt + facet_wrap(as.formula(glue("~{strat_var}")))
  }
  
  return(plt)
}


plot_gams = function(gam_fitted_vals, outcome_short, outcome_label, strat_var = NA, add_density_plots = T, add_unadj_means = T) {
  
  unadj_mean_plt = plot_unadj_zscore_means(outcome_short, outcome_label, strat_var)
  
  tr_means_plot = 
    ggplot(gam_fitted_vals,
           aes(x=age_in_months, y=est, group=tr, color=tr, fill=tr)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "darkgray") +
    geom_ribbon(aes(ymin = ci_lb, ymax = ci_ub), alpha=0.1, color=NA) +
    geom_line(lwd=1,alpha=1) +
    scale_color_manual(name = "Treatment Arm", values = tr_color_pal) + 
    scale_fill_manual(name = "Treatment Arm", values = tr_color_pal) + 
    scale_x_continuous(breaks = seq(1, 13, by = 2)) +
    xlab("Age (Months)") +
    ylab(outcome_label) + 
    theme_minimal()  +
    theme(legend.position="bottom",
          text = element_text(size = 15),
          strip.text = element_text(size = 24), 
          panel.spacing.x = unit(0.5, "cm")) +
    facet_wrap(vars(!!sym(strat_var)), nrow = 1)

  
  # Plot densities
  plt_df = df %>% mutate(out = !!sym(outcome_short)) 
  mean_df = plt_df %>% 
    group_by(age, DPSPtreatmentarm) %>% 
    summarize(mean = mean(out, na.rm = T)) %>% 
    mutate(strat = "All")
  
  plt_df = plt_df %>% mutate(strat = !!sym(strat_var)) %>% 
    bind_rows(plt_df %>% mutate(strat = "All"))%>%  
    mutate(strat = factor(strat, levels = c("All", "Primigravida", "Multigravida", "Male", "Female")))
  
  strat_mean_df = plt_df %>% 
    group_by(age, DPSPtreatmentarm, strat) %>% 
    summarize(mean = mean(out, na.rm = T))
  
  mean_df = mean_df %>% bind_rows(strat_mean_df) %>% 
    mutate(strat = factor(strat, levels = c("All", "Primigravida", "Multigravida", "Male", "Female")))
  
  strat_age_levels = lapply(levels(plt_df$strat), function(x) paste0(x, "-", levels(plt_df$age))) %>% unlist()
  plt_df = plt_df %>% 
    mutate(strat_age = paste0(strat, "-", age), 
           strat_age = factor(strat_age, strat_age_levels))

  mean_df = mean_df %>%
    mutate(strat_age = paste0(strat, "-", age),
           strat_age = factor(strat_age, strat_age_levels))
  
  density_labels_df = plt_df %>% select(strat_age, age) %>% distinct()
  density_labels_list = density_labels_df %>% pull(age) %>% as.character()
  names(density_labels_list) = density_labels_df %>% pull(strat_age)

  density_plt = 
    ggplot(plt_df, aes(x = out, group = DPSPtreatmentarm, color = DPSPtreatmentarm)) + 
    geom_density(kernel = "gaussian", bw = "nrd0", adjust = 1.4) + 
    geom_linerange(data = mean_df,
                   aes(x = mean, ymin = -0.01, ymax = 0.02), linewidth = 0.7) + 
    geom_vline(xintercept = 0, color = "gray", linetype = "dashed") +
    scale_x_continuous(breaks = c(-3, 0, 3)) + 
    scale_color_manual(name = "Treatment Arm", 
                       values = tr_color_pal,
                       breaks = c("SP", "DP", "DP+SP")) + 
    scale_fill_manual(name = "Treatment Arm", 
                      values = tr_color_pal,
                      breaks = c("SP", "DP", "DP+SP")) +
    theme_minimal() + 
    theme(legend.position="bottom",
          panel.grid.minor = element_blank(),
          text = element_text(size = 15),
          strip.text = element_text(size = 15), 
          panel.spacing.x = unit(0.5, "cm")) +
    xlab(outcome_label) +
    ylab("Density") + 
    facet_grid(~strat_age, 
               scales = "free_y",
               labeller = labeller(strat_age = density_labels_list))
  
  # Combined plots
  combined_plot = 
    ggarrange(unadj_mean_plt + theme(plot.margin = margin(t = 0.5, l = 0.75, r = 0.15, unit = "cm")) %>% make_legend_bigger(),
              tr_means_plot + theme(strip.text = element_blank(), plot.margin = margin(t = 0.5, l = 0.75, r = 0.15, unit = "cm")) %>% make_legend_bigger(), 
              density_plt + theme(plot.margin = margin(t = 0.5, l = 0.75, r = 0.15, b = 0.15, unit = "cm")) %>% make_legend_bigger(),
              labels = c("A)", "B)", "C)"), 
              ncol = 1,          
              common.legend = TRUE,
              legend = "bottom",
              label.x = 0.005,
              hjust = 0,
              font.label = list(size = 22), 
              heights = c(4.5, 4, 3.5)) 
  
  return(combined_plot)
}

# WLZ plots #####
wlz_strat_gravidity =
  plot_gams(gam_fitted_vals = fitted_gams_zscores %>% filter(outcome == "wlz", gender == "All"),
            outcome_short = "wlz", 
            outcome_label = "Weight-for-length z-score",
            strat_var = "gravidity")
ggsave(here::here("figures", "main", glue("Figure2-gravidity_mean_wlz.png")), 
       wlz_strat_gravidity,
       height = 11, width = 18, bg = "white")

wlz_strat_gender = 
  plot_gams(gam_fitted_vals = fitted_gams_zscores %>% filter(outcome == "wlz", gravidity == "All"),
            outcome_short = "wlz", outcome_label = "Weight-for-length z-score",
            strat_var = "gender")
ggsave(here::here("figures", "supp", glue("FigureS2-gender_mean_wlz.png")), 
       wlz_strat_gender,
       height = 11, width = 18, bg = "white")

# LAZ plots #####

laz_strat_gravidity =
  plot_gams(gam_fitted_vals = fitted_gams_zscores %>% filter(outcome == "laz", gender == "All"),
            outcome_short = "laz", outcome_label = "Length-for-age z-score",
            strat_var = "gravidity")
ggsave(here::here("figures", "main", glue("Figure3-gravidity_mean_laz.png")), 
       laz_strat_gravidity,
       height = 11, width = 18, bg = "white")

laz_strat_gender = 
  plot_gams(gam_fitted_vals = fitted_gams_zscores %>% filter(outcome == "laz", gravidity == "All"),
            outcome_short = "laz", outcome_label = "Length-for-age z-score",
            strat_var = "gender")
ggsave(here::here("figures", "supp", glue("FigureS4-gender_mean_laz.png")), 
       laz_strat_gender,
       height = 11, width = 18, bg = "white")



