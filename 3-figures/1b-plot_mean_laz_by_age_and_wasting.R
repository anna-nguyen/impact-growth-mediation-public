################################################################################
# @Description - Plots mean LAZ by age (7-13 months) stratified by wasting
#   status in the first 6 months of life
# @Inputs - 0-config.R (sourced for shared settings and helper functions)
#   analysis_data/analysis_df_routine_monthly.RDS (monthly growth data)
# @Outputs - figures/supp/FigureS3-mean_laz_7to13_strat_wastingstatus_0to6m.png
################################################################################
rm(list = ls())
source(here::here("0-config.R"))

raw_df = readRDS(here::here("analysis_data", "analysis_df_routine_monthly.RDS"))%>% 
  filter(age_in_months > 0)

wasting_status_0to6m = raw_df %>%
  filter(age_in_months <= 6) %>% 
  group_by(id) %>% 
  summarize(ever_wasted_0to6m = sum(wasted_last_60d, na.rm = T) > 0) %>% 
  mutate(ever_wasted_0to6m = if_else(ever_wasted_0to6m, 
                                     "Wasted Between 0-6 Months", 
                                     "Not Wasted Between 0-6 Months"))

growth_df = raw_df %>% 
  left_join(wasting_status_0to6m, by = "id")

tr_color_pal = c("SP" = "#E2856E", "DP" = "#7AAEBD", "DP+SP" = "#7774A0")

plot_zscore_means = function(outcome_str, strat_var = NA) {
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
      mutate(graviddich = factor(graviddich, levels = c("All", "Primigravida", "Multigravida")),
             gender = factor(gender, levels = c("All", "Female", "Male")),
             ever_wasted_0to6m = factor(ever_wasted_0to6m, 
                                        levels = c("All",
                                                   "Wasted Between 0-6 Months", 
                                                   "Not Wasted Between 0-6 Months"))
             ) %>% 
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
    geom_ribbon(aes(ymin = ci_lb, ymax = ci_ub), alpha = 0.07, color = NA) +
    geom_line() + 
    scale_color_manual(name = "Treatment Arm", 
                       values = tr_color_pal,
                       breaks = c("SP", "DP", "DP+SP")) + 
    scale_fill_manual(name = "Treatment Arm", 
                      values = tr_color_pal,
                      breaks = c("SP", "DP", "DP+SP")) +
    scale_x_continuous(breaks = seq(1, 13, by = 2)) +
    theme_minimal() + 
    xlab("Age (months)") + 
    ylab("Length-for-age z-score") +
    labs(color = "Treatment Arm", 
         fill = "Treatment Arm")  +
    theme(legend.position="bottom",
          text = element_text(size = 15),
          strip.text = element_text(size = 15))
  
  if (!(is.na(strat_var))) {
    plt = plt + facet_wrap(as.formula(glue("~{strat_var}")))
  }
  
  return(plt)
}

ggsave(here("figures", "supp", "FigureS3-mean_laz_7to13_strat_wastingstatus_0to6m.png"),
       plot_zscore_means("laz", "ever_wasted_0to6m"), 
       height = 4, width = 11, bg = "white")

