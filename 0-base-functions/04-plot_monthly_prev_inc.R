################################################################################
# @Description - Defines functions for plotting monthly prevalence and
#   incidence proportions by treatment arm, with optional significance brackets,
#   faceting by subgroup, and combined prevalence/incidence panel layouts.
################################################################################
#' Plot monthly proportions by treatment arm
#'
#' Creates a point-and-CI plot of monthly proportions (prevalence or
#' incidence) by treatment arm, with Wilson confidence intervals. Optionally
#' adds significance brackets and facets by subgroup.
#'
#' @param meas_df Data frame of individual-level measurements with treatment
#'   arm (DPSPtreatmentarm) and age columns.
#' @param irr_df Data frame of IRR estimates used for significance brackets.
#' @param var Character name of the binary outcome variable to summarize.
#' @param var_at_risk Character name of the at-risk denominator variable.
#' @param include_legend Logical; include legend in the plot (default FALSE).
#' @param facet_var Character name of a subgroup variable for faceting, or
#'   NA for no faceting (default NA).
#' @param add_sig_marker Logical; add significance brackets (default FALSE).
#' @param return_table Logical; if TRUE, return the summary data frame instead
#'   of the plot (default FALSE).
#' @return A ggplot object, or a data frame if return_table is TRUE.
plot_monthly_props = function(meas_df, 
                              irr_df, 
                              var, 
                              var_at_risk, 
                              include_legend = F, 
                              facet_var = NA, 
                              add_sig_marker = FALSE, 
                              return_table = FALSE) {
  if (!is.na(facet_var)) {
    grouped_df = meas_df %>% 
      group_by(DPSPtreatmentarm, age, !!sym(facet_var))%>% 
      summarize(n = sum(!!sym(var), na.rm = TRUE),
                n_at_risk = sum(!!sym(var_at_risk), na.rm = TRUE)) %>%
      group_by(DPSPtreatmentarm, age, !!sym(facet_var))
    if (add_sig_marker) { sig_diffs_raw = irr_df %>% filter(facet_var != "All", y == var) }
  } else {
    grouped_df = meas_df %>% 
      group_by(DPSPtreatmentarm, age) %>% 
      summarize(n = sum(!!sym(var), na.rm = TRUE),
                n_at_risk = sum(!!sym(var_at_risk), na.rm = TRUE)) %>%
      group_by(DPSPtreatmentarm, age)
    if (add_sig_marker) { sig_diffs_raw = irr_df %>% filter(gender == "All", gravidity == "All", y == var) }
  }
  
  plot_df = grouped_df  %>% 
    mutate(prop = n/n_at_risk, 
           ci_lb = wilson.ci(n, n_at_risk, conf.level = 0.95)[1],
           ci_ub = wilson.ci(n, n_at_risk, conf.level = 0.95)[2], 
           prop = ifelse(n == 0 & n_at_risk == 0, NA, prop * 100),
           ci_lb = ifelse(n == 0 & n_at_risk == 0, NA, ci_lb * 100), 
           ci_ub = ifelse(n == 0 & n_at_risk == 0, NA, ci_ub * 100)) 
  
  if(return_table) {
    return(plot_df)
  }
  
  monthly_plot = ggplot(plot_df, aes(x = age, y = prop)) + 
    geom_point(aes(group = DPSPtreatmentarm, color = DPSPtreatmentarm), position = position_dodge(width = 0.5), size = 2) + 
    geom_linerange(aes(ymin = ci_lb, ymax = ci_ub, group = DPSPtreatmentarm, color = DPSPtreatmentarm), linewidth = 1, position = position_dodge(width = 0.5)) 
  
  if (add_sig_marker) {
    # Calculate position for asterisks (slightly above the highest CI)
    plot_data_range = layer_scales(monthly_plot)$y$range$range
    buffer = plot_data_range[2] - plot_data_range[1]
    if (!is.na(facet_var)) {
      plot_heights = plot_df %>% 
        mutate(facet_var = !!sym(facet_var)) %>% 
        group_by(age, facet_var) %>%
        summarize(max_y = max(ci_ub, na.rm = TRUE))      
      sig_diffs_raw = sig_diffs_raw %>% left_join(plot_heights, by = c("age", "facet_var"))
    } else {
      plot_heights = plot_df %>% 
        group_by(age) %>% 
        summarize(max_y = max(ci_ub, na.rm = TRUE))
      sig_diffs_raw = sig_diffs_raw %>% left_join(plot_heights, by = "age")
    }
    
    contrast_groups = 
      lapply(sig_diffs_raw$contrast,
             function(contrast) {
               sep_groups = str_split(contrast, " vs ")[[1]]
               data.frame(tr = sep_groups[1], 
                          comp = sep_groups[2])
             }) %>% 
      bind_rows()
    
    sig_diffs = sig_diffs_raw %>% 
      bind_cols(contrast_groups) %>% 
      mutate(height = case_when(
        contrast == "DP vs SP" ~ max_y + buffer * 0.05, 
        contrast == "DP+SP vs DP" ~ max_y + buffer * 0.075,
        contrast == "DP+SP vs SP" ~ max_y + buffer * 0.1
      )) %>% 
      mutate(xmin = as.numeric(age),
             xmin = if_else(comp == "SP", xmin - 0.2, xmin),
             xmax = as.numeric(age),
             xmax = if_else(tr == "DP+SP", xmax + 0.2, xmax), 
             label = "")
    
    monthly_plot = monthly_plot + 
      geom_bracket(data = sig_diffs, 
                   aes(xmin = xmin, xmax = xmax, 
                       y.position = height, label = label,
                       alpha = sig_diff), 
                   size = 0.7, 
                   tip.length = 0.01,
                   label.size = 5)  +
      scale_alpha_manual(values = c("NA" = 0, "FALSE" = 0.2, "TRUE" = 1)) +
      guides(alpha = FALSE)
  }
  
  if (!is.na(facet_var)) {
    monthly_plot = monthly_plot + facet_wrap(as.formula(glue::glue("~facet_var")))
  }
  
  monthly_plot = monthly_plot +
    scale_color_manual(name = "Treatment Arm", 
                       values = tr_color_pal,
                       breaks = c("SP", "DP", "DP+SP")) +
    xlab("Age (Months)") +
    ylab("Proportion (%)") + 
    theme_minimal() +
    theme(legend.position="none",
          text = element_text(size = 15),
          strip.text = element_text(size = 15),
          plot.title.position = "plot",         
          plot.caption.position =  "plot") 
  
  if (include_legend) {
    monthly_plot = monthly_plot +
      theme(legend.position="bottom",
            legend.title.align = 0.5,            
            legend.box = "vertical",              
            legend.spacing.y = unit(0.1, "cm")) + 
      guides(color = guide_legend(order = 1, title.position = "left"),
             shape = guide_legend(order = 2, title.position = "left"))
  } 
  
  return(monthly_plot)
}
