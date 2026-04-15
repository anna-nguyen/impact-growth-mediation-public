################################################################################
# @Description - Defines functions to classify stunting and wasting episodes
#   from longitudinal growth measurements, including incidence, reversal,
#   relapse, and at-risk indicators for both standard and severe thresholds.
################################################################################
#' Classify stunting episodes from longitudinal growth measurements
#'
#' Adds indicators for stunting status, incident stunting, reversal, relapse,
#' and at-risk flags for both standard (LAZ < -2) and severe (LAZ < -3)
#' thresholds. Handles missing measurements by looking back two time points.
#'
#' @param growth_measurements_df Data frame with columns: id, laz, and
#'   sequential rows per child ordered by measurement time.
#' @return The input data frame with additional columns: stunted,
#'   severely_stunted, new_stunted, stunted_reversal, first_stunted,
#'   stunted_relapse, and corresponding at-risk and severe variants.
categorize_stunting_status = function(growth_measurements_df) {
  growth_measurements_df %>% 
    # Classify stunting + severe stunting based on standard thresholds
    mutate(stunted = laz < -2, 
           severely_stunted = laz < -3) %>% 
    group_by(id) %>% 
    mutate(
      n_measure = row_number(),
      
      # Create indicator if the child was stunted in the immediately preceding measurement
      #   -FALSE if it's the first measurement (or second measurement if first was NA)
      #   -If any measurements are NA, use values from 2 measurements ago 
      stunted_in_past_meas = case_when(n_measure == 1 ~ FALSE,  
                                       n_measure == 2 & is.na(lag(stunted)) ~ FALSE, 
                                       lag(stunted) == TRUE | (is.na(lag(stunted)) & lag(stunted, n = 2) == TRUE) ~ TRUE,
                                       lag(stunted) == FALSE | (is.na(lag(stunted)) & lag(stunted, n = 2) == FALSE)  ~ FALSE,
                                       T ~ NA), 
      
      # Create indicator of incident stunting
      new_stunted = stunted_in_past_meas == FALSE & stunted == TRUE,
      
      # Create indicator of incident stunting reversal
      stunted_reversal = stunted_in_past_meas == TRUE & stunted == FALSE,
      
      # Number of all unique stunting episodes experienced by a child
      n_stunted_episodes = cumsum(replace_na(new_stunted, 0)),
      n_stunted_episodes = ifelse(n_measure == 1, 0, n_stunted_episodes),
      
      # Identify children who experienced their first stunting episode, and those who are at risk of it
      at_risk_first_stunted = (lag(n_stunted_episodes) == 0 | n_measure == 1) & stunted_in_past_meas == FALSE & !is.na(laz),
      first_stunted = new_stunted == TRUE & at_risk_first_stunted == TRUE, 
      
      # Identify children who reversed their first stunting episode, and those who are at risk of it
      at_risk_first_stunted_reversal = n_stunted_episodes == 1 & stunted_in_past_meas == TRUE & !is.na(laz),
      first_stunted_reversal = stunted_reversal == TRUE & at_risk_first_stunted_reversal == TRUE, 
      
      # Identify children who experienced stunting relapse, and those who are at risk of it
      at_risk_stunted_relapse = lag(n_stunted_episodes) > 0 & stunted_in_past_meas == FALSE & !is.na(laz),
      stunted_relapse = new_stunted == TRUE & at_risk_stunted_relapse == TRUE, 
      
      # Estimate severe stunting, repeating steps from above
      severely_stunted_in_past_meas = case_when(n_measure == 1 ~ FALSE,
                                                n_measure == 2 & is.na(lag(severely_stunted)) ~ FALSE,
                                                lag(severely_stunted) == TRUE | (is.na(lag(severely_stunted)) & lag(severely_stunted, n = 2) == TRUE) ~ TRUE,
                                                lag(severely_stunted) == FALSE | (is.na(lag(severely_stunted)) & lag(severely_stunted, n = 2) == FALSE) ~ FALSE,
                                                T ~ NA), 
      
      new_severely_stunted = stunted_in_past_meas == FALSE & severely_stunted == TRUE,
      n_severely_stunted_episodes = cumsum(replace_na(new_severely_stunted, 0)),
      n_severely_stunted_episodes = ifelse(n_measure == 1, 0, n_severely_stunted_episodes),
      
      severely_stunted_reversal = severely_stunted_in_past_meas & severely_stunted == FALSE,
      
      at_risk_first_severely_stunted = (lag(n_severely_stunted_episodes) == 0 | n_measure == 1) & severely_stunted_in_past_meas == FALSE & !is.na(laz),
      first_severely_stunted = new_severely_stunted == TRUE & at_risk_first_severely_stunted == TRUE, 
      
      at_risk_first_severely_stunted_reversal = n_severely_stunted_episodes == 1 & severely_stunted_in_past_meas == TRUE & !is.na(laz),
      first_severely_stunted_reversal = severely_stunted_reversal == TRUE & at_risk_first_severely_stunted_reversal == TRUE, 
      
      at_risk_severely_stunted_relapse = lag(n_severely_stunted_episodes) > 0  & severely_stunted_in_past_meas == FALSE & !is.na(laz),
      severely_stunted_relapse = new_severely_stunted == TRUE & at_risk_severely_stunted_relapse == TRUE
    ) %>% 
    ungroup()
}

#' Classify wasting episodes from longitudinal growth measurements
#'
#' Adds indicators for wasting status, incident wasting (60-day lookback
#' window), recovery, onset, and at-risk flags for both standard (WLZ < -2)
#' and severe (WLZ < -3) thresholds.
#'
#' @param growth_measurements_df Data frame with columns: id, wlz, date, and
#'   sequential rows per child ordered by measurement date.
#' @return The input data frame with additional columns: wasted,
#'   severely_wasted, wasted_onset, wasted_recovery_onset, and corresponding
#'   at-risk and severe variants.
categorize_wasting_status = function(growth_measurements_df) { 
  growth_measurements_df %>% 
    mutate(wasted = wlz < -2, 
           severely_wasted = wlz < -3) %>% 
    group_by(id) %>% 
    mutate(
      n_measure = row_number(),
      
      # Create indicator of wasting in past 60 days
      wasted_last_60d = sapply(seq_along(date),
                               function(i) {
                                 current_date = date[i]
                                 sum(wasted[date > current_date - days(60) & date <= current_date], na.rm = T) > 0}),
      
      # Create indicator of incident wasting
      new_wasted = (lag(wasted_last_60d) == FALSE | n_measure == 1 | (n_measure == 2 & is.na(lag(wlz)) == TRUE)) & wasted == TRUE,
      
      # Create indicator of wasting recovery
      wasted_recovery = lag(wasted_last_60d) == TRUE & wasted_last_60d == FALSE,
      wasted_recovery = ifelse(n_measure == 1 | (n_measure == 2 & is.na(lag(wlz)) == TRUE), FALSE, wasted_recovery),
      
      # Identify children who became wasted, and those who are at risk of it
      at_risk_wasted_onset = ((wasted_last_60d == FALSE | new_wasted == TRUE) & wasted_recovery == FALSE & !is.na(wlz)),
      wasted_onset = new_wasted == TRUE & at_risk_wasted_onset == TRUE, 
      
      # Identify children recovered from wasting, and those who are at risk of it
      at_risk_wasted_recovery_onset = lag(wasted_last_60d) == TRUE, 
      wasted_recovery_onset = wasted_recovery == TRUE & at_risk_wasted_recovery_onset == TRUE,       

      ## Repeat all steps above for severe wasting
      # Create indicator of severe wasting in past 60 days, estimate severe wasting recovery
      severely_wasted_last_60d = sapply(seq_along(date),
                                        function(i) {
                                          current_date = date[i]
                                          sum(severely_wasted[date > current_date - days(60) & date <= current_date], na.rm = T) > 0}),
      
      new_severely_wasted = (lag(severely_wasted_last_60d) == FALSE | n_measure == 1 | (n_measure == 2 & is.na(lag(wlz)) == TRUE)) & severely_wasted == TRUE,
      severely_wasted_recovery = lag(severely_wasted_last_60d) == TRUE & severely_wasted_last_60d == FALSE,
      severely_wasted_recovery = ifelse(n_measure == 1 | n_measure == 2 & is.na(lag(wlz)), FALSE, severely_wasted_recovery),
      
      at_risk_severely_wasted_onset = ((severely_wasted_last_60d == FALSE | new_severely_wasted == TRUE) & severely_wasted_recovery == FALSE & !is.na(wlz)),
      severely_wasted_onset = new_severely_wasted == TRUE & at_risk_severely_wasted_onset == TRUE, 
      
      at_risk_severely_wasted_recovery_onset = lag(severely_wasted_last_60d), 
      severely_wasted_recovery_onset = severely_wasted_recovery == TRUE & at_risk_severely_wasted_recovery_onset == TRUE
    ) %>% 
    ungroup()
}
