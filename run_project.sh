#!/usr/bin/env bash
#
# Run the full analysis pipeline in order.
# Usage: bash run_project.sh [stage]
#   stage (optional): dm, analysis, figures, tables — run only that stage
#
set -euo pipefail

cd "$(dirname "$0")"

run_r() {
  echo ">>> Running $1"
  Rscript "$1"
}

# ── 1. Data management ──────────────────────────────────────────────────────
run_dm() {
  echo "═══ Stage 1: Data Management ═══"
  run_r 1-dm/01-generate_data_dictionary.R
  run_r 1-dm/02a-find_who_zscores_stunting_wasting_status.R
  run_r 1-dm/02b-find_ig21_zscores_stunting_wasting_status.R
  run_r 1-dm/03-clean_pregnancy_birth_mediators_df.R
  run_r 1-dm/04-clean_child_mediators_df.R
  run_r 1-dm/05-clean_medication_mediators.R
  run_r 1-dm/06-covariate-selection.R
  run_r 1-dm/07-generate_analysis_df.R
  run_r 1-dm/08-filter_mediators_by_prev.R
}

# ── 2. Analysis ─────────────────────────────────────────────────────────────
run_analysis() {
  echo "═══ Stage 2: Analysis ═══"
  run_r 2-analysis/00-prep_model_param_grids.R
  run_r 2-analysis/01-estimate_mean_laz_wlz_by_age.R
  run_r 2-analysis/02a-fit_tr-out_cont_models.R
  run_r 2-analysis/02b-fit_tr_out_cat_models.R
  run_r 2-analysis/03-fit_tr-med_cat_models.R
  run_r 2-analysis/04a-fit_med-out_cont_models.R
  run_r 2-analysis/04b-fit_med-out_cat_models.R
  run_r 2-analysis/05-filter_sig_results.R
  run_r 2-analysis/06a-continuous_outcome_mediation.R
  run_r 2-analysis/06b-continuous_outcome_mediation_composite.R
  run_r 2-analysis/07-categorical_outcome_mediation.R
}

# ── 3. Figures ──────────────────────────────────────────────────────────────
run_figures() {
  echo "═══ Stage 3: Figures ═══"
  run_r 3-figures/1a-plot_mean_wlz_laz_by_age.R
  run_r 3-figures/1b-plot_mean_laz_by_age_and_wasting.R
  run_r 3-figures/2-plot_inc_prev_tr-out.R
  run_r 3-figures/3-plot_tr-med_effect_heatmaps.R
  run_r 3-figures/4a-plot_med-out_cont_effect_heatmaps.R
  run_r 3-figures/4b-plot_med-out_cat_effect_heatmaps.R
  run_r 3-figures/5a-plot_mediated_effects_cont.R
  run_r 3-figures/5b-plot_mediated_effects_cat.R
  run_r 3-figures/6-consort_values.R

  echo "── IG-21 Figures ──"
  run_r 3-figures/ig21_plots/1-ig21_plot_mean_wlz_laz_by_age.R
  run_r 3-figures/ig21_plots/2-ig21_plot_inc_prev_tr-out.R
  run_r 3-figures/ig21_plots/3a-ig21_plot_med-out_cont_effect_heatmaps.R
  run_r 3-figures/ig21_plots/3b-ig21_plot_med-out_cat_effect_heatmaps.R
  run_r 3-figures/ig21_plots/4a-ig21_plot_mediated_effects_cont.R
  run_r 3-figures/ig21_plots/4b-ig21_plot_mediated_effects_cat.R
}

# ── 4. Tables ───────────────────────────────────────────────────────────────
run_tables() {
  echo "═══ Stage 4: Tables ═══"
  run_r 4-tables/01a-Table1_baseline_covars.R
  run_r 4-tables/01b_Table1_parent_trial_comparison.R
  run_r 4-tables/02-Table2_total_and_mediated_effects_table.R
  run_r 4-tables/03a-tr-out_cont_table.R
  run_r 4-tables/03b-tr-out_cat_table.R
  run_r 4-tables/04-tr-med_table.R
  run_r 4-tables/05a-med_out_cont_table.R
  run_r 4-tables/05b-med_out_cat_table.R
  run_r 4-tables/06a-mediated_cont_effects_table.R
  run_r 4-tables/06b-mediated_cat_effects_table.R
}

# ── Main ────────────────────────────────────────────────────────────────────
stage="${1:-all}"

case "$stage" in
  dm)       run_dm ;;
  analysis) run_analysis ;;
  figures)  run_figures ;;
  tables)   run_tables ;;
  all)
    run_dm
    run_analysis
    run_figures
    run_tables
    echo "═══ Pipeline complete ═══"
    ;;
  *)
    echo "Unknown stage: $stage"
    echo "Usage: bash run_project.sh [dm|analysis|figures|tables|all]"
    exit 1
    ;;
esac
