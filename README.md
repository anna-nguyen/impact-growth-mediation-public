# Effect mechanisms of different malaria chemoprevention regimens in pregnancy on infant growth outcomes: causal mediation analysis of a randomized controlled trial

**Contributors**: Anna T Nguyen, Joaniter I Nankabirwa, Abel Kakuru, Michelle E. Roh, Miriam Aguti, Harriet Adrama, Jimmy Kizza, Peter Olwoch, Moses R. Kamya, Grant Dorsey, Prasanna Jagannathan, Jade Benjamin-Chung

Intermittent preventive treatment in pregnancy (IPTp) with sulfadoxine-pyrimethamine (SP) has become less effective at preventing malaria due to rising parasite resistance. IPTp with dihydroartemisinin-piperaquine (DP) alone or in combination with SP (DP+SP) dramatically lowers the risk of malaria in pregnancy compared to SP but is associated with lower birthweight and early life wasting. We estimated the effect of IPTp-DP, DP+SP, and SP on infant growth outcomes and assessed possible treatment mechanisms using interventional indirect effects.

Preprint available at: (preprint link)

## Getting Started

### Prerequisites

This project uses [`renv`](https://rstudio.github.io/renv/) for dependency management. To restore the exact package versions used in this analysis:

``` r
# install.packages("renv")  # if not already installed
renv::restore()
```

### Data Setup

Raw data files are read from a local Box Sync directory. Before running the pipeline, update the `box_path` variable in `0-config.R` (line 37) to point to your local Box Sync folder:

``` r
box_path = "/your/path/to/Box Sync/"
```

The `data/` and `analysis_data/` directories (gitignored) are populated by the data management scripts in `1-dm/`.

### Running the Analysis

To run the full pipeline end-to-end:

``` bash
bash run_project.sh
```

Or run a single stage:

``` bash
bash run_project.sh dm        # data management only
bash run_project.sh analysis  # model fitting and mediation only
bash run_project.sh figures   # figure generation only
bash run_project.sh tables    # table generation only
```

Scripts are numbered and run sequentially within each directory:

1.  **`1-dm/`** — `01` through `08`: clean data and build analysis datasets
2.  **`2-analysis/`** — `00` through `07`: fit models and estimate mediation effects
3.  **`3-figures/`** — generate publication figures (including IG-21 supplement)
4.  **`4-tables/`** — generate result tables

All scripts source `0-config.R` at the top, which loads packages and shared utilities.

## Project Structure

### `0-config.R`

Central configuration file: loads libraries, defines file paths, outcome/mediator/covariate variable lists, color palettes, and sources all utility functions.

### `0-base-functions/`

Shared helper functions sourced by all downstream scripts.

| Script | Description |
|----------------------------|--------------------------------------------|
| `01-growth_recovery_and_reversal_functions.R` | Classifies stunting and wasting episodes (incidence, reversal, relapse, at-risk indicators) for standard and severe thresholds |
| `02-define_intermediate_confounders.R` | Defines mediator-outcome confounder lists for time-varying mediation analysis |
| `03-label_mediators.R` | Mediator display label mappings, factor level orderings, and formatting functions for plots and tables |
| `04-plot_monthly_prev_inc.R` | Plots monthly prevalence/incidence proportions by treatment arm with significance brackets |
| `05-plot_helpers.R` | Shared plot utilities: legend sizing, color palette, reusable legend grob |

### `1-dm/` — Data Management

Cleans and prepares data from raw `.dta` files into analysis-ready datasets.

| Script | Description |
|----------------------------|--------------------------------------------|
| `01-generate_data_dictionary.R` | Generates a data dictionary from all `.dta` source files |
| `02a-find_who_zscores_stunting_wasting_status.R` | Calculates WHO z-scores (LAZ, WLZ, WAZ), categorizes stunting/wasting status, aggregates monthly and quarterly |
| `02b-find_ig21_zscores_stunting_wasting_status.R` | Calculates INTERGROWTH-21st z-scores with gestational age-adjusted postnatal age |
| `03-clean_pregnancy_birth_mediators_df.R` | Cleans pregnancy/birth mediators: maternal anemia, parasitemia, malaria, gestational weight gain, placental malaria |
| `04-clean_child_mediators_df.R` | Cleans child mediators: anemia, malaria, parasitemia (monthly and quarterly) |
| `05-clean_medication_mediators.R` | Cleans maternal and child medication use, classifying prescriptions by drug class |
| `06-covariate-selection.R` | Selects and cleans individual-level covariates (child, maternal, household) |
| `07-generate_analysis_df.R` | Merges all mediator, covariate, and growth datasets into analysis-ready data frames |
| `08-filter_mediators_by_prev.R` | Filters mediators by prevalence threshold (≥20 cases per treatment contrast) |

### `2-analysis/` — Statistical Analysis

Fits models and runs causal mediation analyses.

| Script | Description |
|----------------------------|--------------------------------------------|
| `00-prep_model_param_grids.R` | Generates parameter grids for all model-fitting steps (treatment-outcome, treatment-mediator, mediator-outcome) |
| `01-estimate_mean_laz_wlz_by_age.R` | Estimates mean LAZ/WLZ trajectories by age using GAM models with bootstrapped CIs |
| `02a-fit_tr-out_cont_models.R` | Fits treatment-outcome GLMs for continuous outcomes (LAZ, WLZ), stratified by gravidity and gender |
| `02b-fit_tr_out_cat_models.R` | Fits treatment-outcome models for categorical outcomes (wasting/stunting) via negative binomial/robust Poisson |
| `03-fit_tr-med_cat_models.R` | Fits treatment-mediator models to estimate treatment effects on each mediator |
| `04a-fit_med-out_cont_models.R` | Fits mediator-outcome GLMs for continuous outcomes, adjusting for treatment and covariates |
| `04b-fit_med-out_cat_models.R` | Fits mediator-outcome models for categorical outcomes via negative binomial/robust Poisson |
| `05-filter_sig_results.R` | Filters significant treatment-mediator and mediator-outcome pairs; determines expected indirect effect directions |
| `06a-continuous_outcome_mediation.R` | Estimates individual indirect effects for continuous outcomes via causal mediation (crumble) |
| `06b-continuous_outcome_mediation_composite.R` | Estimates composite indirect effects for continuous outcomes by grouping mediators |
| `07-categorical_outcome_mediation.R` | Estimates individual indirect effects for categorical outcomes via causal mediation (crumble) |

### `3-figures/` — Figure Generation

Creates all publication figures.

| Script | Description |
|----------------------------|--------------------------------------------|
| `1a-plot_mean_wlz_laz_by_age.R` | Mean WLZ and LAZ by age with GAM curves, unadjusted means, and density plots |
| `1b-plot_mean_laz_by_age_and_wasting.R` | Mean LAZ by age stratified by early wasting status (0–6 months) |
| `2-plot_inc_prev_tr-out.R` | Wasting and stunting incidence proportions and IRRs by treatment arm |
| `3-plot_tr-med_effect_heatmaps.R` | Treatment-mediator risk ratio heatmaps by gravidity and gender |
| `4a-plot_med-out_cont_effect_heatmaps.R` | Continuous mediator-outcome effect heatmaps (WLZ/LAZ) |
| `4b-plot_med-out_cat_effect_heatmaps.R` | Categorical mediator-outcome relative risk heatmaps (wasting/stunting) |
| `5a-plot_mediated_effects_cont.R` | Continuous mediated effects on WLZ/LAZ, overall and stratified |
| `5b-plot_mediated_effects_cat.R` | Categorical mediated effects on wasting/stunting incidence |
| `6-consort_values.R` | Computes CONSORT diagram sample sizes and exclusion counts |

#### `3-figures/ig21_plots/` — INTERGROWTH-21st Sensitivity Figures

| Script | Description |
|----------------------------|--------------------------------------------|
| `1-ig21_plot_mean_wlz_laz_by_age.R` | IG-21 mean LAZ by age with GAM fits and density plots |
| `2-ig21_plot_inc_prev_tr-out.R` | IG-21 stunting incidence proportions and IRRs |
| `3a-ig21_plot_med-out_cont_effect_heatmaps.R` | IG-21 continuous mediator-outcome heatmaps for LAZ |
| `3b-ig21_plot_med-out_cat_effect_heatmaps.R` | IG-21 categorical mediator-outcome heatmaps for stunting |
| `4a-ig21_plot_mediated_effects_cont.R` | IG-21 continuous mediated effects on LAZ |
| `4b-ig21_plot_mediated_effects_cat.R` | IG-21 categorical mediated effects on stunting |

### `4-tables/` — Table Generation

Creates all publication tables.

| Script | Description |
|----------------------------|--------------------------------------------|
| `01a-Table1_baseline_covars.R` | Table 1: baseline covariates by treatment arm |
| `01b_Table1_parent_trial_comparison.R` | Comparison of baseline covariates between DPSP and IMPACT studies |
| `02-Table2_total_and_mediated_effects_table.R` | Table 2: total treatment effects and composite mediated effects |
| `03a-tr-out_cont_table.R` | Treatment-outcome effects for continuous outcomes (WLZ/LAZ) |
| `03b-tr-out_cat_table.R` | Treatment-outcome effects for categorical outcomes (wasting/stunting) |
| `04-tr-med_table.R` | Treatment-mediator effects with prevalence by arm |
| `05a-med_out_cont_table.R` | Mediator-outcome effects for continuous outcomes |
| `05b-med_out_cat_table.R` | Mediator-outcome effects for categorical outcomes |
| `06a-mediated_cont_effects_table.R` | Individual and composite mediated effects for continuous outcomes |
| `06b-mediated_cat_effects_table.R` | Individual mediated effects for categorical outcomes |

### `5-formatted_tables/`

R Markdown files that format result CSVs into Word documents for manuscript submission.

| File | Description |
|-----------------------|-------------------------------------------------|
| `format_main_tables.Rmd` | Formats main manuscript tables |
| `format_supplemental_tables.Rmd` | Formats supplemental tables |
| `format_supp5and6_tables.Rmd` | Formats IG-21 sensitivity analysis tables |

### Output Directories

| Directory | Contents |
|--------------------------------------|----------------------------------|
| `data/` | Intermediate cleaned datasets (`.RDS`) |
| `analysis_data/` | Analysis-ready merged datasets (`.RDS`) |
| `model_parameter_grids/` | Parameter grids for model fitting (`.RDS`) |
| `results/` | WHO model outputs and mediation results (`.RDS`, `.csv`) |
| `ig_results/` | INTERGROWTH-21st model outputs and mediation results (`.RDS`, `.csv`) |
| `figures/` | Publication figures (`.png`): `main/`, `supp/`, `ig21/` |
| `tables/` | Result tables (`.csv`): `main/`, `supp/`, `ig21/` |

## Data Availability

Data used in this analysis is publicly available in the Stanford Research Data repository (<https://doi.org/10.25740/rp609nq8772>).

## Use of Artificial Intelligence (AI) tools

AI tools (Opus 4.6 on Cursor) were used to parallelize code and document functions for open-source materials, based on original analysis pipelines that were written by the authors. All AI output was manually checked and verified by ATN.

## Funding

This study was supported by the National Institutes of Health through the National Institute of Allergy and Infectious Diseases under awards F31AI179107 (PI: Nguyen), U01AI155325 (PI: Jagannathan), U01AI141308 (PI: Dorsey) and the National Institute of Child Health and Development under award R00HD111572 (PI: Roh); the Gates Foundation under Award INV-030791 (PI Nankabirwa); and the Stanford Data Science Scholars program (Nguyen). Jade Benjamin-Chung is a Chan Zuckerberg Biohub Investigator.
