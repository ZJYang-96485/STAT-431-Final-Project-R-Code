# STAT 431 — Bayesian Active Learning with Gaussian Processes

This repository contains the R source code for the figures and computational analyses in the STAT 431 final project. The original monolithic R file has been split into independent figure scripts, with shared plotting helpers where a panel depends on a saved model archive or analysis table.

**The ZIP contains code and documentation only.** The UCI dataset, intermediate CSV files, model objects, result tables, and generated PDFs are created locally and are intentionally not included, keeping the GitHub repository lightweight.

## Repository structure

```text
STAT431_R_Reproducibility/
├── README.md
├── .gitignore
├── MANIFEST.csv
├── docs/
│   └── REPRODUCIBILITY_NOTES.md
├── R/
│   ├── figure5_core_for_D8.R
│   ├── figure5_plot_helpers.R
│   └── figure6_plot_helpers.R
└── scripts/
    ├── 00_prepare_dataset.R
    ├── 01_install_packages.R
    ├── analysis/
    │   ├── figure5_ivr_analysis.R
    │   └── figure6_model_selection.R
    └── figures/
        ├── figure2a_*.R ... figure2d_*.R
        ├── figure3_*.R
        ├── figure4a_*.R ... figure4d_*.R
        ├── figure5a_*.R ... figure5d_*.R
        ├── figure6a_*.R ... figure6c_*.R
        └── figureD1_*.R ... figureD9_*.R
```

All paths are relative to the project root. Open the project folder in RStudio or set the working directory to this folder before running a script.

## Requirements

- R (a recent R 4.x release is recommended).
- R packages: `readxl` and `DiceKriging`.
- All remaining graphics and data operations use base R.

Install the required packages with:

```r
source("scripts/01_install_packages.R")
```

## Recommended run order

### 1. Prepare the dataset

```r
source("scripts/00_prepare_dataset.R")
```

This downloads the official UCI Concrete Compressive Strength workbook and creates:

- `data/processed/concrete_cleaned.csv`
- data-integrity and descriptive-statistics tables under `results/tables/`

The dataset is from the UCI Machine Learning Repository:
<https://archive.ics.uci.edu/dataset/165/concrete+compressive+strength>

### 2. Figures 2–4 and supplementary data audits D1–D4

Figures 2(a)–2(d) and Figure 3 are self-contained and can be run independently:

```r
source("scripts/figures/figure2a_squared_exponential_kernel.R")
source("scripts/figures/figure2b_gp_prior.R")
source("scripts/figures/figure2c_gp_posterior.R")
source("scripts/figures/figure2d_prior_posterior_uncertainty.R")
source("scripts/figures/figure3_active_learning_workflow.R")
```

Figures 4(a)–4(d) and Appendix Figures D1–D3 require `data/processed/concrete_cleaned.csv`:

```r
source("scripts/figures/figure4a_strength_distribution.R")
source("scripts/figures/figure4b_zero_concentration.R")
source("scripts/figures/figure4c_pearson_correlation_matrix.R")
source("scripts/figures/figure4d_formulation_frequency.R")

source("scripts/figures/figureD1_repeated_input_audit.R")
source("scripts/figures/figureD2_repeated_input_strengths.R")
source("scripts/figures/figureD3_predictor_profile_response_multiplicity.R")
```

Appendix Figure D4 creates the formulation-grouped development/test split used by the later analyses:

```r
source("scripts/figures/figureD4_formulation_grouped_partition_audit.R")
```

It writes:

- `results/data/concrete_development_provisional.csv`
- `results/data/concrete_test_provisional.csv`
- `results/tables/formulation_partition_assignment.csv`

The split is seeded in the script. D4 must be run before D5–D9, Figure 5, and Figure 6.

### 3. Appendix Figures D5–D7

```r
source("scripts/figures/figureD5_development_test_balance.R")
source("scripts/figures/figureD6_gp_predictive_diagnostics.R")
source("scripts/figures/figureD7_gp_hyperparameter_diagnostics.R")
```

D6 fits the initial anisotropic GP and saves `results/models/D6_initial_gp_model.rds`. D7 reads that fitted model; run D6 first.

### 4. Figure 5: IVR versus random sampling

Run the computational experiment once:

```r
source("scripts/analysis/figure5_ivr_analysis.R")
```

This performs 20 paired runs, each with 159 initial labeled inputs and 30 acquisitions per strategy. It saves the run-level metrics, acquisition paths, and:

`results/models/Figure5_final_experiment.rds`

The experiment can take substantial time. The script includes a resumable progress checkpoint under `results/cache/`.

After the experiment completes, generate each panel independently:

```r
source("scripts/figures/figure5a_rmse.R")
source("scripts/figures/figure5b_mae.R")
source("scripts/figures/figure5c_coverage.R")
source("scripts/figures/figure5d_interval_width.R")
```

Each script exports one full-size PDF in `figures/` and also displays the panel in RStudio.

### 5. Appendix Figure D8: IVR acquisition diagnostics

Run after Figure 5 has produced its experiment archive:

```r
source("scripts/figures/figureD8_ivr_acquisition.R")
```

D8 uses the final **integrated variance reduction (IVR)** acquisition method. It reconstructs the original 20 IVR acquisition paths from the Figure 5 archive, verifies the selected global input IDs against the archived paths, and then summarizes the initial IVR-score distribution and sequential selected scores.

This is a computational reconstruction: it refits the initial GP and repeats the sequential covariance updates to recover the IVR scores. It does **not** launch a new experiment or rerun the random-sampling arm. It stops if the current development/test data hashes do not match the archive and warns if the installed `DiceKriging` version differs from the version recorded in the archive. Use the same package version for the most reliable exact path reproduction.

The earlier maximum-posterior-variance version of C8 is intentionally not included because it does not represent the final IVR methodology used in the report.

### 6. Figure 6: GP model selection and physical interpretation

Run the model comparison and selected-formulation analysis:

```r
source("scripts/analysis/figure6_model_selection.R")
```

This performs three repeats of five-fold formulation-grouped cross-validation for the original-scale, log-response, and physics-informed GP specifications. It applies the one-SE selection rule, evaluates the selected model on three response-blind held-out formulations, and saves the model and plotting tables.

Then generate the three figures independently:

```r
source("scripts/figures/figure6a_model_comparison.R")
source("scripts/figures/figure6b_strength_development.R")
source("scripts/figures/figure6c_physical_descriptors.R")
```

### 7. Appendix Figure D9

Run after D4 and D6:

```r
source("scripts/figures/figureD9_repeated_input_sensitivity.R")
```

D9 reuses the D6 fitted model for the original-record treatment and fits the alternative repeated-input representations on the same held-out test set.

## Figure-to-script index

| Report figure | R script |
|---|---|
| Figure 2(a) | `scripts/figures/figure2a_squared_exponential_kernel.R` |
| Figure 2(b) | `scripts/figures/figure2b_gp_prior.R` |
| Figure 2(c) | `scripts/figures/figure2c_gp_posterior.R` |
| Figure 2(d) | `scripts/figures/figure2d_prior_posterior_uncertainty.R` |
| Figure 3 | `scripts/figures/figure3_active_learning_workflow.R` |
| Figure 4(a)–4(d) | `scripts/figures/figure4*.R` |
| Figure 5(a)–5(d) | `scripts/figures/figure5*.R` |
| Figure 6(a)–6(c) | `scripts/figures/figure6*.R` |
| Appendix D1–D9 | `scripts/figures/figureD*.R` |

Figure 1 is not represented by an R script in the uploaded source files; it uses externally sourced/reproduced literature visuals.

## Reproducibility and interpretation notes

- The scripts preserve the seeds, data split, model definitions, and analysis settings from the supplied project code unless a path or figure-letter update was necessary.
- Figure 5's individual panel scripts are plotting-only; they read the saved Figure 5 RDS archive and do not refit the models.
- Figure 6's individual panel scripts are plotting-only; they read the CSV outputs from the Figure 6 analysis.
- Appendix D8 is the final IVR version. The obsolete maximum-posterior-variance C8 redraw script is excluded.
- The older `Figure6_Final(2).R` variant is excluded in favor of `Figure6_Final_Corrected(1).R`. The corrected version uses `repeat_id` rather than the reserved R keyword `repeat` as a data-frame field.
- Appendix labels have been changed from C1–C9 to D1–D9 to match the updated report organization.
- Generated results are not included in this source archive. They are regenerated by running the scripts in the order above.

## Runtime validation status

The scripts were reorganized and checked for source-file dependencies, expected input/output paths, and delimiter balance. An R interpreter was not available in the file-preparation environment, so the scripts could not be executed end-to-end here. Please run them in R/RStudio in the order above; the scripts include input and integrity checks that will stop on missing or inconsistent inputs.
