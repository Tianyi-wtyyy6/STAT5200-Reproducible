# STAT 5200 | California Proposition 99 NNM extension

**Tianyi Wang.** The project estimates California's untreated cigarette sales with three nuclear-norm estimators, tests prediction on observable untreated outcomes, and evaluates reconstruction of observed treated sales in a separate experiment. Units throughout are packs per person per year.

[English report (PDF)](runs/prop99_final/report/standalone.pdf) · [LaTeX entry](runs/prop99_final/report/extension.tex) · [Run manifest](runs/prop99_final/run_manifest.json) · [Execution log](runs/prop99_final/execution.log)

## Reproduce

From this directory on the project server, load R with `module load R/4.5`. Run the following command with a fresh output path. The original source directory is read-only throughout.

~~~bash
Rscript --vanilla run_nnm_extensions.R \
  --source-root ../STAT5200/exports/reproducibility_2026-11-16/STAT5200_Reproducible \
  --out runs/my_reproduction
~~~

The delivery ZIP includes a `frozen_inputs` directory with byte-identical copies of every original file the extension checks or consumes. After extracting the ZIP, change into the extracted `STAT5200_NNM_extension` directory and run:

~~~bash
Rscript --vanilla run_nnm_extensions.R --source-root frozen_inputs --out runs/my_reproduction
python3 scripts/verify_delivery.py --source-root frozen_inputs --out runs/my_reproduction
~~~

R 4.5.2, a C++ compiler compatible with that R installation, Rcpp 1.1.2, RcppArmadillo 15.2.3.1, data.table 1.18.0, yaml 2.3.12, digest 0.6.39, jsonlite 2.0.0 and ggplot2 4.0.1 were used. The included frozen `renv.lock` describes the *original* project. The extension's executed dependency versions and BLAS/LAPACK details are in [sessionInfo](runs/prop99_final/sessionInfo.txt). Python 3 with CVXPY and Clarabel enables the independent Hankel optimization check. The Python deliverable verifier uses the standard library. A TeX installation with pdfLaTeX, Latin Modern, amsmath, booktabs, graphicx, geometry, hyperref, placeins and microtype builds the PDF. LaTeX sources and figures are produced independently of the TeX executable.

The entry point audits the inputs, fits the three California cases, rotates over 38 pseudo-targets, reconstructs the three treated blocks, refits the three robustness variants, and generates all report tables and figures. Use `--workers 1` for serial execution. The default is four processes on Unix. Windows uses serial execution. Each case is saved atomically. Reissue the command with the same output path to resume a matching run. `--phase fits` stops after the checkpoints and `--phase report` rebuilds the output tables, checks and report from them. A different computation fingerprint requires a new output directory.

## Frozen sources and design

The server copy is the 2026-11-16 reproducibility export. The raw SHA-256 is `a946d153e8faee62e6deba7a16db6f4c1251d9e56d5b41de7e79a593eb8110d9`. The processed CSV SHA-256 is `4c568da87dfedde7c44b296688cb8ecf1f91ad1b22c95256acf1b38a9749f902`. All audited code, input and baseline files match the frozen `SHA256SUMS`. The raw archive, CSV and RDS agree on cigarette sales. State IDs, coordinate ordering and the balanced 39-state, 31-year panel come from the frozen files. [Input hashes](runs/prop99_final/input_hashes.csv) · [Data audit](runs/prop99_final/data_audit.csv) · [Drive reproduction folder](https://drive.google.com/drive/folders/1H56VpsyQd7uiO6esjzriflrYSUv8Z_7b) · [Archived results](https://drive.google.com/drive/folders/14LHKQ1f6pRHv4T3mzgGfYlE0ajEfNmpJ)

The comparator run is `run_2f629de521a827b8`. For each imported specification, the matcher checks target, state IDs through the audited panel, donor names against both the registry and donor-pool table, train and prediction years, the visible end, raw hash, outcome values and stored metrics. The main historical SCM (ADH) reference uses its original covariates. Outcome SCM and DiD enter the common outer comparisons. [Baseline matching](runs/prop99_final/baseline_match_audit.csv) · [Frozen T4 cross-check](runs/prop99_final/baseline_T4_crosscheck.csv)

The brief supplies the two-stage objectives attributed to Tianyi Wang et al., Eqs. (4.2)–(4.5) and Algorithm 2. The two personal ChatGPT Library links opened a sign-in page, so manuscript version and pagination could not be independently checked. Published background covers structured time-series completion and nuclear-norm estimation for causal panels. [Gillard and Usevich (2018)](https://doi.org/10.1016/j.ijforecast.2018.03.008) · [Athey et al. (2021)](https://doi.org/10.1080/01621459.2021.1891924)

### Fitting and selection

- **Policy task.** A fold-local training-target mean and sample SD scale all sources. A nonpositive or unavailable scale falls back to 1 and is flagged. Both stages share a constrained Hankel lift. The raw observation loss counts each state-year once. Donor sales through the prediction block end are available to transfer estimators. Target-only fitting and tuning have a separate donor-blind path. Final California labels for 1989–2000 are attached only after both selection and refitting.
- **Treated reconstruction.** The identity lift uses the frozen state-by-year ordering. Both sources are divided by 100 without centering. The fixed auxiliary pool contains 1,197 untreated cells. The outer training set contains eight treated cells and each inner training set contains six. The actual treated labels are attached only for the explicitly held-out coordinates when scoring.
- **Weights.** Size-based TL uses source sample sizes once in Stage 1. CV-weighted TL tunes the target-versus-pool share with within-pool weights proportional to observed counts. Stage 2 always fits only target residuals. At a given fold the sample-size and no-transfer branches are exactly the fixed TL and target-only estimators. The grid recomputes both active stages for every whole configuration.
- **Regularization.** Each fold and stage scales the ratios 0.02, 0.08, 0.32 and 1 by its own zero-solution bound. Exact zero certificates and the single supported row with equal cell weights use closed-form solutions. The other cases use ADMM with singular-value thresholding. Every candidate starts from zero. The numerical rank counts singular values above the larger of 0.0001 times the largest singular value and 1e-10. The unscaled objective includes its data constant. ADMM tolerances are 1e-6 absolute and 1e-5 relative. Selected inner and outer configurations are recomputed at 1e-8 and 1e-7. The outer predictions use these strict fits. The retry starts from zero with half the initial penalty parameter at the same tolerance, with 20,000 iterations.
- **CV.** Pooled raw-scale validation MSE uses all planned held-out labels. A candidate must score every planned fold. Ties within 1e-8 times the larger of 1 and the minimum MSE prefer smaller validation-count-weighted auxiliary share, then larger Stage 1 and Stage 2 penalty ratios. Outer comparisons use cases successful for all required methods on identical years. The paired RMSE tie tolerance is 1e-6. [Configuration](config/experiment.yml) · [Case registry](runs/prop99_final/case_registry.csv) · [Actual masks](runs/prop99_final/fold_masks.csv)
- **Sensitivity.** The short fit starts in 1975. The smaller Hankel row count is floor(T/3), bounded below by 2. The donor deletion removes Utah, the largest full-precision frozen outcome-SCM weight from California's 1970–1988 fit. Every variant retunes within its own design. [Selection basis](runs/prop99_final/prespecified_donor_deletion.csv)

## Numerical outputs

All paths below are relative to [the formal run directory](runs/prop99_final).

| Files | Contents |
|---|---|
| `policy_annual_estimates.csv`, `policy_effect_summary.csv` | Observed sales, annual counterfactuals and gaps, pre-policy training RMSPE, post-policy average and 2000 gap for the three estimators and three frozen comparators. |
| `policy_validation_predictions.csv`, `policy_validation_case_metrics.csv`, `policy_validation_metrics.csv` | Common-case nested California and pseudo-state outer results. Signed error is observed minus predicted. The aggregate file gives macro, median and pooled RMSE, MAE, bias and counts. |
| `policy_evaluation_coverage.csv`, `case_status.csv` | Planned, successful and commonly eligible cases and cells, with exclusions and checkpoints. |
| `pseudo_state_paired_rmse.csv`, `pseudo_paired_summary.csv`, `pseudo_year_metrics.csv`, `policy_validation_horizon.csv` | Paired state RMSE differences, winner counts, annual errors and three four-year horizon groups. Horizon diagnostics also compare predictions and observations with the target training mean. |
| `adaptive_paired_cell_errors.csv`, `adaptive_gain_by_state.csv`, `adaptive_gain_by_year.csv` | Fixed minus adaptive squared error. Positive values favor adaptive transfer. |
| `two_stage_policy_case_metrics.csv`, `two_stage_policy_summary.csv` | First-stage and corrected outer predictive error on the same untreated test cells. |
| `treated_observed_holdout_predictions.csv`, `treated_observed_holdout_metrics.csv`, `treated_two_stage*.csv`, `treated_evaluation_coverage.csv` | Treated-cell predictions, block and pooled metrics, stage diagnostics and coverage. |
| `policy_robustness_annual.csv`, `policy_robustness_summary.csv` | All retuned variants, the main fit and every estimator. |
| `cv_grid.csv`, `cv_cell_predictions.csv`, `cv_pooled_candidates.csv`, `selected_configurations.csv` | For every case, 100 candidate configurations on each of two inner folds. Candidate IDs identify exact Stage 1 and Stage 2 ratios. Rows identify eligibility for each estimator. `mse` here measures inner selection error. |
| `source_weights.csv`, `selected_weights_by_fold.csv`, `fit_diagnostics.csv`, `tolerance_sensitivity.csv` | Counts, actual shares, fitted penalties, rank, residuals, stopping tolerances, iterations, objectives, numerical retries and strict-refit differences. |
| `acceptance_checks.csv`, `independent_hankel.json`, `delivery_verification.json`, `fresh_reproduction.csv` | Numerical and sealed-label checks, the independent CVXPY objective, independently recalculated reporting metrics and a clean rerun comparison. |
| `output_hashes.csv`, `execution.log`, `run_manifest.json`, `sessionInfo.txt` | File-level SHA-256 digests, time-stamped execution, provenance and software versions. |

The `checkpoints` directory holds every fitted stage, including inner candidates. For example, the following expressions retrieve a selected pooled trajectory and its target correction in standardized coordinates:

~~~r
case <- readRDS("runs/prop99_final/checkpoints/CA_main.rds")$result
id <- case$selected$id[case$selected$method == "CV_TL"]
fit <- case$solutions$outer_strict
B <- fit$solutions[[id]]$B
D <- fit$solutions[[id]]$D
raw_sales <- fit$center + fit$scale * (B + D)
H_B <- matrix(B[fit$geometry$index + 1L], fit$geometry$nr, fit$geometry$nc)
~~~

For identity-lift cases, reshape each coefficient vector column-major to 39 rows by 31 years. The geometry object supplies the ordered state names and years. Raw-scale Stage 1 and correction columns are already available in the prediction CSVs. Numerical rank and objective refer to each individual penalized stage. In the fit diagnostics, `eta` identifies the candidate share chosen for Stage 1. The columns `stage_eta`, `n_main` and `n_aux_used` describe the stage actually executed.

## Include the report

Copy the contents of `runs/prop99_final/report` to a subdirectory such as `nnm` beside the main report. The original project's preamble already loads the necessary packages. Include the following where the extension should appear:

~~~tex
\newcommand{\NNMpath}{nnm}
\input{nnm/extension.tex}
~~~

The individual English fragments are `methods.tex`, `results.tex`, `limitations.tex` and `diagnostics.tex`. Include the diagnostics fragment to resolve the supplementary table references. Labels use the `nnm-` prefix after `tab:` or `fig:`. Each illustration is supplied as vector PDF and 300-dpi PNG. The [numeric substitutions](runs/prop99_final/report/report_values.csv) identify the source CSV for every empirical number inserted into the narrative. To rebuild the stand-alone supplement, run pdfLaTeX twice on `standalone.tex` from the report directory.

## Verify the delivery

From the extracted archive, the following command checks the frozen inputs, candidate selection, cell-level scores, report references and all sealed output bytes.

~~~bash
python3 scripts/verify_delivery.py --out runs/prop99_final --source-root frozen_inputs --check-bytes
~~~

To compare another run directly with the delivered stage solutions:

~~~bash
Rscript --vanilla scripts/compare_runs.R runs/prop99_final runs/my_reproduction comparison.csv
~~~
