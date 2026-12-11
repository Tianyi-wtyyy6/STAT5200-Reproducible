# Results index

## California Proposition 99 matrix completion extension

The report, tables and diagnostics below come from run `nnm_7668de116533bb9c`. Policy gaps use observed minus estimated untreated sales, measured in packs per person per year. Prediction errors are evaluated on observed held-out cells. [English report](../research/nnm-extension/runs/prop99_final/report/standalone.pdf) · [中文实验说明](../docs/nnm-guide.zh-CN.md) · [All run files](../research/nnm-extension/runs/prop99_final/)

| Question | Files |
|---|---|
| How large was the estimated California policy effect? | [Annual observed and counterfactual sales](../research/nnm-extension/runs/prop99_final/policy_annual_estimates.csv) · [Average and 2000 gaps by method](../research/nnm-extension/runs/prop99_final/policy_effect_summary.csv) · [Annual gap figure](../research/nnm-extension/runs/prop99_final/report/figures/gaps.pdf) |
| How well did the methods predict untreated outcomes? | [California and pseudo-state predictions](../research/nnm-extension/runs/prop99_final/policy_validation_predictions.csv) · [Metrics](../research/nnm-extension/runs/prop99_final/policy_validation_metrics.csv) · [Coverage](../research/nnm-extension/runs/prop99_final/policy_evaluation_coverage.csv) · [Errors by horizon](../research/nnm-extension/runs/prop99_final/policy_validation_horizon.csv) |
| Which states benefited from changing the transfer weight? | [Within-state method pairs](../research/nnm-extension/runs/prop99_final/pseudo_state_paired_rmse.csv) · [Win, loss and tie counts](../research/nnm-extension/runs/prop99_final/pseudo_paired_summary.csv) · [Paired error figure](../research/nnm-extension/runs/prop99_final/report/figures/paired.pdf) |
| How did the second stage and the three sensitivity checks affect results? | [Stage comparison](../research/nnm-extension/runs/prop99_final/two_stage_policy_summary.csv) · [Sensitivity estimates](../research/nnm-extension/runs/prop99_final/policy_robustness_summary.csv) · [Prespecified donor deletion](../research/nnm-extension/runs/prop99_final/prespecified_donor_deletion.csv) |
| How well could the methods reconstruct observed treated sales? | [Twelve held-out cells by method](../research/nnm-extension/runs/prop99_final/treated_observed_holdout_predictions.csv) · [Block and pooled errors](../research/nnm-extension/runs/prop99_final/treated_observed_holdout_metrics.csv) · [Stage comparison](../research/nnm-extension/runs/prop99_final/treated_two_stage_summary.csv) |
| How were folds and hyperparameters selected? | [Observation masks](../research/nnm-extension/runs/prop99_final/fold_masks.csv) · [CV grid](../research/nnm-extension/runs/prop99_final/cv_grid.csv) · [Selected configurations](../research/nnm-extension/runs/prop99_final/selected_configurations.csv) · [Weights by fold](../research/nnm-extension/runs/prop99_final/selected_weights_by_fold.csv) |
| Where are the fitted objects and solver records? | [All 47 checkpoints](../research/nnm-extension/runs/prop99_final/checkpoints/) · [Solver diagnostics](../research/nnm-extension/runs/prop99_final/fit_diagnostics.csv) · [Baseline matching audit](../research/nnm-extension/runs/prop99_final/baseline_match_audit.csv) · [Execution log](../research/nnm-extension/runs/prop99_final/execution.log) |
| How can I trace a reported number or include the supplement? | [Source tables for reported values](../research/nnm-extension/runs/prop99_final/report/report_values.csv) · [LaTeX inclusion entry](../research/nnm-extension/runs/prop99_final/report/extension.tex) · [Figures](../research/nnm-extension/runs/prop99_final/report/figures/) · [Run manifest](../research/nnm-extension/runs/prop99_final/run_manifest.json) |

## Original SCM and DiD results

[Original run directory](../research/original/results/run_2f629de521a827b8/) · [Main comparison table](../research/original/results/run_2f629de521a827b8/T3_methods.csv) · [Validation table](../research/original/results/run_2f629de521a827b8/T4_validation.csv) · [Baseline reproduction instructions](../docs/SCM_DID_REPRODUCTION.md)

`research/original/results/run_2f629de521a827b8/` is the immutable uploaded
reference. Its logs and validation claims describe earlier executions, not a new
reproduction. `research/original/models/` contains those original fits/predictions.

All new computations go to `results/runs/` (ignored by Git), or an explicit NEW
`--output` directory. Existing output directories are rejected. Keep the printed
path; the wrapper's `validation.json` records mode, source commit, package versions,
platform, elapsed time, status and errors. `metadata/current_run.txt` inside that
workspace identifies the newly computed result directory. Run IDs are hashes of
code/config/data/model-package versions, not chronological run numbers.

- `smoke_checks.csv`: 9 checks on synthetic data and the empirical input hash.
- `results/<run_id>/run_status.csv`: every registered case and its outcome.
- `effect_summary.csv`, `annual_estimates.csv`: effects and yearly predictions.
- `donor_weights.csv`, `predictor_weights.csv`, `did_offsets.csv`: fitted components.
- `optimization_diagnostics.csv`: solver status, warnings, retries and cache use.
- `validation_*.csv`, `paired_method_comparisons.csv`: held-out prediction results.
- `placebo_*.csv`, `robustness_summary.csv`: placebo and sensitivity results.
- `acceptance_checks.csv`, `batch_acceptance_checks.csv`: scientific invariants.
- `T1_*.csv` through `T4_*.csv` and `S_*.csv`: 28 display tables.
- `figures/<run_id>/{main,supplement}/`: 59 PDF/PNG figure pairs plus build hashes.
- `figure_table_index.csv`: exact output paths and input-result mapping.
- `reproduction_comparison.csv`: original verifier's scientific comparisons at
  absolute tolerance 1e-6; failures are reported, never converted to passes.

The full computation starts with no copied model or result caches. Identical fits
may be reused within that new execution (e.g. shared main/placebo cases); the
acceptance tests explicitly refit with caches disabled. The `figures` mode instead
copies frozen results/fits to an isolated workspace and redraws them. It does not
validate fresh estimation. PDF byte identity is not expected across renderers.
