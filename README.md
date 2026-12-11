# California Proposition 99 · STAT 5200

**Tianyi Wang** · California tobacco-control study · Annual cigarette sales in packs per person

How much did cigarette sales in California change after Proposition 99 took effect in 1989? This repository contains two analyses of the same 39-state panel from 1970 through 2000. The original study fits synthetic controls and difference-in-differences. The extension estimates California’s untreated sales trajectory with nuclear-norm matrix completion and tests how much prediction improves when the fit borrows observations from other states.

[English supplement (PDF)](research/nnm-extension/runs/prop99_final/report/standalone.pdf) · [中文完整实验说明](docs/nnm-guide.zh-CN.md) · [Results index](results/README.md)

## Find the code, data and results

| | Original SCM and DiD study | Matrix completion and transfer learning |
|---|---|---|
| Methods and instructions | [Reproduction guide](docs/SCM_DID_REPRODUCTION.md) · [Code-to-result map](docs/CODE_MAP.md) | [Experiment guide](research/nnm-extension/README.md) · [Configuration](research/nnm-extension/config/experiment.yml) |
| Executable code | [Run the baseline](scripts/reproduce.R) · [R models and experiments](research/original/R/) | [Run the extension](research/nnm-extension/run_nnm_extensions.R) · [R models and experiments](research/nnm-extension/R/) · [C++ solver](research/nnm-extension/src/solver.cpp) |
| Data and provenance | [Data dictionary](data/README.md) · [Raw and processed data](research/original/data/) | [Frozen inputs and matched baseline tables](research/nnm-extension/frozen_inputs/) · [Input hashes](research/nnm-extension/runs/prop99_final/input_hashes.csv) |
| Results | [Frozen baseline run](research/original/results/run_2f629de521a827b8/) | [Frozen extension run](research/nnm-extension/runs/prop99_final/) · [Figures and LaTeX report](research/nnm-extension/runs/prop99_final/report/) |
| Validation | [Baseline validation report](docs/VALIDATION.md) | [Acceptance checks](research/nnm-extension/runs/prop99_final/acceptance_checks.csv) · [Case-by-case reproduction](research/nnm-extension/runs/prop99_final/fresh_reproduction.csv) |

## California estimates and held-out predictions

California sold an average of **60.35 packs per person per year** in 1989–2000. Both transfer estimators estimated **87.55** in the absence of the policy, a gap of **−27.20**. Cross-validation selected the sample-size weight, giving the two transfer fits identical annual estimates. The outcome-only synthetic control estimated a gap of **−19.51** and DiD estimated **−27.35**. The 2000 gap was **−44.00** under transfer learning and **−36.18** under DiD. [Annual estimates](research/nnm-extension/runs/prop99_final/policy_annual_estimates.csv) · [Effect summary](research/nnm-extension/runs/prop99_final/policy_effect_summary.csv)

![California observed and estimated untreated cigarette sales, with the 1989 intervention marked](research/nnm-extension/runs/prop99_final/report/figures/paths.png)

The untreated California trajectory after 1988 is unobserved. Across 38 pseudo-treated states with observable outcomes, pooled prediction RMSE was **12.34** for outcome-only synthetic control, **12.96** for CV-weighted transfer, **13.99** for sample-size transfer, **18.30** for DiD and **37.75** for target-only matrix completion. Each method was scored on the same 456 state-years. [Holdout metrics](research/nnm-extension/runs/prop99_final/policy_validation_metrics.csv) · [Paired state comparisons](research/nnm-extension/runs/prop99_final/pseudo_state_paired_rmse.csv)

A second experiment reconstructs observed *treated* California sales by masking four post-policy years at a time. Other observed treated years may enter training. All twelve held-out cells have observed labels. [Treated-outcome reconstruction](research/nnm-extension/runs/prop99_final/treated_observed_holdout_metrics.csv)

## Reproduce from the repository root

To verify the published NNM run using Python 3 and its standard library, run the following after cloning. The verifier checks input hashes, reselects configurations from the saved CV grid, recalculates metrics and checks the frozen output hashes.

```bash
python3 research/nnm-extension/scripts/verify_delivery.py \
  --source-root research/nnm-extension/frozen_inputs \
  --out research/nnm-extension/runs/prop99_final --check-bytes
```

To refit all 47 NNM cases into a fresh output directory, use R 4.5.2, a C++ compiler and the R packages recorded in the experiment guide. Python with CVXPY and Clarabel runs the independent optimizer check. pdfLaTeX builds the English supplement. The published run records the exact versions. [Experiment setup](research/nnm-extension/README.md#reproduce) · [R session](research/nnm-extension/runs/prop99_final/sessionInfo.txt) · [Run manifest](research/nnm-extension/runs/prop99_final/run_manifest.json)

```bash
Rscript --vanilla research/nnm-extension/run_nnm_extensions.R \
  --source-root research/nnm-extension/frozen_inputs --out results/runs/nnm
Rscript --vanilla research/nnm-extension/scripts/compare_runs.R \
  research/nnm-extension/runs/prop99_final results/runs/nnm results/runs/nnm-comparison.csv
```

For the SCM/DiD analysis, create the locked Linux environment and run its smoke test. The baseline guide also covers the three main fits, the full experiment registry and figure regeneration. [Baseline commands and timings](docs/SCM_DID_REPRODUCTION.md)

```bash
micromamba create -y -p "$PWD/.repro-env" -f environment-linux-64.lock
micromamba run -p "$PWD/.repro-env" Rscript --vanilla scripts/reproduce.R smoke
```

## Download the frozen experiment

The 2026-12-10 ZIP contains the same 193 files shown under `research/nnm-extension/`, including inputs, all 47 fitted checkpoints, stage diagnostics, execution logs and the English report. It can be used on its own. To check the download on Linux, run `sha256sum -c STAT5200_NNM_extension.zip.sha256` in the directory containing both files. [ZIP archive](archives/nnm-2026-12-10/STAT5200_NNM_extension.zip) · [SHA-256 checksum](archives/nnm-2026-12-10/STAT5200_NNM_extension.zip.sha256) · [Data and software attribution](docs/THIRD_PARTY.md)

To check the archive against the unpacked experiment and verify the original SCM/DiD file manifest in one pass, run `python3 tests/verify_archives.py`.
