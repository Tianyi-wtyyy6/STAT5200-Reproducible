# Verification from a clean GitHub checkout

On December 10, 2026 (New York time), the published `main` branch was cloned over HTTPS into a new directory. The extension was fitted from its bundled inputs with four workers and an empty output directory. R 4.5.2 compiled the C++ solver, CVXPY and Clarabel checked the independent Hankel example, and pdfLaTeX built the report. The frozen and fresh runs both identified themselves as `nnm_7668de116533bb9c`. [Tested Git commit](https://github.com/Tianyi-wtyyy6/STAT5200-Reproducible/commit/0592ae39df3d64a28b95202afbc7978be81a35d3) · [Fresh run manifest](run-manifest.json) · [Console log](refit.log)

| Check | Result | Record |
|---|---|---|
| Package contents | All 193 unpacked files matched the frozen ZIP. All 1,831 original manifest entries passed SHA-256 verification, and all 26 extension inputs matched their original SCM/DiD files. | [Archive checks](archive-checks.log) |
| Fitting and validation | All 47 cases and all 120 acceptance checks passed. The folds contained 9,400 candidate evaluations and all 83 eligible baseline specifications matched. Four solver fits converged on the configured retry. | [Fresh manifest](run-manifest.json) · [Independent verifier](verification.json) |
| Case-by-case agreement | All selected configurations, observation masks and fitted stage solutions matched. Maximum absolute differences in predictions, Stage 1, residual corrections and CV mean squared errors were all zero. | [47 case comparisons](case-comparison.csv) |
| Tables, figures and report | All 65 comparisons passed. These comprised 57 byte-for-byte checks, one case-status comparison omitting timestamps and elapsed time, three PNG pixel comparisons, and four PDF page-render and extracted-text comparisons. | [65 artifact comparisons](artifact-comparison.csv) |
| Existing baseline entry point | All nine SCM/DiD smoke checks passed in the host R installation. The earlier full baseline validation used the locked Linux environment. | [Smoke results](baseline-smoke-checks.csv) · [Smoke environment](baseline-smoke.json) · [Full baseline record](../../VALIDATION.md) |

The independent table verifier also checked the published run with `--check-bytes`, covering all 129 entries in its output hash manifest. Its scientific check results were identical on the frozen and freshly computed outputs. The case comparison covers the California policy fit, two California pre-policy holdouts, 38 pseudo-state experiments, three treated-outcome reconstruction blocks and three sensitivity fits. [Frozen output hashes](../../../research/nnm-extension/runs/prop99_final/output_hashes.csv)

## Repeat the checks

Run these commands from the repository root with the NNM dependencies available. Use a fresh output directory for a cold refit. The final command compares tables, three plots and the six-page English supplement. It uses PyMuPDF 1.24.5 and Pillow 10.3.0 in the recorded verification environment.

```bash
python3 tests/verify_archives.py
python3 research/nnm-extension/scripts/verify_delivery.py \
  --source-root research/nnm-extension/frozen_inputs \
  --out research/nnm-extension/runs/prop99_final --check-bytes

Rscript --vanilla research/nnm-extension/run_nnm_extensions.R \
  --source-root research/nnm-extension/frozen_inputs --out results/runs/nnm
Rscript --vanilla research/nnm-extension/scripts/compare_runs.R \
  research/nnm-extension/runs/prop99_final results/runs/nnm results/runs/nnm-comparison.csv
python3 research/nnm-extension/scripts/verify_delivery.py \
  --source-root research/nnm-extension/frozen_inputs --out results/runs/nnm
python3 tests/compare_nnm_artifacts.py results/runs/nnm > results/runs/nnm-artifacts.csv
```
