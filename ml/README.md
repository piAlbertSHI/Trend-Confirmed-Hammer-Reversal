# Machine-Learning TCHR Overlay

This directory contains the runtime feature, event, preprocessing, and transfer modules behind the frozen XGBoost quality filter used by TCHR, along with the frozen model bundle and verified audit outputs.

## Pipeline

The workflow builds close-time features from the fixed Hang Seng Index OHLCV window (`2001-03-01` to `2025-05-30`), constructs five-session economic targets, and evaluates the frozen correlation-pruned XGBoost utility models across seven out-of-time test folds. Thresholds are calibrated from prior TCHR entries and frozen before each test window.

Feature construction covers candle geometry, trend distance, volatility, momentum, volume, drawdown, and the TCHR setup state (`features.R`, `splits.R`, `preprocess.R`, `metrics.R`, `event_models.R`, `event_regression.R`, `candidate_events.R`, `candidate_regression.R`, `candidate_policy.R`, and `daily_transfer.R`).

## Integrated result

The transfer audit covers 36 TCHR entry events. Mean realized trade-net uplift is **+417.94 bp**, the fold-bootstrap lower bound is **+143.74 bp**, and six of seven folds are positive. The overlay raises covered-interval compound return from 9.34% to 34.82% while reducing maximum drawdown from −43.25% to −29.57%.

The frozen overlay is applied to 500 paths from each of four Bootstrap processes. Equal-exposure active return remains positive across all four processes. Complete integration and closure tables are documented in [the TCHR ML overlay](../strategy/ml-overlay.md).

## Reproduce

~~~sh
Rscript --vanilla strategy/run-ml-overlay.R
Rscript --vanilla strategy/audit-ml-overlay.R
Rscript --vanilla strategy/run-ml-bootstrap.R --paths=500
Rscript --vanilla strategy/audit-ml-bootstrap.R
Rscript --vanilla strategy/make-overlay-report.R
~~~

The frozen bundle and audit tables live under `ml/results/` (`frozen_overlay_bundle.rds`, `overlay_stability_audit.csv`, `overlay_stability_checks.csv`, `unified_closure_checks.csv`, `unified_closure_summary.csv`, `unified_bootstrap_tail_tests.csv`), and portfolio/Bootstrap outputs are written under `strategy/fixed/results/`.
