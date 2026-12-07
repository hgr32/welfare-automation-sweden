# Welfare Automation in Sweden

An R workflow for studying automated decision-making and social assistance in Swedish municipalities, 2012–2024.

## Workflow

1. `01_data_preparation.R` — Clean and merge population, social assistance, unemployment and provisional ADM adoption-year data to construct a municipality-year panel.
2. `02_did_analysis.R` — Estimate difference-in-differences models, event studies and robustness checks.

```bash
Rscript 01_data_preparation.R data/raw data/derived
Rscript 02_did_analysis.R data/derived/panel_clean.csv analysis_outputs
```
