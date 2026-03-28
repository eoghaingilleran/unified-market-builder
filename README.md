# Unified Market Builder & Risk Dashboard

## Purpose
Prototype tool to automate pre-match football market generation across 
multiple brands, replacing manual odds entry with a pipeline.

Built for: Flutter Entertainment Trading Role — Interview Prototype  
Author: Eoghain Gilleran  
Date: 25/2/26
R Version:

## What this is NOT
This is not production-ready software. It uses dummy probabilities and 
simulated stakes. In production, the probability inputs would connect to 
internal pricing models and the export step would call brand trading APIs.

## How to run
1. Open `scripts/run_pipeline.R` and source it end-to-end.
2. To launch the Shiny app: `shiny::runApp("app/app.R")`
3. To render the Quarto report: `quarto::quarto_render("report/market_builder_report.qmd")`

## Key configurable parameters
| Parameter       | Location              | Default |
|-----------------|-----------------------|---------|
| Margin per brand| scripts/run_pipeline.R| 0.05    |
| Odds lower bound| R/quality_gate_checks.R| 1.01   |
| Odds upper bound| R/quality_gate_checks.R| 50.0   |
| Simulate stakes | R/exposure_metrics.R  | TRUE    |

## Folder structure
data/raw         — input CSVs (fixtures, probabilities)
data/processed   — intermediate joined data
R/               — all core functions (one file per function)
scripts/         — run_pipeline.R orchestrates the full flow
app/             — Shiny dashboard
report/          — Quarto report (.qmd + rendered .html)
output/          — timestamped export CSVs
tests/           — unit tests for core functions