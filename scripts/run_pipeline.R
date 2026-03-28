# =============================================================================
# run_pipeline.R
# Master script — sources all functions and runs the pipeline end-to-end
# =============================================================================

library(tidyverse)
library(lubridate)
library(scales)
library(glue)

# --- Source all core functions -----------------------------------------------
source("R/prob_to_odds.R")
source("R/apply_margin.R")
source("R/generate_markets.R")
source("R/quality_gate_checks.R")
source("R/exposure_metrics.R")
source("R/export_csv.R")

# --- Configuration -----------------------------------------------------------
# In production these would come from a config file or environment variables
config <- list(
  margins = c(
    "Betfair"    = 0.05,
    "Paddy Power" = 0.06,
    "Sky Bet"    = 0.07
  ),
  odds_min        = 1.01,
  odds_max        = 50.0,
  simulate_stakes = TRUE,
  output_dir      = "output/"
)

# --- Load inputs (created in Hour 1.5) ---------------------------------------
fixtures     <- read_csv("data/raw/fixtures.csv",     show_col_types = FALSE)
probabilities <- read_csv("data/raw/probabilities.csv", show_col_types = FALSE)

# --- Run pipeline ------------------------------------------------------------
message("Step 1: Generating markets...")
markets_raw <- generate_markets(fixtures, probabilities, config$margins)

message("Step 2: Running quality gate checks...")
markets_qa  <- quality_gate_checks(markets_raw, config$odds_min, config$odds_max)

message("Step 3: Computing exposure metrics...")
markets_final <- exposure_metrics(markets_qa, simulate = config$simulate_stakes)

message("Step 4: Exporting CSV...")
export_csv(markets_final, config$output_dir)

message("Pipeline complete. Rows generated: ", nrow(markets_final))
message("QA summary:")
print(count(markets_final, qa_flag))