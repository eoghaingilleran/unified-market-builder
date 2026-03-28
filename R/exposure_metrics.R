# =============================================================================
# exposure_metrics.R
# Simulates or accepts stake volumes and computes liability per selection
#
# Liability = stake * (final_odds - 1)
# i.e. how much the book owes if this selection wins
#
# RAG thresholds are percentile-based so they are always meaningful
# regardless of stake scale:
#   RED   = top 20% of liabilities
#   AMBER = next 30% (50th to 80th percentile)
#   GREEN = bottom 50%
#
# In production: stakes would come from a real-time bet ingestion feed.
# Simulated stakes here are seeded for reproducibility.
# =============================================================================

library(tidyverse)

exposure_metrics <- function(markets_df, stakes_df = NULL, simulate = TRUE, seed = 42) {
  
  # --- Step 1: attach stakes -------------------------------------------------
  if (simulate) {
    set.seed(seed)
    markets_df <- markets_df %>%
      mutate(
        # Simulate realistic stake variation:
        # High-profile leagues get higher volumes
        base_stake = case_when(
          league == "Premier League" ~ 5000,
          league == "La Liga"        ~ 4000,
          league == "Bundesliga"     ~ 3500,
          league == "Serie A"        ~ 3500,
          league == "Ligue 1"        ~ 3000,
          TRUE                       ~ 3000
        ),
        # Add random variation — multiply by a factor between 0.3 and 2.0
        simulated_stake = round(base_stake * runif(n(), 0.3, 2.0), -2)
      ) %>%
      select(-base_stake)
  } else {
    if (is.null(stakes_df)) stop("exposure_metrics: stakes_df required when simulate = FALSE")
    markets_df <- left_join(
      markets_df, stakes_df,
      by = c("fixture_id", "brand", "market_type", "selection")
    )
    if (!"simulated_stake" %in% names(markets_df)) {
      stop("exposure_metrics: stakes_df must contain a 'simulated_stake' column")
    }
  }
  # --- Step 2: compute liability ---------------------------------------------
  markets_df <- markets_df %>%
    mutate(
      liability = round(simulated_stake * (final_odds - 1), 2)
    )
  
  # --- Step 3: RAG classification --------------------------------------------
  q80 <- quantile(markets_df$liability, 0.80)
  q50 <- quantile(markets_df$liability, 0.50)
  
  markets_df <- markets_df %>%
    mutate(
      rag_status = case_when(
        liability >= q80 ~ "RED",
        liability >= q50 ~ "AMBER",
        TRUE             ~ "GREEN"
      ),
      # Store thresholds as attributes for use in dashboard labels
      rag_red_threshold   = round(q80, 0),
      rag_amber_threshold = round(q50, 0)
    )
  
  markets_df
}

