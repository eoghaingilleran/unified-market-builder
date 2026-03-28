# =============================================================================
# export_csv.R
# Writes the final markets data to a timestamped CSV in output/
#
# Schema matches the agreed output format for downstream brand tools.
# In production: this step would be replaced by an API call to each
# brand's trading platform rather than a flat file export.
# =============================================================================

library(tidyverse)

export_csv <- function(markets_df, output_dir = "output/") {
  
  # --- Select and order final columns ----------------------------------------
  export_df <- markets_df %>%
    select(
      brand,
      fixture_id,
      fixture_label,
      league,
      kick_off_utc,
      market_type,
      selection,
      true_prob,
      fair_odds,
      margin_applied,
      final_odds,
      implied_prob,
      qa_flag,
      qa_note,
      simulated_stake,
      liability,
      rag_status,
      generated_at
    )
  
  # --- Write with timestamp in filename --------------------------------------
  timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
  filename  <- paste0(output_dir, "export_", timestamp, ".csv")
  
  write_csv(export_df, filename)
  
  message(sprintf("Exported %d rows to %s", nrow(export_df), filename))
  invisible(filename)
}

