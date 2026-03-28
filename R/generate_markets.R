library(tidyverse)

generate_markets <- function(fixtures_df, probs_df, margins) {
  
  required_fix  <- c("fixture_id","brand","home_team","away_team","league","kick_off_utc")
  required_prob <- c("fixture_id","p_home","p_draw","p_away",
                     "p_over25","p_under25","p_btts_yes","p_btts_no")
  
  missing_fix  <- setdiff(required_fix,  names(fixtures_df))
  missing_prob <- setdiff(required_prob, names(probs_df))
  
  if (length(missing_fix)  > 0) stop(paste("fixtures_df missing columns:", paste(missing_fix,  collapse = ", ")))
  if (length(missing_prob) > 0) stop(paste("probs_df missing columns:",   paste(missing_prob, collapse = ", ")))
  
  df <- left_join(fixtures_df, probs_df, by = "fixture_id")
  
  build_market <- function(row, market_type, selections, probs) {
    margin <- if (row$brand %in% names(margins)) margins[row$brand] else 0.05
    final_odds <- apply_margin(probs, margin = margin)
    fair_odds  <- prob_to_odds(probs)
    tibble(
      brand          = row$brand,
      fixture_id     = row$fixture_id,
      fixture_label  = paste(row$home_team, "vs", row$away_team),
      league         = row$league,
      kick_off_utc   = row$kick_off_utc,
      market_type    = market_type,
      selection      = selections,
      true_prob      = round(probs, 4),
      fair_odds      = fair_odds,
      margin_applied = margin,
      final_odds     = final_odds,
      generated_at   = Sys.time()
    )
  }
  map_dfr(1:nrow(df), function(i) {
    r <- df[i, ]
    tryCatch({
      bind_rows(
        build_market(r, "1X2",  c("Home","Draw","Away"),
                     c(r$p_home, r$p_draw, r$p_away)),
        build_market(r, "OU25", c("Over 2.5","Under 2.5"),
                     c(r$p_over25, r$p_under25)),
        build_market(r, "BTTS", c("Yes","No"),
                     c(r$p_btts_yes, r$p_btts_no))
      )
    }, warning = function(w) {
      message(sprintf("Warning on fixture %s (%s): %s", r$fixture_id, r$brand, w$message))
      suppressWarnings(
        bind_rows(
          build_market(r, "1X2",  c("Home","Draw","Away"),
                       c(r$p_home, r$p_draw, r$p_away)),
          build_market(r, "OU25", c("Over 2.5","Under 2.5"),
                       c(r$p_over25, r$p_under25)),
          build_market(r, "BTTS", c("Yes","No"),
                       c(r$p_btts_yes, r$p_btts_no))
        )
      )
    })
  })
}

