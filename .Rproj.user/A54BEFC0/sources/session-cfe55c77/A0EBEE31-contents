# =============================================================================
# quality_gate_checks.R
# Validates generated markets and flags issues for trader review
#
# Rules:
#   1. Implied probability sum out of expected band
#   2. Odds outside sensible bounds
#   3. Extreme raw probability
#   4. BTTS / OU2.5 internal consistency
#
# FAIL = must be reviewed before publishing
# WARN = trader should be aware but can proceed
# OK   = passes all checks
# =============================================================================

library(tidyverse)

quality_gate_checks <- function(markets_df, odds_min = 1.01, odds_max = 50.0) {
  
  # --- Step 1: compute implied probability sum per market --------------------
  ip_sums <- markets_df %>%
    mutate(implied_prob = 1 / final_odds) %>%
    group_by(fixture_id, brand, market_type) %>%
    mutate(ip_sum = sum(implied_prob)) %>%
    ungroup()
  
  # --- Step 2: apply all rules -----------------------------------------------
  checked <- ip_sums %>%
    mutate(
      # Rule 1: overround out of band
      # Expected: between 1.00 and 1.15 for any market
      flag_ip_sum = case_when(
        ip_sum < 1.00        ~ "FAIL",   # under-round — giving money away
        ip_sum > 1.15        ~ "FAIL",   # excessive margin — likely error
        ip_sum > 1.10        ~ "WARN",   # high but not impossible
        TRUE                 ~ "OK"
      ),
      
      # Rule 2: individual odds out of sensible bounds
      flag_odds_bounds = case_when(
        final_odds < odds_min ~ "FAIL",
        final_odds > odds_max ~ "FAIL",
        final_odds < 1.10     ~ "WARN",   # very short — worth a second look
        final_odds > 20.0     ~ "WARN",   # very long — check model input
        TRUE                  ~ "OK"
      ),
      
      # Rule 3: extreme raw probability from model
      flag_extreme_prob = case_when(
        true_prob < 0.02 | true_prob > 0.98 ~ "FAIL",
        true_prob < 0.05 | true_prob > 0.92 ~ "WARN",
        TRUE                                ~ "OK"
      ),
      
      # Rule 4: BTTS Yes > 0.65 but Under 2.5 > 0.55 — inconsistent
      # If a lot of goals are expected (high BTTS), Under 2.5 shouldn't be favourite
      flag_btts_ou = case_when(
        market_type == "BTTS" & selection == "Yes" &
          true_prob > 0.65 ~ "CHECK_OU",  # marker — resolved below
        TRUE               ~ "OK"
      )
    )
  
  # --- Step 3: resolve BTTS/OU consistency across markets -------------------
  # Find fixtures where BTTS Yes is high
  btts_high <- checked %>%
    filter(market_type == "BTTS", selection == "Yes", true_prob > 0.65) %>%
    select(fixture_id, brand) %>%
    mutate(btts_concern = TRUE)
  
  # Find fixtures where Under 2.5 is favourite
  under_fav <- checked %>%
    filter(market_type == "OU25", selection == "Under 2.5", true_prob > 0.55) %>%
    select(fixture_id, brand) %>%
    mutate(under_concern = TRUE)
  
  # Flag any fixture × brand where BOTH conditions are true
  btts_ou_conflict <- inner_join(btts_high, under_fav, by = c("fixture_id","brand")) %>%
    mutate(btts_ou_conflict = TRUE) %>%
    select(fixture_id, brand, btts_ou_conflict)
  
  checked <- checked %>%
    left_join(btts_ou_conflict, by = c("fixture_id","brand")) %>%
    mutate(
      btts_ou_conflict = replace_na(btts_ou_conflict, FALSE),
      flag_btts_ou = case_when(
        btts_ou_conflict ~ "WARN",
        TRUE             ~ "OK"
      )
    )
  
  # --- Step 4: roll up to single qa_flag per row ----------------------------
  checked <- checked %>%
    mutate(
      qa_flag = case_when(
        flag_ip_sum == "FAIL" | flag_odds_bounds == "FAIL" |
          flag_extreme_prob == "FAIL"                      ~ "FAIL",
        flag_ip_sum == "WARN" | flag_odds_bounds == "WARN" |
          flag_extreme_prob == "WARN" | flag_btts_ou == "WARN" ~ "WARN",
        TRUE                                               ~ "OK"
      ),
      
      # Human-readable note summarising which rules fired
      qa_note = pmap_chr(
        list(flag_ip_sum, flag_odds_bounds, flag_extreme_prob,
             flag_btts_ou, ip_sum),
        function(fip, fob, fep, fbo, ips) {
          notes <- c()
          if (fip != "OK") notes <- c(notes, sprintf("IP sum=%.3f", ips))
          if (fob != "OK") notes <- c(notes, "Odds out of bounds")
          if (fep != "OK") notes <- c(notes, "Extreme probability")
          if (fbo != "OK") notes <- c(notes, "BTTS/OU inconsistency")
          if (length(notes) == 0) "OK" else paste(notes, collapse = " | ")
        }
      )
    ) %>%
    select(-btts_ou_conflict)
  
  checked
}
  
