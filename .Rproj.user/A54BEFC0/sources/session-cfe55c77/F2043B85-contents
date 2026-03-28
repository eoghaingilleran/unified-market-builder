# =============================================================================
# generate_dummy_data.R
# Creates reproducible dummy fixtures and model probabilities
# In production: these CSVs would be replaced by API calls to internal
# pricing models and fixture feed systems
# =============================================================================

library(tidyverse)
library(lubridate)

set.seed(42)  # guarantees identical output every run — important for demo

# =============================================================================
# SECTION 1 — FIXTURES
# =============================================================================

# Define fixture pool — realistic but entirely fictional for demo purposes
fixture_pool <- tribble(
  ~home_team,           ~away_team,          ~league,
  "Arsenal",            "Chelsea",           "Premier League",
  "Man City",           "Liverpool",         "Premier League",
  "Aston Villa",        "Tottenham",         "Premier League",
  "Newcastle",          "Man United",        "Premier League",
  "Real Madrid",        "Barcelona",         "La Liga",
  "Atletico Madrid",    "Sevilla",           "La Liga",
  "Bayern Munich",      "Borussia Dortmund", "Bundesliga",
  "RB Leipzig",         "Bayer Leverkusen",  "Bundesliga",
  "PSG",                "Marseille",         "Ligue 1",
  "Lyon",               "Monaco",            "Ligue 1",
  "Inter Milan",        "AC Milan",          "Serie A",
  "Juventus",           "Napoli",            "Serie A"
)

# Assign fixture IDs, kick-off times, and brands
# Three brands mirrors the Flutter multi-tool pain point exactly
brands <- c("Betfair", "Paddy Power", "Sky Bet")

fixtures <- fixture_pool %>%
  mutate(
    fixture_id   = paste0("F", str_pad(row_number(), 3, pad = "0")),
    kick_off_utc = as.POSIXct("2025-03-15 12:00:00", tz = "UTC") +
      hours(c(0,0,0,0, 3,3, 6,6, 9,9, 12,12)) +
      minutes(sample(c(0,15,30,45), 12, replace = TRUE))
  ) %>%
  # Expand so every fixture appears for all three brands
  crossing(brand = brands) %>%
  select(fixture_id, brand, home_team, away_team, league, kick_off_utc) %>%
  arrange(fixture_id, brand)

# =============================================================================
# SECTION 2 — MODEL PROBABILITIES
# =============================================================================
# These simulate what an internal pricing model would output
# Probabilities are generated to be realistic but intentionally include a few
# edge cases that will trigger QA flags — this makes the demo more interesting

generate_probs <- function(fixture_id, home_team, away_team, league) {
  
  # League-level home advantage prior (subtle but realistic)
  home_bias <- case_when(
    league == "Premier League" ~ 0.02,
    league == "La Liga"        ~ 0.03,
    league == "Bundesliga"     ~ 0.01,
    TRUE                       ~ 0.02
  )
  
  # Raw 1X2 — Dirichlet-like via normalised gamma draws
  raw <- c(
    home = rgamma(1, shape = 3 + home_bias * 10),
    draw = rgamma(1, shape = 2),
    away = rgamma(1, shape = 2.5)
  )
  p1x2 <- raw / sum(raw)
  
  # Over/Under 2.5 — correlated loosely with match competitiveness
  competitiveness <- 1 - abs(p1x2["home"] - p1x2["away"])
  p_over25 <- pmin(pmax(rnorm(1, mean = 0.45 + competitiveness * 0.15, sd = 0.06), 0.25), 0.80)
  
  # BTTS — loosely correlated with over 2.5
  p_btts_yes <- pmin(pmax(rnorm(1, mean = p_over25 * 0.85, sd = 0.05), 0.20), 0.80)
  
  tibble(
    fixture_id  = fixture_id,
    p_home      = round(p1x2["home"], 4),
    p_draw      = round(p1x2["draw"], 4),
    p_away      = round(p1x2["away"], 4),
    p_over25    = round(p_over25, 4),
    p_under25   = round(1 - p_over25, 4),
    p_btts_yes  = round(p_btts_yes, 4),
    p_btts_no   = round(1 - p_btts_yes, 4),
    model_source = "DummyModel_v1"
  )
}

# Generate one probability row per fixture (shared across brands — 
# in production each brand might apply its own model adjustments)
probabilities <- map_dfr(1:nrow(fixture_pool), function(i) {
  generate_probs(
    fixture_id = paste0("F", str_pad(i, 3, pad = "0")),
    home_team  = fixture_pool$home_team[i],
    away_team  = fixture_pool$away_team[i],
    league     = fixture_pool$league[i]
  )
})

# =============================================================================
# SECTION 3 — INJECT DELIBERATE EDGE CASES FOR QA DEMO
# =============================================================================
# This is important — without these, the QA gate will show all green
# which makes for a boring demo. Tell the interviewer exactly what you've done.

# Edge case 1: extreme home probability (will trigger WARN)
probabilities[probabilities$fixture_id == "F005", "p_home"] <- 0.91
probabilities[probabilities$fixture_id == "F005", "p_draw"] <- 0.05
probabilities[probabilities$fixture_id == "F005", "p_away"] <- 0.04

# Edge case 2: BTTS/OU inconsistency — high BTTS Yes but also high Under 2.5
probabilities[probabilities$fixture_id == "F009", "p_btts_yes"] <- 0.72
probabilities[probabilities$fixture_id == "F009", "p_btts_no"]  <- 0.28
probabilities[probabilities$fixture_id == "F009", "p_over25"]   <- 0.31
probabilities[probabilities$fixture_id == "F009", "p_under25"]  <- 0.69

# Edge case 3: probabilities don't sum to exactly 1 (data feed rounding issue)
probabilities[probabilities$fixture_id == "F011", "p_home"] <- 0.4101
probabilities[probabilities$fixture_id == "F011", "p_draw"] <- 0.2601
probabilities[probabilities$fixture_id == "F011", "p_away"] <- 0.2101

# =============================================================================
# SECTION 4 — WRITE TO CSV
# =============================================================================

write_csv(fixtures,     "data/raw/fixtures.csv")
write_csv(probabilities, "data/raw/probabilities.csv")

# =============================================================================
# SECTION 5 — QUICK SANITY CHECK
# =============================================================================

cat("\n--- FIXTURES ---\n")
cat("Rows:", nrow(fixtures), "(", n_distinct(fixtures$fixture_id), 
    "fixtures ×", n_distinct(fixtures$brand), "brands)\n")
print(count(fixtures, league))

cat("\n--- PROBABILITIES ---\n")
cat("Rows:", nrow(probabilities), "\n")
cat("1X2 sum check (should be ~1.0 for most rows):\n")
probabilities %>%
  mutate(sum_1x2 = p_home + p_draw + p_away) %>%
  summarise(min = min(sum_1x2), max = max(sum_1x2), mean = mean(sum_1x2)) %>%
  print()

cat("\n--- EDGE CASES INJECTED ---\n")
probabilities %>%
  filter(fixture_id %in% c("F005", "F009", "F011")) %>%
  select(fixture_id, p_home, p_draw, p_away, p_over25, p_btts_yes) %>%
  print()

cat("\nData written to data/raw/\n")

