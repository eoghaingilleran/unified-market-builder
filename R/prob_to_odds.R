prob_to_odds <- function(p) {
  if (!is.numeric(p)) stop("prob_to_odds: p must be numeric")
  if (any(is.na(p)))  stop("prob_to_odds: p contains NA values")
  if (any(p <= 0 | p >= 1)) stop("prob_to_odds: all probabilities must be between 0 and 1 (exclusive)")
  
  odds <- 1 / p
  round(odds, 4)
}