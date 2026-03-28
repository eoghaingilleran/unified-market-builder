apply_margin <- function(prob_vector, margin = 0.05) {
  if (!is.numeric(prob_vector)) stop("apply_margin: prob_vector must be numeric")
  if (any(is.na(prob_vector)))  stop("apply_margin: prob_vector contains NA values")
  if (any(prob_vector <= 0))    stop("apply_margin: probabilities must be positive")
  if (margin < 0 | margin > 0.5) stop("apply_margin: margin must be between 0 and 0.5")
  
  raw_sum <- sum(prob_vector)
  if (abs(raw_sum - 1) > 0.05) {
    warning(sprintf(
      "apply_margin: input probabilities sum to %.4f (expected ~1.0). Check model output.",
      raw_sum
    ))
  }
  normalised <- prob_vector / raw_sum
  scaled_probs <- normalised * (1 + margin)
  odds <- round(1 / scaled_probs, 2)
  odds
}
