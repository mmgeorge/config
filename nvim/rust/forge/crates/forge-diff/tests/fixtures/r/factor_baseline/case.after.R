fit_response <- function(trials) {
  treatments <- c(
    "placebo",
    "standard",
    "high"
  )
  trials$arm <- factor(trials$arm, levels = treatments)
  lm(change ~ arm + baseline, data = trials)
}
