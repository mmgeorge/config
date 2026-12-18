fit_response <- function(trials) {
  treatments <- c(
    "standard",
    "placebo",
    "high"
  )
  trials$arm <- factor(trials$arm, levels = treatments)
  lm(change ~ arm + baseline, data = trials)
}
