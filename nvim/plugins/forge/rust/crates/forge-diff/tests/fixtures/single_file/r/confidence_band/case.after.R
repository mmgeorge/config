intervals <- function(estimates) {
  with(estimates, data.frame(
    lower = mean - 1.96 * se,
    upper = mean + 1.96 * se,
    centre = mean
  ))
}
