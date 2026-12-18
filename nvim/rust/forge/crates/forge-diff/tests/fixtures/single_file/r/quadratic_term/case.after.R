fit <- function(readings) {
  lm(height ~ minutes + I(minutes^2), data = readings)
}
