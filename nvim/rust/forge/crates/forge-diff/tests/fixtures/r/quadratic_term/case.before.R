fit <- function(readings) {
  lm(height ~ minutes, data = readings)
}
