resample_mean <- function(x, draws) {
  replicate(draws, {
    sample_x <- sample(x, length(x), replace = TRUE)
    mean(sample_x)
  })
}
