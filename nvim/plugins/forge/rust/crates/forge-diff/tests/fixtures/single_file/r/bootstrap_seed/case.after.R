resample_mean <- function(x, draws) {
  set.seed(241)
  replicate(draws, {
    sample_x <- sample(x, length(x), replace = TRUE)
    mean(sample_x)
  })
}
