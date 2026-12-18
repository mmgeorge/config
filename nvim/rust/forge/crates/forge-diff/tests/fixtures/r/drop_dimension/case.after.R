extract_month <- function(samples, month) {
  index <- match(month, colnames(samples))
  stopifnot(!is.na(index))
  samples[, index, drop = FALSE]
}
