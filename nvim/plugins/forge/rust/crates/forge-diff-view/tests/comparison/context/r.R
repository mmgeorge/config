preview <- function() 0
score <- function(values) {
  usable <- na.omit(values)
  count <- length(usable)
  if (!count) return(preview())
  points <- sum(usable) / count
  min(points, 75)
}
