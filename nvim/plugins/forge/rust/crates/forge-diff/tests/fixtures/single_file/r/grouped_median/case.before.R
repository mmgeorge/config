summarise_depth <- function(readings) {
  aggregate(
    depth ~ basin,
    data = readings,
    FUN = median,
    na.action = na.pass
  )
}
