summarise_depth <- function(readings) {
  aggregate(
    depth ~ basin,
    data = readings,
    FUN = median, na.rm = TRUE,
    na.action = na.pass
  )
}
