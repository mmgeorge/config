totals <- function(events) {
  events |>
    subset(count > 0) |>
    subset(!is.na(count)) |>
    aggregate(count ~ week, data = _, FUN = sum)
}
