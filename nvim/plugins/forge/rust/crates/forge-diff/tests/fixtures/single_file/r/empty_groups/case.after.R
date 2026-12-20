totals <- function(events) {
  events |>
    subset(!is.na(count)) |>
    aggregate(count ~ week, data = _, FUN = sum)
}
