parse_log <- function(events) {
  events$arrival <- as.Date(events$arrival, format = "%d/%m/%Y")
  events$departure <- as.Date(events$departure, format = "%m/%d/%Y")
  events$duration <- events$departure - events$arrival
  events
}
