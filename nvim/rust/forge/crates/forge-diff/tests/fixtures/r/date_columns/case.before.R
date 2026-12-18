parse_log <- function(events) {
  events$arrival <- as.Date(events$arrival, format = "%m/%d/%Y")
  events$departure <- as.Date(events$departure, format = "%m/%d/%Y")
  events$duration <- events$departure - events$arrival
  events
}
