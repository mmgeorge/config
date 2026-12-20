# From the repository root, Rscript r/integration/report.R prints the station briefing.
# Supply a PDF path as the first argument to also save the station panels.
library(methods)
source("r/integration/R/network.R", encoding = "UTF-8")
source("r/integration/R/review.R", encoding = "UTF-8")
source("r/integration/R/trend.R", encoding = "UTF-8")

write_panels <- function(path, review, trend) {
  grDevices::pdf(path, width = 10, height = 4 * length(review$grids))
  on.exit(grDevices::dev.off(), add = TRUE)
  plot(review, trend = trend)
}

report_means <- function(review) {
  rows <- as.data.frame(review)
  readings <- subset(rows, quality == "measured")
  if (nrow(readings)) {
    cat("\nMean measured height · metres by station\n")
    print(aggregate(height ~ code, data = readings, FUN = mean), row.names = FALSE)
  }
}

briefing <- function(network_path, observations_path, destination = NULL) {
  network <- read_network(network_path)
  series <- read_levels(observations_path, network)
  review <- review_network(series)
  trend <- fit_trend(review, curve = "quadratic")

  show(network)
  show(series)
  print(table(series@readings$code, classify_height(series), dnn = c("Station", "Alarm")))
  print(review)
  cat("\nElevated water episodes\n")
  print(episodes(review), row.names = FALSE)

  report_means(review)
  print(trend)
  if (!is.null(destination)) write_panels(destination, review, trend)
  invisible(list(review = review, trend = trend))
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  briefing(
    "json/integration/network.json", "data/levels.csv",
    destination = if (length(args)) args[[1L]] else NULL
  )
}
