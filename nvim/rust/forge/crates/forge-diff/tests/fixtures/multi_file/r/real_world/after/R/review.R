# Thresholds apply to every available reading, including estimates. Only
# measured heights contribute to the fitted trend and measured maximum.
alarm_levels <- c("unknown", "normal", "warning", "critical")

setGeneric("classify_height", function(height, limits) standardGeneric("classify_height"))

setMethod(
  "classify_height",
  signature(height = "numeric", limits = "data.frame"),
  function(height, limits) {
    stopifnot(nrow(limits) %in% c(1L, length(height)))
    state <- rep("normal", length(height))
    present <- !is.na(height)
    state[!present] <- "unknown"
    state[present & height >= limits$warning] <- "warning"
    state[present & height >= limits$critical] <- "critical"
    ordered(state, levels = alarm_levels)
  }
)

setMethod(
  "classify_height",
  signature(height = "GaugeSeries", limits = "missing"),
  function(height, limits) {
    rows <- height@readings
    sites <- height@network@stations
    selected <- sites[match(rows$code, sites$code), , drop = FALSE]
    classify_height(rows$height, selected)
  }
)

review_network <- function(series) {
  stopifnot(is(series, "GaugeSeries"))
  sites <- active_sites(series)
  times <- series@readings$observed_at
  if (nrow(sites) == 0L || !length(times)) stop("no active stations or observations")

  start <- min(times)
  end <- max(times)
  grids <- lapply(seq_len(nrow(sites)), function(index) {
    build_grid(sites[index, , drop = FALSE], series, start, end)
  })
  names(grids) <- sites$code
  structure(
    list(network = series@network, sites = sites, grids = grids, start = start, end = end),
    class = c("tide_review", "coastal_report")
  )
}

# Keep samples outside the regular grid visible. An unexpected timestamp
# cannot stand in for a missing heartbeat at the scheduled instant.
build_grid <- function(site, series, start, end) {
  expected <- seq(from = start, to = end, by = site$interval * 60)
  ticks <- data.frame(observed_at = expected, scheduled = TRUE)
  readings <- series[site$code]@readings
  rows <- merge(ticks, readings, by = "observed_at", all = TRUE, sort = TRUE)
  rows$scheduled[is.na(rows$scheduled)] <- FALSE
  rows$code <- site$code
  rows$quality[is.na(rows$quality)] <- "missing"
  rows$alarm <- classify_height(rows$height, site)
  rows$minutes <- as.numeric(difftime(rows$observed_at, start, units = "mins"))
  rows
}

as.data.frame.tide_review <- function(x, row.names = NULL, optional = FALSE, ...) {
  result <- do.call(rbind, unname(x$grids))
  rownames(result) <- row.names
  result
}

print.tide_review <- function(x, ...) {
  zone <- x$network@zone
  stamp <- function(time) format(time, "%Y-%m-%d %H:%M", tz = zone)
  cat(sprintf("%s · %s – %s %s\n", x$network@name, stamp(x$start), stamp(x$end), zone))
  print(summary(x), ...)
  invisible(x)
}

summary.tide_review <- function(object, ...) {
  describe <- function(grid) {
    measured <- grid$height[grid$quality == "measured"]
    available <- grid$quality %in% c("measured", "estimated")
    data.frame(
      code = grid$code[[1L]],
      expected = sum(grid$scheduled),
      measured = length(measured),
      estimated = sum(grid$quality == "estimated"),
      offline = sum(grid$quality == "offline"),
      missing = sum(grid$quality == "missing"),
      coverage = mean(available[grid$scheduled]),
      peak = if (length(measured)) max(measured) else NA_real_,
      elevated = sum(grid$alarm >= "warning"),
      critical = sum(grid$alarm == "critical")
    )
  }
  result <- do.call(rbind, lapply(object$grids, describe))
  rownames(result) <- NULL
  result
}

episodes <- function(object, ...) UseMethod("episodes")

episodes.tide_review <- function(object, ...) {
  intervals <- Map(function(grid, cadence) {
    high <- grid$alarm >= "warning"
    previous <- c(FALSE, head(high, -1L))
    steps <- c(NA_real_, diff(grid$minutes))
    starts <- high & (!previous | steps != cadence)
    ids <- cumsum(starts)
    split(grid[high, , drop = FALSE], ids[high])
  }, object$grids, object$sites$interval)

  result <- lapply(do.call(c, unname(intervals)), function(run) {
    data.frame(
      code = run$code[[1L]],
      began = min(run$observed_at),
      last_elevated = max(run$observed_at),
      peak = max(run$height),
      critical = any(run$alarm == "critical")
    )
  })
  if (!length(result)) {
    empty_time <- object$start[FALSE]
    return(data.frame(
      code = character(), began = empty_time, last_elevated = empty_time,
      peak = numeric(), critical = logical()
    ))
  }
  do.call(rbind, unname(result))
}
