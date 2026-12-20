# A network revision supplies the limits and cadence for the entire review.
# Stations without a tide probe remain visible in the roster.
setClass(
  "StationNetwork",
  slots = c(
    name = "character",
    revision = "integer",
    zone = "character",
    contact = "list",
    stations = "data.frame"
  ),
  validity = function(object) {
    sites <- object@stations
    required <- c(
      "code", "name", "interval", "warning", "critical", "enabled", "tide"
    )
    if (!all(required %in% names(sites)) || nrow(sites) == 0L) {
      return("a network needs a nonempty station roster")
    }
    if (anyNA(sites[required]) || anyDuplicated(sites$code)) {
      return("station codes must be unique and required fields must be present")
    }
    if (any(!grepl("^[A-Z]{3}$", sites$code))) {
      return("station codes must have three uppercase letters")
    }
    if (any(sites$warning <= 0 | sites$warning >= sites$critical)) {
      return("warning must be positive and below critical")
    }
    if (any(sites$interval <= 0 | sites$interval != floor(sites$interval))) {
      return("poll intervals must be whole positive minutes")
    }
    if (length(object@zone) != 1L || !object@zone %in% c("UTC", OlsonNames())) {
      return("unknown network time zone")
    }
    TRUE
  }
)

read_network <- function(path) {
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop("Reading network metadata requires the jsonlite package")
  }
  metadata <- jsonlite::read_json(path, simplifyVector = FALSE)

  station_row <- function(site) {
    data.frame(
      code = site$code,
      name = site$name,
      latitude = site$coordinates[[1L]],
      longitude = site$coordinates[[2L]],
      interval = site$interval,
      warning = site$levels$warning,
      critical = site$levels$critical,
      enabled = site$enabled,
      tide = "tide" %in% unlist(site$sensors, use.names = FALSE),
      maintenance = if (is.null(site$maintenance)) NA_character_ else site$maintenance,
      stringsAsFactors = FALSE
    )
  }

  new(
    "StationNetwork",
    name = metadata$name,
    revision = as.integer(metadata$revision),
    zone = metadata$timeZone,
    contact = metadata$contact,
    stations = do.call(rbind, lapply(metadata$stations, station_row))
  )
}

setMethod("show", "StationNetwork", function(object) {
  cat(sprintf("%s · revision %d · %s\n", object@name, object@revision, object@zone))
  cat(sprintf("Duty desk: %s (%s)\n", object@contact$team, object@contact$channel))
  print(object@stations[c("code", "name", "enabled", "maintenance")], row.names = FALSE)
})

setGeneric("active_sites", function(object, ...) standardGeneric("active_sites"))

setMethod("active_sites", "StationNetwork", function(object, tide_only = TRUE, ...) {
  sites <- object@stations
  keep <- sites$enabled
  if (tide_only) keep <- keep & sites$tide
  sites[keep, , drop = FALSE]
})

setClass(
  "GaugeSeries",
  slots = c(network = "StationNetwork", readings = "data.frame"),
  validity = function(object) {
    observations <- object@readings
    required <- c("code", "observed_at", "height", "quality")
    if (!all(required %in% names(observations))) {
      return("missing observation columns")
    }
    if (!inherits(observations$observed_at, "POSIXct") || anyNA(observations$observed_at)) {
      return("expected a timestamp on every observation")
    }
    if (any(!observations$code %in% object@network@stations$code)) {
      return("the feed includes an unknown station")
    }
    if (anyDuplicated(observations[c("code", "observed_at")])) {
      return("each station may report only once per instant")
    }
    if (any(!observations$quality %in% c("measured", "estimated", "offline"))) {
      return("unknown reading quality")
    }
    if (any((observations$quality == "offline") != is.na(observations$height))) {
      return("only offline observations may omit a height")
    }
    if (any(is.infinite(observations$height))) return("invalid infinite elevation")
    TRUE
  }
)

read_levels <- function(path, network) {
  rows <- read.csv(
    path,
    colClasses = c(code = "character", observed_at = "character",
                   height = "numeric", quality = "character"),
    na.strings = c("", "NA"),
    fileEncoding = "UTF-8"
  )
  rows$observed_at <- as.POSIXct(rows$observed_at, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  attr(rows$observed_at, "tzone") <- network@zone
  rows <- rows[order(rows$code, rows$observed_at), , drop = FALSE]
  rownames(rows) <- NULL
  new("GaugeSeries", network = network, readings = rows)
}

setMethod("show", "GaugeSeries", function(object) {
  rows <- object@readings
  cat(sprintf("%d observations from %d stations\n", nrow(rows), length(unique(rows$code))))
  print(table(rows$code, rows$quality, dnn = c("Station", "Quality")))
})

setMethod("active_sites", "GaugeSeries", function(object, ...) {
  active_sites(object@network, ...)
})

setMethod(
  "[",
  signature(x = "GaugeSeries", i = "character", j = "missing"),
  function(x, i, j, ..., drop = FALSE) {
    if (!all(i %in% x@network@stations$code)) stop("unknown station selection")
    rows <- x@readings[x@readings$code %in% i, , drop = FALSE]
    new("GaugeSeries", network = x@network, readings = rows)
  }
)
