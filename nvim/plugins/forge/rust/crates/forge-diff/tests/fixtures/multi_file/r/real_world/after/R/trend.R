# These fits describe the observed window. A short field log cannot predict
# the next tide, so the report leaves times outside that window blank.
fit_trend <- function(object, ...) UseMethod("fit_trend")

fit_trend.tide_review <- function(object, ..., curve = c("linear", "quadratic")) {
  curve <- match.arg(curve)
  structure(
    list(start = object$start, models = lapply(object$grids, fit_station, curve = curve)),
    class = "tide_trend"
  )
}

fit_station <- function(grid, curve) {
  sample <- subset(grid, quality == "measured")
  if (nrow(sample) < 3L) return(NULL)
  formula <- if (curve == "quadratic" && nrow(sample) >= 5L) {
    height ~ minutes + I(minutes^2)
  } else {
    height ~ minutes
  }
  model <- stats::lm(formula, data = sample, na.action = na.fail)
  list(model = model, span = range(sample$minutes), count = nrow(sample))
}

predict.tide_trend <- function(object, newdata, ..., interval = FALSE) {
  stopifnot(is.data.frame(newdata), all(c("code", "observed_at") %in% names(newdata)))
  minutes <- as.numeric(difftime(newdata$observed_at, object$start, units = "mins"))
  columns <- if (interval) c("fit", "lwr", "upr") else "fit"
  values <- matrix(NA_real_, nrow(newdata), length(columns), dimnames = list(NULL, columns))
  for (code in names(object$models)) {
    entry <- object$models[[code]]
    if (is.null(entry)) next
    selected <- which(
      newdata$code == code &
        minutes >= entry$span[1L] &
        minutes <= entry$span[2L]
    )
    if (!length(selected)) next
    values[selected, ] <- stats::predict(
      entry$model,
      newdata = data.frame(minutes = minutes[selected]),
      interval = if (interval) "confidence" else "none",
      ...
    )
  }
  if (interval) values else values[, "fit"]
}

summary.tide_trend <- function(object, ...) {
  rows <- lapply(names(object$models), function(code) {
    entry <- object$models[[code]]
    if (is.null(entry)) {
      return(data.frame(code = code, model = "insufficient data", change = NA_real_))
    }
    endpoints <- data.frame(minutes = entry$span)
    fitted <- predict(entry$model, newdata = endpoints)
    data.frame(
      code = code,
      model = if (length(coef(entry$model)) == 3L) "quadratic" else "linear",
      change = unname(diff(fitted))
    )
  })
  do.call(rbind, rows)
}

print.tide_trend <- function(x, ...) {
  cat("Fitted change across each station's measured span (m)\n")
  print(summary(x), row.names = FALSE, ...)
  invisible(x)
}

plot.tide_review <- function(x, ..., trend = NULL) {
  old <- par(mfrow = c(length(x$grids), 1L), mar = c(4, 4, 3, 1))
  on.exit(par(old), add = TRUE)

  draw_station <- function(grid, site) {
    bounds <- range(c(0, site$critical, grid$height), na.rm = TRUE)
    plot(
      grid$observed_at, grid$height,
      type = "n", ylim = bounds, main = paste(site$code, site$name, sep = " · "),
      xlab = x$network@zone, ylab = "Height (m)", ...
    )
    abline(h = site$warning, col = "#aa6100", lty = 2)
    abline(h = site$critical, col = "#9a193f", lty = 3)
    lines(grid$observed_at, grid$height, col = "#347580")
    points(grid$observed_at, grid$height,
           pch = ifelse(grid$quality == "estimated", 1L, 16L), col = "#113f47")
    if (!is.null(trend)) {
      lines(grid$observed_at, predict(trend, grid), col = "#51518a", lty = 2)
    }
    interrupted <- grid$quality %in% c("offline", "missing")
    if (any(interrupted)) rug(as.numeric(grid$observed_at[interrupted]), col = "#9a193f")
  }

  for (index in seq_along(x$grids)) {
    draw_station(x$grids[[index]], x$sites[index, , drop = FALSE])
  }
  invisible(x)
}
