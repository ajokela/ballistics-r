#' @export
print.ballistics_trajectory <- function(x, ...) {
  u <- attr(x, "units") %||% "metric"
  dist_u <- if (u == "imperial") "yd" else "m"
  vel_u <- if (u == "imperial") "fps" else "m/s"
  en_u <- if (u == "imperial") "ft-lb" else "J"
  cat(sprintf("<ballistics_trajectory [%s]>\n", u))
  cat(sprintf("  Max range:       %.2f %s\n", x$max_range, dist_u))
  cat(sprintf("  Max height:      %.2f %s\n", x$max_height, if (u == "imperial") "in" else "m"))
  cat(sprintf("  Time of flight:  %.4f s\n", x$time_of_flight))
  cat(sprintf("  Impact velocity: %.1f %s\n", x$impact_velocity, vel_u))
  cat(sprintf("  Impact energy:   %.1f %s\n", x$impact_energy, en_u))
  cat(sprintf("  Termination:     %s (%d points)\n", x$termination, nrow(x$points)))
  invisible(x)
}

#' Plot a trajectory
#'
#' @param x A `"ballistics_trajectory"`.
#' @param y What to plot against range: `"drop"` (drop below the line of sight, drawn with
#'   the axis running downward so the curve falls as the bullet does), `"height"` (the
#'   solver-frame height `y`), `"velocity"`, `"energy"` or `"windage"`.
#' @param ... Passed to [graphics::plot()].
#' @export
plot.ballistics_trajectory <- function(x,
                                       y = c("drop", "height", "velocity", "energy", "windage"),
                                       ...) {
  y <- match.arg(y)
  u <- attr(x, "units") %||% "metric"
  pts <- x$points
  dist_u <- if (u == "imperial") "yd" else "m"
  lin_u <- if (u == "imperial") "in" else "m"
  vel_u <- if (u == "imperial") "fps" else "m/s"
  en_u <- if (u == "imperial") "ft-lb" else "J"
  if (identical(y, "drop") && is.null(pts$drop)) {
    stop("this trajectory has no `drop` column (no line-of-sight height); use y = \"height\"")
  }
  yvals <- switch(
    y,
    drop = pts$drop,
    height = pts$y,
    velocity = pts$velocity_magnitude,
    energy = pts$kinetic_energy,
    windage = pts$z
  )
  ylab <- switch(
    y,
    drop = sprintf("Drop below line of sight (%s)", lin_u),
    height = sprintf("Height, solver frame (%s)", lin_u),
    velocity = sprintf("Velocity (%s)", vel_u),
    energy = sprintf("Kinetic energy (%s)", en_u),
    windage = sprintf("Lateral deflection (%s)", lin_u)
  )
  args <- list(
    pts$x, yvals,
    type = "l",
    xlab = sprintf("Range (%s)", dist_u),
    ylab = ylab,
    main = sprintf("Ballistic Trajectory (%s)", y)
  )
  if (identical(y, "drop")) args$ylim <- rev(range(yvals, na.rm = TRUE))
  dots <- list(...)
  args[names(dots)] <- NULL
  do.call(graphics::plot, c(args, dots))
  graphics::grid()
  invisible(x)
}

#' @export
print.ballistics_mc <- function(x, ...) {
  cat("<ballistics_mc>\n")
  cat(sprintf("  Simulations:     %d (arrived: %.0f)\n", nrow(x$impacts), x$target_arrival_count))
  if (!is.null(x$target_plane_cep)) {
    cat(sprintf("  Target CEP:      %.4f m\n", x$target_plane_cep))
  }
  cat(sprintf(
    "  Hit probability: %.2f%% (95%% Wilson: [%.2f%%, %.2f%%])\n",
    100 * x$hit_probability,
    100 * x$hit_probability_wilson_95$lower,
    100 * x$hit_probability_wilson_95$upper
  ))
  invisible(x)
}

#' @export
plot.ballistics_mc <- function(x, ...) {
  imp <- x$impacts[x$impacts$reached_target, , drop = FALSE]
  graphics::plot(
    imp$z, imp$y,
    pch = 16, cex = 0.6, asp = 1,
    xlab = "Lateral deviation (m)",
    ylab = "Vertical deviation (m)",
    main = sprintf("Monte Carlo Impact Cloud (n = %d)", nrow(imp)),
    ...
  )
  graphics::abline(h = 0, v = 0, lty = 2, col = "gray50")
  graphics::grid()
  invisible(x)
}

#' @export
print.ballistics_wez <- function(x, ...) {
  cat("<ballistics_wez>\n")
  rows <- x$rows
  cat(sprintf("  Ranges evaluated: %d\n", length(rows)))
  if (length(rows) > 0L) {
    imp <- identical(attr(x, "units"), "imperial")
    r <- vapply(rows, function(row) row$range_m, numeric(1))
    p <- vapply(rows, function(row) row$p_hit, numeric(1))
    if (imp) r <- r / 0.9144
    u <- if (imp) "yd" else "m"
    cat(sprintf("  %8.1f %s  P(hit) %5.1f%%\n", r, u, 100 * p), sep = "")
    # The last evaluated range still at or above 50%: the WEZ result carries no such field,
    # so it is read off the rows.
    ok <- which(p >= 0.5)
    if (length(ok) > 0L) cat(sprintf("  P(hit) >= 50%% out to %.1f %s\n", r[max(ok)], u))
  }
  invisible(x)
}

#' @export
print.ballistics_card <- function(x, ...) {
  cat("<ballistics_card>\n")
  cat(sprintf("  Rows: %d\n", length(x$rows)))
  invisible(x)
}

#' @export
print.ballistics_error_budget <- function(x, ...) {
  cat("<ballistics_error_budget>\n")
  cat(sprintf("  Ranges evaluated: %d\n", length(x$rows)))
  invisible(x)
}

#' @export
print.ballistics_tolerance <- function(x, ...) {
  cat("<ballistics_tolerance>\n")
  cat(sprintf("  Range: %.1f m | Axes evaluated: %d\n", x$range_m, length(x$axes)))
  invisible(x)
}
