#' @export
print.ballistics_trajectory <- function(x, ...) {
  u <- attr(x, "units") %||% "metric"
  dist_u <- if (u == "imperial") "yd" else "m"
  vel_u <- if (u == "imperial") "fps" else "m/s"
  en_u <- if (u == "imperial") "ft-lb" else "J"
  cat(sprintf("<ballistics_trajectory [%s]>\n", u))
  cat(sprintf("  Max range:       %.2f %s\n", x$max_range, dist_u))
  cat(sprintf("  Max height:      %.2f %s\n", x$max_height, dist_u))
  cat(sprintf("  Time of flight:  %.4f s\n", x$time_of_flight))
  cat(sprintf("  Impact velocity: %.1f %s\n", x$impact_velocity, vel_u))
  cat(sprintf("  Impact energy:   %.1f %s\n", x$impact_energy, en_u))
  cat(sprintf("  Termination:     %s (%d points)\n", x$termination, nrow(x$points)))
  invisible(x)
}

#' @export
plot.ballistics_trajectory <- function(x,
                                       y = c("drop", "velocity", "energy", "windage"),
                                       ...) {
  y <- match.arg(y)
  u <- attr(x, "units") %||% "metric"
  pts <- x$points
  dist_u <- if (u == "imperial") "yd" else "m"
  lin_u <- if (u == "imperial") "in" else "m"
  vel_u <- if (u == "imperial") "fps" else "m/s"
  en_u <- if (u == "imperial") "ft-lb" else "J"
  yvals <- switch(
    y,
    drop = pts$y,
    velocity = pts$velocity_magnitude,
    energy = pts$kinetic_energy,
    windage = pts$z
  )
  ylab <- switch(
    y,
    drop = sprintf("Vertical position (%s)", lin_u),
    velocity = sprintf("Velocity (%s)", vel_u),
    energy = sprintf("Kinetic energy (%s)", en_u),
    windage = sprintf("Lateral deflection (%s)", lin_u)
  )
  graphics::plot(
    pts$x, yvals,
    type = "l",
    xlab = sprintf("Range (%s)", dist_u),
    ylab = ylab,
    main = sprintf("Ballistic Trajectory (%s)", y),
    ...
  )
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
  cat(sprintf("  Ranges evaluated: %d\n", length(x$rows)))
  if (!is.null(x$p_hit_50_range_m)) {
    cat(sprintf("  50%% P(hit) range: %.1f m\n", x$p_hit_50_range_m))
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
