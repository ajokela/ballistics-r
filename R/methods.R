#' @export
print.ballistics_trajectory <- function(x, ...) {
  u <- attr(x, "units") %||% "metric"
  dist_u <- if (u == "imperial") "yd" else "m"
  vel_u <- if (u == "imperial") "fps" else "m/s"
  en_u <- if (u == "imperial") "ft-lb" else "J"
  cat(sprintf("<ballistics_trajectory [%s]>\n", u))
  cat(sprintf("  Max range:       %.2f %s\n", x[["max_range"]], dist_u))
  cat(sprintf("  Max height:      %.2f %s\n", x[["max_height"]], if (u == "imperial") "in" else "m"))
  cat(sprintf("  Time of flight:  %.4f s\n", x[["time_of_flight"]]))
  cat(sprintf("  Impact velocity: %.1f %s\n", x[["impact_velocity"]], vel_u))
  cat(sprintf("  Impact energy:   %.1f %s\n", x[["impact_energy"]], en_u))
  cat(sprintf("  Termination:     %s (%d points)\n", x[["termination"]], nrow(x[["points"]])))
  invisible(x)
}

#' Plot a trajectory
#'
#' @param x A `"ballistics_trajectory"`.
#' @param y What to plot against range: `"drop"` (drop below the line of sight, drawn with
#'   the axis running downward so the curve falls as the bullet does), `"height"` (the
#'   solver-frame height `y`), `"velocity"`, `"energy"` or `"windage"`.
#' @param ... Passed to [graphics::plot()].
#' @examples
#' # .308, 175 gr, G7 0.262, 2650 fps, 1.5 in sight height, zeroed at 100 yd
#' inp <- ballistic_inputs(bc_value = 0.262, bc_type = "G7", bullet_mass = 175,
#'                         muzzle_velocity = 2650, bullet_diameter = 0.308,
#'                         sight_height = 1.5, target_distance = 100)
#' # solve_trajectory() is metric by default; ask for imperial to plot in yd and in
#' tr <- solve_trajectory(inp, max_range = 1000, units = "imperial", auto_zero = TRUE)
#' plot(tr)                                  # drop below the line of sight (in) against yd
#' plot(tr, y = "velocity")                  # fps
#' plot(tr, y = "energy", col = "red", lwd = 2)
#' @export
plot.ballistics_trajectory <- function(x,
                                       y = c("drop", "height", "velocity", "energy", "windage"),
                                       ...) {
  y <- match.arg(y)
  u <- attr(x, "units") %||% "metric"
  pts <- x[["points"]]
  dist_u <- if (u == "imperial") "yd" else "m"
  lin_u <- if (u == "imperial") "in" else "m"
  vel_u <- if (u == "imperial") "fps" else "m/s"
  en_u <- if (u == "imperial") "ft-lb" else "J"
  if (identical(y, "drop") && is.null(pts[["drop"]])) {
    stop("this trajectory has no `drop` column (no line-of-sight height); use y = \"height\"")
  }
  yvals <- switch(
    y,
    drop = pts[["drop"]],
    height = pts[["y"]],
    velocity = pts[["velocity_magnitude"]],
    energy = pts[["kinetic_energy"]],
    windage = pts[["z"]]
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
    pts[["x"]], yvals,
    type = "l",
    xlab = sprintf("Range (%s)", dist_u),
    ylab = ylab,
    main = sprintf("Ballistic Trajectory (%s)", y)
  )
  if (identical(y, "drop")) args[["ylim"]] <- rev(range(yvals, na.rm = TRUE))
  dots <- list(...)
  args[names(dots)] <- NULL
  do.call(graphics::plot, c(args, dots))
  graphics::grid()
  invisible(x)
}

# The population standard deviation (divided by n, not n - 1), as the CLI's `monte-carlo`
# summary computes its Std Dev: the mean, then the root of the mean squared deviation.
.population_sd <- function(v) {
  m <- sum(v) / length(v)
  sqrt(sum((v - m)^2) / length(v))
}

#' @export
print.ballistics_mc <- function(x, ...) {
  n <- nrow(x[["impacts"]])
  cat("<ballistics_mc> Monte Carlo dispersion (metric)\n")
  cat(sprintf("  Simulations:     %d (reached the target distance: %.0f, short: %.1f%%)\n",
              n, x[["target_arrival_count"]], 100 * (x[["target_shortfall_fraction"]] %||% 0)))
  hit <- x[["impacts"]][x[["impacts"]][["reached_target"]] %in% TRUE, , drop = FALSE]
  if (nrow(hit) > 1L) {
    cat(sprintf("  Spread at target: SD vertical %s m, SD lateral %s m (about the mean point)\n",
                .fmt_sig(.population_sd(hit[["y"]])), .fmt_sig(.population_sd(hit[["z"]]))))
  }
  if (!is.null(x[["target_plane_cep"]])) {
    cat(sprintf("  CEP (median miss): %s m\n", .fmt_sig(x[["target_plane_cep"]])))
  }
  d <- x[["dispersion"]]
  if (!is.null(d)) {
    # Each radius measured where enough shots lie beyond it, else the Rayleigh estimate.
    radius <- function(p) {
      if (isTRUE(d[["measured_supported"]][[p]])) {
        sprintf("%s %s m", toupper(p), .fmt_sig(d[[p]]))
      } else {
        sprintf("%s %s m (Rayleigh)", toupper(p), .fmt_sig(d[[paste0("rayleigh_", p)]]))
      }
    }
    cat(sprintf("  Miss radii about the group's centre: %s, %s (see $dispersion)\n",
                radius("r50"), radius("r95")))
  }
  if (length(x[["impact_velocities"]]) > 1L) {
    cat(sprintf("  Impact velocity: mean %s m/s, SD %s m/s (where each trial landed)\n",
                .fmt_sig(mean(x[["impact_velocities"]])),
                .fmt_sig(.population_sd(x[["impact_velocities"]]))))
  }
  cat(sprintf(
    "  Hit probability: %.2f%% (95%% Wilson: [%.2f%%, %.2f%%])\n",
    100 * x[["hit_probability"]],
    100 * x[["hit_probability_wilson_95"]][["lower"]],
    100 * x[["hit_probability_wilson_95"]][["upper"]]
  ))
  invisible(x)
}

#' @export
plot.ballistics_mc <- function(x, ...) {
  imp <- x[["impacts"]][x[["impacts"]][["reached_target"]], , drop = FALSE]
  graphics::plot(
    imp[["z"]], imp[["y"]],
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
  rows <- x[["rows"]]
  cat("<ballistics_wez> Hit probability with one hold on the line of sight\n")
  if (length(rows) > 0L) {
    imp <- identical(attr(x, "units"), "imperial")
    r <- vapply(rows, function(row) row[["range_m"]], numeric(1))
    p <- vapply(rows, function(row) row[["p_hit"]], numeric(1))
    if (imp) r <- r / 0.9144
    u <- if (imp) "yd" else "m"
    share <- function(row, f) {
      if (isTRUE(row[["attribution_unavailable"]])) "" else sprintf("%.0f%%", 100 * row[[f]])
    }
    tab <- data.frame(
      range = sprintf("%.1f %s", r, u),
      p_hit = sprintf("%.1f%%", 100 * p),
      main_cause = vapply(rows, function(row) row[["dominant_error_source"]] %||% "", character(1)),
      wind_call = vapply(rows, share, character(1), f = "wind_call_share"),
      mv_sd = vapply(rows, share, character(1), f = "mv_sd_share"),
      other = vapply(rows, share, character(1), f = "other_share"),
      stringsAsFactors = FALSE
    )
    out <- utils::capture.output(print(tab, row.names = FALSE, right = TRUE))
    cat(paste0("  ", out, "\n"), sep = "")
    # The last evaluated range still at or above 50%: the WEZ result carries no such field,
    # so it is read off the rows.
    ok <- which(p >= 0.5)
    if (length(ok) > 0L) cat(sprintf("  P(hit) >= 50%% out to %.1f %s\n", r[max(ok)], u))
    cat(paste0("  wind_call / mv_sd / other split the random spread only; misses from the\n",
               "  bullet's drop below the one hold are not in them.\n"))
  }
  invisible(x)
}

# One block of card rows (a list of named lists from the engine) as a data frame, columns in
# the CLI's order; a wind card's `wind_columns` become one `wind_<speed>` column per speed.
.card_block_df <- function(rows, speeds) {
  if (length(rows) == 0L) return(data.frame())
  cols <- c("range", "drop_linear", "drop_adj", "come_up", "wind_linear", "wind_adj",
            "velocity", "energy", "time")
  present <- cols[vapply(cols, function(k) {
    any(vapply(rows, function(r) !is.null(r[[k]]), logical(1)))
  }, logical(1))]
  df <- as.data.frame(
    lapply(stats::setNames(present, present), function(k) {
      vapply(rows, function(r) if (is.null(r[[k]])) NA_real_ else as.numeric(r[[k]]), numeric(1))
    }),
    check.names = FALSE
  )
  n_wind <- max(vapply(rows, function(r) length(r[["wind_columns"]]), integer(1)))
  if (n_wind > 0L) {
    m <- t(vapply(rows, function(r) {
      v <- as.numeric(r[["wind_columns"]])
      c(v, rep(NA_real_, n_wind - length(v)))
    }, numeric(n_wind)))
    if (n_wind == 1L) m <- matrix(m, ncol = 1L)
    nm <- if (length(speeds) == n_wind) {
      paste0("wind_", format(as.numeric(speeds), trim = TRUE, drop0trailing = TRUE))
    } else {
      paste0("wind_", seq_len(n_wind))
    }
    colnames(m) <- nm
    df <- cbind(df, as.data.frame(m, check.names = FALSE))
  }
  df
}

#' Card rows as a data frame
#'
#' Turns the `rows` of a card from [come_ups()], [range_table()] or [wind_card()] into a
#' data frame, one row per range, in the CLI's column order. A wind card gets one
#' `wind_<speed>` column per wind speed and, when it has more than one wind angle, an
#' `angle_deg` column. Units are in `x$units` (see [card_request]).
#'
#' @param x A `"ballistics_card"` object.
#' @param row.names,optional Ignored; present for compatibility with [as.data.frame()].
#' @param ... Ignored.
#' @return A `data.frame`.
#' @examples
#' # .308, 175 gr, G7 0.262, 2650 fps, 1.5 in sight height, 100 yd zero
#' req <- list(units = "imperial", muzzle_velocity = 2650, ballistic_coefficient = 0.262,
#'             drag_model = "g7", mass = 175, diameter = 0.308, sight_height = 1.5,
#'             zero_distance = 100, start = 100, end = 1000, step = 100)
#' card <- come_ups(req)
#' df <- as.data.frame(card)
#' df[c("range", "drop_adj", "velocity")]    # yd, MIL, fps
#' card$units$elevation_adjustment            # the unit of drop_adj
#' # A wind card: one wind_<speed> column per wind speed (mph)
#' as.data.frame(wind_card(modifyList(req, list(wind_speeds = c(5, 10, 15)))))
#' @export
as.data.frame.ballistics_card <- function(x, row.names = NULL, optional = FALSE, ...) {
  speeds <- x[["wind_speeds"]]
  blocks <- c(list(x[["rows"]]), x[["extra_angle_rows"]] %||% list())
  angles <- x[["wind_angles_deg"]]
  if (length(angles) > 1L && length(angles) == length(blocks)) {
    dfs <- Map(function(rows, a) {
      d <- .card_block_df(rows, speeds)
      if (nrow(d) > 0L) d <- cbind(angle_deg = a, d)
      d
    }, blocks, angles)
    out <- do.call(rbind, dfs)
    rownames(out) <- NULL
    return(out)
  }
  .card_block_df(x[["rows"]], speeds)
}

#' @export
print.ballistics_card <- function(x, ...) {
  u <- x[["units"]] %||% list()
  title <- switch(x[["kind"]] %||% "",
    come_ups = "Come-up table",
    range_table = "Range table",
    wind_card = "Wind card",
    "Card"
  )
  cat(sprintf("<ballistics_card> %s, zero %s %s\n", title,
              format(x[["zero_distance"]]), u[["distance"]] %||% ""))
  unit_line <- c(
    range = u[["distance"]], velocity = u[["velocity"]], energy = u[["energy"]],
    "drop/wind (linear)" = u[["drop"]], elevation = u[["elevation_adjustment"]],
    windage = u[["windage_adjustment"]], wind = u[["wind_speed"]], time = "s"
  )
  unit_line <- unit_line[!vapply(unit_line, is.null, logical(1))]
  cat("Units:", paste(names(unit_line), unlist(unit_line), sep = " ", collapse = ", "), "\n")
  df <- as.data.frame(x)
  if (nrow(df) > 0L) {
    # Display only, rounded as the CLI's tables round; as.data.frame() keeps full precision.
    places <- c(range = 1, drop_linear = 2, drop_adj = 3, come_up = 3, wind_linear = 2,
                wind_adj = 3, velocity = 0, energy = 0, time = 3, angle_deg = 1)
    shown <- df
    for (k in names(shown)) {
      shown[[k]] <- round(shown[[k]], if (k %in% names(places)) places[[k]] else 3)
    }
    print(shown, row.names = FALSE)
  } else {
    cat("  (no rows)\n")
  }
  if (!is.null(x[["truncation"]])) {
    tr <- x[["truncation"]]
    cat(sprintf("Note: the bullet reached only %s %s; rows stop at %s (asked for %s).\n",
                format(tr[["reach"]], digits = 4), u[["distance"]] %||% "", format(tr[["last_row"]]),
                format(tr[["requested_end"]])))
  }
  invisible(x)
}

#' @export
print.ballistics_error_budget <- function(x, ...) {
  rows <- x[["rows"]]
  n_src <- if (length(rows) > 0L) length(rows[[1]][["sources"]]) else 0L
  cat(sprintf("<ballistics_error_budget> %d range%s, %d source%s (1-sigma, first-order)\n",
              length(rows), if (length(rows) == 1L) "" else "s",
              n_src, if (n_src == 1L) "" else "s"))
  units <- .axis_units()
  for (row in rows) {
    e <- row[["ellipse_95"]]
    hit <- if (is.null(row[["p_hit"]])) "" else sprintf(", P(hit) %.1f%%", 100 * row[["p_hit"]])
    cat(sprintf(paste0("\n  At %s m: SD drop %s m, SD windage %s m, 95%% ellipse %s x %s m",
                       "%s\n"),
                format(row[["range_m"]]), .fmt_sig(row[["sigma_drop_m"]]), .fmt_sig(row[["sigma_windage_m"]]),
                .fmt_sig(e[["semi_major_m"]]), .fmt_sig(e[["semi_minor_m"]]), hit))
    if (length(row[["sources"]]) > 0L) {
      src <- data.frame(
        source = vapply(row[["sources"]], function(s) s[["axis"]], character(1)),
        sigma = vapply(row[["sources"]], function(s) .fmt_sig(s[["sigma"]]), character(1)),
        unit = vapply(row[["sources"]], function(s) units[[s[["axis"]]]] %||% "", character(1)),
        share = sprintf("%.1f%%", 100 * vapply(row[["sources"]], function(s) s[["variance_share"]],
                                               numeric(1))),
        stringsAsFactors = FALSE
      )
      gain <- lapply(row[["sources"]], function(s) s[["p_hit_gain_if_perfect"]])
      if (!all(vapply(gain, is.null, logical(1)))) {
        src[["p_hit_gain"]] <- vapply(gain, function(g) {
          if (is.null(g)) "" else sprintf("+%.1f%%", 100 * g)
        }, character(1))
      }
      out <- utils::capture.output(print(src, row.names = FALSE, right = FALSE))
      cat(paste0("    ", out, "\n"), sep = "")
    }
    if (!is.null(row[["priority_statement"]])) {
      cat(strwrap(row[["priority_statement"]], width = getOption("width") - 2L, indent = 4L,
                  exdent = 4L), sep = "\n")
    }
  }
  .print_unavailable(x[["unavailable_sources"]], "Not propagated")
  invisible(x)
}

#' @export
print.ballistics_tolerance <- function(x, ...) {
  axes <- x[["axes"]]
  cat(sprintf("<ballistics_tolerance> at %s m, %d input%s, each varied alone\n",
              format(x[["range_m"]]), length(axes), if (length(axes) == 1L) "" else "s"))
  if (length(axes) > 0L) {
    units <- .axis_units()
    bound <- function(a, side) {
      if (isFALSE(a[["nominal_inside_target"]])) return("nominal misses")
      if (isTRUE(a[[paste0(side, "_has_no_effect")]])) return("no effect")
      v <- a[[paste0(side, "_bound")]]
      if (is.null(v)) return("none in range")
      paste0(.fmt_sig(v), if (isTRUE(a[[paste0(side, "_at_physical_boundary")]])) " (limit)"
             else "")
    }
    edge <- function(a, side) a[[paste0(side, "_limiting_boundary")]] %||% ""
    tab <- data.frame(
      input = vapply(axes, function(a) a[["axis"]], character(1)),
      unit = vapply(axes, function(a) units[[a[["axis"]]]] %||% "", character(1)),
      nominal = vapply(axes, function(a) .fmt_sig(a[["nominal"]]), character(1)),
      low = vapply(axes, function(a) bound(a, "near"), character(1)),
      high = vapply(axes, function(a) bound(a, "far"), character(1)),
      leaves_by = vapply(axes, function(a) {
        paste(unique(Filter(nzchar, c(edge(a, "near"), edge(a, "far")))), collapse = "/")
      }, character(1)),
      stringsAsFactors = FALSE
    )
    out <- utils::capture.output(print(tab, row.names = FALSE, right = FALSE))
    cat(paste0("  ", out, "\n"), sep = "")
    cat(paste0("  low/high: the input value, searching down and up from nominal, at which the\n",
               "  impact leaves the target; \"none in range\" = it stays in across the domain.\n"))
  }
  .print_unavailable(x[["unavailable_axes"]], "Not evaluated")
  invisible(x)
}

#' @export
print.ballistics_dispersion <- function(x, ...) {
  ok <- x[["measured_supported"]]
  beyond <- x[["min_shots_beyond"]] %||% 10L
  cat(sprintf("<ballistics_dispersion> Miss radii of %d shots about their centre (input units)\n",
              as.integer(x[["n"]])))
  cat(sprintf("  Centre: %s (x), %s (y)\n",
              .fmt_sig(x[["center_x"]]), .fmt_sig(x[["center_y"]])))
  # The CLI's rows and order; a measured figure the group cannot support carries a "*".
  label <- c("R50", "Mean radius", "R90", "R95", "R99", "Sigma")
  m_key <- c("r50", "mean_radius", "r90", "r95", "r99", NA)
  r_key <- c("rayleigh_r50", "rayleigh_mean_radius", "rayleigh_r90", "rayleigh_r95",
             "rayleigh_r99", "rayleigh_sigma")
  m_txt <- vapply(m_key, function(k) if (is.na(k)) "" else .fmt_sig(x[[k]]), character(1))
  star <- vapply(m_key, function(k) {
    if (!is.na(k) && k %in% names(ok) && !isTRUE(ok[[k]])) "*" else " "
  }, character(1))
  r_txt <- vapply(r_key, function(k) .fmt_sig(x[[k]]), character(1))
  w_m <- max(nchar(c("Measured", m_txt)))
  w_r <- max(nchar(c("Rayleigh", r_txt)))
  cat(sprintf("  %-11s  %*s   %*s\n", "", w_m, "Measured", w_r, "Rayleigh"))
  cat(sprintf("  %-11s  %*s%s  %*s\n", label, w_m, m_txt, star, w_r, r_txt), sep = "")
  # The interval for the true sigma, one row under it, as the CLI's "Sigma 90% CI" row.
  if (!is.null(x[["rayleigh_sigma_lower"]]) && !is.null(x[["rayleigh_sigma_upper"]])) {
    cat(sprintf("  Sigma %s%% CI: %s - %s\n",
                format(100 * (x[["sigma_confidence"]] %||% 0.9), drop0trailing = TRUE),
                .fmt_sig(x[["rayleigh_sigma_lower"]]), .fmt_sig(x[["rayleigh_sigma_upper"]])))
  }
  if (any(!ok)) {
    cat(strwrap(sprintf(paste0(
      "* Fewer than %d shots lie beyond this measured radius, so on a group this small it runs ",
      "low: the Rayleigh figure is the better estimate."
    ), as.integer(beyond)), width = getOption("width") - 2L, indent = 2L, exdent = 4L),
    sep = "\n")
  }
  cat(strwrap(paste0(
    "Rayleigh assumes a round group: equal, uncorrelated horizontal and vertical spreads. ",
    "See ?radial_dispersion."
  ), width = getOption("width") - 2L, indent = 2L, exdent = 2L), sep = "\n")
  invisible(x)
}

# The unit of each perturbation axis, keyed by axis name, from the engine's own table.
.axis_units <- function() {
  a <- perturbation_axes()
  stats::setNames(as.list(a[["unit"]]), a[["axis"]])
}

# Four significant figures, without scientific notation for ordinary magnitudes.
.fmt_sig <- function(v) {
  if (is.null(v) || length(v) == 0L) return("")
  format(signif(v, 4), scientific = abs(v) >= 1e6 || (v != 0 && abs(v) < 1e-4),
         trim = TRUE, drop0trailing = TRUE)
}

.print_unavailable <- function(items, label) {
  if (length(items) == 0L) return(invisible(NULL))
  cat(sprintf("  %s:\n", label))
  for (it in items) cat(sprintf("    %s (%s)\n", it[["axis"]], it[["code"]] %||% it[["reason"]] %||% ""))
  invisible(NULL)
}
