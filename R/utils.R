#' Mark a vector to always serialize as a JSON array (even when length 1)
#'
#' In R, scalars and length-1 vectors are identical. Wrap length-1 inputs in
#' `as_json_array()` (or base `I()`) when a Rust serde schema expects a JSON
#' array (such as `ranges_m`, `observations`, or `bc_segments`).
#'
#' @param x An R vector or list.
#' @return `x` with S3 class `"ballistics_array"` prepended.
#' @export
as_json_array <- function(x) {
  if (is.null(x)) return(NULL)
  class(x) <- unique(c("ballistics_array", class(x)))
  x
}

#' Mark an empty list to serialize as an empty JSON object `{}`
#'
#' @param x An R list (default `list()`).
#' @return `x` with S3 class `"ballistics_object"` prepended.
#' @export
as_json_object <- function(x = list()) {
  class(x) <- unique(c("ballistics_object", class(x)))
  x
}

#' Get the underlying ballistics-engine version
#'
#' @return Character scalar: the `ballistics-engine` version this package was built against,
#'   as the engine itself reports it (e.g. `"0.51.0"`). The package's own version is the
#'   engine's plus an optional fourth, package-only component (e.g. `0.51.0.1`).
#' @export
engine_version <- function() {
  rust_engine_version()
}

#' Physical and numerical constants from `ballistics-engine`
#'
#' @return Named list of all physical and numerical constants exported by
#'   `ballistics_engine::constants` and core solver limits.
#' @export
ballistics_constants <- function() {
  rust_ballistics_constants()
}

#' Convert quantities between the CLI's input units and the engine's internal units
#'
#' Uses `ballistics_engine::terminal_commands::UnitConverter`, the CLI's own converter, so
#' conversions match the CLI bit-for-bit. "Metric" here is the CLI's METRIC INPUT units, not
#' SI: bullet mass in grams and diameter and sight height in millimetres.
#'
#' | quantity | imperial | metric | internal |
#' |---|---|---|---|
#' | velocity | fps | m/s | m/s |
#' | mass | grains | g | kg |
#' | distance | yd | m | m |
#' | diameter | in | mm | m |
#' | sight_height | in | mm | m |
#' | wind | mph | m/s | m/s |
#' | temperature | °F | °C | °C |
#' | temperature_delta | °F | °C | °C |
#' | pressure | inHg | hPa | hPa |
#' | altitude | ft | m | m |
#'
#' @param value Numeric vector of values to convert.
#' @param quantity One of `"velocity"`, `"mass"`, `"distance"`, `"diameter"`,
#'   `"sight_height"`, `"wind"`, `"temperature"`, `"temperature_delta"`,
#'   `"pressure"`, `"altitude"`.
#' @param direction Either `"to_metric"` (from the `units` column into the internal units) or
#'   `"from_metric"` (back).
#' @param units Unit system (`"imperial"` or `"metric"`).
#' @return Converted numeric vector.
#' @export
unit_convert <- function(value,
                         quantity = c("velocity", "mass", "distance", "diameter",
                                      "sight_height", "wind", "temperature",
                                      "temperature_delta", "pressure", "altitude"),
                         direction = c("to_metric", "from_metric"),
                         units = c("imperial", "metric")) {
  quantity <- match.arg(quantity)
  direction <- match.arg(direction)
  units <- match.arg(units)
  rust_unit_convert(as.double(value), quantity, direction, units)
}

#' List all `ballistics-engine` CLI commands and surface availability
#'
#' @return A `data.frame` with columns `name` and `availability`.
#' @export
cli_commands <- function() {
  rust_cli_commands_table()
}

# Null-coalescing operator for R 4.2+ compatibility
`%||%` <- function(x, y) if (is.null(x)) y else x

# Internal helpers for imperial <-> SI unit conversion on high-level R wrappers
.to_si_inputs <- function(inputs, units) {
  if (identical(units, "metric") || is.null(inputs)) return(inputs)
  out <- inputs
  if (!is.null(out$muzzle_velocity)) out$muzzle_velocity <- out$muzzle_velocity * 0.3048
  if (!is.null(out$bullet_mass)) out$bullet_mass <- out$bullet_mass * 0.00006479891
  if (!is.null(out$bullet_diameter)) out$bullet_diameter <- out$bullet_diameter * 0.0254
  if (!is.null(out$bullet_length)) out$bullet_length <- out$bullet_length * 0.0254
  if (!is.null(out$sight_height)) out$sight_height <- out$sight_height * 0.0254
  if (!is.null(out$muzzle_height)) out$muzzle_height <- out$muzzle_height * 0.0254
  if (!is.null(out$target_height)) out$target_height <- out$target_height * 0.0254
  if (!is.null(out$target_distance)) out$target_distance <- out$target_distance * 0.9144
  if (!is.null(out$sample_interval)) out$sample_interval <- out$sample_interval * 0.9144
  if (!is.null(out$altitude)) out$altitude <- out$altitude * 0.3048
  if (!is.null(out$temperature)) out$temperature <- (out$temperature - 32.0) * 5.0 / 9.0
  if (!is.null(out$pressure)) out$pressure <- out$pressure * 33.863886666667
  if (!is.null(out$wind_speed)) out$wind_speed <- out$wind_speed * 0.44704
  # The powder model in imperial: reference temperature in °F, sensitivity in fps per °F, and
  # a curve of (°F, fps) pairs, as the CLI takes them. Fields whose name states a unit
  # (`*_m`, `*_c`, `*_mps`) are already in that unit and are left alone.
  if (!is.null(out$powder_temp)) out$powder_temp <- (out$powder_temp - 32.0) * 5.0 / 9.0
  if (!is.null(out$powder_temp_sensitivity)) {
    out$powder_temp_sensitivity <- out$powder_temp_sensitivity * 0.3048 * 9.0 / 5.0
  }
  if (!is.null(out$powder_temp_curve)) {
    out$powder_temp_curve <- lapply(.as_pairs(out$powder_temp_curve), function(p) {
      c((p[[1]] - 32.0) * 5.0 / 9.0, p[[2]] * 0.3048)
    })
  }
  out
}

# Rows of (a, b) pairs from a 2-column data.frame or matrix, or a list of length-2 vectors.
.as_pairs <- function(x) {
  if (is.data.frame(x) || is.matrix(x)) {
    x <- as.matrix(x)
    return(lapply(seq_len(nrow(x)), function(i) as.double(x[i, 1:2])))
  }
  lapply(x, function(p) as.double(unlist(p))[1:2])
}

.to_si_wind <- function(wind, units) {
  if (identical(units, "metric") || is.null(wind)) return(wind)
  out <- wind
  if (!is.null(out$speed)) out$speed <- out$speed * 0.44704
  if (!is.null(out$vertical_speed)) out$vertical_speed <- out$vertical_speed * 0.44704
  out
}

.to_si_atmosphere <- function(atmosphere, units) {
  if (identical(units, "metric") || is.null(atmosphere)) return(atmosphere)
  out <- atmosphere
  if (!is.null(out$temperature)) out$temperature <- (out$temperature - 32.0) * 5.0 / 9.0
  if (!is.null(out$pressure)) out$pressure <- out$pressure * 33.863886666667
  if (!is.null(out$altitude)) out$altitude <- out$altitude * 0.3048
  out
}

# A zero target height in the caller's units to meters; NULL stays NULL (= the line of sight).
.to_si_height <- function(h, units) {
  if (is.null(h)) return(NULL)
  if (identical(units, "imperial")) h * 0.0254 else h
}

# solve_v1() samples (a list of per-sample lists) as a data.frame, one row per sample, the
# documented shape. `flags` is a list column of character vectors.
.v1_samples_df <- function(samples) {
  first <- c("distance_m", "time_s", "speed_mps", "energy_j", "drop_m", "windage_m", "mach")
  keys <- unique(unlist(lapply(samples, names)))
  num_cols <- c(intersect(first, keys), setdiff(sort(keys), c(first, "flags")))
  df <- as.data.frame(
    lapply(stats::setNames(num_cols, num_cols), function(k) {
      vapply(samples, function(s) {
        v <- s[[k]]
        if (is.null(v)) NA_real_ else as.numeric(v)
      }, numeric(1))
    }),
    stringsAsFactors = FALSE
  )
  if ("flags" %in% keys) {
    df$flags <- I(lapply(samples, function(s) as.character(unlist(s$flags))))
  }
  df
}

# Drop below the line of sight for every point, `line_of_sight_height_m - y` (positive below),
# the engine's own definition (the CLI's Drop column, solve_v1's drop_m). Called while
# `res$points` is still in meters.
.add_los_drop <- function(res) {
  if (is.data.frame(res$points) && !is.null(res$line_of_sight_height_m)) {
    res$points$drop <- res$line_of_sight_height_m - res$points$y
  }
  res
}

.convert_trajectory_result_units <- function(res, units) {
  res <- .add_los_drop(res)
  if (identical(units, "metric")) {
    attr(res, "units") <- "metric"
    return(res)
  }
  m_to_yd <- 1.0 / 0.9144
  m_to_in <- 1.0 / 0.0254
  mps_to_fps <- 1.0 / 0.3048
  j_to_ftlb <- 0.73756214927727
  res$max_range <- res$max_range * m_to_yd
  # Heights in inches, as `points$y`.
  res$max_height <- res$max_height * m_to_in
  res$impact_velocity <- res$impact_velocity * mps_to_fps
  res$impact_energy <- res$impact_energy * j_to_ftlb
  # A converted value takes a name that says its unit. An absent reading (a NULL entry, e.g.
  # a Mach distance the bullet never slowed to) is renamed too, and stays NULL.
  renamed <- function(res, from, to, f) {
    if (from %in% names(res)) {
      v <- res[[from]]
      res[from] <- NULL
      res[to] <- list(if (is.null(v)) NULL else v * f)
    }
    res
  }
  res <- renamed(res, "station_speed_of_sound_mps", "station_speed_of_sound_fps", mps_to_fps)
  res <- renamed(res, "mach_1_2_distance_m", "mach_1_2_distance_yd", m_to_yd)
  res <- renamed(res, "mach_1_0_distance_m", "mach_1_0_distance_yd", m_to_yd)
  res <- renamed(res, "mach_0_9_distance_m", "mach_0_9_distance_yd", m_to_yd)
  res <- renamed(res, "line_of_sight_height_m", "line_of_sight_height_in", m_to_in)
  if (is.data.frame(res$points)) {
    res$points$x <- res$points$x * m_to_yd
    res$points$y <- res$points$y * m_to_in
    res$points$z <- res$points$z * m_to_in
    if (!is.null(res$points$drop)) res$points$drop <- res$points$drop * m_to_in
    res$points$velocity_magnitude <- res$points$velocity_magnitude * mps_to_fps
    res$points$kinetic_energy <- res$points$kinetic_energy * j_to_ftlb
  }
  if (is.data.frame(res$sampled_points)) {
    res$sampled_points$distance_m <- res$sampled_points$distance_m * m_to_yd
    res$sampled_points$drop_m <- res$sampled_points$drop_m * m_to_in
    res$sampled_points$wind_drift_m <- res$sampled_points$wind_drift_m * m_to_in
    res$sampled_points$velocity_mps <- res$sampled_points$velocity_mps * mps_to_fps
    res$sampled_points$energy_j <- res$sampled_points$energy_j * j_to_ftlb
    names(res$sampled_points)[names(res$sampled_points) == "distance_m"] <- "distance_yd"
    names(res$sampled_points)[names(res$sampled_points) == "drop_m"] <- "drop_in"
    names(res$sampled_points)[names(res$sampled_points) == "wind_drift_m"] <- "wind_drift_in"
    names(res$sampled_points)[names(res$sampled_points) == "velocity_mps"] <- "velocity_fps"
    names(res$sampled_points)[names(res$sampled_points) == "energy_j"] <- "energy_ftlb"
  }
  attr(res, "units") <- "imperial"
  res
}
