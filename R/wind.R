#' Create a downrange segmented `WindSock` handle
#'
#' @param segments A `data.frame` or list of wind segments (`speed_kmh`,
#'   `angle_deg`, `until_m`, optional `vertical_mps`).
#' @return An opaque handle of class `"WindSockHandle"`.
#' @export
wind_sock <- function(segments) {
  WindSockHandle$new(segments)
}

#' Create a 3D `WindField` handle (`constant`, `profile`, `log`, or `ekman`)
#'
#' @param type One of `"constant"`, `"profile"`, `"log"`, `"ekman"`.
#' @param ... Parameters for the selected wind field:
#'   - `"constant"`: `wx`, `wy`, `wz` (m/s).
#'   - `"profile"`: `levels` (`data.frame` with `altitude_m`, `speed_mps`, `direction_from_deg`).
#'   - `"log"`: `reference_speed_mps`, `reference_height_m`, `roughness_m`, `direction_from_deg`.
#'   - `"ekman"`: `geostrophic_mps`, `latitude_deg`, `eddy_viscosity_m2s`, `direction_from_deg`.
#' @param height_offset_m Optional vertical height offset (m) wrapped via `HeightOffset`.
#' @return An opaque handle of class `"WindFieldHandle"`.
#' @export
wind_field <- function(type = c("constant", "profile", "log", "ekman"),
                       ...,
                       height_offset_m = NULL) {
  type <- match.arg(type)
  args <- list(...)
  handle <- switch(
    type,
    constant = WindFieldHandle$constant(args$wx %||% 0, args$wy %||% 0, args$wz %||% 0),
    profile = WindFieldHandle$profile(args$levels),
    log = WindFieldHandle$log_profile(
      args$reference_speed_mps, args$reference_height_m,
      args$roughness_m, args$direction_from_deg
    ),
    ekman = WindFieldHandle$ekman_profile(
      args$geostrophic_mps, args$latitude_deg,
      args$eddy_viscosity_m2s, args$direction_from_deg
    )
  )
  if (!is.null(height_offset_m)) {
    handle <- handle$with_height_offset(height_offset_m)
  }
  handle
}

#' Convert wind speed, direction (radians), and vertical speed to a 3D wind vector
#'
#' @param speed_mps Horizontal wind speed (m/s).
#' @param direction_rad Wind-FROM direction in radians (`0` = headwind, `pi/2` = from right).
#' @param vertical_mps Vertical wind component (m/s; positive = updraft).
#' @return Length-3 numeric vector `c(wx, wy, wz)` (m/s).
#' @export
wind_vector <- function(speed_mps, direction_rad, vertical_mps = 0) {
  rust_wind_vector(speed_mps, direction_rad, vertical_mps)
}

#' Validate a table/list of wind segments
#'
#' @param segments A `data.frame` or list of wind segments.
#' @return `TRUE` if valid; raises an error otherwise.
#' @export
validate_wind_segments <- function(segments) {
  rust_validate_wind_segments(segments)
}

#' Parse a CLI-style wind segment specification string
#'
#' @param spec Wind segment string, `SPEED:ANGLE:UNTIL[:VERTICAL]`, as the CLI's `--wind-segment`
#'   (e.g. `"10:90:500"`, `"10:3oc:500"`, `"10:10h30:500:1"`). The angle is degrees or a clock
#'   position (`3oc`, `10h30`).
#' @param imperial Logical; interpret speed/distance in imperial units (mph/yd).
#' @return Named list with `speed_kmh`, `angle_deg`, `until_m`, `vertical_mps`,
#'   `has_explicit_vertical` (a 4th, vertical field was given) and `angle_was_clock` (the
#'   angle was written as a clock position).
#' @export
parse_wind_segment <- function(spec, imperial = FALSE) {
  rust_parse_wind_segment(spec, isTRUE(imperial))
}

#' Parse a wind direction token (degrees, or a clock position like `"3oc"` or `"10h30"`)
#'
#' @param token Direction string.
#' @param standalone Logical; use standalone parser rules.
#' @return Named list with `degrees` and `was_clock`.
#' @export
parse_wind_direction <- function(token, standalone = FALSE) {
  rust_parse_wind_direction(token, isTRUE(standalone))
}

#' Convert a compass wind bearing to shooter-relative angle
#'
#' @param bearing Compass wind-FROM bearing (degrees or radians).
#' @param shot_azimuth Shot compass bearing (degrees or radians).
#' @param radians Logical; `TRUE` if inputs/output are radians, `FALSE` for degrees.
#' @return Shooter-relative wind-FROM angle.
#' @export
compass_to_shooter_bearing <- function(bearing, shot_azimuth, radians = FALSE) {
  rust_compass_bearing_to_shooter_relative(bearing, shot_azimuth, isTRUE(radians))
}

#' Boundary-layer wind-shear speed ratio vs. height above launch
#'
#' @param height_rel_launch_m Numeric vector of heights relative to launch (m).
#' @param model One of `"none"`, `"logarithmic"`, `"power_law"`, `"ekman_spiral"`,
#'   `"custom_layers"`.
#' @return Numeric vector of wind-speed scaling ratios.
#' @export
boundary_layer_speed_ratio <- function(height_rel_launch_m,
                                       model = c("logarithmic", "power_law", "ekman_spiral", "none", "custom_layers")) {
  model <- match.arg(model)
  rust_boundary_layer_speed_ratio(as.double(height_rel_launch_m), model)
}

#' Evaluate a `WindShearProfile` across altitudes
#'
#' @param profile Named list describing `WindShearProfile` (`model`,
#'   `surface_wind`, `reference_height`, `roughness_length`, `power_exponent`,
#'   `geostrophic_wind`, `custom_layers`).
#' @param altitudes_m Numeric vector of altitudes (m).
#' @return A `data.frame` with columns `altitude_m, wx, wy, wz`.
#' @export
wind_shear_at_altitude <- function(profile, altitudes_m) {
  rust_wind_shear_at_altitude(profile, as.double(altitudes_m))
}

#' Compute the 3D wind vector at a 3D projectile position with optional wind shear
#'
#' @param position Length-3 numeric vector `c(x, y, z)` (m).
#' @param wind_segments Wind segments `data.frame`/list.
#' @param enable_wind_shear Logical; apply boundary-layer wind shear.
#' @param wind_shear_model Model name: `"logarithmic"` (or `"log"`), `"power_law"` (or
#'   `"power"`), `"ekman_spiral"`, `"custom_layers"` or `"none"`, any case. Any other name is
#'   an error (the engine itself would fly it as no shear).
#' @param shooter_altitude_m Site altitude (m).
#' @return Length-3 numeric wind vector (m/s).
#' @export
wind_at_position <- function(position,
                             wind_segments,
                             enable_wind_shear = FALSE,
                             wind_shear_model = "logarithmic",
                             shooter_altitude_m = 0) {
  rust_wind_at_position(
    as.double(position), wind_segments, isTRUE(enable_wind_shear),
    wind_shear_model, shooter_altitude_m
  )
}

#' Evaluate `WindShearWindSock` at a 3D position
#'
#' @param segments_mps `data.frame(speed_mps, angle_deg, until_m)`.
#' @param shear_profile Optional `WindShearProfile` list.
#' @param shooter_altitude_m Site altitude (m).
#' @param position Length-3 position vector `c(x, y, z)` (m).
#' @return Length-3 numeric wind vector (m/s).
#' @export
wind_shear_sock_vector <- function(segments_mps,
                                   shear_profile = NULL,
                                   shooter_altitude_m = 0,
                                   position = c(0, 0, 0)) {
  rust_wind_shear_sock_vector(segments_mps, shear_profile, shooter_altitude_m, as.double(position))
}

#' Parse a named wind-scenario set document
#'
#' @param text JSON/text wind-scenario set specification.
#' @param units Unit system (`"metric"` or `"imperial"`).
#' @return Parsed `WindScenarioSetV1` list.
#' @export
parse_wind_scenario_set <- function(text, units = c("metric", "imperial")) {
  units <- match.arg(units)
  rust_parse_wind_scenario_set(text, units)
}

#' Parse a target specification string (e.g. `"rect:18x30"`, `"circle:10"`)
#'
#' @param spec Target specification string, as the CLI's `hold-corridor --target`:
#'   `rect:WIDTHxHEIGHT` or `circle:DIAMETER`, in inches for imperial and cm for metric.
#' @param units Unit system (`"metric"` or `"imperial"`).
#' @return Parsed `TargetSpec` list.
#' @export
parse_target_spec <- function(spec, units = c("metric", "imperial")) {
  units <- match.arg(units)
  rust_parse_target_spec(spec, units)
}

#' Solve robust minimax hold corridors across named segmented-wind scenarios
#'
#' @param scenarios A parsed `WindScenarioSetV1` list or raw scenario JSON text.
#' @param ranges_m Numeric vector of target ranges in meters.
#' @param target Optional `TargetSpec` list or spec string (e.g. `"rect:18x30"`, inches in
#'   imperial, cm in metric).
#' @param load Named list describing `CorridorLoad` (`muzzle_velocity_mps`, `bc`,
#'   `drag_model`, `mass_kg`, `diameter_m`, `zero_distance_m`, `sight_height_m`,
#'   atmosphere fields `temperature_c`, `pressure_hpa`, `humidity_pct`, `altitude_m`), in SI.
#'   Omitted fields take `hold-corridor`'s defaults: drag model G1 and a sight height of
#'   2 in (imperial) or 50 mm (metric). A typed temperature or pressure flies as typed at
#'   altitude; an omitted one is the standard atmosphere at `altitude_m`.
#' @param format Optional output format (`NULL` for structured R list, or
#'   `"table"` / `"json"` for formatted text).
#' @param units Unit system (`"metric"` or `"imperial"`).
#' @return Structured `RobustHoldReportV1` list, or formatted string if `format` is set.
#' @export
solve_robust_hold <- function(scenarios,
                              ranges_m,
                              target = NULL,
                              load = list(),
                              format = NULL,
                              units = c("metric", "imperial")) {
  units <- match.arg(units)
  rust_solve_robust_hold(scenarios, as.double(ranges_m), target, load, format, units)
}
