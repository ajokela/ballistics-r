#' Create a Mach-keyed Drop Scale Factor (`DsfTable`) handle
#'
#' @param points Optional `data.frame` or list of `{mach, dsf}` points.
#' @return An opaque handle of class `"DsfTableHandle"`.
#' @export
dsf_table <- function(points = NULL) {
  DsfTableHandle$from_points(points)
}

#' Back-solve true muzzle velocity from a downrange chronograph reading
#'
#' @param measured_velocity Measured velocity (m/s in metric, fps in imperial).
#' @param screen_distance_m Distance from muzzle to chronograph screen (meters).
#' @param bc Ballistic coefficient.
#' @param drag_model `"G1"` or `"G7"`.
#' @param mass Bullet mass (kg in metric, grains in imperial).
#' @param diameter Bullet diameter (m in metric, inches in imperial).
#' @param temperature Ambient temperature (C in metric, F in imperial), or `NULL`.
#' @param pressure Station pressure (hPa in metric, inHg in imperial), or `NULL`.
#' @param humidity_pct Relative humidity percent (`0..100`).
#' @param altitude Station altitude (m in metric, ft in imperial).
#' @param bc_segments Optional velocity-BC segments `data.frame`/list.
#' @param units Unit system (`"metric"` or `"imperial"`).
#' @return Named list with `muzzle_velocity_mps` (or `muzzle_velocity_fps`) and `iterations`.
#' @export
correct_chrono_velocity <- function(measured_velocity,
                                    screen_distance_m = 3.0,
                                    bc = 0.5,
                                    drag_model = "G7",
                                    mass = if (match.arg(units) == "imperial") 168 else 0.010886,
                                    diameter = if (match.arg(units) == "imperial") 0.308 else 0.00782,
                                    temperature = NULL,
                                    pressure = NULL,
                                    humidity_pct = 50,
                                    altitude = 0,
                                    bc_segments = NULL,
                                    units = c("metric", "imperial")) {
  units <- match.arg(units)
  v_fps <- if (units == "metric") measured_velocity / 0.3048 else measured_velocity
  m_gr <- if (units == "metric") mass / 0.00006479891 else mass
  d_in <- if (units == "metric") diameter / 0.0254 else diameter
  t_f <- if (is.null(temperature)) NULL else if (units == "metric") temperature * 9 / 5 + 32 else temperature
  p_in <- if (is.null(pressure)) NULL else if (units == "metric") pressure / 33.863886666667 else pressure
  a_ft <- if (units == "metric") altitude / 0.3048 else altitude
  res <- rust_correct_chrono_velocity_fps(
    v_fps, screen_distance_m, bc, drag_model, m_gr, d_in,
    t_f, p_in, humidity_pct, a_ft, bc_segments
  )
  if (units == "metric") {
    res$muzzle_velocity_mps <- res$muzzle_velocity_fps * 0.3048
  }
  res
}

#' Back-solve effective muzzle velocity from a single observed drop (MIL)
#'
#' @param measured_drop_mil Observed drop in MIL.
#' @param range Target range (m in metric, yd in imperial).
#' @param bc Ballistic coefficient.
#' @param drag_model `"G1"` or `"G7"`.
#' @param mass Bullet mass (kg or grains).
#' @param diameter Bullet diameter (m or inches).
#' @param zero_distance Zero range (m or yd).
#' @param sight_height Sight height (m or in; default 0.05 m / 2 in, the CLI's).
#' @param temperature Optional ambient temperature (C or F).
#' @param pressure Optional station pressure (hPa or inHg).
#' @param humidity_pct Relative humidity percent.
#' @param altitude Altitude (m or ft).
#' @param bc_segments Optional velocity-BC segments.
#' @param units Unit system (`"metric"` or `"imperial"`).
#' @return Named list (`TrueVelocityLocalResult`), plus `effective_velocity_mps` in metric mode.
#' @export
true_velocity <- function(measured_drop_mil,
                          range,
                          bc,
                          drag_model = "G7",
                          mass = if (match.arg(units) == "imperial") 168 else 0.010886,
                          diameter = if (match.arg(units) == "imperial") 0.308 else 0.00782,
                          zero_distance = 100,
                          sight_height = if (match.arg(units) == "imperial") 2 else 0.05,
                          temperature = NULL,
                          pressure = NULL,
                          humidity_pct = 50,
                          altitude = 0,
                          bc_segments = NULL,
                          units = c("metric", "imperial")) {
  units <- match.arg(units)
  r_yd <- if (units == "metric") range / 0.9144 else range
  z_yd <- if (units == "metric") zero_distance / 0.9144 else zero_distance
  m_gr <- if (units == "metric") mass / 0.00006479891 else mass
  d_in <- if (units == "metric") diameter / 0.0254 else diameter
  sh_in <- if (units == "metric") sight_height / 0.0254 else sight_height
  t_f <- if (is.null(temperature)) NULL else if (units == "metric") temperature * 9 / 5 + 32 else temperature
  p_in <- if (is.null(pressure)) NULL else if (units == "metric") pressure / 33.863886666667 else pressure
  a_ft <- if (units == "metric") altitude / 0.3048 else altitude
  res <- rust_calculate_true_velocity_local(
    measured_drop_mil, r_yd, bc, drag_model, m_gr, d_in, z_yd, sh_in,
    t_f, p_in, humidity_pct, a_ft, bc_segments
  )
  if (units == "metric") {
    res$effective_velocity_mps <- res$effective_velocity_fps * 0.3048
  }
  res
}

#' Multi-observation joint MV and BC truing
#'
#' @param observations `data.frame(range_yd, drop)`, list of observations, or
#'   character vector of `"range:drop"` strings.
#' @param drop_unit `"mil"`, `"moa"`, or `"in"`.
#' @param bc_input Nominal BC.
#' @param drag_model `"G1"` or `"G7"`.
#' @param mass_gr Bullet weight (grains).
#' @param diameter_in Bullet diameter (inches).
#' @param zero_yd Zero distance (yards).
#' @param sight_in Sight height (inches; default 2, the CLI's).
#' @param temperature_f Optional ambient temperature (F).
#' @param pressure_inhg Optional station pressure (inHg).
#' @param humidity_pct Relative humidity percent.
#' @param altitude_ft Station altitude (ft).
#' @param bc_segments Optional velocity-BC segments.
#' @param dial_cf Scope elevation tracking correction factor (default `1.0`).
#' @param units Unit system for parsing string `observations` (`"imperial"` or `"metric"`).
#' @return Named list (`MultiTruingReport`).
#' @export
multi_observation_truing <- function(observations,
                                     drop_unit = c("mil", "moa", "in"),
                                     bc_input = 0.25,
                                     drag_model = "G7",
                                     mass_gr = 168,
                                     diameter_in = 0.308,
                                     zero_yd = 100,
                                     sight_in = 2,
                                     temperature_f = NULL,
                                     pressure_inhg = NULL,
                                     humidity_pct = 50,
                                     altitude_ft = 0,
                                     bc_segments = NULL,
                                     dial_cf = 1.0,
                                     units = c("imperial", "metric")) {
  drop_unit <- match.arg(drop_unit)
  units <- match.arg(units)
  rust_run_multi_observation_truing(
    observations, drop_unit, bc_input, drag_model, mass_gr, diameter_in,
    zero_yd, sight_in, temperature_f, pressure_inhg, humidity_pct, altitude_ft,
    bc_segments, dial_cf, units
  )
}

#' Compute the recommended MV calibration range window (meters) from Mach 1.2 distance
#'
#' @param mach_1_2_distance_m Distance (m) where velocity drops below Mach 1.2.
#' @return Named list `list(near_m, far_m)`, or `NULL`.
#' @export
mv_calibration_window <- function(mach_1_2_distance_m) {
  rust_mv_calibration_window(mach_1_2_distance_m)
}

#' Compute the DSF truing window start distance (meters) from Mach 0.9 distance
#'
#' @param mach_0_9_distance_m Distance (m) where velocity drops below Mach 0.9.
#' @return Numeric scalar distance in meters, or `NULL`.
#' @export
dsf_window_start <- function(mach_0_9_distance_m) {
  rust_dsf_window_start(mach_0_9_distance_m)
}

#' Discretize a candidate range interval (yards) for truing experiment planning
#'
#' @param start_yd Start range (yd).
#' @param end_yd End range (yd).
#' @param step_yd Step (yd).
#' @return Numeric vector of candidate ranges in yards.
#' @export
discretize_truing_ranges <- function(start_yd, end_yd, step_yd) {
  rust_discretize_truing_range_interval(start_yd, end_yd, step_yd)
}

#' Design an optimal observation-range plan for identifiable MV/BC truing
#'
#' @param request Named list matching `TruingExperimentPlanRequestV1`.
#' @return Named list (`TruingExperimentPlanV1`).
#' @export
plan_truing_experiment <- function(request) {
  rust_plan_truing_experiment(request)
}

#' Bayesian MAP uncertainty-aware joint MV/BC truing with covariance and predictive bands
#'
#' @param request Named list matching `UncertaintyTruingRequestV1`.
#' @return Named list (`UncertaintyTruingReportV1`).
#' @export
uncertainty_truing <- function(request) {
  rust_run_uncertainty_truing(request)
}

#' Back-solve effective crosswind from observed horizontal miss(es)
#'
#' @param request Named list matching `WindTruingRequest`.
#' @param format Optional output format (`NULL` for list, or `"table"`, `"json"`, `"csv"`).
#' @param units Unit system for formatted output (`"metric"` or `"imperial"`).
#' @return Named list (`WindTruingReport`) or formatted string.
#' @export
true_wind <- function(request, format = NULL, units = c("metric", "imperial")) {
  units <- match.arg(units)
  rust_solve_wind_truing(request, format, units)
}

#' Parse a wind-truing observation string (e.g. `"600:-8.5"`)
#'
#' @param spec Observation string `RANGE:RIGHT_IN[:SIGMA]`, as the CLI's `true-wind --miss`:
#'   the range (yd in imperial, m in metric) and the miss to the RIGHT in inches (negative =
#'   left), in both unit systems, with an optional standard deviation in inches.
#' @param units Unit system (`"imperial"` or `"metric"`).
#' @return Named list (`WindObservation`).
#' @export
parse_wind_observation <- function(spec, units = c("imperial", "metric")) {
  units <- match.arg(units)
  rust_parse_wind_observation(spec, units)
}

#' Compute scope tracking correction factor from a tall-target test
#'
#' @param request Named list matching `TallTargetRequestV1` (`dialed`,
#'   `measured`, `range`, `unit`, `metric`).
#' @return Named list (`TallTargetResultV1`).
#' @export
tall_target <- function(request) {
  rust_tall_target(request)
}

#' Derive a Mach-keyed DSF point from an observed drop (`truing_service::derive_dsf_point_v1`)
#'
#' @param request Named list matching `DsfDeriveRequestV1`.
#' @return Named list (`DsfPointResultV1`).
#' @export
derive_dsf_point <- function(request) {
  rust_derive_dsf_point(request)
}

#' Compute a dial/hold/hybrid engagement plan via `truing_service::dial_plan_v1`
#'
#' @param request Named list matching `DialPlanRequestV1`.
#' @return Named list (`DialPlanReportV1`).
#' @export
dial_plan <- function(request) {
  rust_dial_plan(request)
}

#' Solve a trajectory and apply a Mach-keyed DSF table post-correction
#'
#' @param inputs `BallisticInputs` list (SI).
#' @param dsf_points A `data.frame` or list of `{mach, dsf}` points.
#' @param wind Optional `WindConditions` list (SI).
#' @param atmosphere Optional `AtmosphericConditions` list (SI).
#' @param max_range_m Maximum integration range (m).
#' @return An object of class `"ballistics_trajectory"` with DSF-adjusted drops.
#' @export
apply_dsf_trajectory <- function(inputs = ballistic_inputs(),
                                 dsf_points,
                                 wind = NULL,
                                 atmosphere = NULL,
                                 max_range_m = 1500) {
  res <- rust_dsf_apply_to_trajectory(inputs, wind, atmosphere, max_range_m, dsf_points)
  res <- .convert_trajectory_result_units(res, "metric")
  class(res) <- c("ballistics_trajectory", class(res))
  res
}
