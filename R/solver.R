#' Construct a `BallisticInputs` configuration list
#'
#' Creates a named list of ballistic input parameters. Any omitted fields use
#' `ballistics-engine`'s `BallisticInputs::default()` values.
#'
#' @param bc_value Ballistic coefficient (G1, G7, etc.).
#' @param bc_type Drag model (`"G1"`, `"G2"`, `"G5"`, `"G6"`, `"G7"`, `"G8"`,
#'   `"GI"`, `"GS"`, `"RA4"`).
#' @param bullet_mass Bullet mass (kg in metric, grains in imperial).
#' @param muzzle_velocity Muzzle velocity (m/s in metric, fps in imperial).
#' @param bullet_diameter Bullet diameter (m in metric, inches in imperial).
#' @param bullet_length Optional bullet length (m in metric, inches in imperial).
#' @param sight_height Sight height above bore (m in metric, inches in imperial).
#' @param target_distance Target/zero distance (m in metric, yards in imperial).
#' @param muzzle_angle Explicit launch angle in radians.
#' @param shooting_angle Uphill/downhill shooting angle in radians.
#' @param twist_rate Barrel twist rate in inches per turn.
#' @param is_twist_right Logical; `TRUE` for right-hand twist.
#' @param use_rk4 Logical; use RK4 integration.
#' @param use_adaptive_rk45 Logical; use adaptive RK45 integration.
#' @param enable_trajectory_sampling Logical; populate `sampled_points`.
#' @param sample_interval Sampling interval (m in metric, yards in imperial).
#' @param ... Any additional `BallisticInputs` fields (e.g., `enable_coriolis`,
#'   `latitude`, `shot_azimuth`, `cant_angle`, `enable_magnus`,
#'   `enable_advanced_effects`, `use_enhanced_spin_drift`, `enable_wind_shear`,
#'   `wind_shear_model`, `enable_pitch_damping`, `enable_precession_nutation`,
#'   `enable_aerodynamic_jump`, `bc_reference_standard`, `drops_reference`,
#'   `powder_temp_curve`, `bc_segments`, `bc_segments_data`, `custom_drag_table`,
#'   `cd_scale`, `custom_drag_reference`, `sight_offset_lateral_m`,
#'   `zero_poi_vertical_m`, `zero_poi_horizontal_m`, `powder_temp`,
#'   `powder_temp_sensitivity`, `powder_temp_curve`, etc.). A field whose name states a unit
#'   (`*_m`, `*_c`, `*_mps`) is in that unit in both unit systems. In imperial,
#'   `powder_temp` is in °F, `powder_temp_sensitivity` in fps per °F and `powder_temp_curve`
#'   is (°F, fps) pairs; in metric, °C, m/s per °C and (°C, m/s).
#' @return A named list suitable for [solve_trajectory()],
#'   [calculate_zero_angle()], [run_monte_carlo()], and [ballistics_solver()].
#' @export
ballistic_inputs <- function(bc_value = 0.5,
                             bc_type = "G1",
                             bullet_mass = NULL,
                             muzzle_velocity = NULL,
                             bullet_diameter = NULL,
                             bullet_length = NULL,
                             sight_height = NULL,
                             target_distance = NULL,
                             muzzle_angle = NULL,
                             shooting_angle = NULL,
                             twist_rate = NULL,
                             is_twist_right = TRUE,
                             use_rk4 = NULL,
                             use_adaptive_rk45 = NULL,
                             enable_trajectory_sampling = NULL,
                             sample_interval = NULL,
                             ...) {
  args <- list(
    bc_value = bc_value,
    bc_type = bc_type,
    bullet_mass = bullet_mass,
    muzzle_velocity = muzzle_velocity,
    bullet_diameter = bullet_diameter,
    bullet_length = bullet_length,
    sight_height = sight_height,
    target_distance = target_distance,
    muzzle_angle = muzzle_angle,
    shooting_angle = shooting_angle,
    twist_rate = twist_rate,
    is_twist_right = is_twist_right,
    use_rk4 = use_rk4,
    use_adaptive_rk45 = use_adaptive_rk45,
    enable_trajectory_sampling = enable_trajectory_sampling,
    sample_interval = sample_interval
  )
  extra <- list(...)
  out <- c(args, extra)
  out[!vapply(out, is.null, logical(1))]
}

#' Construct a `WindConditions` configuration list
#'
#' @param speed Wind speed (m/s in metric, mph in imperial).
#' @param direction Wind-FROM direction in radians (`0` = headwind, `pi/2` = from right).
#' @param vertical_speed Vertical wind component (m/s in metric, mph in imperial; positive = updraft).
#' @return Named list of wind conditions.
#' @export
wind_conditions <- function(speed = 0, direction = 0, vertical_speed = 0) {
  list(speed = speed, direction = direction, vertical_speed = vertical_speed)
}

#' Construct an `AtmosphericConditions` configuration list
#'
#' Omitted (`NULL`) `temperature` or `pressure` preserves `StationAtmospherePresence`
#' semantics so ICAO standard air at `altitude` is resolved automatically.
#'
#' @param temperature Ambient temperature (C in metric, F in imperial), or `NULL`.
#' @param pressure Absolute station pressure (hPa in metric, inHg in imperial), or `NULL`.
#' @param humidity Relative humidity percent (`0..100`; sensor band `-5..105`).
#' @param altitude Station altitude (m in metric, ft in imperial).
#' @return Named list of atmospheric conditions.
#' @export
atmospheric_conditions <- function(temperature = NULL,
                                   pressure = NULL,
                                   humidity = 50,
                                   altitude = 0) {
  out <- list(
    temperature = temperature,
    pressure = pressure,
    humidity = humidity,
    altitude = altitude
  )
  out[!vapply(out, is.null, logical(1))]
}

#' Create a stateful `BallisticsSolver` handle
#'
#' Wraps `ballistics_engine::TrajectorySolver` in an opaque handle supporting
#' `$set_max_range()`, `$set_time_step()`, `$set_wind_segments()`,
#' `$set_atmo_segments()`, `$solve()`, `$equivalent_horizontal_range()`,
#' `$effective_drag_coefficient()`, `$position_at_range()`,
#' `$observation_at_range()`, and `$sample_observations()`.
#'
#' @param inputs List of ballistic inputs (SI units; see [ballistic_inputs()]).
#' @param wind Optional list of wind conditions (SI units).
#' @param atmosphere Optional list of atmospheric conditions (SI units).
#' @return An external pointer handle of class `"BallisticsSolver"`.
#' @export
ballistics_solver <- function(inputs = ballistic_inputs(),
                              wind = NULL,
                              atmosphere = NULL) {
  BallisticsSolver$new(inputs, wind, atmosphere)
}

#' Solve a ballistic trajectory
#'
#' Runs `ballistics_engine::TrajectorySolver` and returns summary metrics plus
#' a `points` `data.frame` (and `sampled_points` when sampling is enabled).
#'
#' @param inputs List of ballistic inputs (see [ballistic_inputs()]).
#' @param wind Optional list of wind conditions (see [wind_conditions()]).
#' @param atmosphere Optional list of atmospheric conditions (see [atmospheric_conditions()]).
#' @param max_range Optional maximum integration range (m in metric, yd in imperial).
#' @param time_step Optional integration time step in seconds.
#' @param units Unit system: `"metric"` (SI, default) or `"imperial"`.
#' @param auto_zero Logical; if `TRUE` and `inputs$muzzle_angle` is not set,
#'   automatically solves the zero launch angle at `inputs$target_distance`
#'   before integrating. The rifle is zeroed on its line of sight
#'   (`muzzle_height + sight_height`), as the CLI zeroes, unless
#'   `inputs$target_height` gives another zero height in the same frame.
#' @return An object of S3 class `"ballistics_trajectory"`. Its `points` data frame has
#'   `x` (downrange), `y` (height in the solver's frame: the muzzle starts at
#'   `muzzle_height`, 0 by default), `z` (lateral, positive right), and `drop`, the drop
#'   below the line of sight (`line_of_sight_height_m - y`, positive below), the same
#'   quantity as `solve_v1()`'s `drop_m` and the CLI's Drop column. In imperial, `x` is in
#'   yards, `y`, `z`, `drop` and `max_height` are in inches, and every converted field is
#'   named for its unit: `line_of_sight_height_in`, `station_speed_of_sound_fps` and
#'   `mach_1_2_distance_yd` / `mach_1_0_distance_yd` / `mach_0_9_distance_yd`.
#' @param wind_segments Optional downrange wind segments: a `data.frame` or list with
#'   `speed_kmh`, `angle_deg` (wind-FROM, degrees), `until_m` and optional `vertical_mps`.
#'   These keys state their units and are read in them whatever `units` is.
#' @param atmo_segments Optional downrange atmosphere segments with `temperature_c`,
#'   `pressure_hpa`, `humidity_percent` and `until_m`, read in those units whatever `units` is.
#' @export
solve_trajectory <- function(inputs = ballistic_inputs(),
                             wind = NULL,
                             atmosphere = NULL,
                             max_range = NULL,
                             time_step = NULL,
                             wind_segments = NULL,
                             atmo_segments = NULL,
                             units = c("metric", "imperial"),
                             auto_zero = FALSE) {
  units <- match.arg(units)
  inp_si <- .to_si_inputs(inputs, units)
  w_si <- .to_si_wind(wind, units)
  a_si <- .to_si_atmosphere(atmosphere, units)
  mr_m <- if (is.null(max_range)) {
    NULL
  } else if (identical(units, "imperial")) {
    max_range * 0.9144
  } else {
    max_range
  }
  if (isTRUE(auto_zero) && is.null(inp_si$muzzle_angle)) {
    zd <- if (!is.null(inp_si$target_distance)) inp_si$target_distance else 100.0
    # NULL target height = the line of sight (muzzle height + sight height), as the CLI zeroes.
    inp_si$muzzle_angle <- rust_calculate_zero_angle(inp_si, zd, inp_si$target_height, w_si, a_si, FALSE)
    # The engine's `windage_zero_bias_rad`: a zero copied onto separate flight inputs must
    # also steer the launch by the horizontal POI offset and the lateral sight offset, as the
    # CLI and WASM auto-zero do; the elevation angle cannot carry it.
    bias_m <- (inp_si$zero_poi_horizontal_m %||% 0) + (inp_si$sight_offset_lateral_m %||% 0)
    if (bias_m != 0 && zd > 0) {
      inp_si$azimuth_angle <- (inp_si$azimuth_angle %||% 0) + bias_m / zd
    }
  }
  res <- rust_solve_trajectory(inp_si, w_si, a_si, mr_m, time_step, wind_segments, atmo_segments)
  res <- .convert_trajectory_result_units(res, units)
  class(res) <- c("ballistics_trajectory", class(res))
  res
}

#' Build an explicit-SI `SolveRequestV1` list
#'
#' Convenience constructor populating all required top-level v1 blocks
#' (`schema_version`, `projectile`, `rifle`, `shot`, `atmosphere`, `wind`,
#' `solver`, `effects`, `sampling`) for [solve_v1()], [error_budget()],
#' [explain_difference()], [tolerance_envelope()], and `perturbation_*()`.
#'
#' @param mass_kg Projectile mass (kg).
#' @param diameter_m Projectile diameter (m).
#' @param drag_model Reference drag model string (e.g. `"g7"`, `"g1"`).
#' @param ballistic_coefficient Ballistic coefficient.
#' @param muzzle_velocity_mps Muzzle velocity (m/s).
#' @param max_range_m Maximum integration range (m).
#' @param zero_distance_m Zero range (m).
#' @param sight_height_m Sight height above bore (m).
#' @param twist_rate_m_per_turn Optional barrel twist (m/turn).
#' @param twist_direction `"right"` or `"left"`.
#' @param length_m Optional projectile length (m).
#' @param atmosphere Named list for `AtmosphereV1` (SI: `temperature_k`, `pressure_pa`,
#'   `relative_humidity` in `0..1`, `altitude_m`).
#' @param wind Named list for `WindV1` (`speed_mps`, `direction_from_rad`,
#'   `vertical_speed_mps`, or `segments`).
#' @param solver Named list for `SolverV1` (`method`, `time_step_s`).
#' @param effects Named list for `EffectsV1`.
#' @param sampling Named list for `SamplingV1` (`interval_m`).
#' @return Named list ready for [solve_v1()].
#' @export
solve_request_v1 <- function(mass_kg = 0.010886,
                             diameter_m = 0.0078232,
                             drag_model = "g7",
                             ballistic_coefficient = 0.243,
                             muzzle_velocity_mps = 807.72,
                             max_range_m = 1000.0,
                             zero_distance_m = 100.0,
                             sight_height_m = 0.05,
                             twist_rate_m_per_turn = 0.254,
                             twist_direction = "right",
                             length_m = NULL,
                             atmosphere = list(
                               temperature_k = 288.15,
                               pressure_pa = 101325.0,
                               relative_humidity = 0.5,
                               altitude_m = 0.0
                             ),
                             wind = as_json_object(),
                             solver = as_json_object(),
                             effects = as_json_object(),
                             sampling = list(interval_m = 100.0)) {
  proj <- list(
    mass_kg = mass_kg,
    diameter_m = diameter_m,
    length_m = length_m,
    drag_model = toupper(drag_model),
    ballistic_coefficient = ballistic_coefficient
  )
  proj <- proj[!vapply(proj, is.null, logical(1))]
  rifle <- list(
    muzzle_velocity_mps = muzzle_velocity_mps,
    sight_height_m = sight_height_m,
    twist_rate_m_per_turn = twist_rate_m_per_turn,
    twist_direction = twist_direction
  )
  rifle <- rifle[!vapply(rifle, is.null, logical(1))]
  shot <- list(
    max_range_m = max_range_m,
    zero_distance_m = zero_distance_m
  )
  shot <- shot[!vapply(shot, is.null, logical(1))]
  list(
    schema_version = 1L,
    projectile = proj,
    rifle = rifle,
    shot = shot,
    atmosphere = atmosphere,
    wind = wind,
    solver = solver,
    effects = effects,
    sampling = sampling
  )
}

#' Decode and validate a `solve-json` v1 request
#'
#' @param request Named R list or JSON string conforming to `SolveRequestV1`.
#' @return Validated request list, or a `SolveErrorEnvelopeV1` list on error.
#' @export
decode_solve_request_v1 <- function(request) {
  rust_decode_solve_request_v1(request)
}

#' Solve a trajectory using the versioned explicit-SI `solve_v1` contract
#'
#' @param request Named R list or JSON string conforming to `SolveRequestV1`.
#' @param return_envelope Logical; if `TRUE`, returns the `SolveErrorEnvelopeV1`
#'   list on failure instead of raising an R error.
#' @return Named list representing `SolveSuccessV1`: `samples` is a `data.frame` (one row
#'   per sample; `flags` is a list column) and `resolved_request` is tagged as resolved (see
#'   [as_resolved_request()]).
#' @export
solve_v1 <- function(request, return_envelope = FALSE) {
  res <- rust_solve_v1(request, isTRUE(return_envelope))
  if (identical(res$status, "ok") && is.list(res$samples) && length(res$samples) > 0L &&
      !is.data.frame(res$samples)) {
    res$samples <- .v1_samples_df(res$samples)
  }
  if (is.list(res$resolved_request)) {
    res$resolved_request <- as_resolved_request(res$resolved_request)
  }
  res
}

#' Calculate the zero launch angle (radians)
#'
#' @param inputs Ballistic inputs list.
#' @param target_distance Target distance (m in metric, yd in imperial).
#' @param target_height Zero target height in the engine's sight-line frame (m in metric,
#'   in in imperial), measured from the same datum as `inputs$muzzle_height`. `NULL` (the
#'   default) zeroes on the line of sight, `muzzle_height + sight_height`, as the CLI does;
#'   `0` would be the bore line, one sight height low.
#' @param wind Optional wind conditions list.
#' @param atmosphere Optional atmospheric conditions list.
#' @param resolved Logical; if `TRUE`, treats `atmosphere` as already resolved.
#' @param units Unit system (`"metric"` or `"imperial"`).
#' @return Numeric scalar zero angle in radians.
#' @export
calculate_zero_angle <- function(inputs = ballistic_inputs(),
                                 target_distance = 100,
                                 target_height = NULL,
                                 wind = NULL,
                                 atmosphere = NULL,
                                 resolved = FALSE,
                                 units = c("metric", "imperial")) {
  units <- match.arg(units)
  inp_si <- .to_si_inputs(inputs, units)
  w_si <- .to_si_wind(wind, units)
  a_si <- .to_si_atmosphere(atmosphere, units)
  td_m <- if (identical(units, "imperial")) target_distance * 0.9144 else target_distance
  th_m <- .to_si_height(target_height, units)
  rust_calculate_zero_angle(inp_si, td_m, th_m, w_si, a_si, isTRUE(resolved))
}

#' Find near and far zero crossing distances from a launch angle
#'
#' @param inputs Ballistic inputs list.
#' @param zero_angle_rad Launch angle in radians.
#' @param target_height Zero target height in the engine's sight-line frame (m in metric,
#'   in in imperial), measured from the same datum as `inputs$muzzle_height`. `NULL` (the
#'   default) finds the line-of-sight crossings, `muzzle_height + sight_height`, as the CLI does;
#'   `0` would find the bore-line crossings.
#' @param wind Optional wind conditions list.
#' @param atmosphere Optional atmospheric conditions list.
#' @param resolved Logical; treat atmosphere as already resolved.
#' @param units Unit system (`"metric"` or `"imperial"`).
#' @return Named list with the near and far zero crossings: `near_m` and `far_m` in metric,
#'   `near_yd` and `far_yd` in imperial (`NULL` when there is no such crossing).
#' @export
calculate_zero_range <- function(inputs = ballistic_inputs(),
                                 zero_angle_rad,
                                 target_height = NULL,
                                 wind = NULL,
                                 atmosphere = NULL,
                                 resolved = FALSE,
                                 units = c("metric", "imperial")) {
  units <- match.arg(units)
  inp_si <- .to_si_inputs(inputs, units)
  w_si <- .to_si_wind(wind, units)
  a_si <- .to_si_atmosphere(atmosphere, units)
  th_m <- .to_si_height(target_height, units)
  res <- rust_calculate_zero_range_from_angle(
    inp_si, zero_angle_rad, th_m, w_si, a_si, isTRUE(resolved)
  )
  if (identical(units, "imperial")) {
    return(list(
      near_yd = if (is.null(res$near_m)) NULL else res$near_m / 0.9144,
      far_yd = if (is.null(res$far_m)) NULL else res$far_m / 0.9144
    ))
  }
  res
}

#' Estimate ballistic coefficient from observed drop or velocity data
#'
#' @param velocity Muzzle velocity (m/s in metric, fps in imperial).
#' @param mass Bullet mass (kg in metric, grains in imperial).
#' @param diameter Bullet diameter (m in metric, inches in imperial).
#' @param points 2-column `data.frame`, matrix, or list of `(distance, drop)` or
#'   `(distance, velocity)` pairs (in SI meters & m/s for metric, or yards &
#'   inches/fps for imperial).
#' @param drag_model Drag model string (default `"G7"`).
#' @param mode Fit mode: `"drop"` or `"velocity"`.
#' @param atmosphere Optional atmospheric conditions list.
#' @param zero_range Optional zero range (m in metric, yd in imperial).
#' @param sight_height Sight height above bore (m in metric, in in imperial).
#' @param units Unit system (`"metric"` or `"imperial"`).
#' @return Named list with `bc`, `rms_error`, `drag_model`, `mode`, `at_bound`.
#' @export
estimate_bc <- function(velocity,
                        mass,
                        diameter,
                        points,
                        drag_model = "G7",
                        mode = c("drop", "velocity"),
                        atmosphere = NULL,
                        zero_range = NULL,
                        sight_height = if (match.arg(units) == "imperial") 2 else 0.05,
                        units = c("metric", "imperial")) {
  units <- match.arg(units)
  mode <- match.arg(mode)
  a_si <- .to_si_atmosphere(atmosphere, units)
  if (identical(units, "imperial")) {
    velocity <- velocity * 0.3048
    mass <- mass * 0.00006479891
    diameter <- diameter * 0.0254
    sight_height <- sight_height * 0.0254
    if (!is.null(zero_range)) zero_range <- zero_range * 0.9144
    # A list of (range, value) pairs is rows, not columns.
    pts_df <- as.data.frame(do.call(rbind, .as_pairs(points)))
    pts_df[[1]] <- as.double(pts_df[[1]]) * 0.9144
    pts_df[[2]] <- if (mode == "drop") {
      as.double(pts_df[[2]]) * 0.0254
    } else {
      as.double(pts_df[[2]]) * 0.3048
    }
    points <- pts_df
  }
  rust_estimate_bc_fit(
    velocity, mass, diameter, points, drag_model, mode, a_si, zero_range, sight_height
  )
}

#' Interpolate a measured powder temperature-to-velocity curve
#'
#' @param curve 2-column `data.frame` or matrix of `(temperature_c, velocity_mps)`.
#' @param temps_c Numeric vector of query temperatures in Celsius.
#' @return Numeric vector of interpolated muzzle velocities (m/s).
#' @export
interpolate_powder_curve <- function(curve, temps_c) {
  rust_interpolate_powder_temp_curve(curve, as.double(temps_c))
}

#' Parse a powder temperature sweep specification
#'
#' @param spec Sweep string `"START:END:STEP"` (e.g. `"0:100:10"`), as the CLI's
#'   `--powder-sweep`.
#' @return Numeric vector of temperatures.
#' @export
parse_powder_sweep <- function(spec) {
  rust_parse_powder_sweep(spec)
}

#' Resolve powder-temperature-adjusted muzzle velocity (m/s)
#'
#' @param base_velocity_mps Base muzzle velocity (m/s).
#' @param ambient_temp_c Ambient air temperature (C).
#' @param use_powder_sensitivity Logical; enable linear powder sensitivity model.
#' @param powder_temp_sensitivity Linear slope (m/s per degree C).
#' @param powder_ref_temp_c Reference powder temperature (C).
#' @param powder_temp_curve Optional 2-column `(temp_c, velocity_mps)` curve.
#' @param powder_curve_temp_c Optional explicit powder temperature (C) for curve lookup.
#' @return Adjusted muzzle velocity in m/s.
#' @export
resolve_powder_velocity <- function(base_velocity_mps,
                                    ambient_temp_c,
                                    use_powder_sensitivity = FALSE,
                                    powder_temp_sensitivity = 0,
                                    powder_ref_temp_c = 21.11111111111111,
                                    powder_temp_curve = NULL,
                                    powder_curve_temp_c = NULL) {
  rust_resolve_powder_adjusted_velocity(
    base_velocity_mps,
    ambient_temp_c,
    isTRUE(use_powder_sensitivity),
    powder_temp_sensitivity,
    powder_ref_temp_c,
    powder_temp_curve,
    powder_curve_temp_c
  )
}

#' Fast fixed-step trajectory integration
#'
#' Exposes `ballistics_engine::fast_trajectory::fast_integrate` and
#' `fast_integrate_with_segments`.
#'
#' @param inputs Ballistic inputs list (SI).
#' @param initial_state Length-6 numeric vector `c(x, y, z, vx, vy, vz)` (m, m/s).
#' @param t_span Length-2 numeric vector `c(t_start, t_end)` (s).
#' @param horiz_m Target horizontal range (m).
#' @param vert_m Target vertical height (m). Not read by the engine's fast integrator (only the
#'   horizontal target range ends the flight); kept for compatibility.
#' @param atmosphere Optional atmosphere list (station or uniform).
#' @param wind_segments Optional wind segments `data.frame`/list.
#' @param atmo_segments Optional downrange atmosphere segments `data.frame`/list.
#' @param query_times Optional numeric vector of query times (s) for dense interpolation.
#' @return List with `success`, `trajectory` (`data.frame`), `t_events`, and `interpolated`.
#' @export
fast_integrate <- function(inputs = ballistic_inputs(),
                           initial_state,
                           t_span = c(0, 10),
                           horiz_m = 1000,
                           vert_m = 0,
                           atmosphere = NULL,
                           wind_segments = NULL,
                           atmo_segments = NULL,
                           query_times = NULL) {
  rust_fast_integrate(
    inputs, as.double(initial_state), t_span[1], t_span[2],
    horiz_m, vert_m, atmosphere, wind_segments, atmo_segments, query_times
  )
}

#' Compute aerodynamic-jump launch-angle offset (radians)
#'
#' @param inputs Ballistic inputs list (SI).
#' @param atmosphere Optional atmosphere list.
#' @return Numeric scalar launch angle offset in radians.
#' @export
aerodynamic_jump_launch_offset <- function(inputs = ballistic_inputs(), atmosphere = NULL) {
  rust_aerodynamic_jump_launch_offset_rad(inputs, atmosphere)
}

#' Low-level ODE trajectory integration (RK4 / RK45 / Euler)
#'
#' Exposes `ballistics_engine::trajectory_integration::try_integrate_trajectory`.
#'
#' @param initial_state Length-6 numeric vector `c(x, y, z, vx, vy, vz)`.
#' @param t_span Length-2 numeric vector `c(t_start, t_end)`.
#' @param params Named list of `TrajectoryParams` fields (`mass_kg`, `bc`,
#'   `drag_model`, `wind_segments`, `atmosphere`, `target_distance_m`, etc.).
#' @param method Integrator method: `"RK45"`, `"RK4"`, or `"Euler"`.
#' @param tolerance Relative/absolute error tolerance for adaptive RK45.
#' @param max_step Maximum integration step size (s).
#' @return A `data.frame` with columns `t, x, y, z, vx, vy, vz`.
#' @export
integrate_trajectory <- function(initial_state,
                                 t_span = c(0, 5),
                                 params = list(),
                                 method = c("RK45", "RK4", "Euler"),
                                 tolerance = 1e-6,
                                 max_step = 0.01) {
  method <- match.arg(method)
  rust_integrate_trajectory(
    as.double(initial_state), t_span[1], t_span[2], params, method, tolerance, max_step
  )
}

#' Compute instantaneous 6-DOF equations-of-motion derivatives
#'
#' @param pos Length-3 numeric vector `c(x, y, z)` (m).
#' @param vel Length-3 numeric vector `c(vx, vy, vz)` (m/s).
#' @param inputs Ballistic inputs list (SI).
#' @param wind_vector Optional length-3 wind vector (m/s).
#' @param atmosphere Optional atmosphere list.
#' @param bc_used Effective ballistic coefficient to apply.
#' @param omega_vector Optional Earth rotation vector (rad/s).
#' @param time_s Flight time (s).
#' @param atmo_segments Optional downrange atmosphere segments.
#' @return Length-6 numeric vector `c(vx, vy, vz, ax, ay, az)`.
#' @export
compute_derivatives <- function(pos,
                                vel,
                                inputs = ballistic_inputs(),
                                wind_vector = NULL,
                                atmosphere = NULL,
                                bc_used = inputs$bc_value %||% 0.5,
                                omega_vector = NULL,
                                time_s = 0,
                                atmo_segments = NULL) {
  rust_compute_derivatives(
    as.double(pos), as.double(vel), inputs, wind_vector, atmosphere,
    bc_used, omega_vector, time_s, atmo_segments
  )
}

#' Interpolate Mach-keyed BC segments
#'
#' @param mach Numeric vector of Mach numbers.
#' @param segments 2-column `data.frame` or matrix of `(mach, bc)`.
#' @param inputs Optional `BallisticInputs` list.
#' @return Numeric vector of interpolated BCs.
#' @export
derivatives_interpolated_bc <- function(mach, segments, inputs = NULL) {
  rust_derivatives_interpolated_bc(as.double(mach), segments, inputs)
}

#' Sample a solved state trajectory at regular distance intervals
#'
#' @param trajectory A `data.frame` or list containing `t` (or `times`), `x`, `y`,
#'   `z`, `vx`, `vy`, `vz`.
#' @param outputs Named list of `TrajectoryOutputs` (`target_distance_horiz_m`,
#'   `target_vertical_height_m`, `time_of_flight_s`, `max_ord_dist_horiz_m`,
#'   `sight_height_m`).
#' @param step_m Distance step size in meters.
#' @param mass_kg Projectile mass in kg.
#' @return A `data.frame` of sampled trajectory points with flags.
#' @export
sample_trajectory <- function(trajectory, outputs = list(), step_m = 50, mass_kg = 0.01) {
  rust_sample_trajectory(trajectory, outputs, step_m, mass_kg)
}
