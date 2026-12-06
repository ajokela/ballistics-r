#' Create a streaming `Welford` mean/variance accumulator handle
#'
#' @return An opaque handle of class `"WelfordHandle"`.
#' @export
welford <- function() {
  WelfordHandle$new()
}

#' Create an anytime-valid `BernoulliConfidenceSequence` handle
#'
#' @param level Confidence level: `"p90"`, `"p95"` (default), or `"p99"`.
#' @return An opaque handle of class `"ConfidenceSeqHandle"`.
#' @export
confidence_sequence <- function(level = c("p95", "p90", "p99")) {
  level <- match.arg(level)
  ConfidenceSeqHandle$new(level)
}

#' Run a Monte Carlo ballistic dispersion simulation
#'
#' @param inputs Base `BallisticInputs` list (see [ballistic_inputs()]).
#' @param wind Optional base `WindConditions` list.
#' @param atmosphere Optional base `AtmosphericConditions` list.
#' @param params Named list of `MonteCarloParams` (`num_simulations`,
#'   `velocity_std_dev`, `angle_std_dev`, `bc_std_dev`, `wind_speed_std_dev`,
#'   `target_distance`, `base_wind_speed`, `base_wind_direction`,
#'   `azimuth_std_dev`). The base wind may be given here or as `wind`, not both.
#'
#' The launch geometry is the CLI's `monte-carlo` one (and the WEZ's): the bore 1.5 m above
#' the ground and the ground at 0, unless `inputs` sets `muzzle_height` /
#' `ground_threshold`. Results are in SI units whatever `units` is (`units` converts the
#' inputs and `hit_radius`).
#' @param wind_direction_std_dev Standard deviation of wind direction (radians).
#' @param seed Optional integer RNG seed for reproducibility.
#' @param hit_radius Circular hit-zone radius (m in metric, in in imperial).
#' @param units Unit system (`"metric"` or `"imperial"`).
#' @return An object of S3 class `"ballistics_mc"`.
#' @export
run_monte_carlo <- function(inputs = ballistic_inputs(),
                            wind = NULL,
                            atmosphere = NULL,
                            params = list(num_simulations = 500, velocity_std_dev = 3.0),
                            wind_direction_std_dev = 0,
                            seed = NULL,
                            hit_radius = if (match.arg(units) == "imperial") 11.811 else 0.3,
                            units = c("metric", "imperial")) {
  units <- match.arg(units)
  inp_si <- .to_si_inputs(inputs, units)
  w_si <- .to_si_wind(wind, units)
  a_si <- .to_si_atmosphere(atmosphere, units)
  p_si <- params
  hr_m <- hit_radius
  if (identical(units, "imperial")) {
    if (!is.null(p_si$velocity_std_dev)) p_si$velocity_std_dev <- p_si$velocity_std_dev * 0.3048
    if (!is.null(p_si$wind_speed_std_dev)) p_si$wind_speed_std_dev <- p_si$wind_speed_std_dev * 0.44704
    if (!is.null(p_si$base_wind_speed)) p_si$base_wind_speed <- p_si$base_wind_speed * 0.44704
    if (!is.null(p_si$target_distance)) p_si$target_distance <- p_si$target_distance * 0.9144
    hr_m <- hit_radius * 0.0254
  }
  res <- rust_run_monte_carlo(inp_si, w_si, a_si, p_si, wind_direction_std_dev, seed, hr_m)
  attr(res, "units") <- units
  class(res) <- c("ballistics_mc", class(res))
  res
}

#' Run an adaptive-stopping seeded Monte Carlo simulation
#'
#' Stops early once the anytime-valid Bernoulli confidence sequence half-width
#' reaches `convergence$target_half_width`.
#'
#' @param inputs Base `BallisticInputs` list (SI).
#' @param wind Optional base `WindConditions` list (SI).
#' @param atmosphere Optional base `AtmosphericConditions` list (SI).
#' @param params `MonteCarloParams` list (SI).
#' @param convergence Named list with `level` (`"p90"`/`"p95"`/`"p99"`),
#'   `target_half_width`, `min_samples`, `max_samples`, `batch_size`.
#' @param hit_radius_m Target hit radius in meters.
#' @param seed RNG seed.
#' @return Named list representing `AdaptiveMcReportV1`.
#' @export
run_monte_carlo_adaptive <- function(inputs = ballistic_inputs(),
                                     wind = NULL,
                                     atmosphere = NULL,
                                     params = list(velocity_std_dev = 3.0),
                                     convergence = list(
                                       level = "p95",
                                       target_half_width = 0.05,
                                       min_samples = 50,
                                       max_samples = 2000,
                                       batch_size = 50
                                     ),
                                     hit_radius_m = 0.3,
                                     seed = 42) {
  rust_run_monte_carlo_adaptive(inputs, wind, atmosphere, params, convergence, hit_radius_m, seed)
}

#' Single-shot Monte Carlo kernel evaluation (`monte_carlo::solve_trajectory_for_monte_carlo`)
#'
#' @param inputs `BallisticInputs` list (SI).
#' @param atmosphere Optional `AtmosphericConditions` list (SI).
#' @return Named list (`TrajectoryOutput`: `drop`, `wind_drift`, `time`,
#'   `velocity`, `energy`, `mach`, `spin_drift`, `distance`).
#' @export
solve_trajectory_mc <- function(inputs = ballistic_inputs(), atmosphere = NULL) {
  rust_solve_trajectory_for_monte_carlo(inputs, atmosphere)
}

#' Circular Error Probable (CEP, 50% radius) from 2D impact coordinates
#'
#' @param wind_drift Numeric vector of lateral impacts.
#' @param drop Numeric vector of vertical impacts.
#' @return Numeric scalar CEP.
#' @export
calculate_cep <- function(wind_drift, drop) {
  rust_calculate_cep(as.double(wind_drift), as.double(drop))
}

#' 95% confidence ellipse from 2D impact coordinates
#'
#' @param wind_drift Numeric vector of lateral impacts.
#' @param drop Numeric vector of vertical impacts.
#' @return Named list with `center_x`, `center_y`, `semi_major`, `semi_minor`, `angle_rad`.
#' @export
confidence_ellipse <- function(wind_drift, drop) {
  rust_calculate_confidence_ellipse(as.double(wind_drift), as.double(drop))
}

#' Subsample 2D Monte Carlo impact points for plotting
#'
#' @param wind_drift Numeric vector of lateral impacts.
#' @param drop Numeric vector of vertical impacts.
#' @param max_points Maximum number of points to return.
#' @return A `data.frame` with columns `wind_drift` and `drop`.
#' @export
sample_points_for_viz <- function(wind_drift, drop, max_points = 500) {
  rust_sample_points_for_visualization(as.double(wind_drift), as.double(drop), max_points)
}

#' Linear-interpolated percentile over a sorted numeric vector
#'
#' @param sorted_values Sorted numeric vector.
#' @param p Probability in `[0, 1]` (as [stats::quantile()]'s `probs`): `0.5` is the median.
#' @return Numeric scalar percentile.
#' @export
mc_percentile <- function(sorted_values, p) {
  if (!is.numeric(p) || length(p) != 1L || is.na(p) || p < 0 || p > 1) {
    stop("p is a probability in [0, 1] (0.5 = the median), not a percent")
  }
  rust_mc_percentile(as.double(sorted_values), p)
}

#' Fixed-sample Wilson score confidence interval for a binomial proportion
#'
#' @param successes Number of hits/successes.
#' @param trials Total number of trials.
#' @param level Confidence level (`"p90"`, `"p95"`, `"p99"`).
#' @return Length-2 numeric vector `c(lower, upper)`.
#' @export
wilson_interval <- function(successes, trials, level = c("p95", "p90", "p99")) {
  level <- match.arg(level)
  rust_wilson_interval(successes, trials, level)
}

#' Parse a WEZ target-size specification string (e.g. `"18x30"`, `"5"`)
#'
#' @param spec Target size, as the CLI's `monte-carlo --target-size`: `"WIDTHxHEIGHT"` for a
#'   rectangle, or a single number for a circle of that RADIUS; inches in imperial, cm in
#'   metric, with no unit suffix.
#' @param units Unit system (`"metric"` or `"imperial"`).
#' @return Named list describing the metric target geometry.
#' @export
parse_target_size <- function(spec, units = c("metric", "imperial")) {
  units <- match.arg(units)
  rust_parse_target_size(spec, units)
}

#' Compute Weapon Employment Zone (WEZ) hit probability vs. range
#'
#' @param velocity Muzzle velocity (m/s in metric, fps in imperial).
#' @param angle Zero/launch angle in radians. `NULL` (the default) zeroes the rifle the way the
#'   WEZ flies it: level, in still air, on its line of sight (the engine's WEZ bore height of
#'   1.5 m plus its default sight height), at 100 m in metric or 100 yd in imperial.
#' @param bc Ballistic coefficient.
#' @param mass Bullet mass (kg in metric, grains in imperial).
#' @param diameter Bullet diameter (m in metric, inches in imperial).
#' @param num_sims Monte Carlo trials per range.
#' @param velocity_std Muzzle velocity SD (m/s or fps).
#' @param angle_std Launch angle / precision SD (radians).
#' @param bc_std BC standard deviation.
#' @param wind_std Wind speed SD (m/s or mph).
#' @param wind_direction_std Wind direction SD (radians).
#' @param wind_speed Mean wind speed (m/s or mph).
#' @param wind_direction Mean wind direction (radians).
#' @param wind_vertical Vertical wind (m/s or mph).
#' @param wind_call_error Wind-call estimation error SD (m/s or mph).
#' @param target_size Spec string as [parse_target_size()] (`"18x30"`, or `"5"` for a circle of
#'   radius 5; inches in imperial, cm in metric) or list (`radius_m` or `width_m`/`height_m`).
#' @param wez_start Start range (m or yd).
#' @param wez_end End range (m or yd).
#' @param wez_step Range step (m or yd).
#' @param drag_model Drag model string (default `"G7"`).
#' @param custom_drag_table Optional custom drag table.
#' @param cd_scale Whole-curve drag multiplier.
#' @param cant Rifle cant angle (radians).
#' @param sight_offset_lateral_m Lateral sight offset (m).
#' @param humidity_percent Relative humidity percent (`0..100`).
#' @param units Unit system (`"metric"` or `"imperial"`).
#' @return An object of S3 class `"ballistics_wez"`.
#' @export
compute_wez <- function(velocity,
                        angle = NULL,
                        bc,
                        mass,
                        diameter,
                        num_sims = 200,
                        velocity_std = 0,
                        angle_std = 0.000290888,
                        bc_std = 0,
                        wind_std = 0,
                        wind_direction_std = 0,
                        wind_speed = 0,
                        wind_direction = pi / 2,
                        wind_vertical = 0,
                        wind_call_error = 0,
                        target_size = if (match.arg(units) == "imperial") "18x30" else "30x50",
                        wez_start = 100,
                        wez_end = 1000,
                        wez_step = 100,
                        drag_model = "G7",
                        custom_drag_table = NULL,
                        cd_scale = 1.0,
                        cant = 0,
                        sight_offset_lateral_m = 0,
                        humidity_percent = 50,
                        units = c("metric", "imperial")) {
  units <- match.arg(units)
  v_si <- if (units == "imperial") velocity * 0.3048 else velocity
  m_si <- if (units == "imperial") mass * 0.00006479891 else mass
  d_si <- if (units == "imperial") diameter * 0.0254 else diameter
  vs_si <- if (units == "imperial") velocity_std * 0.3048 else velocity_std
  ws_si <- if (units == "imperial") wind_speed * 0.44704 else wind_speed
  wsd_si <- if (units == "imperial") wind_std * 0.44704 else wind_std
  wv_si <- if (units == "imperial") wind_vertical * 0.44704 else wind_vertical
  wce_si <- if (units == "imperial") wind_call_error * 0.44704 else wind_call_error
  s_si <- if (units == "imperial") wez_start * 0.9144 else wez_start
  e_si <- if (units == "imperial") wez_end * 0.9144 else wez_end
  st_si <- if (units == "imperial") wez_step * 0.9144 else wez_step
  res <- rust_compute_wez(
    v_si, angle, bc, m_si, d_si, num_sims,
    vs_si, angle_std, bc_std, wsd_si, wind_direction_std,
    ws_si, wind_direction, wv_si, wce_si,
    target_size, s_si, e_si, st_si, drag_model,
    custom_drag_table, cd_scale, cant, sight_offset_lateral_m,
    humidity_percent, units
  )
  attr(res, "units") <- units
  class(res) <- c("ballistics_wez", class(res))
  res
}

#' Error function erf(x) from `ballistics_engine::special` (vectorized)
#' @param x Numeric vector.
#' @return Numeric vector.
#' @export
special_erf <- function(x) rust_special_erf(as.double(x))

#' Complementary error function erfc(x) (vectorized)
#' @param x Numeric vector.
#' @return Numeric vector.
#' @export
special_erfc <- function(x) rust_special_erfc(as.double(x))

#' Standard normal CDF Phi(z) (vectorized)
#' @param z Numeric vector.
#' @return Numeric vector.
#' @export
special_normal_cdf <- function(z) rust_special_normal_cdf(as.double(z))

#' Log-gamma function ln Gamma(x) (vectorized)
#' @param x Numeric vector.
#' @return Numeric vector.
#' @export
special_ln_gamma <- function(x) rust_special_ln_gamma(as.double(x))

#' Log-beta function ln B(a, b) (vectorized)
#' @param a Numeric vector.
#' @param b Numeric vector.
#' @return Numeric vector.
#' @export
special_ln_beta <- function(a, b) rust_special_ln_beta(as.double(a), as.double(b))

#' List all 32 perturbation input axes and their metadata
#'
#' @return A `data.frame` with columns `axis`, `group`, `kind`, `unit`,
#'   `requires_rezero`, `domain_lower`, `domain_upper`.
#' @export
perturbation_axes <- function() {
  rust_perturbation_axes()
}

#' List perturbation axes belonging to a named `InputGroup`
#'
#' @param group Group name (e.g. `"atmosphere"`, `"wind"`, `"muzzle_velocity"`).
#' @return Character vector of axis names.
#' @export
perturbation_axes_in_group <- function(group) {
  rust_perturbation_axes_in_group(group)
}

#' Evaluate a `SolveRequestV1` at explicit downrange distances via the perturbation kernel
#'
#' @param request `SolveRequestV1` list or JSON string, or a resolved request (see
#'   [as_resolved_request()]).
#' @param ranges_m Numeric vector of downrange distances (m).
#' @return A `data.frame` with columns `range_m, drop_m, windage_m, time_s, velocity_mps`.
#' @export
perturbation_evaluate <- function(request, ranges_m) {
  rust_perturbation_evaluate(request, as.double(ranges_m))
}

#' Read the value of a single `InputAxis` from a solve request
#'
#' @param request `SolveRequestV1` list, or a resolved request (see [as_resolved_request()]).
#' @param axis Axis name (see [perturbation_axes()]).
#' @return Scalar value of that axis, or `NULL` if unavailable.
#' @export
perturbation_read_axis <- function(request, axis) {
  rust_perturbation_read_axis(request, axis)
}

#' Return a copy of a solve request with one `InputAxis` modified
#'
#' @param request `SolveRequestV1` list, or a resolved request (see [as_resolved_request()]).
#' @param axis Axis name (see [perturbation_axes()]).
#' @param value New axis value.
#' @return Modified `SolveRequestV1` list, rebuilt from the resolved request by the engine's
#'   reverse conversion (pressure stated as absolute, wind as shooter-relative), so it can be
#'   solved or passed to any decision-support function as an ordinary request.
#' @export
perturbation_with_axis <- function(request, axis, value) {
  rust_perturbation_with_axis(request, axis, value)
}

#' Mark a list as an already-resolved solve request
#'
#' The decision-support functions ([perturbation_read_axis()], [perturbation_with_axis()],
#' [perturbation_central_difference()], [perturbation_bisect_axis()], [explain_difference()],
#' [error_budget()], [tolerance_envelope()], [perturbation_evaluate()]) take either a
#' `SolveRequestV1` or a resolved request (`ResolvedSolveRequestV1`). The two share field
#' names but not meaning: a resolved pressure is already QNH-reduced and a resolved wind
#' direction is already shooter-relative. So a resolved request must say so. The one
#' returned by [solve_v1()] (`$resolved_request`) already does; use this for one built or read
#' some other way (e.g. from JSON). Anything untagged is read as a `SolveRequestV1` and
#' resolved first.
#'
#' @param x A `ResolvedSolveRequestV1` list.
#' @return `x`, with class `"ballistics_resolved_request"` added.
#' @export
as_resolved_request <- function(x) {
  if (!is.list(x)) stop("as_resolved_request() needs a list (a ResolvedSolveRequestV1)")
  class(x) <- unique(c("ballistics_resolved_request", class(x)))
  x
}

#' Compute central-difference drop and windage sensitivities along one `InputAxis`
#'
#' @param request `SolveRequestV1` list, or a resolved request (see [as_resolved_request()]).
#' @param axis Continuous axis name (see [perturbation_axes()]).
#' @param ranges_m Numeric vector of ranges (m).
#' @param step Optional finite-difference step size.
#' @return A `data.frame` with columns `range_m, d_drop_d_x, d_windage_d_x, step_used, scheme`.
#' @export
perturbation_central_difference <- function(request, axis, ranges_m, step = NULL) {
  rust_perturbation_central_difference(request, axis, as.double(ranges_m), step)
}

#' Bisect a single continuous `InputAxis` against a monotone R predicate
#'
#' @param request `SolveRequestV1` list, or a resolved request (see [as_resolved_request()]).
#' @param axis Continuous axis name.
#' @param range_m Evaluation range (m).
#' @param lower Lower search bound.
#' @param upper Upper search bound.
#' @param predicate R function `function(obs)` returning logical (`TRUE`/`FALSE`),
#'   where `obs` is a list `(range_m, drop_m, windage_m, time_s, velocity_mps)`.
#' @param tolerance Bisection stopping tolerance in axis units.
#' @return Numeric boundary value, or `NULL` if not bracketed.
#' @export
perturbation_bisect_axis <- function(request, axis, range_m, lower, upper,
                                     predicate, tolerance = 1e-4) {
  rust_perturbation_bisect_axis(request, axis, range_m, lower, upper, predicate, tolerance)
}

#' Explain differences between two solve requests by symmetric counterfactual group swaps
#'
#' @param request_a Baseline `SolveRequestV1` or `ResolvedSolveRequestV1`.
#' @param request_b Comparison `SolveRequestV1` or `ResolvedSolveRequestV1`.
#' @param ranges_m Numeric vector of ranges (m).
#' @return Named list (`SolutionDiffReportV1`).
#' @export
explain_difference <- function(request_a, request_b, ranges_m) {
  rust_explain_difference(request_a, request_b, as.double(ranges_m))
}

.normalize_target_geometry <- function(target) {
  if (is.null(target)) return(NULL)
  if (!is.list(target)) return(target)
  if (!is.null(target$circle) || !is.null(target$rect)) return(target)
  if (!is.null(target$radius_m)) {
    return(list(circle = list(radius_m = target$radius_m)))
  }
  if (!is.null(target$width_m) && !is.null(target$height_m)) {
    return(list(rect = list(width_m = target$width_m, height_m = target$height_m)))
  }
  target
}

#' Bivariate normal hit probability over a rectangular or circular target
#'
#' @param var_drop Drop variance (m^2).
#' @param var_wind Windage variance (m^2).
#' @param cov Drop-windage covariance (m^2).
#' @param target Target geometry list: either `list(circle = list(radius_m = ...))`
#'   / `list(rect = list(width_m = ..., height_m = ...))` or the flat shorthand
#'   `list(radius_m = ...)` / `list(width_m = ..., height_m = ...)`.
#' @return Hit probability in `[0, 1]`.
#' @export
p_hit_bivariate <- function(var_drop, var_wind, cov, target) {
  rust_p_hit_bivariate(var_drop, var_wind, cov, .normalize_target_geometry(target))
}

#' Propagate input uncertainties to impact covariance and ranked variance shares
#'
#' @param request `SolveRequestV1` or `ResolvedSolveRequestV1`.
#' @param sources Named list or named numeric vector mapping `InputAxis` names
#'   to 1-sigma uncertainties in SI units (e.g. `list(muzzle_velocity_mps = 3, wind_speed = 1.0)`).
#' @param ranges_m Numeric vector of ranges (m).
#' @param target Optional `TargetGeometryV1` list for analytical hit probability.
#' @return An object of S3 class `"ballistics_error_budget"` (`ErrorBudgetReportV1`).
#' @export
error_budget <- function(request, sources, ranges_m, target = NULL) {
  if (!is.list(sources)) sources <- as.list(sources)
  res <- rust_error_budget(
    request, sources, as.double(ranges_m), .normalize_target_geometry(target)
  )
  class(res) <- c("ballistics_error_budget", class(res))
  res
}

#' Compute one-variable tolerance envelopes keeping impact inside a target
#'
#' @param request `SolveRequestV1` or `ResolvedSolveRequestV1`.
#' @param axes Character vector of `InputAxis` names to envelope.
#' @param range_m Target range (m).
#' @param target `TargetGeometryV1` list.
#' @param domains Optional named list mapping axis names to `c(lower, upper)` search bounds.
#' @return An object of S3 class `"ballistics_tolerance"` (`ToleranceReportV1`).
#' @export
tolerance_envelope <- function(request, axes, range_m, target, domains = NULL) {
  res <- rust_tolerance_envelope(
    request, as.character(axes), range_m, .normalize_target_geometry(target), domains
  )
  class(res) <- c("ballistics_tolerance", class(res))
  res
}
