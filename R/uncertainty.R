#' Create a streaming `Welford` mean/variance accumulator handle
#'
#' Keeps a running count, mean and variance of the numbers you feed it, one batch at a
#' time, without storing them. Use it to summarise a long Monte Carlo run in constant memory.
#' The numbers keep whatever unit you push in.
#'
#' The handle has these methods, called with `$` (for example `h$push(x)`):
#' * `$push(values)`: add a numeric vector. `NA` values are skipped. Returns nothing.
#' * `$count()`: how many values have been added.
#' * `$mean()`: their mean.
#' * `$sample_variance()`: the variance with an n - 1 divisor.
#' * `$population_variance()`: the variance with an n divisor.
#' * `$sample_std()`: the standard deviation, the square root of `$sample_variance()`.
#' * `$summary()`: a named list with `count`, `mean`, `sample_variance`,
#'   `population_variance` and `sample_std`.
#'
#' With no values, every statistic is 0. With one value, both variances are 0.
#'
#' @return An opaque handle of class `"WelfordHandle"` with the methods above.
#' @examples
#' # Chronograph readings (ft/s), added one string at a time
#' w <- welford()
#' w$push(c(2648, 2655, 2641, 2652, 2660))
#' w$push(c(2645, 2657, NA))   # a missed reading (NA) is skipped
#' w$count()
#' w$mean()
#' w$sample_std()              # the SD a chronograph reports
#' @export
welford <- function() {
  WelfordHandle$new()
}

#' Create an anytime-valid `BernoulliConfidenceSequence` handle
#'
#' Tracks hits and misses and gives a confidence interval for the hit probability. Unlike
#' a fixed-sample interval ([wilson_interval()]), you may look at it after every batch and
#' stop as soon as it is tight enough. The interval stays valid however you decide to stop.
#' [run_monte_carlo_adaptive()] uses the same method.
#'
#' The handle has these methods, called with `$` (for example `h$update(hits)`):
#' * `$update(hits)`: add a logical vector, `TRUE` for a hit. `NA` values are skipped.
#'   Returns nothing.
#' * `$update_batch(hits, trials)`: add a count of hits out of a count of trials (whole
#'   numbers). Returns nothing. More `hits` than `trials` is an error.
#' * `$successes()` and `$trials()`: the running counts.
#' * `$bounds()`: the interval, `c(lower, upper)`, as probabilities between 0 and 1.
#' * `$half_width()`: half the width of that interval, in probability units (0.05 means
#'   plus or minus 5 percentage points).
#' * `$summary()`: a named list with `successes`, `trials`, `lower`, `upper` and
#'   `half_width`.
#'
#' With no trials the interval is `c(0, 1)` and the half-width is 0.5.
#'
#' @param level Confidence level: `"p90"` (90 percent), `"p95"` (95 percent, the default)
#'   or `"p99"` (99 percent).
#' @return An opaque handle of class `"ConfidenceSeqHandle"` with the methods above.
#' @examples
#' # First-round hits on a 600 yd plate, logged string by string
#' cs <- confidence_sequence("p95")
#' cs$update_batch(hits = 8, trials = 10)
#' cs$update_batch(hits = 7, trials = 10)
#' cs$update(c(TRUE, TRUE, FALSE, TRUE, TRUE))   # five more shots, TRUE = hit
#' cs$bounds()       # hit probability, valid however often you look
#' cs$half_width()   # keep shooting until this is small enough
#' wilson_interval(cs$successes(), cs$trials())   # narrower, valid for a fixed count only
#' @export
confidence_sequence <- function(level = c("p95", "p90", "p99")) {
  level <- match.arg(level)
  ConfidenceSeqHandle$new(level)
}

#' Run a Monte Carlo ballistic dispersion simulation
#'
#' Fires the same shot many times. Each time, the muzzle velocity, launch angle, aim
#' direction, ballistic coefficient and wind speed (and wind direction, if you ask) are
#' nudged by random amounts. It records where each bullet is when it reaches the target
#' distance. Use it to see how big a group to expect and how often a shot lands inside a
#' circle of a given size.
#'
#' Each nudge is a bell-curve (normal) spread around its base value. The spreads are
#' independent of each other. You set their standard deviations (SD) in `params` and
#' `wind_direction_std_dev`.
#'
#' Left out, `params` is `list(num_simulations = 500, velocity_std_dev = 3.0)`: 500 trials
#' with a muzzle-velocity SD of 3.0 (m/s in metric, the default unit system; fps in
#' imperial) and every other spread 0. In a `params` list you build yourself, a field you
#' leave out takes the value listed under `params` below, so a spread you leave out of it is
#' 0 and that input does not vary. The CLI's `monte-carlo` defaults differ: 1000 trials, a
#' velocity SD of 1.0 (fps imperial, m/s metric), a launch-angle SD of 0.1 degree (and half
#' that for the aim), a BC SD of 0.01 and a wind-speed SD of 1.0 (mph imperial, m/s metric).
#' To reproduce it in imperial, pass `params = list(num_simulations = 1000, velocity_std_dev
#' = 1, angle_std_dev = 0.1 * pi / 180, azimuth_std_dev = 0.05 * pi / 180, bc_std_dev = 0.01,
#' wind_speed_std_dev = 1)`.
#'
#' The rifle is NOT zeroed for you. The bullet leaves the bore at `inputs$muzzle_angle`
#' (radians, up is positive; the default is 0, level). Set it yourself, for example with
#' [calculate_zero_angle()]. `angle_std_dev` spreads the bullet around that angle.
#' `inputs$target_distance` is not the target distance here: use `params$target_distance`.
#'
#' The launch geometry is the CLI's `monte-carlo` one (and the WEZ's): the bore 1.5 m above
#' the ground and the ground at 0, unless `inputs` sets `muzzle_height` /
#' `ground_threshold`. A trial that hits the ground before the target distance is a miss.
#' A trial whose solve fails is dropped, so the result can hold fewer trials than asked.
#'
#' @section Far targets:
#' Nothing zeroes the rifle here: each trial is launched at the inputs' `muzzle_angle`, level
#' (0) when the list sets none, from the bore 1.5 m above the ground. A far `target_distance`
#' is then out of reach and most trials reach the ground first: a 175 gr .308, G7 0.262 at
#' 2650 ft/s, launched level 1.5 m up, lands about 440 yd out, so every trial falls short of a
#' 600 yd target. When more than half the trials fall short of a `params$target_distance` you
#' gave (the CLI's rule, `MONTE_CARLO_SHORTFALL_NOTE_ABOVE`), the run warns, naming the share,
#' the target, the launch angle and the bore height in the run's units (engine 0.54.0; through
#' 0.53.0 it returned the misses without a word). The remedy is what the CLI's `monte-carlo
#' --auto-zero` does: zero the rifle at the target first, `inputs$muzzle_angle <-
#' calculate_zero_angle(inputs, target_distance)` (with the same `units`), then run. Or raise
#' the bore with `inputs$muzzle_height`.
#'
#' @param inputs The base shot: a list from [ballistic_inputs()] (bullet, muzzle velocity,
#'   sight height, launch angle and so on). Each field is in the unit system chosen by
#'   `units`; [ballistic_inputs()] gives every field's unit in both systems.
#' @param wind Optional base wind (one constant wind; for wind that changes along the range
#'   see [wind_segments]). A list with:
#'   * `speed`: wind speed (m/s metric, mph imperial). Default 0.
#'   * `direction`: radians, the direction the wind blows FROM. 0 = headwind, pi/2 = from
#'     the right, pi = tailwind, 3*pi/2 = from the left. Default 0. Not converted by `units`.
#'   * `vertical_speed`: vertical wind (same unit as `speed`). Positive = updraft. Default 0.
#'
#'   Give the base wind here, in `params` or in `inputs` (`wind_speed`, `wind_angle`). Here
#'   and in `params` both is an error, and so is `params` and `inputs` both; given here, it is
#'   flown instead of the inputs' wind.
#' @param atmosphere Optional base air, a list with `temperature` (degrees C metric, F
#'   imperial), `pressure` (station, i.e. absolute, pressure: hPa metric, inHg imperial),
#'   `humidity` (relative humidity, 0 to 100 percent in both systems; `humidity_percent` is
#'   also read) and `altitude` (m metric, ft imperial). Left out, the air in `inputs` is
#'   used. When given, it replaces the air fields in `inputs`.
#' @param params Named list of the spreads and the target. Default
#'   `list(num_simulations = 500, velocity_std_dev = 3.0)`: 500 trials, a velocity SD of 3.0
#'   (m/s metric, fps imperial) and no other spread. In a list you pass, a field you leave
#'   out takes the value given here:
#'   * `num_simulations`: number of trials. Left out: 1000, as the CLI.
#'   * `velocity_std_dev`: muzzle velocity SD (m/s metric, fps imperial). Left out: 0 (the
#'     CLI: 1.0).
#'   * `angle_std_dev`: SD of the vertical launch angle, in radians. Left out: 0 (the CLI:
#'     0.1 degree, 0.001745 rad). More than a quarter turn (pi / 2) warns, as an angle in
#'     degrees would.
#'   * `azimuth_std_dev`: SD of the horizontal aim, in radians. Left out: 0 (the CLI: half
#'     the angle SD). More than a quarter turn (pi / 2) warns, as an angle in degrees would.
#'   * `bc_std_dev`: SD of the ballistic coefficient (same units as the BC). Left out: 0 (the
#'     CLI: 0.01).
#'   * `wind_speed_std_dev`: wind speed SD (m/s metric, mph imperial). Left out: 0 (the CLI:
#'     1.0).
#'   * `target_distance`: distance to the target plane (m metric, yd imperial). Left out:
#'     where the undisturbed bullet lands.
#'   * `base_wind_speed`: base wind speed (m/s metric, mph imperial). Left out: 0.
#'   * `base_wind_direction`: base wind direction in radians, wind-FROM as for `wind`.
#'     Left out: 0. Not converted by `units`. More than a full turn (2 * pi) warns, as an
#'     angle in degrees would.
#'
#'   `base_wind_speed` and `base_wind_direction` are the base wind if you do not use `wind`.
#'   Any other name (`velocity_sd`, or `wind_direction_std_dev`, which is an argument) warns,
#'   naming the field or argument it most likely meant, and does nothing.
#' @param wind_direction_std_dev SD of the wind direction, in radians. Default 0. Not
#'   converted by `units`. More than a full turn (2 * pi) warns, as an angle in degrees would.
#' @param seed Optional whole number to seed the random draws, so a run can be repeated.
#'   `NULL` gives a different run each time.
#' @param hit_radius Radius of the circular hit zone around the point of aim at the target
#'   plane (m metric, in imperial). The default is 0.3 m (11.811 in).
#' @param units Unit system: `"metric"` (the default) or `"imperial"`. It converts `inputs`,
#'   `wind`, `atmosphere`, the speed and distance fields of `params`, and `hit_radius`. It does not
#'   convert angles (always radians), `bc_std_dev` or `wind_direction_std_dev`. The results
#'   are in SI (metres, m/s) whatever `units` is.
#' @return An object of S3 class `"ballistics_mc"`: a named list, with the attribute
#'   `"units"` set to `units`. All lengths are metres and speeds m/s. Fields:
#'   * `ranges`: one number per trial, the distance (m) at which its flight ended, normally
#'     at the ground. It does not depend on the target distance.
#'   * `impact_velocities`: one number per trial, the speed (m/s) at that ground impact, not
#'     at the target plane.
#'   * `impacts`: a `data.frame`, one row per trial, with `x`, `y`, `z` and
#'     `reached_target`. `y` and `z` are how far the bullet is from where the undisturbed
#'     bullet is at the target plane, in metres: `y` positive = high, negative = low; `z`
#'     positive = right, negative = left. `x` is always 0 (the target plane).
#'     `reached_target` is `FALSE` for a trial that fell short; its row reads `y = -1e9`,
#'     `z = 0`, which marks a miss and is not a real position.
#'   * `target_arrival_count`: how many trials reached the target plane.
#'   * `target_shortfall_fraction`: the fraction (0 to 1) that did not.
#'   * `target_plane_cep`: metres. The median distance from the point of aim among the
#'     trials that reached the plane (half of them landed closer). `NULL` if none did.
#'   * `dispersion`: the miss radii of the trials that reached the plane about their own
#'     centre, as the CLI's `monte-carlo -o json` reports them in its `dispersion` object: a
#'     [radial_dispersion()] result (class `"ballistics_dispersion"`) of `impacts$z` and
#'     `impacts$y` for those trials, in metres, with the measured and Rayleigh R50 to R99,
#'     the 90 percent interval for the true sigma (`rayleigh_sigma_lower`,
#'     `rayleigh_sigma_upper`) and the `measured_supported` flags. Unlike `target_plane_cep`,
#'     its radii are measured
#'     from the group's centre, not the point of aim. `NULL` if fewer than 2 trials reached
#'     the plane.
#'   * `hit_probability`: the fraction (0 to 1) of all trials that landed within
#'     `hit_radius` of the point of aim. Trials that fell short count as misses.
#'   * `hit_probability_wilson_95`: a 95 percent Wilson confidence interval for
#'     `hit_probability`, a list with `p_hat` (the estimate), `lower`, `upper` and `trials`.
#'
#'   Printed, it summarises the run: the trial counts, the spread at the target plane (the
#'   SD of `impacts$y` and `impacts$z` over the trials that reached it), the CEP and miss
#'   radii, the mean and SD of `impact_velocities`, and the hit probability. Each SD is the
#'   population SD (divided by n, not n - 1), as the CLI's `monte-carlo` summary prints its
#'   Std Dev; [stats::sd()] gives the sample SD, slightly larger.
#' @examples
#' load <- ballistic_inputs(bc_value = 0.243, bc_type = "G7", bullet_mass = 0.010886,
#'                          muzzle_velocity = 807.72, bullet_diameter = 0.0078232,
#'                          sight_height = 0.0381)
#' load$muzzle_angle <- calculate_zero_angle(load, 100)  # zero at 100 m
#' mc <- run_monte_carlo(load, seed = 1, hit_radius = 0.1,
#'                       params = list(num_simulations = 200, velocity_std_dev = 3,
#'                                     angle_std_dev = 0.0003, target_distance = 300))
#' mc$hit_probability   # share of shots inside a 0.1 m circle
#' sd(mc$impacts$y)     # vertical spread at 300 m, in metres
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
  .check_flown_lists(inputs, wind, atmosphere, params)
  .warn_if_degrees("wind_direction_std_dev", wind_direction_std_dev, 2 * pi)
  inp_si <- .to_si_inputs(.cli_sight_height(inputs, units), units)
  w_si <- .to_si_wind(wind, units)
  a_si <- .to_si_atmosphere(atmosphere, units)
  p_si <- params
  hr_m <- hit_radius
  if (identical(units, "imperial")) {
    if (!is.null(p_si[["velocity_std_dev"]])) p_si[["velocity_std_dev"]] <- p_si[["velocity_std_dev"]] * 0.3048
    if (!is.null(p_si[["wind_speed_std_dev"]])) p_si[["wind_speed_std_dev"]] <- p_si[["wind_speed_std_dev"]] * 0.44704
    if (!is.null(p_si[["base_wind_speed"]])) p_si[["base_wind_speed"]] <- p_si[["base_wind_speed"]] * 0.44704
    if (!is.null(p_si[["target_distance"]])) p_si[["target_distance"]] <- p_si[["target_distance"]] * 0.9144
    hr_m <- hit_radius * 0.0254
  }
  res <- rust_run_monte_carlo(inp_si, w_si, a_si, p_si, wind_direction_std_dev, seed, hr_m)
  if (!is.null(p_si[["target_distance"]])) {
    .warn_mc_shortfall("run_monte_carlo()", res[["target_shortfall_fraction"]],
                       p_si[["target_distance"]], inp_si, units)
  }
  if (!is.null(res[["dispersion"]])) {
    class(res[["dispersion"]]) <- c("ballistics_dispersion", class(res[["dispersion"]]))
  }
  attr(res, "units") <- units
  class(res) <- c("ballistics_mc", class(res))
  res
}

#' Run an adaptive-stopping seeded Monte Carlo simulation
#'
#' Like [run_monte_carlo()], but it chooses its own number of trials. It runs in batches
#' and stops once the anytime-valid confidence interval for the hit probability is narrow
#' enough (its half-width reaches `convergence$target_half_width`) or the trial limit is
#' reached. It keeps running totals, not every trial, so a long run uses little memory.
#' Like [run_monte_carlo()], it warns when more than half the trials fall short of a
#' `params$target_distance` you gave; see "Far targets" there.
#'
#' Unlike [run_monte_carlo()]: there is no `units` argument, so everything is in SI;
#' `params$num_simulations` is ignored (the trial count comes from `convergence`); the wind
#' direction is not spread (there is no `wind_direction_std_dev`); and the run is always
#' seeded. The rifle is not zeroed and the launch geometry is the same as in
#' [run_monte_carlo()], so read its details first.
#'
#' @param inputs The base shot: a list from [ballistic_inputs()], in SI (metres, m/s, kg,
#'   radians, degrees C, hPa). Set `muzzle_angle` yourself to aim.
#' @param wind Optional base wind list in SI: `speed` (m/s), `direction` (radians,
#'   wind-FROM: 0 = headwind, pi/2 = from the right) and `vertical_speed` (m/s, positive =
#'   updraft). Give the base wind here, in `params` or in `inputs` (`wind_speed`,
#'   `wind_angle`). Here and in `params` both is an error, and so is `params` and `inputs`
#'   both; given here, it is flown instead of the inputs' wind.
#' @param atmosphere Optional base air list in SI: `temperature` (degrees C), `pressure`
#'   (station pressure, hPa), `humidity` (0 to 100 percent) and `altitude` (m).
#' @param params Named list of the spreads, as for [run_monte_carlo()] but all in SI:
#'   `velocity_std_dev` (m/s), `angle_std_dev` and `azimuth_std_dev` (radians),
#'   `bc_std_dev`, `wind_speed_std_dev` (m/s), `target_distance` (m; default where the
#'   undisturbed bullet lands), `base_wind_speed` (m/s) and `base_wind_direction` (radians,
#'   wind-FROM). `num_simulations` is ignored. Default `list(velocity_std_dev = 3.0)`: a
#'   muzzle-velocity SD of 3.0 m/s and every other spread 0. In a list you build yourself, a
#'   spread you leave out is 0. The CLI's `monte-carlo --adaptive` defaults differ: SDs of
#'   1 fps (0.3048 m/s) for velocity, 0.1 degree (0.001745 rad) for the launch angle and half
#'   that for the aim, 0.01 for the BC and 1 mph (0.44704 m/s) for the wind speed.
#' @param convergence Named list that says when to stop. The defaults are the CLI's
#'   `monte-carlo --adaptive` defaults, and a field you leave out takes the same value:
#'   * `level`: confidence level, `"p90"`, `"p95"` or `"p99"` (`"p95"`).
#'   * `target_half_width`: stop when the interval's half-width is at or below this, in
#'     probability units, so 0.05 means plus or minus 5 percentage points (0.02). Must be
#'     above 0.
#'   * `min_samples`: never stop before this many trials (1000).
#'   * `max_samples`: never run more than this many trials (100000). At least `min_samples`.
#'   * `batch_size`: trials between checks (500). Above 0.
#'
#'   For a quicker, rougher answer, pass e.g. `list(target_half_width = 0.05, min_samples =
#'   50, batch_size = 50)`.
#' @param hit_radius_m Radius of the circular hit zone around the point of aim at the
#'   target plane, in metres.
#' @param seed Whole number to seed the random draws (default 42). The same seed gives the
#'   same result.
#' @return A named list (the engine's `AdaptiveMcReportV1`):
#'   * `schema_version`: 1.
#'   * `method`: the name of the statistical method.
#'   * `assumptions`: four plain-language caveats. For example, the interval covers
#'     sampling error only, not error in the model or in your inputs.
#'   * `confidence_percent`: the confidence level as a whole number (90, 95 or 99).
#'   * `hit_probability`: the fraction (0 to 1) of trials inside the hit zone. Trials that
#'     fell short of the target count as misses.
#'   * `ci_low`, `ci_high`: the confidence interval for `hit_probability`.
#'   * `samples`: trials counted. `attempts`: trials drawn, including any whose solve
#'     failed. `arrivals`: trials that reached the target plane.
#'   * `stop_reason`: `"target_half_width_met"` or `"max_samples_reached"`.
#'   * `hit_radius_m`: the hit-zone radius used (m).
#'   * `target_distance_m`: the target plane distance used (m).
#'   * `mean_impact_velocity_mps`, `std_impact_velocity_mps`: mean and SD of the speed at
#'     ground impact (m/s), over the trials that reached the target plane.
#'   * `mean_drop_at_target_m`, `std_drop_at_target_m`: mean and SD (m) of the vertical
#'     miss at the target plane. It is the distance from where the undisturbed bullet is,
#'     positive = high, not a drop below the bore. The mean is near 0; the SD is the
#'     vertical spread.
#'   * `mean_wind_drift_at_target_m`, `std_wind_drift_at_target_m`: the same for the
#'     sideways miss (m), positive = right. The SD is the horizontal spread.
#'
#'   The four `mean_`/`std_` miss fields cover only the `arrivals` trials. The SD uses an
#'   n - 1 divisor.
#' @examples
#' load <- ballistic_inputs(bc_value = 0.262, bc_type = "G7",
#'                          bullet_mass = 175 * 0.00006479891,   # 175 gr, in kg
#'                          muzzle_velocity = 2650 * 0.3048,     # 2650 ft/s, in m/s
#'                          bullet_diameter = 0.308 * 0.0254,    # .308 in, in m
#'                          sight_height = 1.5 * 0.0254)         # 1.5 in, in m
#' load$muzzle_angle <- calculate_zero_angle(load, 100 * 0.9144)   # 100 yd zero
#' r <- run_monte_carlo_adaptive(load, seed = 1, hit_radius_m = 4 * 0.0254,  # 8 in circle
#'        params = list(velocity_std_dev = 10 * 0.3048,          # 10 ft/s SD
#'                      angle_std_dev = 0.0003,                  # 0.3 mrad SD
#'                      target_distance = 400 * 0.9144),         # 400 yd
#'        convergence = list(target_half_width = 0.05, min_samples = 200, batch_size = 100))
#' unlist(r[c("hit_probability", "ci_low", "ci_high")])
#' r$samples
#' r$stop_reason
#' r$std_drop_at_target_m / 0.0254   # vertical spread, inches
#' @export
run_monte_carlo_adaptive <- function(inputs = ballistic_inputs(),
                                     wind = NULL,
                                     atmosphere = NULL,
                                     params = list(velocity_std_dev = 3.0),
                                     convergence = list(
                                       level = "p95",
                                       target_half_width = 0.02,
                                       min_samples = 1000,
                                       max_samples = 100000,
                                       batch_size = 500
                                     ),
                                     hit_radius_m = 0.3,
                                     seed = 42) {
  .check_flown_lists(inputs, wind, atmosphere, params, convergence)
  res <- rust_run_monte_carlo_adaptive(inputs, wind, atmosphere, params, convergence,
                                       hit_radius_m, seed)
  if (!is.null(params[["target_distance"]]) && isTRUE(res[["samples"]] > 0)) {
    .warn_mc_shortfall("run_monte_carlo_adaptive()", 1 - res[["arrivals"]] / res[["samples"]],
                       params[["target_distance"]], inputs, "metric")
  }
  res
}

#' Single-shot Monte Carlo kernel evaluation (`monte_carlo::solve_trajectory_for_monte_carlo`)
#'
#' Flies one shot, with no random spread, to `inputs$target_distance` and reports the
#' result there. This is the one-trial solver that Monte Carlo runs repeat. There is no
#' `units` argument: everything is SI. Unlike [run_monte_carlo()] it does not set the bore
#' height; it flies `inputs$muzzle_angle` and `inputs$muzzle_height` as given (the rifle is
#' not zeroed). The wind is a constant wind from `inputs$wind_speed` (m/s) and
#' `inputs$wind_angle` (radians, wind-FROM: 0 = headwind, pi/2 = from the right). It is an
#' error if the bullet does not reach the target distance.
#'
#' @param inputs Shot list from [ballistic_inputs()], in SI: metres, m/s, kg, radians.
#'   `target_distance` (m) is where the result is read. It must be above 0.
#' @param atmosphere Optional air list in SI: `temperature` (degrees C), `pressure` (station
#'   pressure, hPa), `humidity` (0 to 100 percent) and `altitude` (m). It replaces the air
#'   fields in `inputs`.
#' @return A named list of numbers, all read at the target distance:
#'   * `drop`: metres below the horizontal line of sight (positive = below).
#'   * `wind_drift`: total sideways miss in metres, positive = right (a wind from the right
#'     gives a negative value). It includes `spin_drift` when that is enabled.
#'   * `time`: time of flight (s).
#'   * `velocity`: speed (m/s).
#'   * `energy`: kinetic energy (J).
#'   * `mach`: speed as a Mach number.
#'   * `spin_drift`: the part of the sideways drift caused by bullet spin (m). It is 0
#'     unless `inputs$use_enhanced_spin_drift` is `TRUE`.
#'   * `distance`: the downrange distance reached (m).
#' @examples
#' load <- ballistic_inputs(bc_value = 0.262, bc_type = "G7",
#'                          bullet_mass = 175 * 0.00006479891,   # 175 gr, in kg
#'                          muzzle_velocity = 2650 * 0.3048,     # 2650 ft/s, in m/s
#'                          bullet_diameter = 0.308 * 0.0254,    # .308 in, in m
#'                          sight_height = 1.5 * 0.0254)         # 1.5 in, in m
#' load$muzzle_angle <- calculate_zero_angle(load, 100 * 0.9144)   # 100 yd zero
#' load$target_distance <- 300 * 0.9144                            # read at 300 yd
#' load$wind_speed <- 10 * 0.44704                                 # 10 mph
#' load$wind_angle <- pi / 2                                       # from the right
#' r <- solve_trajectory_mc(load)
#' c(drop_in = r$drop / 0.0254, drift_in = r$wind_drift / 0.0254,
#'   velocity_fps = r$velocity / 0.3048)
#' @export
solve_trajectory_mc <- function(inputs = ballistic_inputs(), atmosphere = NULL) {
  .check_flown_lists(inputs, atmosphere = atmosphere)
  rust_solve_trajectory_for_monte_carlo(inputs, atmosphere)
}

#' Circular Error Probable (CEP, 50% radius) from 2D impact coordinates
#'
#' Finds the centre of the impacts (the mean of each coordinate), then the distance of
#' every impact from that centre. The CEP is the median of those distances: a circle of
#' that radius around the centre holds half the impacts. It measures spread, not
#' accuracy: it is the same wherever the group lands.
#'
#' The inputs are the positions of the individual shots of ONE group on the target, one
#' element per shot: holes measured on paper, or the `impacts` of [run_monte_carlo()]. They
#' are not a trajectory's drop and wind drift at a series of ranges.
#'
#' For the other miss radii of the same group (the mean radius, R90, R95 and R99) and their
#' Rayleigh estimates, use [radial_dispersion()]. Its `r50` is this CEP, bit for bit. It also
#' says when a group has too few shots for a measured radius: the CEP needs 20 shots to rest on
#' 10 beyond it, and on a smaller group the Rayleigh R50 is the steadier figure.
#'
#' @param x Numeric vector of the sideways position of each shot (right positive, say), one
#'   element per shot. Any length unit (inches, cm, mm, or an angle such as mil if every shot
#'   is at one range), but the same unit as `y`.
#' @param y Numeric vector of the vertical position of each shot (up positive, say), the
#'   same length as `x` and in the same unit.
#' @param wind_drift,drop Deprecated: the old names of `x` and `y`. They still work, with a
#'   warning naming the new ones. They were renamed because they read like a trajectory's
#'   outputs at a series of ranges, which these are not.
#' @return A single number, the CEP, in the unit you passed in. It is 0 if the vectors are
#'   empty or have different lengths.
#' @seealso [radial_dispersion()] for every miss radius of the group, measured and Rayleigh.
#' @examples
#' # A 10-shot group at 100 yd: each hole's position on the paper, in inches from the
#' # point of aim (right and up are positive)
#' right <- c(0.42, -0.31, 0.12, 0.65, -0.18, 0.05, -0.44, 0.29, 0.37, -0.09)
#' up    <- c(0.21, -0.48, 0.73, -0.12, 0.33, -0.25, 0.10, 0.56, -0.36, 0.02)
#' calculate_cep(x = right, y = up)   # inches: half the holes are this close
#'                                    # to the group's centre
#' plot(right, up, asp = 1, xlab = "right (in)", ylab = "up (in)")
#' symbols(mean(right), mean(up), circles = calculate_cep(right, up),
#'         inches = FALSE, add = TRUE)
#' @export
calculate_cep <- function(x, y, wind_drift, drop) {
  xy <- .shot_xy("calculate_cep()", environment())
  rust_calculate_cep(as.double(xy[["x"]]), as.double(xy[["y"]]))
}

#' 95% confidence ellipse from 2D impact coordinates
#'
#' Fits an ellipse to a group of impacts. The ellipse is centred on the mean impact. Its
#' axes follow the directions in which the group is widest and narrowest. It is sized so
#' that about 95 percent of impacts from a normal (bell-curve) group fall inside.
#'
#' The inputs are the positions of the individual shots of ONE group on the target, one
#' element per shot: holes measured on paper, or the `impacts` of [run_monte_carlo()]. They
#' are not a trajectory's drop and wind drift at a series of ranges.
#'
#' @param x Numeric vector of the sideways position of each shot (the first axis of the
#'   ellipse), one element per shot. Any length unit, but the same unit as `y`.
#' @param y Numeric vector of the vertical position of each shot (the second axis), the same
#'   length as `x` and in the same unit.
#' @param wind_drift,drop Deprecated: the old names of `x` and `y`. They still work, with a
#'   warning naming the new ones.
#' @return A named list, in the unit you passed in except for the angle:
#'   * `center_x`: mean of `x`.
#'   * `center_y`: mean of `y`.
#'   * `semi_major`: half the length of the long axis of the ellipse.
#'   * `semi_minor`: half the length of the short axis.
#'   * `angle_rad`: radians, the direction of the long axis, measured from the `x` axis
#'     toward the `y` axis, between -pi/2 and pi/2. Near 0 means the group is
#'     widest sideways; near plus or minus pi/2 means it is tallest.
#'
#'   All five are 0 if there are fewer than 2 points or the vectors differ in length.
#' @examples
#' # A 10-shot group at 100 yd: each hole's position on the paper, in inches from the
#' # point of aim (right and up are positive)
#' right <- c(0.42, -0.31, 0.12, 0.65, -0.18, 0.05, -0.44, 0.29, 0.37, -0.09)
#' up    <- c(0.21, -0.48, 0.73, -0.12, 0.33, -0.25, 0.10, 0.56, -0.36, 0.02)
#' e <- confidence_ellipse(x = right, y = up)
#' c(e$center_x, e$center_y)                     # group centre, inches
#' c(long_axis = 2 * e$semi_major, short_axis = 2 * e$semi_minor)   # inches
#' e$angle_rad * 180 / pi                        # tilt of the long axis, degrees from level
#'
#' # Draw it over the group
#' a <- seq(0, 2 * pi, length.out = 100)
#' x <- e$semi_major * cos(a); y <- e$semi_minor * sin(a)
#' plot(right, up, asp = 1, xlab = "right (in)", ylab = "up (in)")
#' lines(e$center_x + x * cos(e$angle_rad) - y * sin(e$angle_rad),
#'       e$center_y + x * sin(e$angle_rad) + y * cos(e$angle_rad))
#' @export
confidence_ellipse <- function(x, y, wind_drift, drop) {
  xy <- .shot_xy("confidence_ellipse()", environment())
  rust_calculate_confidence_ellipse(as.double(xy[["x"]]), as.double(xy[["y"]]))
}

# Warn when more than the engine's share of the trials (`MONTE_CARLO_SHORTFALL_NOTE_ABOVE`, a
# half) fell short of the target distance that was asked for, as the CLI's `monte-carlo` notes
# it: each trial launches from the bore, held at the inputs' `muzzle_angle` (0 when none is set)
# from its height above the ground (`muzzle_height`, else the engine's 1.5 m), and a trial that
# reaches the ground first is a miss. `shortfall` is the fraction, `target_m` the distance (m),
# `inputs_si` the SI inputs and `units` the run's units, which the message speaks.
.warn_mc_shortfall <- function(fn, shortfall, target_m, inputs_si, units) {
  rule <- rust_monte_carlo_shortfall_rule()
  if (is.null(shortfall) || !is.finite(shortfall) || shortfall <= rule[["note_above"]]) {
    return(invisible(NULL))
  }
  num <- function(v) format(signif(v, 6), drop0trailing = TRUE, trim = TRUE)
  imperial <- identical(units, "imperial")
  target <- if (imperial) num(target_m / 0.9144) else num(target_m)
  bore_m <- inputs_si[["muzzle_height"]] %||% rule[["bore_height_m"]]
  bore <- if (imperial) sprintf("%.1f ft", bore_m / 0.3048) else sprintf("%s m", num(bore_m))
  angle <- inputs_si[["muzzle_angle"]]
  held <- if (is.null(angle)) {
    "at muzzle_angle 0 (level), with no zero solved"
  } else {
    sprintf("at the inputs' muzzle_angle, %s rad (%s degrees)", num(angle),
            num(angle * 180 / pi))
  }
  zero_call <- sprintf("inputs$muzzle_angle <- calculate_zero_angle(inputs, %s%s)", target,
                       if (imperial) ', units = "imperial"' else "")
  warning(sprintf(paste0(
    "%s: %.1f %% of the trials fell short of the target distance, %s %s: each is launched ",
    "from a bore %s above the ground %s, and a trial that reaches the ground first is a miss. ",
    "Zero the rifle at the target first, as the CLI's monte-carlo --auto-zero does: %s. Or ",
    "raise the bore with inputs$muzzle_height."
  ), fn, 100 * shortfall, target, if (imperial) "yd" else "m", bore, held, zero_call),
  call. = FALSE)
  invisible(NULL)
}

#' Miss radii of a group about its centre: measured and Rayleigh
#'
#' Finds the centre of a group of impacts (the mean of each coordinate) and each impact's
#' distance from it, its radius. From those radii it reports the group's mean radius and its
#' R50 (the CEP), R90, R95 and R99, measured and Rayleigh, as Ballistipedia and the `mcgs`
#' tool report a group, and says which measured figures the group has enough shots for.
#'
#' It gives two sets of figures:
#'
#' * **Measured**: the group's own mean radius and radius percentiles R50 (the CEP), R90, R95
#'   and R99. A percentile is read between the sorted radii at rank `p * (n - 1)`, the rule of
#'   [calculate_cep()] and of [stats::quantile()]'s default, so `r50` equals
#'   `calculate_cep(x, y)` bit for bit.
#' * **Rayleigh**: the circular normal model fitted to all `n` shots. Its `rayleigh_sigma` is
#'   the per-axis standard deviation, estimated with Ballistipedia's unbiased estimator for radii
#'   measured from the group's own centre, `c_G(2n - 1) * sqrt(sum(r^2) / (2 * (n - 1)))`. Every
#'   Rayleigh radius follows from it: R_p = `sigma * sqrt(-2 * log(1 - p))` (1.17741, 2.14597,
#'   2.44775 and 3.03485 sigma for R50, R90, R95 and R99), and the mean radius is
#'   `sigma * sqrt(pi / 2)` (1.25331 sigma).
#'
#' The inputs are the positions of the individual shots of ONE group on the target, one element
#' per shot: holes measured on paper, or the `impacts` of [run_monte_carlo()]. They are not a
#' trajectory's drop and wind drift at a series of ranges. It measures spread, not accuracy: the
#' radii are about the group's centre, wherever it landed.
#'
#' @section Which figures to read:
#' A measured R_p rests on the roughly `n * (1 - p)` shots that lie beyond it. On a small group
#' that is very few: in a 10-shot group R90, R95 and R99 all lie between the two farthest shots.
#' Such a figure is not just noisy, it runs LOW, because a radius read from the group can never
#' pass its farthest shot. Over many simulated 10-shot circular normal groups, the measured R99
#' averages only 0.724 of the true R99, where the Rayleigh R99 averages 1.000; its
#' root-mean-square error is 0.314 of the true R99, against 0.168 for the Rayleigh R99.
#'
#' So the rule here: a measured R_p is supported (`measured_supported`) when at least
#' `min_shots_beyond` (10) shots lie beyond it, `n * (1 - p) >= 10`. R50 needs 20 shots, R90
#' 100, R95 200 and R99 1000. For a measured figure that is not supported, read the Rayleigh one:
#' it uses every shot. The print method marks such a figure with `*`. The measured mean radius
#' also uses every shot and needs no such rule.
#'
#' The Rayleigh figures assume a round group: a circular normal pattern, whose horizontal and
#' vertical spreads are normal, equal and uncorrelated, about one centre. A group strung out
#' vertically (by muzzle-velocity spread) or sideways (by wind) breaks that assumption, and
#' there a supported measured figure describes the group better than the Rayleigh one.
#' [confidence_ellipse()] shows how elongated a group is.
#'
#' @param x Numeric vector of the sideways position of each shot, one element per shot. Any
#'   length unit, but the same unit as `y`.
#' @param y Numeric vector of the vertical position of each shot, the same length as `x` and
#'   in the same unit.
#' @param sigma_confidence The confidence level of the interval for the true sigma
#'   (`rayleigh_sigma_lower`, `rayleigh_sigma_upper`): a number between 0 and 1, exclusive.
#'   Default 0.9, the engine's (and the CLI's `Sigma 90% CI` row). Anything else is an error.
#' @return An object of S3 class `"ballistics_dispersion"`: a named list, every radius in the
#'   unit you passed in. The fields, as the CLI's `monte-carlo -o json` `dispersion` object
#'   names them:
#'   * `n`: the number of impacts (an integer).
#'   * `center_x`, `center_y`: the centre the radii are measured from, the means of `x` and
#'     of `y`.
#'   * `mean_radius`, `r50`, `r90`, `r95`, `r99`: the measured mean radius and radius
#'     percentiles. `r50` is the CEP.
#'   * `rayleigh_sigma`: the estimated circular normal sigma (per-axis standard deviation).
#'   * `sigma_confidence`, `rayleigh_sigma_lower`, `rayleigh_sigma_upper`: the two-sided
#'     `sigma_confidence` interval for the true sigma (engine 0.54.0). With `S` the sum of the
#'     squared radii about the centre, `S / sigma^2` is chi-square with `2(n - 1)` degrees of
#'     freedom, so the interval is `sqrt(S / qchisq(c(1 + c, 1 - c) / 2, 2 * (n - 1)))`, the
#'     closed form of Ballistipedia's "Confidence Intervals". A small group's interval is wide:
#'     ten shots give about 0.78 to 1.37 times `rayleigh_sigma` at 90 percent. `rayleigh_sigma`
#'     carries a small-sample correction, so it is not the interval's midpoint. Every Rayleigh
#'     radius is a fixed multiple of sigma, so the interval scales to any of them: `r95`'s is
#'     `rayleigh_r95 / rayleigh_sigma` times these bounds.
#'   * `rayleigh_mean_radius`, `rayleigh_r50`, `rayleigh_r90`, `rayleigh_r95`,
#'     `rayleigh_r99`: the Rayleigh mean radius and radius percentiles.
#'   * `measured_supported`: a named logical vector (`r50`, `r90`, `r95`, `r99`), `TRUE` where at
#'     least `min_shots_beyond` shots lie beyond the measured radius (see "Which figures to
#'     read").
#'   * `min_shots_beyond`: 10, the shots the rule asks for beyond a measured radius.
#'
#'   It is an error when the vectors are not numeric, differ in length, hold fewer than 2 shots,
#'   or hold an `NA`, `NaN` or infinite value.
#' @references
#' Ballistipedia, <https://dbookstaber.github.io/ballistipedia/>, in particular "Closed Form
#' Precision" (the Rayleigh estimates and the sigma estimator).
#'
#' mcgs, a Monte Carlo group-size tool, <https://github.com/lstange/mcgs>.
#' @seealso [calculate_cep()] for the CEP alone, [confidence_ellipse()] for the group's shape.
#' @examples
#' # A 10-shot group at 100 yd: each hole's position on the paper, in inches from the
#' # point of aim (right and up are positive)
#' right <- c(0.42, -0.31, 0.12, 0.65, -0.18, 0.05, -0.44, 0.29, 0.37, -0.09)
#' up    <- c(0.21, -0.48, 0.73, -0.12, 0.33, -0.25, 0.10, 0.56, -0.36, 0.02)
#' d <- radial_dispersion(x = right, y = up)
#' d                         # every measured percentile is marked: 10 shots are too few
#' d$rayleigh_r95            # inches: read this, not d$r95
#' d$r50 == calculate_cep(right, up)
#' # The 90% interval for the true sigma, and a 95% one
#' c(d$rayleigh_sigma_lower, d$rayleigh_sigma, d$rayleigh_sigma_upper)
#' d95 <- radial_dispersion(right, up, sigma_confidence = 0.95)
#' c(d95$rayleigh_sigma_lower, d95$rayleigh_sigma_upper)
#'
#' # 400 simulated shots support R50, R90 and R95, but not R99 (that needs 1000)
#' set.seed(1)
#' big <- radial_dispersion(rnorm(400, sd = 0.3), rnorm(400, sd = 0.3))
#' big$measured_supported
#' c(measured = big$r95, rayleigh = big$rayleigh_r95)
#'
#' # The group with its R50 and R95 circles (Rayleigh) about its centre
#' plot(right, up, asp = 1, xlab = "right (in)", ylab = "up (in)")
#' symbols(rep(d$center_x, 2), rep(d$center_y, 2),
#'         circles = c(d$rayleigh_r50, d$rayleigh_r95), inches = FALSE, add = TRUE)
#' @export
radial_dispersion <- function(x, y, sigma_confidence = 0.9) {
  .check_group_vectors("radial_dispersion()", x, y)
  if (!is.numeric(sigma_confidence) || length(sigma_confidence) != 1L ||
      is.na(sigma_confidence) || !(sigma_confidence > 0 && sigma_confidence < 1)) {
    stop(paste0(
      "radial_dispersion(): sigma_confidence must be one number between 0 and 1 (exclusive), ",
      "the confidence level of the sigma interval, such as 0.9 for 90 percent."
    ), call. = FALSE)
  }
  res <- rust_radial_dispersion(as.double(x), as.double(y), as.double(sigma_confidence))
  class(res) <- c("ballistics_dispersion", class(res))
  res
}

# The shot positions `x` and `y` of a shot-group function, from the caller's frame `env`,
# accepting the deprecated names `wind_drift` (for `x`) and `drop` (for `y`) with a warning
# that names the new ones. Positional calls bind `x` and `y` and never warn.
.shot_xy <- function(fn, env) {
  given <- function(nm) !eval(call("missing", as.name(nm)), env)
  old_names <- c(x = "wind_drift", y = "drop")
  what <- c(x = "the sideways position of each shot", y = "the vertical position of each shot")
  out <- list()
  used <- character()
  for (new in names(old_names)) {
    old <- old_names[[new]]
    if (given(new) && given(old)) {
      stop(sprintf("%s: give `%s` or its old name `%s`, not both.", fn, new, old),
           call. = FALSE)
    }
    if (given(old)) {
      out[new] <- list(get(old, envir = env))
      used <- c(used, old)
    } else if (given(new)) {
      out[new] <- list(get(new, envir = env))
    } else {
      stop(sprintf("%s needs `%s`, %s.", fn, new, what[[new]]), call. = FALSE)
    }
  }
  if (length(used) > 0L) {
    renamed <- vapply(used, function(old) {
      new <- names(old_names)[old_names == old]
      sprintf("`%s` is now `%s` (%s)", old, new, what[[new]])
    }, character(1))
    msg <- sprintf(paste0("%s: %s. The old name%s still work%s for now; `wind_drift` and ",
                          "`drop` read like a trajectory's outputs, which shot positions are ",
                          "not."),
                   fn, paste(renamed, collapse = " and "),
                   if (length(used) > 1L) "s" else "", if (length(used) > 1L) "" else "s")
    warning(warningCondition(msg, class = "deprecatedWarning", call = NULL))
  }
  out
}

# Refuse a group that has no miss radii: each of `x` and `y` must be a numeric
# vector, one finite position per shot, equal in length, at least 2 shots. `fn` names the caller.
.check_group_vectors <- function(fn, x, y) {
  vecs <- list(x = x, y = y)
  for (nm in names(vecs)) {
    if (!is.numeric(vecs[[nm]])) {
      stop(sprintf("%s needs `%s` as a numeric vector, one position per shot; got %s.",
                   fn, nm, class(vecs[[nm]])[1L]), call. = FALSE)
    }
  }
  if (length(x) != length(y)) {
    stop(sprintf(paste0("%s: `x` has %d shots and `y` has %d; give one position ",
                        "per shot in each, in the same order."),
                 fn, length(x), length(y)), call. = FALSE)
  }
  if (length(x) < 2L) {
    stop(sprintf(paste0("%s needs at least 2 shots to measure radii about their centre; ",
                        "got %d."), fn, length(x)), call. = FALSE)
  }
  shots <- function(i) {
    paste0(paste(utils::head(i, 5L), collapse = ", "), if (length(i) > 5L) ", ..." else "")
  }
  for (nm in names(vecs)) {
    v <- vecs[[nm]]
    na <- which(is.na(v) & !is.nan(v))
    if (length(na) > 0L) {
      stop(sprintf(paste0("%s: `%s` is NA at shot %s. A shot with no position has no radius: ",
                          "leave it out of both `x` and `y`."),
                   fn, nm, shots(na)), call. = FALSE)
    }
    bad <- which(!is.finite(v))
    if (length(bad) > 0L) {
      stop(sprintf("%s: `%s` is %s at shot %s; every position must be a finite number.",
                   fn, nm, format(v[bad[1L]]), shots(bad)), call. = FALSE)
    }
  }
  invisible(NULL)
}

#' Subsample 2D Monte Carlo impact points for plotting
#'
#' Thins a long list of impacts so a plot stays light. If there are `max_points` or fewer,
#' all points are returned. Otherwise it keeps evenly spaced points (every n-th one, in the
#' original order); it does not pick at random.
#'
#' @param x Numeric vector of the sideways position of each impact. Any length unit, but the
#'   same unit as `y`.
#' @param y Numeric vector of the vertical position of each impact, the same length as `x` and
#'   in the same unit.
#' @param max_points Most points to return: a whole number (a count, dimensionless).
#' @param wind_drift,drop Deprecated: the old names of `x` and `y`. They still work, with a
#'   warning naming the new ones.
#' @return A `data.frame` with columns `wind_drift` (the kept `x`) and `drop` (the kept `y`),
#'   in the units you passed in, one row per kept point. The columns keep their 0.52.0 names,
#'   so code that reads them is unchanged.
#' @examples
#' load <- ballistic_inputs(bc_value = 0.262, bc_type = "G7", bullet_mass = 175,  # gr
#'                          muzzle_velocity = 2650, bullet_diameter = 0.308,       # ft/s, in
#'                          sight_height = 1.5)                                    # in
#' load$muzzle_angle <- calculate_zero_angle(load, 100, units = "imperial")       # 100 yd zero
#' mc <- run_monte_carlo(load, units = "imperial", seed = 1,
#'                       wind = list(speed = 10, direction = pi / 2),             # mph, from right
#'                       params = list(num_simulations = 2000, velocity_std_dev = 10,
#'                                     angle_std_dev = 0.0002, azimuth_std_dev = 0.0002,
#'                                     wind_speed_std_dev = 2, target_distance = 300))
#' hit <- mc$impacts$reached_target
#' pts <- sample_points_for_viz(x = mc$impacts$z[hit] / 0.0254,   # m to inches
#'                              y = mc$impacts$y[hit] / 0.0254, max_points = 200)
#' nrow(pts)
#' plot(pts$wind_drift, pts$drop, asp = 1, xlab = "right (in)", ylab = "up (in)")
#' @export
sample_points_for_viz <- function(x, y, max_points = 500, wind_drift, drop) {
  xy <- .shot_xy("sample_points_for_viz()", environment())
  rust_sample_points_for_visualization(as.double(xy[["x"]]), as.double(xy[["y"]]), max_points)
}

#' Linear-interpolated percentile over a sorted numeric vector
#'
#' Returns the value below which a fraction `p` of the sorted values fall. Between two
#' neighbouring values it interpolates in a straight line, as [stats::quantile()] does by
#' default.
#'
#' @param sorted_values Numeric vector sorted from smallest to largest. This is not checked:
#'   an unsorted vector gives a wrong answer without an error. Any unit.
#' @param p Probability in `[0, 1]` (as [stats::quantile()]'s `probs`): `0.5` is the median.
#' @return Numeric scalar percentile, in the unit of `sorted_values`. It is 0 for an empty
#'   vector.
#' @examples
#' # How far 10 shots landed from the point of aim, inches
#' miss <- sort(c(0.8, 1.2, 0.5, 1.9, 1.1, 0.7, 1.4, 0.9, 2.3, 1.0))
#' mc_percentile(miss, 0.5)   # the median miss
#' mc_percentile(miss, 0.9)   # 90 percent of the shots were closer than this
#' quantile(miss, 0.9)        # the same
#' @export
mc_percentile <- function(sorted_values, p) {
  if (!is.numeric(p) || length(p) != 1L || is.na(p) || p < 0 || p > 1) {
    stop("p is a probability in [0, 1] (0.5 = the median), not a percent")
  }
  rust_mc_percentile(as.double(sorted_values), p)
}

#' Fixed-sample Wilson score confidence interval for a binomial proportion
#'
#' A confidence interval for a hit rate, from a fixed number of shots. For an interval you
#' can check as the shots come in and stop whenever you like, use [confidence_sequence()].
#'
#' @param successes Number of hits (a whole number, at most `trials`, or an error).
#' @param trials Total number of trials (a whole number).
#' @param level Confidence level: `"p90"` (90 percent), `"p95"` (95 percent, the default) or
#'   `"p99"` (99 percent).
#' @return Length-2 numeric vector `c(lower, upper)`, a hit probability between 0 and 1.
#'   With no trials it is `c(0, 1)`.
#' @examples
#' # 43 hits in 54 shots at a 600 yd plate
#' wilson_interval(successes = 43, trials = 54)                 # 95 percent
#' wilson_interval(successes = 43, trials = 54, level = "p90")  # 90 percent
#' @export
wilson_interval <- function(successes, trials, level = c("p95", "p90", "p99")) {
  level <- match.arg(level)
  rust_wilson_interval(successes, trials, level)
}

#' Parse a WEZ target-size specification string (e.g. `"18x30"`, `"circle:10"`)
#'
#' Turns the text you would type for a target size into a size in metres. Every function
#' that takes a target as text reads it the same way, as does [parse_target_spec()].
#'
#' @param spec Target size, as the CLI's `monte-carlo --target-size`: `"WIDTHxHEIGHT"` or
#'   `"rect:WIDTHxHEIGHT"` for a rectangle (`"18x30"`: 18 wide, 30 high; the `x` may be upper
#'   case), or `"circle:DIAMETER"` for a circle (`"circle:10"`: 10 across). Every number must
#'   be above 0. Inches in imperial, cm in metric, with no unit suffix. A bare number is an
#'   error: before 0.52.0 it meant a circle's radius, so `"5"` then is `"circle:10"` now.
#' @param units Unit system of the numbers in `spec`: `"metric"` (cm) or `"imperial"`
#'   (inches).
#' @return A named list in metres. For a rectangle: `shape` (`"rect"`), `width_m` (the
#'   sideways extent, across the windage direction) and `height_m` (the up-down extent). For a
#'   circle: `shape` (`"circle"`), `radius_m` and `diameter_m` (twice the radius).
#' @examples
#' parse_target_size("18x30", units = "imperial")       # 18 in wide, 30 in high
#' parse_target_size("circle:10", units = "imperial")   # 10 in across
#' parse_target_size("30x50")                           # metric, the default: cm
#' @export
parse_target_size <- function(spec, units = c("metric", "imperial")) {
  units <- match.arg(units)
  rust_parse_target_size(spec, units)
}

#' Compute Weapon Employment Zone (WEZ) hit probability vs. range
#'
#' For each range in a sweep, fires `num_sims` randomly nudged shots and reports the share
#' that land inside the target. It answers "how far can I hit this target with ONE hold?".
#' The rifle is aimed once (at `angle`) and is not re-dialled for each range, so the hit
#' probability falls as the bullet drops away from the line of sight. The target is centred
#' on that straight line of sight (the bore height of 1.5 m plus the default sight height),
#' the same at every range. The air is standard sea level (15 C, 1013.25 hPa) with the
#' humidity you give. The random draws use a fixed seed per range, so the same inputs give
#' the same answer.
#'
#' Each nudge is a bell-curve (normal) spread, set by the standard deviations (SD) below.
#' An SD of 0 is switched off. Only `angle_std` has a spread by default (1 MOA); the muzzle
#' velocity, BC and wind-speed SDs default to 0, where the CLI's `monte-carlo --wez` uses
#' 1.0 (fps imperial, m/s metric), 0.01 and 1.0 (mph imperial, m/s metric). The sideways aim
#' spread is half of `angle_std`.
#' The rows also say which kind of error matters most at each range.
#'
#' @param velocity Muzzle velocity (m/s in metric, fps in imperial).
#' @param angle Zero/launch angle in radians (the bore's elevation above level, up is
#'   positive), held for every range. `NULL` (the default) zeroes the rifle the way the
#'   WEZ flies it: level, in still air, on its line of sight (the engine's WEZ bore height of
#'   1.5 m plus its default sight height), at 100 m in metric or 100 yd in imperial. More
#'   than a quarter turn (pi / 2) warns, as an angle in degrees would.
#' @param bc Ballistic coefficient (no unit), for the drag model in `drag_model`, which must
#'   be given with it: a BC without its drag model is an error. Not used when
#'   `custom_drag_table` is given.
#' @param mass Bullet mass (kg in metric, grains in imperial).
#' @param diameter Bullet diameter (m in metric, inches in imperial).
#' @param num_sims Monte Carlo trials per range, a whole number (a count; default 200).
#' @param velocity_std Muzzle velocity SD (m/s metric, fps imperial). Default 0, off (the
#'   CLI's `--velocity-std`: 1.0).
#' @param angle_std SD of the vertical aim, in radians (0.000290888 is about 1 MOA, the
#'   default). The sideways aim SD is half of it. More than a quarter turn (pi / 2) warns.
#' @param bc_std SD of the ballistic coefficient (no unit). Default 0, off (the CLI's
#'   `--bc-std`: 0.01).
#' @param wind_std SD of the wind speed from gusts and variation (m/s metric, mph imperial).
#'   Default 0, off (the CLI's `--wind-std`: 1.0).
#' @param wind_direction_std SD of the wind direction (radians). More than a full turn
#'   (2 * pi) warns, as an angle in degrees would.
#' @param wind_speed Mean wind speed (m/s metric, mph imperial).
#' @param wind_direction Mean wind direction in radians, the direction the wind blows FROM:
#'   0 = headwind, pi/2 = from the right (the default), pi = tailwind, 3*pi/2 = from the
#'   left. Not converted by `units`. More than a full turn (2 * pi) warns, as an angle in
#'   degrees would.
#' @param wind_vertical Vertical wind (m/s metric, mph imperial). Positive = updraft.
#' @param wind_call_error SD of your error in judging the wind speed (m/s metric, mph
#'   imperial). It adds to `wind_std` as the root of the sum of squares.
#' @param target_size Target size, one of:
#'   * a text spec as [parse_target_size()]: `"18x30"` is a rectangle 18 wide and 30 high,
#'     `"circle:10"` a circle 10 across. Inches in imperial, cm in metric.
#'     The defaults are `"18x30"` (imperial) and `"30x50"` (metric).
#'   * a list in METRES (not converted by `units`): `radius_m` (circle), `diameter_m`
#'     (circle) or both `width_m` (sideways) and `height_m` (up-down) for a rectangle.
#' @param wez_start Start range (m metric, yd imperial). Default 100.
#' @param wez_end End range, included (m metric, yd imperial). Default 1000. At least
#'   `wez_start`.
#' @param wez_step Range step (m metric, yd imperial). Must be above 0. Default 100.
#' @param drag_model The drag model `bc` was published for: `"G1"`, `"G2"`, `"G5"`, `"G6"`,
#'   `"G7"`, `"G8"`, `"GI"`, `"GS"` or `"RA4"`. Required, unless `custom_drag_table` is
#'   given.
#' @param custom_drag_table Optional drag table that replaces `drag_model` and `bc`: a
#'   [drag_table()] handle, or a `data.frame` (or list) with `mach` (rising, at least 2 rows,
#'   0 or more) and `cd` (the drag coefficient, above 0). With it, the error-source columns
#'   are unavailable (`attribution_unavailable` is `TRUE` on every row); `p_hit` is not
#'   affected.
#' @param cd_scale Multiplier on the whole drag curve of `custom_drag_table`, dimensionless
#'   (1 = no change). It has no effect without a custom table.
#' @param cant Rifle cant (tilt) in radians. Positive = clockwise as seen from the shooter.
#'   Not converted by `units`. More than a quarter turn (pi / 2) warns, as an angle in
#'   degrees would.
#' @param sight_offset_lateral_m Sideways distance from bore to sight, in metres in both
#'   unit systems. Positive = the sight is to the right of the bore.
#' @param humidity_percent Relative humidity, 0 to 100 percent in both unit systems.
#' @param units Unit system: `"metric"` (the default) or `"imperial"`. It converts
#'   `velocity`, `mass`, `diameter`, `velocity_std`, the wind speeds and errors,
#'   `target_size` text and the `wez_*` ranges. It does not convert angles (always
#'   radians), `bc_std`, `sight_offset_lateral_m`, `humidity_percent` or a `target_size`
#'   list. The results are in SI whatever `units` is.
#' @return An object of S3 class `"ballistics_wez"`: a named list, with the attribute
#'   `"units"` set to `units`. Fields:
#'   * `target_size`: the target as used, in metres: `width_m` and `height_m` for a
#'     rectangle, or `radius_m` for a circle.
#'   * `wind_speed_std_mps`: `wind_std` in m/s.
#'   * `wind_call_error_mps`: `wind_call_error` in m/s.
#'   * `combined_wind_speed_std_mps`: the wind-speed SD actually used, the root of the sum
#'     of the squares of the two above (m/s).
#'   * `num_sims_per_step`: trials per range.
#'   * `rows`: a plain list with one element per range (not a data frame). Each is a list
#'     with:
#'     * `range_m`: the range in metres, whatever `units` is.
#'     * `p_hit`: the fraction (0 to 1) of trials that landed inside the target.
#'     * `dominant_error_source`: which source adds most to the miss: `"wind_call"` (your
#'       wind-call error), `"mv_sd"` (muzzle velocity spread) or `"other"` (everything
#'       else: aim, BC, and the gust and direction spread). `NULL` when it cannot be worked
#'       out.
#'     * `wind_call_share`, `mv_sd_share`, `other_share`: each source's share (0 to 1) of
#'       the miss variance. The three add up to 1, or all are 0.
#'     * `attribution_unavailable`: `TRUE` when the three shares and the dominant source
#'       are not meaningful. This is so when the bullet does not reach that range, or a
#'       custom drag table is used. `p_hit` is still valid.
#' @examples
#' wez <- compute_wez(velocity = 807.72, bc = 0.243, drag_model = "G7", mass = 0.010886,
#'                    diameter = 0.0078232, num_sims = 100, velocity_std = 3,
#'                    wind_speed = 4, wind_std = 1, wind_call_error = 1, target_size = "60x60",
#'                    wez_start = 100, wez_end = 300, wez_step = 100)
#' t(sapply(wez$rows, function(r) c(range_m = r$range_m, p_hit = r$p_hit)))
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
                        drag_model,
                        custom_drag_table = NULL,
                        cd_scale = 1.0,
                        cant = 0,
                        sight_offset_lateral_m = 0,
                        humidity_percent = 50,
                        units = c("metric", "imperial")) {
  units <- match.arg(units)
  for (a in list(list("angle", angle), list("angle_std", angle_std), list("cant", cant))) {
    .warn_if_degrees(a[[1]], a[[2]], pi / 2)
  }
  .warn_if_degrees("wind_direction", wind_direction, 2 * pi)
  .warn_if_degrees("wind_direction_std", wind_direction_std, 2 * pi)
  if (missing(drag_model)) {
    if (is.null(custom_drag_table)) {
      if (!missing(bc)) .bc_without_model("bc", bc, "drag_model")
    } else {
      # The custom table replaces the drag model and the BC, so neither is read.
      drag_model <- "G7"
    }
  }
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
#'
#' The standard error function. For example `special_erf(1)` is about 0.8427. `NA` stays `NA`.
#'
#' @param x Numeric vector (no unit).
#' @return Numeric vector, the same length as `x`, with values between -1 and 1.
#' @examples
#' special_erf(c(0.5, 1, 2))
#' 2 * pnorm(c(0.5, 1, 2) * sqrt(2)) - 1   # the same, from base R
#' # Share of a normal group within 1 SD of its centre, on one axis
#' special_erf(1 / sqrt(2))
#' @export
special_erf <- function(x) rust_special_erf(as.double(x))

#' Complementary error function erfc(x) (vectorized)
#'
#' Equals 1 minus [special_erf()]. `NA` stays `NA`.
#'
#' @param x Numeric vector (no unit).
#' @return Numeric vector, the same length as `x`, with values between 0 and 2.
#' @examples
#' special_erfc(c(0.5, 1, 2))
#' 1 - special_erf(c(0.5, 1, 2))   # the same
#' # Share of a normal group more than 2 SD from its centre, on one axis
#' special_erfc(2 / sqrt(2))
#' @export
special_erfc <- function(x) rust_special_erfc(as.double(x))

#' Standard normal CDF Phi(z) (vectorized)
#'
#' The probability that a standard normal (bell-curve, mean 0, SD 1) value is at or below
#' `z`. For example `special_normal_cdf(1.96)` is about 0.975. `NA` stays `NA`.
#'
#' @param z Numeric vector: distance from the mean in standard deviations (no unit).
#' @return Numeric vector of probabilities between 0 and 1, the same length as `z`.
#' @examples
#' special_normal_cdf(c(-1.96, 0, 1, 1.96))
#' pnorm(c(-1.96, 0, 1, 1.96))   # the same, from base R
#' # A 3 in vertical SD: the chance a shot lands no more than 4.5 in above the group centre
#' special_normal_cdf(4.5 / 3)
#' @export
special_normal_cdf <- function(z) rust_special_normal_cdf(as.double(z))

#' Log-gamma function ln Gamma(x) (vectorized)
#'
#' The natural log of the gamma function. For a whole number n it is the log of
#' (n - 1) factorial. `NA` stays `NA`.
#'
#' @param x Numeric vector (no unit).
#' @return Numeric vector, the same length as `x`.
#' @examples
#' special_ln_gamma(c(0.5, 5, 10.5))
#' lgamma(c(0.5, 5, 10.5))        # the same, from base R
#' exp(special_ln_gamma(5))       # 4 factorial
#' @export
special_ln_gamma <- function(x) rust_special_ln_gamma(as.double(x))

#' Log-beta function ln B(a, b) (vectorized)
#'
#' The natural log of the beta function. `NA` stays `NA`.
#'
#' @param a Numeric vector (no unit). Length 1, or the same length as `b`.
#' @param b Numeric vector (no unit). Length 1, or the same length as `a`.
#' @return Numeric vector, as long as the longer of `a` and `b`. Other lengths are an error.
#' @examples
#' special_ln_beta(2, c(3, 4))
#' lbeta(2, c(3, 4))   # the same, from base R
#' @export
special_ln_beta <- function(a, b) rust_special_ln_beta(as.double(a), as.double(b))

#' List all 32 perturbation input axes and their metadata
#'
#' An "axis" is one input of a solve request that the decision-support functions can vary:
#' [perturbation_central_difference()], [perturbation_bisect_axis()], [error_budget()],
#' [tolerance_envelope()] and so on. Their `axis` argument takes the names in the `axis`
#' column. A request holds its values in SI units, so each axis is read and set in the unit
#' in the `unit` column.
#'
#' @return A `data.frame` with one row per axis and these columns:
#'   * `axis`: the axis name.
#'   * `group`: its group, one of `"projectile_drag"`, `"muzzle_velocity"`,
#'     `"zero_sight_geometry"`, `"atmosphere"`, `"wind"`, `"shot_geometry"` or `"effects"`
#'     (see [perturbation_axes_in_group()]). [explain_difference()] reports differences by
#'     group.
#'   * `kind`: `"continuous"` (a number) or `"categorical"` (a choice or a switch). Only
#'     continuous axes can be differentiated, bisected or given an uncertainty.
#'   * `unit`: the unit of a continuous axis: `"kg"`, `"m"`, `"m/turn"` (metres of barrel
#'     per full turn of the rifling), `"m/s"`, `"rad"`, `"K"` (kelvin), `"Pa"` (pascal) or
#'     `"fraction"` (relative humidity, 0 to 1, so 0.5 = 50 percent). It is `""` for
#'     `ballistic_coefficient` (no unit) and for every categorical axis.
#'   * `requires_rezero`: `TRUE` when changing the axis invalidates the zero, so the engine
#'     must re-zero the rifle for the changed solve before it is comparable.
#'   * `domain_lower`, `domain_upper`: the physical limits of the axis, `NA` when it has
#'     none. Only `relative_humidity` (0 to 1) and `wind_speed` (0 to `Inf`) have them.
#'
#'   The categorical axes are `twist_direction` (`"right"` or `"left"`), `drag_model` (for
#'   example `"G7"`) and the switches `magnus_enabled`, `coriolis_enabled` and
#'   `enhanced_spin_drift_enabled` (`TRUE` or `FALSE`). Angles are radians. A wind
#'   direction is the direction the wind blows FROM, relative to the shooter: 0 = headwind,
#'   pi/2 = from the right. `wind_vertical` is positive for an updraft.
#' @examples
#' ax <- perturbation_axes()
#' nrow(ax)
#' ax[ax$group == "atmosphere", c("axis", "kind", "unit", "requires_rezero")]
#' ax$axis[ax$kind == "categorical"]
#' @export
perturbation_axes <- function() {
  rust_perturbation_axes()
}

#' List perturbation axes belonging to a named `InputGroup`
#'
#' @param group Group name, one of `"projectile_drag"`, `"muzzle_velocity"`,
#'   `"zero_sight_geometry"`, `"atmosphere"`, `"wind"`, `"shot_geometry"` or `"effects"`.
#'   [perturbation_axes()] lists each axis with its group.
#' @return Character vector of the axis names in that group (for `"wind"`: `"wind_speed"`,
#'   `"wind_direction"` and `"wind_vertical"`). An unknown group is an error.
#' @examples
#' perturbation_axes_in_group("wind")
#' perturbation_axes_in_group("atmosphere")
#' @export
perturbation_axes_in_group <- function(group) {
  rust_perturbation_axes_in_group(group)
}

#' Evaluate a `SolveRequestV1` at explicit downrange distances via the perturbation kernel
#'
#' Solves the request once and reads the result at each distance you give. All results are
#' in SI units.
#'
#' @param request `SolveRequestV1` list or JSON string (see [solve_request_v1()]), or a
#'   resolved request (see [as_resolved_request()]).
#' @param ranges_m Numeric vector of downrange distances in metres. Each must lie inside the
#'   distance the solve covers (up to the request's `max_range_m`), or it is an error.
#' @return A `data.frame` with one row per distance and these columns:
#'   * `range_m`: the distance (m).
#'   * `drop_m`: how far the bullet is below the line of sight, in metres. Positive = below.
#'   * `windage_m`: sideways offset in metres. Positive = to the right (a wind from the
#'     right gives a negative value).
#'   * `time_s`: time of flight (s).
#'   * `velocity_mps`: speed (m/s).
#' @examples
#' req <- solve_request_v1(mass_kg = 175 * 0.00006479891,       # 175 gr
#'                         diameter_m = 0.308 * 0.0254,          # .308 in
#'                         drag_model = "g7", ballistic_coefficient = 0.262,
#'                         muzzle_velocity_mps = 2650 * 0.3048,  # 2650 ft/s
#'                         sight_height_m = 1.5 * 0.0254,        # 1.5 in
#'                         zero_distance_m = 100 * 0.9144)       # 100 yd zero
#' yd <- c(300, 600, 800)
#' ev <- perturbation_evaluate(req, ranges_m = yd * 0.9144)
#' data.frame(yd, drop_in = ev$drop_m / 0.0254, velocity_fps = ev$velocity_mps / 0.3048)
#' @export
perturbation_evaluate <- function(request, ranges_m) {
  rust_perturbation_evaluate(request, as.double(ranges_m))
}

#' Read the value of a single `InputAxis` from a solve request
#'
#' @param request `SolveRequestV1` list, or a resolved request (see [as_resolved_request()]).
#' @param axis Axis name (see [perturbation_axes()]).
#' @return The value of that axis. A continuous axis gives a number in the axis's own unit
#'   (the `unit` column of [perturbation_axes()]): for example `temperature` in kelvin
#'   (288.15 for a 15 C day), `pressure` in pascals (101325), `relative_humidity` as a
#'   fraction (0.5 = 50 percent), `wind_direction` in radians. A categorical axis gives
#'   `TRUE`/`FALSE`, a drag model name such as `"G7"` or a twist direction (`"right"` or
#'   `"left"`). It is `NULL` when the request has no value for the axis (for example an
#'   optional field you did not set, or a wind axis when the wind is given in segments).
#' @examples
#' req <- solve_request_v1(mass_kg = 175 * 0.00006479891,       # 175 gr
#'                         diameter_m = 0.308 * 0.0254,          # .308 in
#'                         drag_model = "g7", ballistic_coefficient = 0.262,
#'                         muzzle_velocity_mps = 2650 * 0.3048,  # 2650 ft/s
#'                         sight_height_m = 1.5 * 0.0254,        # 1.5 in
#'                         zero_distance_m = 100 * 0.9144)       # 100 yd zero
#' perturbation_read_axis(req, "muzzle_velocity_mps") / 0.3048   # ft/s
#' perturbation_read_axis(req, "temperature")   # kelvin: the 15 C standard day
#' perturbation_read_axis(req, "pressure")      # pascals
#' perturbation_read_axis(req, "drag_model")
#' perturbation_read_axis(req, "length")        # NULL: not set in this request
#' @export
perturbation_read_axis <- function(request, axis) {
  rust_perturbation_read_axis(request, axis)
}

#' Return a copy of a solve request with one `InputAxis` modified
#'
#' @param request `SolveRequestV1` list, or a resolved request (see [as_resolved_request()]).
#' @param axis Axis name (see [perturbation_axes()]).
#' @param value New axis value. For a continuous axis, a number in the axis's own unit (the
#'   `unit` column of [perturbation_axes()]: SI, so kelvin for `temperature`, pascals for
#'   `pressure`, a 0 to 1 fraction for `relative_humidity`, radians for angles). For a
#'   categorical axis: `TRUE`/`FALSE` for a switch, a drag model name such as `"G1"` for
#'   `drag_model`, or `"right"` / `"left"` for `twist_direction` (either in any case).
#'   Setting `ballistic_coefficient` keeps the request's `drag_model`, so give the new BC in
#'   that model; setting `drag_model` keeps the BC.
#' @return Modified `SolveRequestV1` list, rebuilt from the resolved request by the engine's
#'   reverse conversion (pressure stated as absolute, wind as shooter-relative), so it can be
#'   solved or passed to any decision-support function as an ordinary request.
#' @examples
#' req <- solve_request_v1(mass_kg = 175 * 0.00006479891,       # 175 gr
#'                         diameter_m = 0.308 * 0.0254,          # .308 in
#'                         drag_model = "g7", ballistic_coefficient = 0.262,
#'                         muzzle_velocity_mps = 2650 * 0.3048,  # 2650 ft/s
#'                         sight_height_m = 1.5 * 0.0254,        # 1.5 in
#'                         zero_distance_m = 100 * 0.9144)       # 100 yd zero
#' hot <- perturbation_with_axis(req, "temperature", (95 - 32) * 5 / 9 + 273.15)  # 95 F, in K
#' perturbation_read_axis(hot, "temperature")
#' rbind(standard = perturbation_evaluate(req, 600 * 0.9144),     # at 600 yd
#'       hot = perturbation_evaluate(hot, 600 * 0.9144))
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
#' @param x A `ResolvedSolveRequestV1` list: the `$resolved_request` of a [solve_v1()] result
#'   has the right shape. Its fields are in SI units (metres, m/s, kg, kelvin, pascals,
#'   radians, relative humidity as a 0 to 1 fraction).
#' @return `x`, with class `"ballistics_resolved_request"` added. Nothing else changes.
#' @examples
#' # A load fired at 5000 ft, with the altimeter setting (QNH) as the pressure
#' req <- solve_request_v1(mass_kg = 175 * 0.00006479891, diameter_m = 0.308 * 0.0254,
#'                         drag_model = "g7", ballistic_coefficient = 0.262,
#'                         muzzle_velocity_mps = 2650 * 0.3048,
#'                         sight_height_m = 1.5 * 0.0254, zero_distance_m = 100 * 0.9144,
#'                         atmosphere = list(pressure_pa = 29.92 * 3386.388640341,  # 29.92 inHg
#'                                           pressure_reference = "qnh",
#'                                           altitude_m = 5000 * 0.3048))
#' resolved <- solve_v1(req)$resolved_request   # already tagged
#' plain <- unclass(resolved)                   # as if read back from a saved JSON file
#' perturbation_read_axis(plain, "pressure")    # wrong: read as a new request, reduced twice
#' perturbation_read_axis(as_resolved_request(plain), "pressure")   # station pressure, Pa
#' @export
as_resolved_request <- function(x) {
  if (!is.list(x)) stop("as_resolved_request() needs a list (a ResolvedSolveRequestV1)")
  class(x) <- unique(c("ballistics_resolved_request", class(x)))
  x
}

#' Compute central-difference drop and windage sensitivities along one `InputAxis`
#'
#' Measures how much the impact moves when one input changes by a small amount. It solves
#' the shot with the input a little higher and a little lower and divides the difference
#' in impact by the size of the change.
#'
#' @param request `SolveRequestV1` list, or a resolved request (see [as_resolved_request()]).
#' @param axis Continuous axis name (see [perturbation_axes()]; a categorical axis is an
#'   error).
#' @param ranges_m Numeric vector of ranges in metres, inside the distance the request
#'   covers (up to its `max_range_m`).
#' @param step Optional step size, in the axis's own unit (the `unit` column of
#'   [perturbation_axes()]). `NULL` (the default) lets the engine choose; the size it used
#'   is returned in `step_used`.
#' @return A `data.frame` with one row per range and these columns:
#'   * `range_m`: the range (m).
#'   * `d_drop_d_x`: change in `drop_m` (metres below the line of sight, so a positive
#'     number means the bullet lands lower as the input rises) per one unit of the axis. For
#'     `muzzle_velocity_mps` that is metres per (m/s); for an angle axis, metres per
#'     radian.
#'   * `d_windage_d_x`: change in `windage_m` (metres, positive = right) per one unit of
#'     the axis.
#'   * `step_used`: the step size used, in the axis's unit.
#'   * `scheme`: `"central"` (one step each side), or `"forward_one_sided"` or
#'     `"backward_one_sided"` when one side was out of the axis's physical range (such as
#'     below 0 m/s of wind), so only the other side was used. A one-sided value is less
#'     accurate.
#' @examples
#' req <- solve_request_v1(mass_kg = 175 * 0.00006479891,       # 175 gr
#'                         diameter_m = 0.308 * 0.0254,          # .308 in
#'                         drag_model = "g7", ballistic_coefficient = 0.262,
#'                         muzzle_velocity_mps = 2650 * 0.3048,  # 2650 ft/s
#'                         sight_height_m = 1.5 * 0.0254,        # 1.5 in
#'                         zero_distance_m = 100 * 0.9144)       # 100 yd zero
#' s <- perturbation_central_difference(req, "muzzle_velocity_mps",
#'                                      ranges_m = c(300, 600) * 0.9144)
#' s
#' # Inches of extra drop for every 10 ft/s the muzzle velocity runs slow
#' -s$d_drop_d_x * (10 * 0.3048) / 0.0254
#' @export
perturbation_central_difference <- function(request, axis, ranges_m, step = NULL) {
  rust_perturbation_central_difference(request, axis, as.double(ranges_m), step)
}

#' Bisect a single continuous `InputAxis` against a monotone R predicate
#'
#' Searches for the value of one input at which a yes/no test on the result changes from
#' true to false (or false to true). For example: how low can the muzzle velocity go before
#' the drop at 500 m passes 1.5 m? It halves the search range again and again.
#'
#' @param request `SolveRequestV1` list, or a resolved request (see [as_resolved_request()]).
#' @param axis Continuous axis name (see [perturbation_axes()]).
#' @param range_m Evaluation range in metres (one number), inside the distance the request
#'   covers.
#' @param lower Lower search bound, in the axis's own unit (the `unit` column of
#'   [perturbation_axes()]).
#' @param upper Upper search bound, in the axis's own unit. The test must give a different
#'   answer at `lower` than at `upper`.
#' @param predicate R function `function(obs)` returning a single `TRUE` or `FALSE`,
#'   where `obs` is a list with `range_m`, `drop_m` (m, positive = below the line of
#'   sight), `windage_m` (m, positive = right), `time_s` (s) and `velocity_mps` (m/s) at
#'   `range_m`. It should change from one answer to the other only once between `lower` and
#'   `upper`. An error in it, or any other return value, is an error.
#' @param tolerance Stop when the search range is this narrow, in the axis's own unit
#'   (default 1e-4).
#' @return The axis value (a number in the axis's unit) where the predicate changes, found
#'   to within `tolerance`. `NULL` if the predicate gives the same answer at `lower` and
#'   `upper`; that does not say whether it is true or false throughout.
#' @examples
#' req <- solve_request_v1(mass_kg = 175 * 0.00006479891,       # 175 gr
#'                         diameter_m = 0.308 * 0.0254,          # .308 in
#'                         drag_model = "g7", ballistic_coefficient = 0.262,
#'                         muzzle_velocity_mps = 2650 * 0.3048,  # 2650 ft/s
#'                         sight_height_m = 1.5 * 0.0254,        # 1.5 in
#'                         zero_distance_m = 100 * 0.9144)       # 100 yd zero
#' # How slow can the muzzle velocity run before a 600 yd shot, held for 2650 ft/s,
#' # lands more than 4 in low?
#' r <- 600 * 0.9144
#' held <- perturbation_evaluate(req, r)$drop_m
#' mv <- perturbation_bisect_axis(req, "muzzle_velocity_mps", range_m = r,
#'                                lower = 2400 * 0.3048, upper = 2650 * 0.3048,
#'                                predicate = function(obs) obs$drop_m <= held + 4 * 0.0254)
#' mv / 0.3048   # ft/s
#' @export
perturbation_bisect_axis <- function(request, axis, range_m, lower, upper,
                                     predicate, tolerance = 1e-4) {
  rust_perturbation_bisect_axis(request, axis, range_m, lower, upper, predicate, tolerance)
}

#' Explain differences between two solve requests by symmetric counterfactual group swaps
#'
#' Says where the difference between two shots comes from. For each group of inputs
#' (see [perturbation_axes()]) it swaps that group's values from request B into A, and from
#' A into B, and averages the two changes in the result. Whatever the groups do not explain
#' is reported as an interaction remainder, not shared out among them.
#'
#' @param request_a Baseline `SolveRequestV1` or `ResolvedSolveRequestV1`.
#' @param request_b Comparison `SolveRequestV1` or `ResolvedSolveRequestV1`.
#' @param ranges_m Numeric vector of ranges in metres, inside the distance both requests
#'   cover.
#' @return A named list (the engine's `SolutionDiffReportV1`):
#'   * `schema_version`: 1.
#'   * `method`: the name of the method.
#'   * `assumptions`: plain-language caveats (character vector).
#'   * `skipped_axes`: a list of the axes that could not be swapped and were left out of
#'     their group in both directions (empty if none). Each has `group`, `axis`,
#'     `direction` (`"forward"` or `"backward"`, the two swap directions) and `reason`.
#'     Their effect goes into the interaction remainder.
#'   * `rows`: a list with one element per range, each with `range_m` (m), `total`,
#'     `contributions` and `interaction_remainder`.
#'     * `total`: the difference B minus A in the result at that range.
#'     * `contributions`: a list with one element per group, each with `group` (one of the
#'       seven group names of [perturbation_axes()]) and `delta`: that group's share of the
#'       difference.
#'     * `interaction_remainder`: what `total` has that the groups do not explain.
#'
#'   Every `total`, `delta` and `interaction_remainder` is a list of four numbers, each B
#'   minus A (a counterfactual swap): `drop_m` (m; positive means B is lower), `windage_m`
#'   (m; positive means B is further right), `time_s` (s) and `velocity_mps` (m/s).
#' @examples
#' req <- solve_request_v1(mass_kg = 175 * 0.00006479891,       # 175 gr
#'                         diameter_m = 0.308 * 0.0254,          # .308 in
#'                         drag_model = "g7", ballistic_coefficient = 0.262,
#'                         muzzle_velocity_mps = 2650 * 0.3048,  # 2650 ft/s
#'                         sight_height_m = 1.5 * 0.0254,        # 1.5 in
#'                         zero_distance_m = 100 * 0.9144)       # 100 yd zero
#' # The same rifle on a hot day at 5000 ft, with a 10 mph wind from the right
#' day2 <- req
#' day2$atmosphere <- list(temperature_k = (95 - 32) * 5 / 9 + 273.15,  # 95 F
#'                         altitude_m = 5000 * 0.3048, relative_humidity = 0.2)
#' day2$wind <- list(speed_mps = 10 * 0.44704, direction_from_rad = pi / 2)
#' d <- explain_difference(req, day2, ranges_m = 600 * 0.9144)   # at 600 yd
#' row <- d$rows[[1]]
#' data.frame(group = sapply(row$contributions, `[[`, "group"),
#'            drop_in = sapply(row$contributions, function(g) g$delta$drop_m) / 0.0254,
#'            windage_in = sapply(row$contributions, function(g) g$delta$windage_m) / 0.0254)
#' unlist(row$total)   # B minus A, SI units
#' @export
explain_difference <- function(request_a, request_b, ranges_m) {
  rust_explain_difference(request_a, request_b, as.double(ranges_m))
}

.normalize_target_geometry <- function(target) {
  if (is.null(target)) return(NULL)
  if (!is.list(target)) return(target)
  if (!is.null(target[["circle"]]) || !is.null(target[["rect"]])) return(target)
  if (!is.null(target[["radius_m"]])) {
    return(list(circle = list(radius_m = target[["radius_m"]])))
  }
  if (!is.null(target[["width_m"]]) && !is.null(target[["height_m"]])) {
    return(list(rect = list(width_m = target[["width_m"]], height_m = target[["height_m"]])))
  }
  target
}

#' Bivariate normal hit probability over a rectangular or circular target
#'
#' The chance that a shot lands inside a target when its miss is spread as a two-way
#' bell curve (vertical and sideways, possibly correlated). The target is centred on the
#' average impact point (there is no offset).
#'
#' @param var_drop Variance of the vertical impact, in square metres (m^2). This is the
#'   square of the standard deviation in metres.
#' @param var_wind Variance of the sideways impact, in m^2.
#' @param cov Covariance of the vertical and sideways impact, in m^2 (0 if they are
#'   unrelated).
#' @param target Target geometry list, in metres, centred on the average impact point:
#'   either `list(circle = list(radius_m = ...))` / `list(rect = list(width_m = ...,
#'   height_m = ...))` or the flat shorthand `list(radius_m = ...)` /
#'   `list(width_m = ..., height_m = ...)`. `radius_m` is the circle's radius. For a
#'   rectangle, `width_m` is the full sideways extent and `height_m` the full up-down extent
#'   (not half-extents). A target with no area gives 0.
#' @return Hit probability in `[0, 1]`. It is 1 if both variances are 0 and the target has
#'   area.
#' @examples
#' # Shots spread with a 3 in vertical SD and a 2 in sideways SD, in metres
#' sd_up <- 3 * 0.0254
#' sd_right <- 2 * 0.0254
#' p_hit_bivariate(var_drop = sd_up^2, var_wind = sd_right^2, cov = 0,
#'                 target = list(radius_m = 5 * 0.0254))                  # a 10 in circle
#' p_hit_bivariate(var_drop = sd_up^2, var_wind = sd_right^2, cov = 0,
#'                 target = list(width_m = 6 * 0.0254, height_m = 11 * 0.0254))  # 6 x 11 in
#' @export
p_hit_bivariate <- function(var_drop, var_wind, cov, target) {
  rust_p_hit_bivariate(var_drop, var_wind, cov, .normalize_target_geometry(target))
}

#' Propagate input uncertainties to impact covariance and ranked variance shares
#'
#' Says how much each uncertain input spreads the impact, and which one is worth measuring
#' better. For each input you give a 1-sigma uncertainty (one standard deviation). The
#' function finds how far each input moves the impact (see
#' [perturbation_central_difference()]) and adds the effects up as if the inputs were
#' independent and the effects were straight lines. It also draws a 95 percent ellipse
#' around the impact point.
#'
#' @param request `SolveRequestV1` (see [solve_request_v1()]) or `ResolvedSolveRequestV1`
#'   (see [as_resolved_request()]).
#' @param sources Named list or named numeric vector. Each name is an axis from
#'   [perturbation_axes()] and each value is that input's 1-sigma uncertainty, in the
#'   axis's own SI unit (the `unit` column there). For example
#'   `list(muzzle_velocity_mps = 3, wind_speed = 1.0)` is 3 m/s on muzzle velocity and
#'   1 m/s on wind speed. A temperature uncertainty is in kelvin, a pressure one in pascals,
#'   an angle one in radians, a relative humidity one as a 0 to 1 fraction. Only continuous
#'   axes can be used; a categorical one is listed in `unavailable_sources`.
#' @param ranges_m Numeric vector of ranges in metres, inside the distance the request
#'   covers (up to its `max_range_m`).
#' @param target Optional target for the hit probability, in metres, centred on the average
#'   impact point: `list(radius_m = ...)` for a circle or `list(width_m = ...,
#'   height_m = ...)` for a rectangle (full sideways and up-down extents). The nested form
#'   `list(circle = list(radius_m = ...))` also works. See [p_hit_bivariate()]. Without it,
#'   no hit probability is given.
#' @return An object of S3 class `"ballistics_error_budget"`: a named list
#'   (the engine's `ErrorBudgetReportV1`). Fields:
#'   * `schema_version`: 1.
#'   * `method`: the name of the method.
#'   * `assumptions`: plain-language caveats (character vector), for example that sources
#'     are treated as independent and the effects as first-order (straight-line).
#'   * `unavailable_sources`: sources that could not be used, a list (empty if none). Each
#'     has `axis`, `sigma`, `code` (such as `"categorical_axis"`) and `reason`.
#'   * `rows`: a list with one element per range, each with:
#'     * `range_m`: the range (m).
#'     * `sigma_drop_m`: standard deviation of the vertical impact (m).
#'     * `sigma_windage_m`: standard deviation of the sideways impact (m).
#'     * `covariance_m2`: how the vertical and sideways impact vary together (m^2).
#'     * `ellipse_95`: the 95 percent ellipse, a list with `semi_major_m` and `semi_minor_m`
#'       (half of its long and short axes, m), `rotation_rad` (radians, direction of the
#'       long axis measured from the vertical (drop) axis toward the sideways (windage)
#'       axis) and `area_m2` (m^2).
#'     * `p_hit`: probability the impact is inside `target`; `NULL` if `target` is `NULL`.
#'     * `sources`: the sources, ranked from the one that adds most to the least, a list
#'       where each has:
#'       * `axis`: the input's name.
#'       * `sigma`: the uncertainty you gave, in the axis's unit.
#'       * `d_drop_d_x`, `d_windage_d_x`: metres of drop (positive = lower) and of sideways
#'         impact (positive = right) per one unit of the axis.
#'       * `scheme`: `"central"`, `"forward_one_sided"` or `"backward_one_sided"` (see
#'         [perturbation_central_difference()]). One-sided is normal for `wind_speed` in
#'         still air.
#'       * `variance_share`: the fraction (0 to 1) of the total impact variance (vertical
#'         plus sideways) from this source. The shares add up to 1.
#'       * `ellipse_area_reduction_m2`: how much the 95 percent ellipse area (m^2) would
#'         shrink if only this source were known perfectly. With only two sources this is
#'         the same for both (use `variance_share` instead).
#'       * `p_hit_gain_if_perfect`: how much `p_hit` would rise if only this source were
#'         known perfectly; `NULL` without a target.
#'     * `priority_statement`: one sentence naming the input most worth measuring better at
#'       that range.
#' @examples
#' req <- solve_request_v1(mass_kg = 0.010886, diameter_m = 0.0078232, drag_model = "g7",
#'                         ballistic_coefficient = 0.243, muzzle_velocity_mps = 807.72,
#'                         max_range_m = 800, zero_distance_m = 100, sight_height_m = 0.0381,
#'                         twist_rate_m_per_turn = 0.254,
#'                         wind = list(speed_mps = 4, direction_from_rad = pi / 2))
#' eb <- error_budget(req, sources = c(muzzle_velocity_mps = 3, wind_speed = 1),
#'                    ranges_m = c(300, 500), target = list(width_m = 0.3, height_m = 0.5))
#' eb$rows[[2]]$p_hit
#' eb$rows[[2]]$priority_statement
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
#' For each input you name, finds how far it can move up and down from its current value,
#' with everything else held fixed, before the impact leaves the target. For example: how
#' far off may the wind speed be before I miss a circle of radius 0.25 m at 500 m? The
#' bounds are one input at a time: two inputs each at their limit together may miss even if
#' either alone would not. They are not probabilities.
#'
#' @param request `SolveRequestV1` (see [solve_request_v1()]) or `ResolvedSolveRequestV1`
#'   (see [as_resolved_request()]).
#' @param axes Character vector of axis names from [perturbation_axes()]. Continuous axes
#'   only; a categorical one is listed in `unavailable_axes`.
#' @param range_m Target range in metres (one number), inside the distance the request
#'   covers (up to its `max_range_m`).
#' @param target Target geometry, in metres, centred on the nominal impact point (the
#'   current impact with every input at its value): `list(radius_m = ...)` for a circle or
#'   `list(width_m = ..., height_m = ...)` for a rectangle (full sideways and up-down
#'   extents). The nested form `list(circle = list(radius_m = ...))` also works. See
#'   [p_hit_bivariate()].
#' @param domains Named list with one entry per axis in `axes`: `c(lower, upper)`, the
#'   range to search, in the axis's own unit (the `unit` column of [perturbation_axes()]).
#'   The axis's current value must lie strictly between the two. Required: an axis with no
#'   entry is an error.
#'   For `wind_speed` the lower bound may not be below 0; for `relative_humidity` the
#'   bounds must lie in 0 to 1.
#' @return An object of S3 class `"ballistics_tolerance"`: a named list (the engine's
#'   `ToleranceReportV1`). Fields:
#'   * `schema_version`: 1.
#'   * `method`: the name of the method.
#'   * `assumptions`: plain-language caveats (character vector).
#'   * `range_m`: the range (m).
#'   * `unavailable_axes`: axes that could not be searched, a list (empty if none). Each has
#'     `axis`, `code` (such as `"categorical_axis"`) and `reason`.
#'   * `axes`: a list with one element per searched axis, in the order requested, each with:
#'     * `axis`: the axis name.
#'     * `nominal`: the axis's current value, in its unit.
#'     * `nominal_inside_target`: `TRUE` when the current impact is inside the target. It is
#'       `FALSE` only for a target with no area; then nothing is searched.
#'     * `near_bound`: the value, between the lower bound of the domain and `nominal`, at
#'       which the impact leaves the target; `NULL` if it does not leave within the domain.
#'     * `far_bound`: the same between `nominal` and the upper bound of the domain.
#'     * `near_limiting_boundary`, `far_limiting_boundary`: which edge of the target is
#'       crossed at that bound: `"top"`, `"bottom"` (up-down, bottom = the bullet lands
#'       lower), `"left"`, `"right"` (sideways, as the shooter sees it) or `"radial"` (a
#'       circle). `NULL` when there is no bound.
#'     * `unbounded_in_domain`: `TRUE` when the impact stays inside the target over the
#'       whole domain in both directions.
#'     * `near_has_no_effect`, `far_has_no_effect`: `TRUE` when there is no bound because
#'       the input has no measurable effect on the impact in that direction.
#'     * `near_at_physical_boundary`, `far_at_physical_boundary`: `TRUE` when `nominal` sits
#'       on the axis's own physical limit (for example calm wind), so that direction was
#'       not searched.
#'     * `margin_linear_m`: the smaller half-extent of the target (m): the radius for a
#'       circle, half the shorter side for a rectangle. The same for every axis.
#' @examples
#' req <- solve_request_v1(mass_kg = 0.010886, diameter_m = 0.0078232, drag_model = "g7",
#'                         ballistic_coefficient = 0.243, muzzle_velocity_mps = 807.72,
#'                         max_range_m = 800, zero_distance_m = 100, sight_height_m = 0.0381,
#'                         twist_rate_m_per_turn = 0.254,
#'                         wind = list(speed_mps = 4, direction_from_rad = pi / 2))
#' tol <- tolerance_envelope(req, "wind_speed", range_m = 500,
#'                           target = list(radius_m = 0.25),
#'                           domains = list(wind_speed = c(0, 15)))
#' c(tol$axes[[1]]$near_bound, tol$axes[[1]]$far_bound)  # wind speed limits, m/s
#' @export
tolerance_envelope <- function(request, axes, range_m, target, domains) {
  axes <- as.character(axes)
  if (missing(domains) || is.null(domains)) domains <- list()
  absent <- setdiff(axes, names(domains))
  if (length(absent) > 0L) {
    stop(sprintf(paste0("`domains` needs a c(lower, upper) search range for each axis, in the ",
                        "axis's unit (see perturbation_axes()); missing: %s"),
                 paste(absent, collapse = ", ")), call. = FALSE)
  }
  res <- rust_tolerance_envelope(
    request, axes, range_m, .normalize_target_geometry(target), domains
  )
  class(res) <- c("ballistics_tolerance", class(res))
  res
}
