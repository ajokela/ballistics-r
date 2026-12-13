#' Create a Mach-keyed Drop Scale Factor (`DsfTable`) handle
#'
#' A drop scale factor (DSF) is a multiplier on the bullet drop below the line of sight. A DSF
#' of 1.05 makes the drop 5 percent bigger; 1 changes nothing. A DSF table keys these
#' multipliers to Mach number (the bullet's speed divided by the local speed of sound), so you
#' can correct the transonic zone, where drag models are least reliable. Get one point from
#' a shot with [derive_dsf_point()]. Apply a table with [apply_dsf_trajectory()].
#'
#' @section Rules for the points:
#' * `mach` has no unit and must be above 0 and below 1.2. Faster shots belong to
#'   muzzle-velocity truing ([true_velocity()], [multi_observation_truing()]).
#' * `dsf` has no unit and must be above 0.5 and below 2.
#' * A table holds at most 6 points. More is an error. Points are kept sorted by Mach.
#'
#' @section How the table is read:
#' At a bullet speed of Mach `m`:
#' * At or below the lowest point's Mach, the lowest point's DSF is used.
#' * Between two points, the DSF is interpolated in a straight line.
#' * Above the highest point, the DSF slides in a straight line to 1 at Mach 1.2.
#' * At Mach 1.2 and above, and for an empty table, the DSF is 1 (no change).
#'
#' @section Methods of the handle:
#' * `$points()`: a `data.frame` of the table, columns `mach` and `dsf`, sorted by Mach.
#' * `$factor_at(mach)`: the DSF at each Mach number in a numeric vector (`NA` stays `NA`).
#' * `$upsert(mach, dsf)`: add a point. A point within 0.05 Mach of an existing one replaces
#'   it. Returns `"appended"`, or `"replaced(mach=...,dsf=...)"` naming the point it replaced.
#'   Errors if the table already holds 6 points.
#'
#' @param points `NULL` (default) for an empty table, or a `data.frame` (or a list of rows,
#'   each `list(mach = , dsf = )`) with the columns `mach` and `dsf`, both required, both
#'   without a unit.
#' @return An opaque handle of class `"DsfTableHandle"` with the methods above.
#' @examples
#' tab <- dsf_table(data.frame(mach = c(0.9, 1.0), dsf = c(1.04, 1.02)))
#' tab$points()
#' # Below the lowest point, between the two, above the highest, and at Mach 1.2
#' tab$factor_at(c(0.8, 0.95, 1.1, 1.2))
#' # A new point within 0.05 Mach of an existing one replaces it
#' tab$upsert(mach = 0.92, dsf = 1.05)
#' tab$points()
#' @export
dsf_table <- function(points = NULL) {
  DsfTableHandle$from_points(points)
}

#' Back-solve true muzzle velocity from a downrange chronograph reading
#'
#' Use this when the chronograph screen is some distance in front of the muzzle, so the bullet
#' has already slowed down when it was timed. The function finds the muzzle velocity that, in
#' the drag model, gives your reading at the screen distance.
#'
#' @section Units:
#' `units` sets the unit of the numeric arguments (the list below is metric / imperial).
#' Only `screen_distance_m` and the velocity bands in `bc_segments` ignore it.
#' * `measured_velocity`: m/s / fps.
#' * `mass`: kilograms / grains. `diameter`: metres / inches.
#' * `temperature`: degrees C / degrees F. `pressure`: hPa / inHg. `altitude`: metres / feet.
#' * `screen_distance_m`: metres in both systems.
#' * `bc_segments`: `velocity_min` and `velocity_max` in fps in both systems.
#'
#' @param measured_velocity Speed read at the screen: m/s (metric) or fps (imperial).
#' @param screen_distance_m Distance from the muzzle to the screen, in metres in both unit
#'   systems (default 3).
#' @param bc Ballistic coefficient (no unit) for `drag_model`. Give `drag_model` with it: a
#'   BC without its drag model is an error, since a BC means nothing without the model it was
#'   published for. Left out together with `drag_model`, 0.5 (G1).
#' @param drag_model The drag model `bc` (and `bc_segments`) was published for: `"G1"` or
#'   `"G7"`, in any letter case. Required with `bc` or `bc_segments`; the default `"G1"` goes
#'   only with the default BC. (The CLI's `true-velocity` reads `--bc` without
#'   `--drag-model` as G1.)
#' @param mass Bullet mass: kg (metric, default 0.010886, which is 168 grains) or grains
#'   (imperial, default 168).
#' @param diameter Bullet diameter: metres (metric, default 0.00782) or inches (imperial,
#'   default 0.308).
#' @param temperature Air temperature at the rifle: degrees C (metric) or F (imperial). `NULL`
#'   (default) means no reading, and the standard (ICAO) temperature for `altitude` is used.
#' @param pressure Station pressure, the actual air pressure where you shoot (not corrected to
#'   sea level): hPa (metric) or inHg (imperial). `NULL` (default) means standard pressure for
#'   `altitude`.
#' @param humidity_pct Relative humidity in percent, 0 to 100 (default 50).
#' @param altitude Station altitude: metres (metric) or feet (imperial). Default 0.
#' @param bc_segments `NULL` (default, one BC for all speeds) or a `data.frame` (or list of
#'   rows) of velocity bands, each with all three of: `velocity_min` and `velocity_max` (bullet
#'   speed band, fps in BOTH unit systems) and `bc_value` (BC for that band, in `drag_model`;
#'   `bc` is accepted as a synonym). Needs `drag_model`.
#' @param units `"metric"` (default) or `"imperial"`: the unit system of the arguments above.
#' @return A named list:
#' * `muzzle_velocity_fps`: the back-solved muzzle velocity, fps.
#' * `iterations`: number of solver iterations used (integer).
#' * `muzzle_velocity_mps`: the same velocity in m/s; only present when `units = "metric"`.
#' @seealso [true_velocity()] and [multi_observation_truing()] for velocity truing from drop.
#' @examples
#' # The chronograph, 15 ft in front of the muzzle, read 2620 fps. Reference load:
#' # 175 gr .308, G7 BC 0.262. (Metric is the default; the screen distance is in metres.)
#' mv <- correct_chrono_velocity(measured_velocity = 2620, screen_distance_m = 15 * 0.3048,
#'                               bc = 0.262, drag_model = "G7", mass = 175, diameter = 0.308,
#'                               units = "imperial")
#' mv$muzzle_velocity_fps
#' # The same reading in metric units: m/s, kg and metres
#' correct_chrono_velocity(2620 * 0.3048, screen_distance_m = 15 * 0.3048, bc = 0.262,
#'                         drag_model = "G7", mass = 175 * 0.00006479891,
#'                         diameter = 0.308 * 0.0254)$muzzle_velocity_mps
#' @export
correct_chrono_velocity <- function(measured_velocity,
                                    screen_distance_m = 3.0,
                                    bc = 0.5,
                                    drag_model = "G1",
                                    mass = if (match.arg(units) == "imperial") 168 else 0.010886,
                                    diameter = if (match.arg(units) == "imperial") 0.308 else 0.00782,
                                    temperature = NULL,
                                    pressure = NULL,
                                    humidity_pct = 50,
                                    altitude = 0,
                                    bc_segments = NULL,
                                    units = c("metric", "imperial")) {
  units <- match.arg(units)
  if (missing(drag_model)) {
    if (!missing(bc)) .bc_without_model("bc", bc, "drag_model")
    if (!is.null(bc_segments)) .bc_without_model("bc_segments", bc_segments, "drag_model")
  }
  v_fps <- if (units == "metric") measured_velocity / 0.3048 else measured_velocity
  m_gr <- if (units == "metric") mass / 0.00006479891 else mass
  d_in <- if (units == "metric") diameter / 0.0254 else diameter
  t_f <- if (is.null(temperature)) NULL else if (units == "metric") temperature * 9 / 5 + 32 else temperature
  p_in <- if (is.null(pressure)) NULL else if (units == "metric") pressure / .HPA_PER_INHG else pressure
  a_ft <- if (units == "metric") altitude / 0.3048 else altitude
  res <- rust_correct_chrono_velocity_fps(
    v_fps, screen_distance_m, bc, drag_model, m_gr, d_in,
    t_f, p_in, humidity_pct, a_ft, bc_segments
  )
  if (units == "metric") {
    res[["muzzle_velocity_mps"]] <- res[["muzzle_velocity_fps"]] * 0.3048
  }
  res
}

#' Back-solve effective muzzle velocity from a single observed drop (MIL)
#'
#' Finds the "effective" muzzle velocity: the speed at which the model puts the bullet the
#' measured number of mil below the line of sight at `range`, for a rifle zeroed at
#' `zero_distance`. It absorbs every error in your inputs (BC, true velocity, air), so it is a
#' fitting number, not a chronograph reading. For several observations at once, and to fit BC
#' as well, use [multi_observation_truing()].
#'
#' @section Units:
#' `units` sets the unit of the numeric arguments (metric / imperial). The drop is always in
#' mil.
#' * `range`, `zero_distance`: metres / yards. `sight_height`: metres / inches.
#' * `mass`: kilograms / grains. `diameter`: metres / inches.
#' * `temperature`: degrees C / degrees F. `pressure`: hPa / inHg. `altitude`: metres / feet.
#' * `bc_segments`: `velocity_min` and `velocity_max` in fps in both systems.
#'
#' @param measured_drop_mil Observed drop in mil (milliradians; 1 mil is 3.6 inches at 100
#'   yards). Positive means the bullet struck below the line of sight.
#' @param range Target range: metres (metric) or yards (imperial).
#' @param bc Ballistic coefficient (no unit) for `drag_model`.
#' @param drag_model The drag model `bc` (and `bc_segments`) was published for: `"G1"` or
#'   `"G7"`, in any letter case. Required: a BC without its drag model is an error, since a
#'   BC means nothing without the model it was published for. (The CLI's `true-velocity`
#'   reads `--bc` without `--drag-model` as G1.)
#' @param mass Bullet mass: kg (metric, default 0.010886 = 168 grains) or grains (imperial,
#'   default 168).
#' @param diameter Bullet diameter: metres (metric, default 0.00782) or inches (imperial,
#'   default 0.308).
#' @param zero_distance Distance at which the rifle is zeroed: metres or yards. Default 100 in
#'   either system.
#' @param sight_height Height of the sight line above the bore: metres (metric, default 0.05)
#'   or inches (imperial, default 2, the CLI's).
#' @param temperature Air temperature: degrees C or F. `NULL` (default) means no reading, and
#'   the standard (ICAO) temperature for `altitude` is used.
#' @param pressure Station pressure (actual, not sea-level corrected): hPa or inHg. `NULL`
#'   (default) means standard pressure for `altitude`.
#' @param humidity_pct Relative humidity in percent, 0 to 100 (default 50).
#' @param altitude Station altitude: metres or feet. Default 0.
#' @param bc_segments `NULL` (default) or a `data.frame` (or list of rows) of velocity bands,
#'   each with `velocity_min` and `velocity_max` (fps in BOTH unit systems) and `bc_value`
#'   (BC for that band, in `drag_model`; `bc` is accepted as a synonym). All three are
#'   required.
#' @param units `"metric"` (default) or `"imperial"`: the unit system of the arguments above.
#' @return A named list:
#' * `effective_velocity_fps`: the fitted muzzle velocity, fps.
#' * `iterations`: number of search iterations used (integer).
#' * `final_error_mil`: model drop minus measured drop at the fitted velocity, in mil.
#'   Positive means the model still shows more drop than you measured.
#' * `calculated_drop_mil`: the model's drop in mil at the fitted velocity.
#' * `confidence`: `"high"` (converged, absolute error under 0.005 mil), `"medium"` (converged
#'   to within 0.01 mil, or stopped early with error under 0.1 mil) or `"low"` (did not
#'   converge, error 0.1 mil or more).
#' * `effective_velocity_mps`: the same velocity in m/s; only present when
#'   `units = "metric"`.
#' @examples
#' # A 168 grain .308 (G1 BC 0.475) landed 3.65 mil below the line of sight at 600 yards.
#' true_velocity(measured_drop_mil = 3.65, range = 600, bc = 0.475, drag_model = "G1",
#'               units = "imperial")
#' @seealso [multi_observation_truing()], [correct_chrono_velocity()]
#' @export
true_velocity <- function(measured_drop_mil,
                          range,
                          bc,
                          drag_model,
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
  if (missing(drag_model) && !missing(bc)) .bc_without_model("bc", bc, "drag_model")
  r_yd <- if (units == "metric") range / 0.9144 else range
  z_yd <- if (units == "metric") zero_distance / 0.9144 else zero_distance
  m_gr <- if (units == "metric") mass / 0.00006479891 else mass
  d_in <- if (units == "metric") diameter / 0.0254 else diameter
  sh_in <- if (units == "metric") sight_height / 0.0254 else sight_height
  t_f <- if (is.null(temperature)) NULL else if (units == "metric") temperature * 9 / 5 + 32 else temperature
  p_in <- if (is.null(pressure)) NULL else if (units == "metric") pressure / .HPA_PER_INHG else pressure
  a_ft <- if (units == "metric") altitude / 0.3048 else altitude
  res <- rust_calculate_true_velocity_local(
    measured_drop_mil, r_yd, bc, drag_model, m_gr, d_in, z_yd, sh_in,
    t_f, p_in, humidity_pct, a_ft, bc_segments
  )
  if (units == "metric") {
    res[["effective_velocity_mps"]] <- res[["effective_velocity_fps"]] * 0.3048
  }
  res
}

#' Multi-observation joint MV and BC truing
#'
#' Fits the muzzle velocity (MV) to drops you measured at two or more ranges. When the ranges
#' are spread out enough (including a transonic one) it also fits the ballistic coefficient
#' (BC). When they are not, it keeps your BC and fits MV only, and says why in `reason`. A fit
#' with as many observations as fitted values is exactly determined: its residuals are zero by
#' construction and `quality` says so.
#'
#' @section What `dial_cf` does:
#' The scope's tracking correction factor (CF) is the true angle the turret delivers divided by
#' the angle you dialed (from [tall_target()]; 0.95 means 5 percent under-tracking). Angular
#' observations (`drop_unit` `"mil"` or `"moa"`) are multiplied by it before the fit, so the
#' tracking error is not baked into the fitted MV and BC. In the result, `observed_drop`,
#' `predicted_drop`, `residual` and `rms` are divided by it again, so they read in scope
#' (dial) units. `fitted_mv_fps` and `fitted_bc` are true values. `drop_unit = "in"` is a tape
#' measurement and is never scaled.
#'
#' @param observations The measured drops. One of:
#'   * a `data.frame` with columns `range_yd` (yards; `range` is accepted as a synonym) and
#'     `drop`;
#'   * a list of observations, each `list(range_yd = , drop = )`;
#'   * a character vector of `"RANGE:DROP"` strings, such as `"600:5.1"`.
#'
#'   `drop` is in `drop_unit` and positive means below the line of sight; it must not be zero.
#'   Ranges must be positive and differ from each other. In a `data.frame` or list the range is
#'   always yards. In a string it is yards when `units = "imperial"` and metres when
#'   `units = "metric"`; the report always gives yards.
#' @param drop_unit Unit of the drops: `"mil"` (milliradians; 1 mil is 3.6 inches at 100
#'   yards), `"moa"` (true minutes of angle) or `"in"` (inches of drop below the line of
#'   sight, a linear tape measurement rather than an angle).
#' @param bc_input Your nominal ballistic coefficient (no unit), the starting point of the fit
#'   and the value kept if BC cannot be fitted. Give `drag_model` with it: a BC without its
#'   drag model is an error, since a BC means nothing without the model it was published
#'   for. Left out together with `drag_model`, 0.25 (G7), a G7 BC for the default 168 gr .308.
#' @param drag_model The drag model `bc_input` (and `bc_segments`) was published for: `"G1"`
#'   or `"G7"`, in any letter case. Required with `bc_input` or `bc_segments`; the default
#'   `"G7"` goes only with the default BC 0.25. (The CLI's `true-velocity` requires `--bc` and
#'   reads it without `--drag-model` as G1.)
#' @param mass_gr Bullet mass in grains (default 168).
#' @param diameter_in Bullet diameter in inches (default 0.308).
#' @param zero_yd Zero distance in yards (default 100).
#' @param sight_in Sight height above the bore in inches (default 2, the CLI's).
#' @param temperature_f Air temperature in degrees F. `NULL` (default) means no reading, and
#'   the standard (ICAO) temperature for `altitude_ft` is used.
#' @param pressure_inhg Station pressure in inHg (actual, not sea-level corrected). `NULL`
#'   (default) means standard pressure for `altitude_ft`.
#' @param humidity_pct Relative humidity in percent, 0 to 100 (default 50).
#' @param altitude_ft Station altitude in feet (default 0).
#' @param bc_segments `NULL` (default) or a `data.frame` (or list of rows) of velocity bands,
#'   each with `velocity_min` and `velocity_max` (fps) and `bc_value` (BC for that band, in
#'   `drag_model`; `bc` is accepted as a synonym). All three are required. Needs
#'   `drag_model`.
#' @param dial_cf Scope elevation tracking correction factor, no unit, strictly between 0.5 and
#'   1.5 (default 1, meaning no correction). See the section above. Ignored when
#'   `drop_unit = "in"`.
#' @param units `"imperial"` (default) or `"metric"`. This only changes how the ranges in
#'   string `observations` are read (yards or metres). It changes no other number, and all
#'   other arguments are imperial either way.
#' @return A named list:
#' * `fitted_mv_fps`: fitted muzzle velocity, fps.
#' * `fitted_bc`: the BC after fitting. Equal to `bc_input` when `bc_fitted` is `FALSE`.
#' * `bc_input`: the BC you supplied.
#' * `bc_fitted`: `TRUE` if the observations could separate BC from MV and BC was fitted;
#'   `FALSE` if only MV was fitted and BC was held at `bc_input`.
#' * `observations`: a `data.frame` with one row per observation: `range_yd` (yards),
#'   `observed_drop`, `predicted_drop` and `residual` (all three in `drop_unit`, scope units
#'   after `dial_cf`; residual is predicted minus observed).
#' * `rms`: root-mean-square of the residuals, in `drop_unit`.
#' * `iterations`: iterations used (integer). `converged`: `TRUE` if the fit settled.
#' * `sensitivity_ratio`: how strongly BC moves the drops compared with MV (no unit). BC is
#'   only fitted at 0.2 or more.
#' * `condition_number`: how entangled MV and BC are in these observations (no unit). BC is
#'   only fitted at 1000 or less; a large value means the ranges are too alike.
#' * `quality`: a one-line plain-English verdict on the fit.
#' * `reason`: why BC was held at `bc_input`, or `""` when there is nothing to explain.
#' * `mach_1_2_distance_m`: distance in metres where the fitted load slows below Mach 1.2,
#'   found on a 3000 yard solve. `NULL` if it never does. Feed it to [mv_calibration_window()].
#' * `window_solved_range_m`: how far in metres that solve actually reached.
#' * `muzzle_mach`: the fitted load's Mach number at the muzzle.
#' @examples
#' # Drops in mil from a 168 gr .308, G1 BC 0.475, that really leaves at 2680 fps
#' obs <- data.frame(range_yd = c(300, 600, 900), drop = c(1.25, 4.45, 9.05))
#' fit <- multi_observation_truing(obs, bc_input = 0.475, drag_model = "G1")
#' fit$fitted_mv_fps
#' fit$observations
#' @seealso [true_velocity()], [plan_truing_experiment()] to choose the ranges,
#'   [uncertainty_truing()] for error bars, [tall_target()] for `dial_cf`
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
  if (missing(drag_model)) {
    if (!missing(bc_input)) .bc_without_model("bc_input", bc_input, "drag_model")
    if (!is.null(bc_segments)) .bc_without_model("bc_segments", bc_segments, "drag_model")
  }
  rust_run_multi_observation_truing(
    observations, drop_unit, bc_input, drag_model, mass_gr, diameter_in,
    zero_yd, sight_in, temperature_f, pressure_inhg, humidity_pct, altitude_ft,
    bc_segments, dial_cf, units
  )
}

#' Compute the recommended MV calibration range window (meters) from Mach 1.2 distance
#'
#' Muzzle velocity should be calibrated on shots that are not too far inside the transonic
#' zone. The window runs from 90 percent of the distance at which the bullet slows to Mach 1.2,
#' up to that distance.
#'
#' @param mach_1_2_distance_m Distance in metres where the bullet's speed falls below Mach 1.2,
#'   such as `mach_1_2_distance_m` from [multi_observation_truing()]. `NULL` is allowed.
#' @return A named list `list(near_m, far_m)`, both in metres: `near_m` is 0.9 times the input
#'   and `far_m` is the input. `NULL` when the input is `NULL`.
#' @seealso [dsf_window_start()]
#' @examples
#' # Fit the reference load (175 gr .308, G7 BC 0.262) to drops measured in mil
#' obs <- data.frame(range_yd = c(300, 600, 900), drop = c(1.40, 4.58, 9.10))
#' fit <- multi_observation_truing(obs, bc_input = 0.262, drag_model = "G7", mass_gr = 175,
#'                                 sight_in = 1.5)
#' w <- mv_calibration_window(fit$mach_1_2_distance_m)
#' unlist(w)            # metres
#' unlist(w) / 0.9144   # yards
#' @export
mv_calibration_window <- function(mach_1_2_distance_m) {
  rust_mv_calibration_window(mach_1_2_distance_m)
}

#' Compute the DSF truing window start distance (meters) from Mach 0.9 distance
#'
#' Drop scale factors ([dsf_table()]) are meant for shots at or beyond the point where the
#' bullet slows to Mach 0.9. The window starts at 90 percent of that distance.
#'
#' @param mach_0_9_distance_m Distance in metres where the bullet's speed falls below Mach 0.9.
#'   `NULL` is allowed.
#' @return A number: 0.9 times the input, in metres. `NULL` when the input is `NULL`.
#' @seealso [mv_calibration_window()], [derive_dsf_point()]
#' @examples
#' # Where the reference load slows below Mach 0.9
#' load <- ballistic_inputs(muzzle_velocity = 2650, bc_value = 0.262, bc_type = "G7",
#'                          bullet_mass = 175, bullet_diameter = 0.308, sight_height = 1.5)
#' traj <- solve_trajectory(load, max_range = 1600, units = "imperial")
#' m09 <- traj$mach_0_9_distance_yd * 0.9144   # yards to metres
#' dsf_window_start(m09)            # metres
#' dsf_window_start(m09) / 0.9144   # yards
#' @export
dsf_window_start <- function(mach_0_9_distance_m) {
  rust_dsf_window_start(mach_0_9_distance_m)
}

#' Discretize a candidate range interval (yards) for truing experiment planning
#'
#' Turns a range interval into evenly spaced candidate ranges, the first step of
#' [plan_truing_experiment()].
#'
#' @param start_yd Start range in yards.
#' @param end_yd End range in yards. Must not be smaller than `start_yd`.
#' @param step_yd Step in yards. Must be positive.
#' @return A numeric vector of candidate ranges in yards, from `start_yd` in steps of
#'   `step_yd`, never past `end_yd`.
#' @examples
#' # Every 100 yd from 300 to 1200 yd
#' discretize_truing_ranges(start_yd = 300, end_yd = 1200, step_yd = 100)
#' # A step that does not divide the interval stops short of the end
#' discretize_truing_ranges(300, 1050, 100)
#' @export
discretize_truing_ranges <- function(start_yd, end_yd, step_yd) {
  rust_discretize_truing_range_interval(start_yd, end_yd, step_yd)
}

#' Design an optimal observation-range plan for identifiable MV/BC truing
#'
#' Chooses which of your available target distances to shoot at so that a fit can tell muzzle
#' velocity (MV) from ballistic coefficient (BC). It searches the combinations of
#' `candidate_ranges_yd` and returns the best set of `observation_count` stations.
#'
#' @section Request fields:
#' `request` is a named list. Field names are exact and an unknown name is an error. Every
#' field is required.
#' * `model`: a list, see "Model fields" below.
#' * `candidate_ranges_yd`: numeric vector of ranges you can shoot at, in yards. Invalid,
#'   repeated or unreachable ones are set aside and reported in `rejected_candidates`. Use
#'   [discretize_truing_ranges()] to build it from an interval.
#' * `observation_count`: how many stations to choose, a whole number of 2 or more.
#' * `minimum_separation_yd`: smallest allowed gap between two chosen stations, yards, 0 or
#'   more.
#' * `measurement_sigma_1sd`: how precisely you can measure a drop (one standard deviation),
#'   in `drop_unit`.
#' * `drop_unit`: `"mil"`, `"moa"` or `"in"` (inches below the line of sight), lower case.
#'
#' @section Model fields:
#' The load and the air the plan is designed for. Imperial units, except where noted. All are
#' required except `temperature_f` and `pressure_inhg`. Field names are exact and an unknown
#' name is an error.
#' * `muzzle_velocity_fps`: nominal muzzle velocity, fps, from 1000 to 5000.
#' * `ballistic_coefficient`: nominal BC, no unit, from 0.05 to 2.
#' * `drag_model`: `"g1"` or `"g7"`, lower case.
#' * `mass_gr`: bullet mass, grains. `diameter_in`: bullet diameter, inches.
#' * `zero_distance_yd`: zero distance, yards. `sight_height_in`: sight height over the bore,
#'   inches. All four must be positive.
#' * `temperature_f`: air temperature, degrees F. Optional: leave it out (or `NULL`) and the
#'   standard (ICAO) temperature for `altitude_ft` is used.
#' * `pressure_inhg`: station pressure, inHg. Optional in the same way.
#' * `humidity_pct`: relative humidity, percent from 0 to 100.
#' * `altitude_ft`: station altitude, feet.
#'
#' @param request Named list as described above.
#' @return A named list:
#' * `mode`: `"joint_mv_bc"` if the chosen stations can separate MV from BC, or `"mv_only"` if
#'   they can only fix MV.
#' * `selected_stations`: list with one entry per chosen station, each a list of
#'   `input_index` (zero-based position in `candidate_ranges_yd`), `range_yd` (yards),
#'   `predicted_drop` (in `drop_unit`), `scaled_mv_sensitivity` and `scaled_bc_sensitivity`
#'   (how far the drop moves, in measurement sigmas, for a 100 percent change in MV or BC) and
#'   `leave_one_out_information_gain_nats` (information lost if this station is dropped).
#' * `unselected_candidate_ranges_yd`: usable ranges that were not chosen, yards.
#' * `rejected_candidates`: list of `input_index`, `range_yd`, `reason` (`"invalid_range"`,
#'   `"duplicate_range"` or `"unreachable"`) and `detail` (text). Empty if none.
#' * `information`: list of design diagnostics: `sensitivity_ratio`, `condition_number`
#'   (`NULL` if the design cannot separate MV from BC), `minimum_singular_value`,
#'   `maximum_singular_value`, `weak_axis_fractional_sigma_1sd` (the 1-sigma uncertainty, as a
#'   fraction, on the weakest combination of MV and BC; `NULL` if not separable),
#'   `log_determinant` (`NULL` if not separable) and `expected_information_gain_nats`.
#' * `requested_observation_count`, `minimum_separation_yd`, `measurement_sigma_1sd`,
#'   `measurement_drop_unit`: your request, echoed.
#' * `eligible_candidate_count`: number of usable candidate ranges.
#' * `raw_combination_count`, `evaluated_design_count`: station sets possible and station sets
#'   scored.
#' * `search_strategy`: `"exhaustive"` or `"greedy_exchange"` (used when there are too many
#'   combinations).
#' * `warnings`: character vector of limits of the plan.
#' @seealso [multi_observation_truing()], [uncertainty_truing()]
#' @examples
#' # The reference load: 175 gr .308, G7 BC 0.262, 2650 fps, 1.5 in sight, 100 yd zero
#' model <- list(muzzle_velocity_fps = 2650, ballistic_coefficient = 0.262, drag_model = "g7",
#'               mass_gr = 175, diameter_in = 0.308, zero_distance_yd = 100,
#'               sight_height_in = 1.5, humidity_pct = 50, altitude_ft = 0)
#' # Pick 3 of the ranges 300 to 1200 yd, at least 200 yd apart; drops read to 0.1 mil
#' plan <- plan_truing_experiment(list(model = model,
#'   candidate_ranges_yd = discretize_truing_ranges(300, 1200, 100),
#'   observation_count = 3, minimum_separation_yd = 200,
#'   measurement_sigma_1sd = 0.1, drop_unit = "mil"))
#' plan$mode
#' sapply(plan$selected_stations, `[[`, "range_yd")   # shoot at these ranges, yards
#' plan$information$condition_number
#' @export
plan_truing_experiment <- function(request) {
  rust_plan_truing_experiment(request)
}

#' Bayesian MAP uncertainty-aware joint MV/BC truing with covariance and predictive bands
#'
#' Fits muzzle velocity (MV) and ballistic coefficient (BC) together from drops that each carry
#' their own measurement error, and optionally from priors (what you already believe about MV
#' and BC). MAP means the most probable values given the data and the priors. It also reports
#' error bars on the fitted values and on the drops predicted at other ranges. The error bars
#' come from a local straight-line (Gaussian) approximation; check `approximation$status`.
#'
#' @section Request fields:
#' `request` is a named list. Field names are exact and an unknown name is an error. Every
#' field is required, but the list inside `priors` and `predictions` may be empty.
#' * `model`: the load and air, see "Model fields" below.
#' * `drop_unit`: `"mil"`, `"moa"` or `"in"` (inches below the line of sight), lower case. It
#'   is the unit of every drop and sigma below.
#' * `observations`: list of `list(range_yd = , drop = , sigma = )`: range in yards, drop in
#'   `drop_unit` (positive below the line of sight), and `sigma`, the one-standard-deviation
#'   measurement error, in `drop_unit`, above 0. Repeated ranges are allowed, but they do not
#'   by themselves separate MV from BC.
#' * `priors`: `list(muzzle_velocity_fps = , ballistic_coefficient = )`. Each is `NULL` or
#'   left out (no prior) or `list(mean = , sigma = )` in fps or BC units. For no priors pass
#'   `list(muzzle_velocity_fps = NULL, ballistic_coefficient = NULL)`. A plain `list()` is an
#'   error, because R sends it as an empty array.
#' * `predictions`: list (possibly `list()`) of
#'   `list(range_yd = , future_observation_sigma = )`. `range_yd` is a range in yards to
#'   predict the drop at. `future_observation_sigma` may be left out: it is the measurement
#'   sigma, in `drop_unit`, you would have on a future shot there.
#'
#' @inheritSection plan_truing_experiment Model fields
#'
#' @param request Named list as described above.
#' @return A named list:
#' * `schema_version`: 1. `drop_unit`: your unit, echoed.
#' * `map_muzzle_velocity_fps`, `map_ballistic_coefficient`: the fitted MV (fps) and BC.
#' * `iterations`, `converged`: the optimiser's count and whether it settled.
#' * `priors`: your priors, echoed.
#' * `observations`: list, one per observation, each with `range_yd`, `observed_drop`,
#'   `sigma`, `predicted_drop` and `residual` (predicted minus observed), all in `drop_unit`,
#'   and `standardized_residual` (residual divided by sigma, no unit).
#' * `baseline`: the same view before the fit, at the MV and BC you entered:
#'   `muzzle_velocity_fps`, `ballistic_coefficient`, `chi_square` and `observations` (same
#'   fields as above).
#' * `diagnostics`: list. `chi_square` is the sum of squared standardized residuals;
#'   `prior_penalty` is the priors' share and `penalized_chi_square` their sum (what the fit
#'   minimises). `effective_parameter_count`, `effective_degrees_of_freedom` and
#'   `reduced_chi_square` can be `NULL`. `bc_sensitivity_ratio` and `data_condition_number`
#'   say how separable BC and MV are. The `map_*` fields (`map_convergence_criterion` is
#'   `"scaled_gradient"`, `"objective_mesh"` or `NULL`) record how the optimiser was verified.
#' * `approximation`: list with `status`, either `"available"` or `"unavailable"`, and
#'   `details`. If available, `details` holds `covariance` (`mv_variance_fps2` in fps squared,
#'   `mv_bc_covariance_fps`, `bc_variance`), `muzzle_velocity_interval_95` and
#'   `ballistic_coefficient_interval_95` (each a list of `estimate`, `standard_deviation`,
#'   `lower`, `upper`, `probability` = 0.95), `mv_bc_correlation` (from -1 to 1) and
#'   `scaled_information_condition_number`. If unavailable, `details` holds `code`
#'   (`"optimizer_did_not_converge"`, `"map_at_parameter_bound"`,
#'   `"rank_deficient_information"` or `"non_finite_information"`) and `message`.
#' * `predictive_bands`: list, one per prediction: `range_yd`, `predicted_drop` (in
#'   `drop_unit`), `latent_interval_95` (95 percent interval for the model's drop; same fields
#'   as above) and `future_observation_interval_95` (the wider interval for a new measured
#'   shot; only when you gave `future_observation_sigma`). Both are `NULL` when the
#'   approximation is unavailable.
#' * `warnings`: list of `list(code = , message = )`, the problems found in the fit.
#' @seealso [multi_observation_truing()], [plan_truing_experiment()]
#' @examples
#' model <- list(muzzle_velocity_fps = 2650, ballistic_coefficient = 0.262, drag_model = "g7",
#'               mass_gr = 175, diameter_in = 0.308, zero_distance_yd = 100,
#'               sight_height_in = 1.5, humidity_pct = 50, altitude_ft = 0)
#' # Drops in mil at three ranges, a chronograph prior on MV (2650 +/- 25 fps), none on BC
#' r <- uncertainty_truing(list(model = model, drop_unit = "mil",
#'   observations = list(list(range_yd = 700, drop = 5.9, sigma = 0.1),
#'                       list(range_yd = 900, drop = 9.1, sigma = 0.1),
#'                       list(range_yd = 1200, drop = 15.8, sigma = 0.15)),
#'   priors = list(muzzle_velocity_fps = list(mean = 2650, sigma = 25),
#'                 ballistic_coefficient = NULL),
#'   predictions = list(list(range_yd = 1000, future_observation_sigma = 0.1))))
#' c(mv_fps = r$map_muzzle_velocity_fps, bc = r$map_ballistic_coefficient)
#' unlist(r$approximation$details$muzzle_velocity_interval_95[c("lower", "upper")])  # fps
#' unlist(r$predictive_bands[[1]]$latent_interval_95[c("lower", "upper")])  # mil, 1000 yd
#' @export
uncertainty_truing <- function(request) {
  rust_run_uncertainty_truing(request)
}

#' Back-solve effective crosswind from observed horizontal miss(es)
#'
#' Works out the constant crosswind that would explain where your group centres landed
#' sideways, after taking out spin drift (always) and the Coriolis effect (when you give
#' `earth`). Mixed units: the load and air are imperial, but the observed misses are in
#' metres.
#'
#' @section Request fields:
#' `request` is a named list. Field names are exact and an unknown name is an error.
#' * `observations` (required): list of `list(range_m = , miss_right_m = , sigma_m = )`.
#'   `range_m` is the range in metres (positive, and different in every observation).
#'   `miss_right_m` is the sideways miss of the group centre in metres, positive to the RIGHT of
#'   the aim point, negative to the left. `sigma_m` is optional: the one-standard-deviation
#'   measurement error, metres, above 0; give it on every observation or on none.
#'   [parse_wind_observation()] builds one from a string.
#' * `muzzle_velocity_fps` (required): known muzzle velocity, fps, from 1000 to 5000. Wind is
#'   the unknown here, so velocity is an input. True it with [true_velocity()] if unsure.
#' * `bc` (required): ballistic coefficient, no unit, from 0.05 to 2. `drag_model` (required):
#'   `"g1"` or `"g7"`, lower case.
#' * `mass_gr` (grains), `diameter_in` (inches), `zero_distance_yd` (yards) and
#'   `sight_height_in` (inches), all required and positive.
#' * `temperature_f` (degrees F) and `pressure_inhg` (station pressure, inHg): optional. When
#'   left out the standard (ICAO) air for `altitude_ft` is used.
#' * `humidity_pct` (percent, 0 to 100) and `altitude_ft` (feet): required.
#' * `twist` (required): `list(rate_in = , right_hand = )`. `rate_in` is inches of barrel per
#'   turn, positive (11 for a 1:11 twist). `right_hand` is `TRUE` for right-hand twist (spin
#'   drift to the right), `FALSE` for left. Both fields are needed.
#' * `earth` (optional): `list(latitude_deg = , shot_azimuth_deg = )`. Latitude in degrees,
#'   north positive, from -90 to 90. Azimuth is the compass bearing the shot is fired along,
#'   degrees, 0 north and 90 east. Give both or neither. Without it the Coriolis effect is not
#'   modelled and stays inside the solved wind.
#' * `called_crosswind_mph` (optional): the wind you called, mph, not zero, with the same sign
#'   convention as the solved wind. It adds `wind_call_factor` to the result.
#'
#' @section Sign convention:
#' Crosswind in mph is positive for wind FROM the shooter's left (9 o'clock) pushing the
#' bullet right, negative for wind from the right.
#'
#' @param request Named list as described above.
#' @param format `NULL` (default) returns the list. `"table"`, `"json"` or `"csv"` returns a
#'   text report instead.
#' @param units `"metric"` (default) or `"imperial"`. It changes ONLY the text of `format`, not
#'   a number in the list. In the text, range and wind are in metres and m/s (metric) or
#'   yards and mph (imperial); misses are in inches in both.
#' @return With `format = NULL`, a named list (all lengths in metres, wind in mph):
#' * `solutions`: list, one per observation, each with `range_m`, `observed_miss_right_m`,
#'   `sigma_m` (`NULL` if not given), `solved_crosswind_mph`, `modeled_miss_right_m` (the
#'   model's miss at that wind), `residual_m` (modelled minus observed), `no_wind_lateral_m`
#'   (the model's miss with zero wind: spin drift plus any Coriolis), `sensitivity_m_per_mph`
#'   (metres of miss per mph of wind), `solved_sigma_mph` (`NULL` if no sigma), `iterations`
#'   and `converged`.
#' * `mean_crosswind_mph`: the combined crosswind, mph. `mean_sigma_mph`: its 1-sigma
#'   uncertainty, mph; `NULL` unless every observation had a sigma.
#' * `inverse_variance_weighted`: `TRUE` if the mean is weighted by the sigmas, `FALSE` if it
#'   is a plain average.
#' * `uncertainty`: list with `status`. When `"available"`, `detail` holds a 95 percent
#'   interval: `low_mph`, `high_mph`, `probability`, `sigma_mph` (the larger of the two
#'   estimates), `basis` (`"empirical_scatter"` or `"propagated_measurement"`, whichever set
#'   `sigma_mph`), `empirical_sigma_mph`, `propagated_sigma_mph` (either may be `NULL`) and
#'   `dof`. When `"unavailable"`, `detail` holds `code` (`"single_observation"` or
#'   `"no_usable_estimate"`) and `message`. Note the element is named `detail`, singular.
#' * `called_crosswind_mph`: your call, echoed (`NULL` if none). `wind_call_factor`: mean
#'   solved wind divided by your call. Above 1 you under-called, below 1 you over-called,
#'   negative you called the wrong side. `NULL` if no call.
#' * `subtracted_effects`, `unsubtracted_effects`: character vectors naming the lateral effects
#'   taken out of the wind and the ones left inside it.
#'
#' With `format` set, a character string.
#' @seealso [parse_wind_observation()]
#' @examples
#' # Group centres landed 8.5 in left at 600 yd and 15 in left at 800 yd, after a call of
#' # 5 mph from the right (-5). Reference load, 1:10 right-hand twist.
#' req <- list(observations = list(parse_wind_observation("600:-8.5:1.5"),
#'                                 parse_wind_observation("800:-15:2")),
#'             muzzle_velocity_fps = 2650, bc = 0.262, drag_model = "g7", mass_gr = 175,
#'             diameter_in = 0.308, zero_distance_yd = 100, sight_height_in = 1.5,
#'             humidity_pct = 50, altitude_ft = 0,
#'             twist = list(rate_in = 10, right_hand = TRUE), called_crosswind_mph = -5)
#' w <- true_wind(req)
#' w$mean_crosswind_mph   # negative: from the right
#' w$wind_call_factor     # below 1: the call was too strong
#' cat(true_wind(req, format = "table", units = "imperial"))
#' @export
true_wind <- function(request, format = NULL, units = c("metric", "imperial")) {
  units <- match.arg(units)
  rust_solve_wind_truing(request, format, units)
}

#' Parse a wind-truing observation string (e.g. `"600:-8.5"`)
#'
#' Turns the text form of an observation, as the CLI's `true-wind --miss` takes it, into the
#' list [true_wind()] wants. Mixed units: the range is in yards or metres, the miss and sigma
#' are in inches, and the result is in metres.
#'
#' @param spec Observation string `RANGE:RIGHT_IN[:SIGMA_IN]`. `RANGE` is in yards when
#'   `units = "imperial"` and metres when `units = "metric"`. `RIGHT_IN` is the sideways miss
#'   in inches in BOTH unit systems, positive to the RIGHT of the aim point and negative to the
#'   left. The optional `SIGMA_IN` is the one-standard-deviation measurement error, also in
#'   inches.
#' @param units `"imperial"` (default) or `"metric"`. It only sets the unit of `RANGE`.
#' @return A named list in metres: `miss_right_m` (positive right), `range_m` and `sigma_m`
#'   (`NULL` when the string had no sigma).
#' @seealso [true_wind()]
#' @examples
#' # 600 yd; the group centre 8.5 in LEFT of the aim, measured to 1.5 in (one sigma)
#' str(parse_wind_observation("600:-8.5:1.5"))   # metres
#' # A range in metres; the miss is still in inches
#' str(parse_wind_observation("550:-8.5", units = "metric"))
#' @export
parse_wind_observation <- function(spec, units = c("imperial", "metric")) {
  units <- match.arg(units)
  rust_parse_wind_observation(spec, units)
}

#' Compute scope tracking correction factor from a tall-target test
#'
#' A tall-target test checks how far a scope really moves the point of impact when you dial.
#' You dial a known amount on a tall target, shoot, and measure how far the impact moved. The
#' result is the tracking correction factor (CF): the angle the turret really delivers divided
#' by the angle you dialed. 0.95 means the scope under-tracks and delivers 95 percent of what
#' you dialed.
#'
#' @section How to use the factor:
#' Pass it as `dial_cf` to [multi_observation_truing()] and as `elevation_cf` or `windage_cf`
#' to [plan_corrections()] or [dial_plan()]. A true angle divided by the CF gives the setting to
#' dial, so an under-tracking scope (CF below 1) needs more dial.
#'
#' @param request Named list. Every field is required and an unknown name is an error.
#' * `dialed`: how much you dialed, in `unit`; above 0.
#' * `measured`: how far the impact moved, above 0. Inches when `metric` is `FALSE`,
#'   centimetres when `metric` is `TRUE`.
#' * `range`: distance to the tall target, at least 1. Yards when `metric` is `FALSE`, metres
#'   when `TRUE`.
#' * `unit`: the angular unit of `dialed`: `"mil"`, `"moa"` (true MOA), `"smoa"` (shooter's
#'   MOA, one inch per 100 yards) or `"iphy"` (same as `"smoa"`). Upper case also works.
#'   `"clicks"` is refused: convert clicks to an angle first.
#' * `metric`: `TRUE` or `FALSE`, choosing the units of `measured` and `range` above.
#' @return A named list:
#' * `dialed`: your `dialed`, echoed, in `unit`.
#' * `actual`: the angle the scope really delivered, in `unit`.
#' * `correction_factor`: `actual` divided by `dialed`, no unit.
#' * `within_accepted_band`: `TRUE` if the factor is strictly between 0.5 and 1.5. Outside it,
#'   suspect the test, not the scope.
#' @examples
#' # Dialed 10 mil at 100 yards; the impact moved 34.2 inches.
#' tall_target(list(dialed = 10, measured = 34.2, range = 100, unit = "mil", metric = FALSE))
#' @export
tall_target <- function(request) {
  rust_tall_target(request)
}

#' Derive a Mach-keyed DSF point from an observed drop (`truing_service::derive_dsf_point_v1`)
#'
#' Compares the drop you measured with the drop the model predicts at the same range, and
#' returns the ratio as a drop scale factor (DSF) at the Mach number the bullet had there. Add
#' the point to a table with `$upsert()` ([dsf_table()]). It only calculates; it stores nothing.
#'
#' @section Request fields:
#' `request` is a named list. Every field is required and an unknown name is an error.
#' * `model`: the load and air, see "Model fields" below. The model assumes no wind, a level
#'   shot and one BC for all speeds. The flight does not stop at the ground (an observed drop
#'   shows the bullet got there): it runs to 1000 yards, or 5% past a farther `range_yd`.
#' * `range_yd`: range of the observation, yards, above 0.
#' * `observed_drop`: the drop you measured at that range, in `drop_unit`, positive below the
#'   line of sight.
#' * `drop_unit`: `"mil"`, `"moa"` or `"in"` (inches below the line of sight), lower case.
#'
#' The observation must be transonic or subsonic. If the bullet is faster than Mach 1.2 at
#' `range_yd` the call fails, because that is a job for [true_velocity()].
#'
#' @inheritSection plan_truing_experiment Model fields
#'
#' @param request Named list as described above.
#' @return A named list:
#' * `mach`: the bullet's Mach number at `range_yd`.
#' * `dsf`: observed drop divided by predicted drop, no unit.
#' * `predicted_drop`, `observed_drop`: both in `drop_unit`.
#' * `drop_unit`: your unit, echoed.
#' * `warnings`: character vector of cautions, empty when there are none. One warns that the
#'   point is less reliable when the flight ended early (the 100 s flight-time limit) close
#'   past a subsonic `range_yd`.
#' @seealso [dsf_table()], [apply_dsf_trajectory()], [dsf_window_start()]
#' @examples
#' model <- list(muzzle_velocity_fps = 2650, ballistic_coefficient = 0.262, drag_model = "g7",
#'               mass_gr = 175, diameter_in = 0.308, zero_distance_yd = 100,
#'               sight_height_in = 1.5, humidity_pct = 50, altitude_ft = 0)
#' # At 1200 yd the bullet landed 15.9 mil below the line of sight
#' p <- derive_dsf_point(list(model = model, range_yd = 1200, observed_drop = 15.9,
#'                            drop_unit = "mil"))
#' unlist(p[c("mach", "dsf", "predicted_drop", "observed_drop")])
#' # Keep it in a table
#' tab <- dsf_table()
#' tab$upsert(p$mach, p$dsf)
#' tab$points()
#' @export
derive_dsf_point <- function(request) {
  rust_derive_dsf_point(request)
}

#' Compute a dial/hold/hybrid engagement plan via `truing_service::dial_plan_v1`
#'
#' Turns a correction (how far the impact must move, in mil) into ranked plans: dial it on the
#' turret, hold it in the reticle, or dial what the turret can reach and hold the rest. It is
#' [plan_corrections()] with the range in yards.
#'
#' @section Request fields:
#' `request` is a named list. An unknown name is an error.
#' * `correction` (required): `list(elevation_mil = , windage_mil = )`, both required. True
#'   angles in mil. `elevation_mil` is positive when the impact must move UP (bullet landed
#'   low); `windage_mil` is positive when it must move RIGHT. Never scaled by a tracking CF.
#' * `optic` (required): the turret and reticle geometry, see "Optic profile" below.
#' * `range_yd` (required): range in yards (not metres), 0 or more. It is converted to metres
#'   for the report.
#' * `elevation_cf`, `windage_cf` (optional, default 1): tracking correction factors from
#'   [tall_target()], positive. A true angle divided by the CF gives the dial setting.
#' * `preferences` (optional): `list(prefer_hold = , max_hold_mil = )`. `prefer_hold` is
#'   required if you give `preferences`: `TRUE` prefers holding when plans tie, `FALSE`
#'   prefers dialing. `max_hold_mil` is optional: a cap on any hold, true mil.
#'
#' @inheritSection plan_corrections Optic profile
#'
#' @param request Named list as described above.
#' @return A named list in the same form as [plan_corrections()] returns; see "Result fields"
#'   there. Its `range_m` is `range_yd` converted to metres.
#' @seealso [plan_corrections()], [tall_target()]
#' @examples
#' # A 0.1 mil scope with 10 mil of elevation left above the zero, and 5 mil holds
#' optic <- list(elevation_click = "0.1mil", windage_click = "0.1mil", zero_stop = TRUE,
#'               clicks_per_revolution = 100,
#'               elevation_travel = list(down_mil = 0.5, up_mil = 10),
#'               windage_travel = list(down_mil = 5, up_mil = 5),
#'               reticle_hold_bounds = list(up_mil = 5, down_mil = 5, left_mil = 5,
#'                                          right_mil = 5))
#' # At 1000 yd the impact must move 12.4 mil up and 1.3 mil left
#' dp <- dial_plan(list(correction = list(elevation_mil = 12.4, windage_mil = -1.3),
#'                      optic = optic, range_yd = 1000))
#' best <- dp$plans[[1]]
#' best$strategy
#' str(best$instructions[[1]][c("direction", "delta_clicks", "hold_mil")])   # elevation
#' @export
dial_plan <- function(request) {
  rust_dial_plan(request)
}

#' Solve a trajectory and apply a Mach-keyed DSF table post-correction
#'
#' Solves a trajectory in SI units, then multiplies the drop below the line of sight at each
#' point by the table's drop scale factor ([dsf_table()]) for the bullet's Mach number at that
#' point. Only the vertical position changes. Distances, windage, velocity, energy and time,
#' and the summary values such as `max_range`, `time_of_flight` and `impact_velocity`, are
#' not touched.
#'
#' It does not zero the rifle (like [solve_trajectory()] with its default
#' `auto_zero = FALSE`): it flies the `muzzle_angle` in `inputs`, 0 by default, the bore
#' parallel to the line of sight. For a zeroed rifle, set `muzzle_angle` to the angle
#' [calculate_zero_angle()] returns.
#'
#' @param inputs A `BallisticInputs` list from [ballistic_inputs()], in SI units (see that page
#'   for the fields). Default `ballistic_inputs()`.
#' @param dsf_points A `data.frame` (or list of rows) of DSF points, with the columns `mach`
#'   and `dsf`, both required and without a unit. `mach` must be above 0 and below 1.2, `dsf`
#'   above 0.5 and below 2, and there can be at most 6 points. How they are read between
#'   points is described under [dsf_table()].
#' @param wind Optional wind list from [wind_conditions()] (SI units), or `NULL`. Left out, the wind `inputs` names (`wind_speed`, `wind_angle`), or no wind if it names
#'   neither. Given, it is flown instead of the list's.
#' @param atmosphere Optional atmosphere list from [atmospheric_conditions()] (SI units), or
#'   `NULL`. Left out, the air `inputs` names (`altitude`, `temperature`, `pressure`,
#'   `humidity_percent`), or standard sea-level air if it names none. Given, it is flown
#'   instead of the list's.
#' @param max_range_m Maximum range to integrate to, in metres (default 1500).
#' @return An object of class `"ballistics_trajectory"` in metric units, the same object
#'   [solve_trajectory()] returns (see that page for its fields), with the DSF-adjusted drops.
#' @seealso [dsf_table()], [derive_dsf_point()]
#' @examples
#' # The reference load in SI units, zeroed at 100 yd
#' load <- ballistic_inputs(bc_value = 0.262, bc_type = "G7",
#'                          bullet_mass = 175 * 0.00006479891,   # grains to kg
#'                          muzzle_velocity = 2650 * 0.3048,     # fps to m/s
#'                          bullet_diameter = 0.308 * 0.0254,    # inches to m
#'                          sight_height = 1.5 * 0.0254)
#' load$muzzle_angle <- calculate_zero_angle(load, target_distance = 100 * 0.9144)
#' dsf <- data.frame(mach = c(0.9, 1.0), dsf = c(1.04, 1.02))
#' tr <- apply_dsf_trajectory(load, dsf_points = dsf, max_range_m = 1000)
#' plain <- solve_trajectory(load, max_range = 1000)
#' # Drop below the line of sight at 1000 m, in metres, with and without the table
#' c(dsf = tail(tr$points$drop, 1), plain = tail(plain$points$drop, 1))
#' @export
apply_dsf_trajectory <- function(inputs = ballistic_inputs(),
                                 dsf_points,
                                 wind = NULL,
                                 atmosphere = NULL,
                                 max_range_m = 1500) {
  .check_flown_lists(inputs, wind, atmosphere)
  res <- rust_dsf_apply_to_trajectory(inputs, wind, atmosphere, max_range_m, dsf_points)
  res <- .convert_trajectory_result_units(res, "metric")
  class(res) <- c("ballistics_trajectory", class(res))
  res
}
