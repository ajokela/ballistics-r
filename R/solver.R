#' Construct a `BallisticInputs` configuration list
#'
#' Creates a named list of ballistic input parameters: the load, the rifle and, optionally,
#' the air and the effects to model. Give the numbers in the unit system you pass as `units`
#' to the function that uses the list (metric by default; see each argument). Omitted fields
#' take the engine's defaults: 800 m/s, 10 g, 7.62 mm, BC 0.5 G1, a 1:12 in right-hand twist,
#' 15 °C, 1013.25 hPa, 50 % humidity and sea level, with no wind. An omitted `target_distance`
#' (the zero distance) is 100 m in metric and 100 yd in imperial, as the CLI, wherever the
#' list is zeroed ([calculate_zero_angle()], [solve_trajectory()] with `auto_zero = TRUE`).
#'
#' An omitted `sight_height` is 0.05 m (5 cm) in metric and exactly 2 in in imperial, as the
#' CLI (50 mm and 2 in). The engine's own default, 0.05 m, would be 1.9685 in.
#'
#' A BC means nothing without the drag model it was published for, so a BC given without
#' `bc_type` is an error, here and in every function that reads an inputs list: a list you
#' build yourself that holds `bc_value`, `bc_segments` or `bc_segments_data` but no `bc_type`
#' is refused. Given neither, the list flies the default pair, BC 0.5 G1. (The CLI reads
#' `-b` without `--drag-model` as G1.)
#'
#' The air and the wind of a shot can be given here: `altitude`, `temperature`, `pressure`,
#' `humidity_percent`, `wind_speed` and `wind_angle`. Every function that takes this list
#' beside an `atmosphere` or `wind` argument flies them when that argument is left out, and
#' flies the argument instead when it is given (so [atmospheric_conditions()] and
#' [wind_conditions()] still override the list). A `temperature` or `pressure` given here is a
#' reading and flies as given; one left out is the standard (ICAO) value at the `altitude`, as
#' in [atmospheric_conditions()]. In 0.52.0 and earlier the solves dropped these fields.
#'
#' @param bc_value Ballistic coefficient, for the drag model `bc_type`. Give `bc_type` with
#'   it: `bc_value` without `bc_type` is an error. Left out together with `bc_type`, 0.5 (G1).
#'   Changing `bc_value` in a list this function returned (`inp[["bc_value"]] <- 0.3`) keeps
#'   that list's `bc_type`, so give the new BC in that model.
#' @param bc_type The drag model `bc_value` (and `bc_segments_data`, if given) was published
#'   for: `"G1"`, `"G2"`, `"G5"`, `"G6"`, `"G7"`, `"G8"`, `"GI"`, `"GS"` or `"RA4"`, any
#'   case. Required with `bc_value` or BC segments; the default `"G1"` goes only with the
#'   default BC.
#' @param bullet_mass Bullet mass (kg in metric, grains in imperial).
#' @param muzzle_velocity Muzzle velocity (m/s in metric, fps in imperial).
#' @param bullet_diameter Bullet diameter (m in metric, inches in imperial).
#' @param bullet_length Optional bullet length (m in metric, inches in imperial), the whole
#'   bullet, plastic tip included. Left out, every solve estimates it from the mass and the
#'   diameter.
#' @param sight_height Sight height above bore (m in metric, inches in imperial). Left out,
#'   0.05 m in metric and 2 in in imperial, as the CLI.
#' @param target_distance The zero distance (m in metric, yards in imperial), where
#'   [calculate_zero_angle()] and [solve_trajectory()] with `auto_zero = TRUE` zero the list.
#'   Left out, 100 m in metric and 100 yd in imperial, as the CLI.
#' @param muzzle_angle Explicit launch angle in radians. More than a quarter turn (pi / 2) warns,
#'   as an angle in degrees would.
#' @param shooting_angle Uphill/downhill shooting angle in radians. More than a quarter turn
#'   (pi / 2) warns, as an angle in degrees would.
#' @param twist_rate Barrel twist rate in inches per turn.
#' @param is_twist_right Logical; `TRUE` for right-hand twist.
#' @param use_rk4 Logical; use RK4 integration.
#' @param use_adaptive_rk45 Logical; use adaptive RK45 integration.
#' @param enable_trajectory_sampling Logical; populate `sampled_points`.
#' @param sample_interval Sampling interval (m in metric, yards in imperial).
#' @param plastic_tip_length Optional length of the bullet's plastic tip, in the unit of
#'   `bullet_length` (m in metric, inches in imperial), part of `bullet_length`. It applies the
#'   Courtney & Miller plastic-tip correction to the Miller stability factor: the light tip
#'   adds length but almost no mass, so the bullet's moment of inertia is taken from its metal
#'   length, `bullet_length - plastic_tip_length`, and `Sg` rises (a 178 gr .308 1.40 in long
#'   at 2650 fps from a 1:10 twist: 1.73 without a tip, 2.05 with a 0.12 in tip). Every
#'   function that reads this list flies it wherever the engine reads `Sg`: the stability
#'   functions, the spin drift, the aerodynamic jump and the Magnus yaw of repose. Left out or
#'   0, no tip. A tip needs a stated `bullet_length` (an estimated length is a metal bullet's) and
#'   must be at least 0 and shorter than it; anything else is an error, as in the engine
#'   (0.54.0).
#' @param ... Any other `BallisticInputs` field. In imperial (`units = "imperial"` in the
#'   function that uses the list), these are converted:
#'   * `muzzle_height`, `target_height`: heights above the ground (m, or inches in imperial).
#'     `target_height` places the target for `drops_reference = "target"` and does not move
#'     the zero.
#'   * `altitude` (m, or feet), `temperature` (°C, or °F), `pressure` (station pressure in
#'     hPa, or inHg), `wind_speed` (m/s, or mph).
#'   * `powder_temp` (°C, or °F), `powder_temp_sensitivity` (m/s per °C, or fps per °F) and
#'     `powder_temp_curve`, (temperature, velocity) pairs in those units. With
#'     `use_powder_sensitivity = TRUE`, an omitted `powder_temp_sensitivity` is 1 fps per °F
#'     (0.54864 m/s per °C) and an omitted `powder_temp`, the temperature the muzzle velocity
#'     was measured at, is 70 °F (21.1111 °C), in both unit systems, as the CLI's
#'     `--use-powder-sensitivity`. The velocity then changes with the air temperature.
#'
#'   These are the same in both unit systems. Every angle in the list is in RADIANS except
#'   `latitude`. One larger than it can be warns when the list is flown, because that is
#'   what an angle in degrees looks like: a direction (`wind_angle`, `shot_azimuth`, the `direction` of `wind_layers`)
#'   over a full turn, 2 * pi, and a slope, launch angle, cant or aim offset over a quarter
#'   turn, pi / 2. `wind_angle = 90` warns and flies 90 radians, which is 116.6 degrees, not
#'   a wind from the right: give `90 * pi / 180`, that is `pi / 2`. The value still flies as
#'   given.
#'   * `humidity_percent` (or `humidity`): relative humidity, 0 to 100.
#'   * `wind_angle`: wind direction in radians, the direction the wind blows FROM: 0 =
#'     headwind, `pi / 2` = from the right.
#'   * `latitude`: degrees, positive north (used by Coriolis).
#'   * `shot_azimuth`: radians, the compass bearing of the shot (0 = north, `pi / 2` = east),
#'     used by Coriolis.
#'   * `cant_angle`: radians, the rifle's tilt about the line of sight, positive clockwise
#'     as the shooter sees it (the top of the scope tips right).
#'   * `azimuth_angle`: radians, a small horizontal aim offset, positive right.
#'   * `ground_threshold`: metres; the solve stops when the bullet falls this far below the
#'     muzzle (default -100).
#'   * `sight_offset_lateral_m`: metres, the sight's sideways offset from the bore, positive
#'     right.
#'   * `zero_poi_vertical_m`, `zero_poi_horizontal_m`: metres, a deliberate point-of-impact
#'     offset at the zero distance, positive high and right.
#'   * `drops_reference`: `"los"` (drop below the line of sight, the default) or `"target"`.
#'   * Effects, each `TRUE`/`FALSE` and off by default: `enable_coriolis`, `enable_magnus`,
#'     `enable_advanced_effects`, `use_enhanced_spin_drift`, `use_powder_sensitivity`,
#'     `enable_wind_shear`, `enable_pitch_damping`, `enable_precession_nutation`,
#'     `enable_aerodynamic_jump`.
#'   * `wind_shear_model`, read when `enable_wind_shear = TRUE`: `"power_law"` (default, as the
#'     CLI's `--enable-wind-shear`), `"logarithmic"`, `"ekman_spiral"`, `"custom_layers"` or
#'     `"none"`, any case. Every alias the CLI's `--wind-shear-model` takes is read too:
#'     `"power-law"`, `"powerlaw"` and `"exponential"`; `"ekman-spiral"` and `"ekman"`;
#'     `"custom-layers"` and `"custom"`; and also `"log"`, `"power"`, `"ekmanspiral"` and
#'     `"customlayers"`. Any other name is an error.
#'     - `"ekman_spiral"` is the atmospheric boundary layer the CLI flies: the `"logarithmic"`
#'       profile, exactly, up to the top of the surface layer (104.5 m above the ground for a
#'       10 mph wind at 45 degrees), and above it an Ekman spiral that turns the wind with
#'       height, veering (turning clockwise) north of the equator and backing south of it, and
#'       strengthens it to the geostrophic wind. It reads `latitude`, which must be given and at
#'       least 5 degrees from the equator, or the call is an error; `enable_coriolis` need not
#'       be on.
#'     - `"custom_layers"` flies `wind_layers` and needs them.
#'   * `wind_layers`: the winds by height that `"custom_layers"` flies, as the CLI's
#'     `--wind-layer SPEED:ANGLE:HEIGHT`. A `data.frame` with one row per layer and the columns
#'     `height` (above the ground: m, or feet in imperial), `speed` (m/s, or mph in imperial)
#'     and `direction` (radians in both unit systems, the direction the wind blows FROM, as
#'     `wind_angle`). The wind is interpolated linearly, component by component, between the
#'     layers' heights and held beyond them. The layers are the wind, so give them with
#'     `enable_wind_shear = TRUE` and `wind_shear_model = "custom_layers"` and without a wind
#'     speed or wind segments; anything else is an error, and so are two layers at one height
#'     and a negative or non-finite height or speed.
#'   * Drag: `bc_reference_standard`; `bc_segments_data`, a velocity-banded BC as a
#'     `data.frame` of `velocity_min`, `velocity_max` (fps in both unit systems) and
#'     `bc_value`, which needs `bc_type`, and is flown when given unless `use_bc_segments` is
#'     `FALSE`, as the CLI's `--bc-segment` (0.52.0 flew it only with `use_bc_segments = TRUE`);
#'     `custom_drag_table`, a [drag_table()] handle or a `data.frame` of `mach` and `cd`;
#'     `cd_scale`, a multiplier on the drag curve; `custom_drag_reference`.
#'
#'   A field whose name states a unit (`*_m`, `*_c`, `*_mps`) is in that unit in both unit
#'   systems.
#'
#'   A name no function reads warns when the list is flown, naming the field it most likely
#'   meant, and still does nothing: `enable_spin_drift = TRUE` (the CLI's flag and
#'   [integrate_trajectory()]'s name) warns `Did you mean use_enhanced_spin_drift?`, and so do
#'   misspellings and a function's own argument (`max_range`) put in the list. So do
#'   `caliber_inches` and `weight_grains`, which every solve derives from `bullet_diameter` and
#'   `bullet_mass`. The wind, atmosphere, Monte Carlo `params` and `convergence` lists are
#'   checked the same way. In 0.53.0 such a name was dropped without a word.
#' @return A named list suitable for [solve_trajectory()],
#'   [calculate_zero_angle()], [run_monte_carlo()], and [ballistics_solver()].
#' @examples
#' # A .308 175 gr load: G7 BC 0.262, 2650 fps, 1.5 in sight height, zeroed at 100 yd.
#' # The numbers are imperial, so pass units = "imperial" to the function that uses the list.
#' load <- ballistic_inputs(bc_value = 0.262, bc_type = "G7",
#'                          bullet_mass = 175,        # grains
#'                          muzzle_velocity = 2650,   # fps
#'                          bullet_diameter = 0.308,  # inches
#'                          sight_height = 1.5,       # inches
#'                          target_distance = 100)    # yards
#' str(load)
#' tr <- solve_trajectory(load, max_range = 500, units = "imperial", auto_zero = TRUE)
#' tr$impact_velocity  # fps at 500 yd
#' # The same load in metric (the default unit system): kg, m/s and m
#' load_si <- ballistic_inputs(bc_value = 0.262, bc_type = "G7",
#'                             bullet_mass = 175 * 0.00006479891, muzzle_velocity = 2650 * 0.3048,
#'                             bullet_diameter = 0.308 * 0.0254, sight_height = 1.5 * 0.0254,
#'                             target_distance = 100 * 0.9144)
#' calculate_zero_angle(load_si, target_distance = 100 * 0.9144)  # its 100 yd zero, radians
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
                             plastic_tip_length = NULL,
                             ...) {
  extra <- list(...)
  if (missing(bc_type) || is.null(bc_type)) {
    if (!missing(bc_value) && !is.null(bc_value)) {
      .bc_without_model("bc_value", bc_value, "bc_type")
    }
    for (k in c("bc_segments_data", "bc_segments")) {
      if (!is.null(extra[[k]])) .bc_without_model(k, extra[[k]], "bc_type")
    }
  }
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
    sample_interval = sample_interval,
    plastic_tip_length = plastic_tip_length
  )
  out <- c(args, extra)
  out[!vapply(out, is.null, logical(1))]
}

#' Construct a `WindConditions` configuration list
#'
#' @param speed Wind speed (m/s in metric, mph in imperial).
#' @param direction Wind-FROM direction in radians (`0` = headwind, `pi/2` = from right).
#'   More than a full turn (2 * pi) warns when the wind is flown, as an angle in degrees
#'   would.
#' @param vertical_speed Vertical wind component (m/s in metric, mph in imperial; positive = updraft).
#' @return A named list with `speed`, `direction` and `vertical_speed`, as given. The
#'   function you pass it to converts the speeds according to its own `units`. A wind list
#'   you build yourself with any other name (`angle`, `wind_speed`) warns when it is flown,
#'   naming the field it most likely meant, and the name does nothing.
#' @examples
#' # 10 mph from the right (with units = "imperial" in the function that uses it)
#' wind <- wind_conditions(speed = 10, direction = pi / 2)
#' load <- ballistic_inputs(bc_value = 0.262, bc_type = "G7", bullet_mass = 175,
#'                          muzzle_velocity = 2650, bullet_diameter = 0.308, sight_height = 1.5,
#'                          target_distance = 100, enable_trajectory_sampling = TRUE,
#'                          sample_interval = 100)
#' tr <- solve_trajectory(load, wind = wind, max_range = 600, units = "imperial", auto_zero = TRUE)
#' tr$sampled_points[c("distance_yd", "wind_drift_in")]  # negative: pushed left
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
#' @return A named list with `temperature`, `pressure`, `humidity` and `altitude`, as given.
#'   The function you pass it to converts them according to its own `units`. An atmosphere
#'   list you build yourself with any other name (`altitude_ft`, `temperature_c`) warns when it
#'   is flown, naming the field it most likely meant, and the name does nothing. (The
#'   integration kernels, [fast_integrate()] and [compute_derivatives()], read `altitude_m`,
#'   `temperature_c` and `pressure_hpa` too.)
#' @examples
#' # 40 F, 25.0 inHg station pressure, 30 % humidity, 5000 ft (with units = "imperial")
#' air <- atmospheric_conditions(temperature = 40, pressure = 25.0, humidity = 30, altitude = 5000)
#' load <- ballistic_inputs(bc_value = 0.262, bc_type = "G7", bullet_mass = 175,
#'                          muzzle_velocity = 2650, bullet_diameter = 0.308, sight_height = 1.5,
#'                          target_distance = 100)
#' tr <- solve_trajectory(load, atmosphere = air, max_range = 500, units = "imperial",
#'                        auto_zero = TRUE)
#' tr$impact_velocity  # fps at 500 yd
#' # Only an altitude: standard (ICAO) temperature and pressure at 1500 m
#' atmospheric_conditions(altitude = 1500)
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
#' A reusable solver for one load. Everything is metric (SI): there is no `units` argument,
#' so give [ballistic_inputs()], [wind_conditions()] and [atmospheric_conditions()] in metres,
#' m/s, kilograms, °C and hPa. The handle does not zero the rifle (like [solve_trajectory()]
#' with its default `auto_zero = FALSE`): it flies the `muzzle_angle` in `inputs`, 0 by
#' default, the bore parallel to the line of sight. For a zeroed rifle, set `muzzle_angle` to
#' the angle [calculate_zero_angle()] returns.
#'
#' Methods (call them with `$`):
#' * `$set_max_range(range_m)`: where the solve stops, in metres.
#' * `$set_time_step(step_s)`: the integration step, in seconds.
#' * `$set_wind_segments(segments)`: wind that changes with range; see [wind_segments].
#' * `$set_atmo_segments(segments)`: air that changes with range, a `data.frame` of
#'   `temperature_c`, `pressure_hpa`, `humidity_percent` and `until_m`.
#' * `$solve()`: flies the trajectory and returns the same metric list as
#'   [solve_trajectory()] (without its `drop` column and without the
#'   `"ballistics_trajectory"` class). The methods below read the last solve, so call this
#'   first.
#' * `$position_at_range(range_m)`: `c(x, y, z)` in metres at that distance (`y` up in the
#'   solver's frame, `z` positive right). Past the end of the solve it returns the last
#'   point, so check `x`.
#' * `$observation_at_range(distance_m)`: a list of `distance_m`, `time_s`, `speed_mps`,
#'   `energy_j`, `drop_m` (below the line of sight, positive below), `windage_m` (positive
#'   right), `mach` and `flags`.
#' * `$sample_observations(interval_m, max_samples)`: the same fields as a `data.frame`, one
#'   row every `interval_m` metres from the muzzle.
#' * `$equivalent_horizontal_range(target_range_m, zero_distance_m)`: for an uphill or
#'   downhill shot (`shooting_angle` in `inputs`), the flat-ground range, in metres, that needs
#'   the same angular hold as the inclined shot at `target_range_m`. `NULL` inside the zero
#'   distance or where no such range exists.
#' * `$effective_drag_coefficient(mach, velocity_mps)`: the drag coefficient the solver uses
#'   at that Mach number and speed, or `NULL` without the bullet's mass and diameter.
#'
#' @param inputs List of ballistic inputs, metric (see [ballistic_inputs()]).
#' @param wind Optional wind, metric: [wind_conditions()] with `speed` in m/s. Left out, the wind `inputs` names (`wind_speed`, `wind_angle`), or no wind if it names
#'   neither. Given, it is flown instead of the list's.
#' @param atmosphere Optional air, metric: [atmospheric_conditions()] in °C, hPa and metres.
#'   Left out, the air `inputs` names (`altitude`, `temperature`, `pressure`,
#'   `humidity_percent`), or standard sea-level air if it names none. Given, it is flown
#'   instead of the list's.
#' @return An external pointer handle of class `"BallisticsSolver"`.
#' @examples
#' # Everything is SI. The .308 175 gr load (G7 0.262, 2650 fps, 1.5 in sight height):
#' load <- ballistic_inputs(bc_value = 0.262, bc_type = "G7",
#'                          bullet_mass = 175 * 0.00006479891,   # kg
#'                          muzzle_velocity = 2650 * 0.3048,     # m/s
#'                          bullet_diameter = 0.308 * 0.0254,    # m
#'                          sight_height = 1.5 * 0.0254)         # m
#' # Zero it at 100 yd (91.44 m): the handle flies the muzzle_angle it is given
#' load$muzzle_angle <- calculate_zero_angle(load, target_distance = 100 * 0.9144)
#' s <- ballistics_solver(load)
#' s$set_max_range(1000 * 0.9144)
#' invisible(s$solve())
#' s$observation_at_range(500 * 0.9144)$drop_m / 0.0254  # inches below the line of sight
#' obs <- s$sample_observations(100 * 0.9144, 11)          # every 100 yd
#' data.frame(yd = obs$distance_m / 0.9144, drop_in = obs$drop_m / 0.0254,
#'            fps = obs$speed_mps / 0.3048)
#' @export
ballistics_solver <- function(inputs = ballistic_inputs(),
                              wind = NULL,
                              atmosphere = NULL) {
  .check_flown_lists(inputs, wind, atmosphere)
  BallisticsSolver$new(inputs, wind, atmosphere)
}

#' Solve a ballistic trajectory
#'
#' Runs `ballistics_engine::TrajectorySolver` and returns summary metrics plus
#' a `points` `data.frame` (and `sampled_points` when sampling is enabled).
#'
#' @param inputs List of ballistic inputs (see [ballistic_inputs()]).
#' @param wind Optional list of wind conditions (see [wind_conditions()]). Left out, the wind `inputs` names (`wind_speed`, `wind_angle`), or no wind if it names
#'   neither. Given, it is flown instead of the list's.
#' @param atmosphere Optional list of atmospheric conditions (see [atmospheric_conditions()]).
#'   Left out, the air `inputs` names (`altitude`, `temperature`, `pressure`,
#'   `humidity_percent`), or standard sea-level air if it names none. Given, it is flown
#'   instead of the list's.
#' @param max_range Where the solve stops (m in metric, yd in imperial). Default 1000: 1000 m
#'   in metric and 1000 yd in imperial, as the CLI's `trajectory --max-range`.
#' @param time_step Optional integration time step in seconds.
#' @param units Unit system: `"metric"` (SI, default) or `"imperial"`.
#' @param auto_zero Logical; if `TRUE` and `inputs$muzzle_angle` is not set,
#'   automatically solves the zero launch angle at `inputs$target_distance` (left out, 100 yd
#'   in imperial and 100 m in metric, as the CLI and [calculate_zero_angle()]; 0.52.0 zeroed
#'   at 100 m in both) before integrating. The rifle is zeroed on its line of sight
#'   (`muzzle_height + sight_height`), as the CLI and the browser terminal zero.
#'   `inputs$target_height` does not move the zero; to zero high or low, set
#'   `inputs$zero_poi_vertical_m`. The zero is solved on a level range without the shot's
#'   Coriolis (`shooting_angle`, `cant_angle`, `enable_coriolis`, `latitude` and
#'   `shot_azimuth` are left out of the zero solve, then flown), as the CLI and the browser.
#' @return A list of class `"ballistics_trajectory"`. Units are metric (m, m/s, J) unless
#'   `units = "imperial"`, which gives yards for distances along the range, inches for
#'   heights and drops, fps and ft-lb, and renames each converted `*_m` / `*_mps` field for its
#'   unit (`*_yd`, `*_in`, `*_fps`).
#'   * `points`: a data frame, one row per integration step: `time` (s); `x`, the distance
#'     downrange; `y`, the height in the solver's frame (the muzzle starts at
#'     `muzzle_height`, 0 by default, so the line of sight is at `muzzle_height +
#'     sight_height`); `z`, sideways, positive right; `velocity_magnitude`;
#'     `kinetic_energy`; `drag_coefficient`; and `drop`, the drop below the line of sight
#'     (positive below), the CLI's Drop column and `solve_v1()`'s `drop_m`.
#'   * `sampled_points`: with `enable_trajectory_sampling = TRUE` in the inputs, one row
#'     every `sample_interval`: `distance_m`, `drop_m` (below the line of sight),
#'     `wind_drift_m` (the sideways position, positive right), `velocity_mps`,
#'     `energy_j`, `time_s` and `flags` (comma-separated: `zero_crossing`, `apex`,
#'     `mach_transition`; `zero_crossing` marks the sample nearest each crossing of the line
#'     of sight, as the CLI's `--sample-trajectory`). In imperial they are `distance_yd`,
#'     `drop_in`, `wind_drift_in`, `velocity_fps`, `energy_ftlb`.
#'   * `line_of_sight_crossings_m`: with sampling, the exact distances where the path crosses
#'     the line of sight, ascending, found on the solver's dense trajectory, not between the
#'     samples (engine 0.54.0; `line_of_sight_crossings_yd` in imperial). These are the
#'     distances to quote: the flags only mark the nearest sample, and a coarse interval can
#'     put both crossings next to one sample. A 168 gr G1 0.475 at 2700 ft/s zeroed at 100 yd
#'     with a 2 in sight height, sampled every 100 yd, crosses at 77.46 and 99.66 yd, both
#'     nearest the 100 yd sample, which is flagged. Through 0.53.0 a crossing was found only
#'     where the drop changed sign between two samples, and that zero flagged none. Empty
#'     without sampling, or when the path never crosses the line.
#'   * `max_range`: the distance the solve reached; `max_height`: the highest `y`;
#'     `time_of_flight` (s); `impact_velocity` and `impact_energy`: speed and energy at the
#'     last point.
#'   * `termination`: why the solve stopped: `"max_range"`, `"ground_threshold"`,
#'     `"time_limit"` or `"velocity_floor"`.
#'   * `line_of_sight_height_m`, `station_speed_of_sound_mps`, `projectile_mass_kg`.
#'   * `mach_1_2_distance_m`, `mach_1_0_distance_m`, `mach_0_9_distance_m`: where the bullet
#'     slows through Mach 1.2, 1.0 and 0.9; `NULL` if it never does within the range.
#'   * With the matching effect enabled (otherwise `NULL`): `aerodynamic_jump`
#'     (`vertical_jump_moa`, `horizontal_jump_moa`, `jump_angle_rad`,
#'     `magnus_component_moa`, `yaw_component_moa`, `stabilization_factor`);
#'     `angular_state` (`pitch_angle`, `yaw_angle` in rad; `pitch_rate`, `yaw_rate` in
#'     rad/s; `precession_angle`, `nutation_phase`, accumulated, in rad); `max_yaw_angle` and
#'     `max_precession_angle` (rad); `min_pitch_damping`; `transonic_mach`.
#' @param wind_segments Optional wind that changes with range: a `data.frame` (one row per
#'   segment) or list with `speed_kmh` (km/h), `angle_deg` (degrees the wind blows FROM: 0 =
#'   headwind, 90 = from the right), `until_m` (metres downrange where the segment ends) and
#'   optional `vertical_mps` (m/s, positive up). These keys are read in their own units
#'   whatever `units` is. When given, they replace `wind`. See [wind_segments].
#' @param atmo_segments Optional downrange atmosphere segments with `temperature_c`,
#'   `pressure_hpa`, `humidity_percent` and `until_m`, read in those units whatever `units` is.
#' @examples
#' # .308 175 gr, G7 BC 0.262, 2650 fps, 1.5 in sight height, zeroed at 100 yd,
#' # with a row every 100 yd
#' load <- ballistic_inputs(bc_value = 0.262, bc_type = "G7", bullet_mass = 175,
#'                          muzzle_velocity = 2650, bullet_diameter = 0.308, sight_height = 1.5,
#'                          target_distance = 100, enable_trajectory_sampling = TRUE,
#'                          sample_interval = 100)
#' tr <- solve_trajectory(load, max_range = 1000, units = "imperial", auto_zero = TRUE)
#' tr$sampled_points[c("distance_yd", "drop_in", "velocity_fps", "energy_ftlb")]
#' tr$time_of_flight  # seconds to 1000 yd
#' tr$termination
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
  .check_flown_lists(inputs, wind, atmosphere)
  inp_si <- .to_si_inputs(.cli_sight_height(inputs, units), units)
  w_si <- .to_si_wind(wind, units)
  a_si <- .to_si_atmosphere(atmosphere, units)
  # 1000 in the unit system's distance unit, as the CLI's `trajectory --max-range`.
  if (is.null(max_range)) max_range <- 1000
  mr_m <- if (identical(units, "imperial")) max_range * 0.9144 else max_range
  if (isTRUE(auto_zero) && is.null(inp_si[["muzzle_angle"]])) {
    zd <- .zero_distance_m(NULL, inp_si, units)
    # Zero on the line of sight (muzzle height + sight height), as the CLI and the browser
    # terminal do. `inputs$target_height` is the engine's height of the target above the
    # ground, not a zero offset, so it does not move the zero (zero_poi_vertical_m does).
    # The zero is the rifle's, solved on a level range without the shot's Coriolis, as the
    # CLI's `trajectory --auto-zero` and the browser terminal solve it: the shot's slope, cant,
    # latitude and bearing belong to the shot, not to the day the rifle was zeroed. The latitude
    # stays when the "ekman_spiral" shear reads it (the engine's `clear_shot_coriolis()`): it is
    # the wind's, not only the Coriolis effect's.
    zero_si <- inp_si
    zero_si[["shooting_angle"]] <- 0
    zero_si[["cant_angle"]] <- 0
    zero_si[["enable_coriolis"]] <- FALSE
    if (!.ekman_reads_latitude(zero_si)) zero_si[["latitude"]] <- NULL
    zero_si[["shot_azimuth"]] <- 0
    inp_si[["muzzle_angle"]] <- rust_calculate_zero_angle(zero_si, zd, NULL, w_si, a_si, FALSE)
    # The engine's `windage_zero_bias_rad`: a zero copied onto separate flight inputs must
    # also steer the launch by the horizontal POI offset and the lateral sight offset, as the
    # CLI and WASM auto-zero do; the elevation angle cannot carry it.
    bias_m <- (inp_si[["zero_poi_horizontal_m"]] %||% 0) + (inp_si[["sight_offset_lateral_m"]] %||% 0)
    if (bias_m != 0 && zd > 0) {
      inp_si[["azimuth_angle"]] <- (inp_si[["azimuth_angle"]] %||% 0) + bias_m / zd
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
#' Every number is SI (kg, m, m/s, K, Pa, radians) and every name says its unit; there is no
#' `units` argument. The defaults describe a .308 168 gr load (0.010886 kg; G7 0.243 at
#' 2650 fps) from a 1:10 in twist with a 5 cm sight height, zeroed at 100 m in sea-level
#' standard air. Each is a default of this function only: `solve-json` flies an omitted
#' twist as 1:12 in.
#'
#' @param mass_kg Projectile mass (kg).
#' @param diameter_m Projectile diameter (m).
#' @param drag_model The drag model `ballistic_coefficient` was published for: `"g1"`,
#'   `"g2"`, `"g5"`, `"g6"`, `"g7"`, `"g8"`, `"gi"`, `"gs"` or `"ra4"` (any case). Required
#'   with `ballistic_coefficient`; the default `"g7"` goes only with the default BC 0.243.
#' @param ballistic_coefficient Ballistic coefficient against `drag_model` (lb/in^2). Give
#'   `drag_model` with it: a BC without its drag model is an error, since a BC means nothing
#'   without the model it was published for. Left out together with `drag_model`, G7 0.243.
#' @param muzzle_velocity_mps Muzzle velocity (m/s).
#' @param max_range_m Where the solve stops (m).
#' @param zero_distance_m Zero range (m). The solve finds the bore angle that crosses the line
#'   of sight there.
#' @param sight_height_m Height of the sight's centre above the bore's centre (m).
#' @param twist_rate_m_per_turn Barrel twist, metres of travel per turn (0.254 = 1:10 in).
#'   `NULL` means 1:12 in, with an assumption noted in the result.
#' @param twist_direction `"right"` or `"left"`, viewed from the breech.
#' @param length_m Optional projectile length (m), plastic tip included, used by the spin
#'   effects.
#' @param atmosphere Named list; every field is optional:
#'   * `temperature_k` (kelvin; °C + 273.15) and `pressure_pa` (pascals; hPa × 100). An
#'     omitted one is the standard (ICAO) value at `altitude_m`.
#'   * `pressure_reference`: `"absolute"` (station pressure, the default) or `"qnh"` (a
#'     sea-level-corrected altimeter setting, reduced to the station using `altitude_m`).
#'   * `relative_humidity`: a FRACTION from 0 to 1 (0.5 = 50 %).
#'   * `altitude_m`: the station altitude (m).
#'   * `latitude_rad`: radians, positive north; required by `effects$coriolis` and by
#'     `effects$wind_shear_model = "ekman_spiral"` (at least 5 degrees from the equator).
#' @param wind Named list. An empty list ([as_json_object()], the default) is still air. A
#'   constant wind gives `speed_mps` and `direction_from_rad` (radians, the direction the wind
#'   blows FROM: 0 = headwind, `pi / 2` = from the right), and optionally
#'   `vertical_speed_mps` (positive up). Wind that changes with range gives instead
#'   `segments`, a list of segments each with `until_distance_m` (where it ends),
#'   `speed_mps`, `direction_from_rad` and optional `vertical_speed_mps`. Note these names
#'   differ from [wind_segments] (km/h and degrees). Winds by height, for
#'   `effects$wind_shear_model = "custom_layers"`, give instead `layers`, a list of layers each
#'   with `height_m` (above the ground), `speed_mps` and `direction_from_rad`; they are the
#'   wind, so not with a speed or segments. `wind_reference = "compass"` reads every
#'   direction as a compass bearing, which then needs `shot.shot_azimuth_rad`.
#' @param solver Named list: `method` (`"rk45"`, the default, `"rk4"` or `"euler"`) and
#'   `time_step_s` (the fixed step for RK4 and Euler, s).
#' @param effects Named list of `TRUE`/`FALSE` switches, all off by default: `coriolis`
#'   (needs `atmosphere$latitude_rad`), `magnus`, `enhanced_spin_drift` (not with `magnus`),
#'   `aerodynamic_jump`; and `wind_shear_model`: `"none"` (default), `"logarithmic"`,
#'   `"power_law"`, `"ekman_spiral"` (needs `atmosphere$latitude_rad`) or `"custom_layers"`
#'   (needs `wind$layers`), spelled exactly so (the request's own names; the aliases
#'   [ballistic_inputs()] reads, such as `"power-law"`, are refused here). Each is flown as
#'   [ballistic_inputs()] describes it.
#' @param sampling Named list: `interval_m`, the spacing of the output rows (m).
#' @param plastic_tip_length_m Optional length of the bullet's plastic tip (m), part of
#'   `length_m`: `projectile.plastic_tip_length_m`, the Courtney & Miller correction to the
#'   Miller stability (engine 0.54.0), as `plastic_tip_length` in [ballistic_inputs()]. It
#'   needs `length_m` and must be at least 0 and shorter than it; [solve_v1()] refuses
#'   anything else.
#' @return A named list of the request blocks `schema_version`, `projectile`, `rifle`,
#'   `shot`, `atmosphere`, `wind`, `solver`, `effects` and `sampling`. Edit it before passing
#'   it to [solve_v1()] to reach the fields this constructor does not set, e.g.
#'   `req$shot$shooting_angle_rad` (uphill positive, radians), `req$shot$cant_angle_rad`,
#'   `req$shot$muzzle_angle_rad` (a fixed bore angle instead of a zero search),
#'   `req$rifle$muzzle_height_m`, `req$rifle$sight_offset_lateral_m` (positive when the sight
#'   is right of the bore), `req$shot$zero_poi_up_m` / `zero_poi_right_m`,
#'   `req$projectile$bc_segments` (bands of `velocity_min_mps`, `velocity_max_mps`,
#'   `ballistic_coefficient`, fastest first) or `req$projectile$drag_table`. Changing
#'   `req$projectile$ballistic_coefficient` keeps `req$projectile$drag_model`, so give the
#'   new BC (and any band BCs) in that model, or change both.
#'
#'   An uphill or downhill shot (`req$shot$shooting_angle_rad`, positive uphill) with a zero
#'   distance and no `target_height_m` is zeroed the way the CLI zeroes it: the rifle is
#'   zeroed level against its line of sight, then the shot is flown at the angle. The
#'   resolved request echoes this as `shot$zero_frame = "level"`. A `target_height_m` you
#'   set instead is a world-vertical height the zero search aims at on the incline (set
#'   `req$shot$zero_frame <- "level"` to read it on a level rifle). Engines before 0.52.0
#'   aimed an inclined zero without `target_height_m` at a level line of sight, which
#'   cancelled the incline.
#' @examples
#' # The .308 175 gr load (G7 0.262, 2650 fps, 1.5 in sight height, 100 yd zero), in SI
#' req <- solve_request_v1(mass_kg = 175 * 0.00006479891, diameter_m = 0.308 * 0.0254,
#'                         drag_model = "g7", ballistic_coefficient = 0.262,
#'                         muzzle_velocity_mps = 2650 * 0.3048,
#'                         sight_height_m = 1.5 * 0.0254,
#'                         zero_distance_m = 100 * 0.9144,
#'                         max_range_m = 1000 * 0.9144,
#'                         sampling = list(interval_m = 100 * 0.9144))  # a row every 100 yd
#' res <- solve_v1(req)
#' data.frame(yd = res$samples$distance_m / 0.9144, drop_in = res$samples$drop_m / 0.0254)
#' # Reach the fields the constructor does not set by editing the list: a 10 degree uphill shot
#' req$shot$shooting_angle_rad <- 10 * pi / 180
#' solve_v1(req)$summary$equivalent_horizontal_range_m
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
                             sampling = list(interval_m = 100.0),
                             plastic_tip_length_m = NULL) {
  if ((missing(drag_model) || is.null(drag_model)) && !missing(ballistic_coefficient)) {
    .bc_without_model("ballistic_coefficient", ballistic_coefficient, "drag_model")
  }
  proj <- list(
    mass_kg = mass_kg,
    diameter_m = diameter_m,
    length_m = length_m,
    plastic_tip_length_m = plastic_tip_length_m,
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
#' @examples
#' req <- decode_solve_request_v1(solve_request_v1())
#' req$rifle$twist_rate_m_per_turn
#' # A request that is not valid gives an error list, not an R error
#' bad <- solve_request_v1()
#' bad$projectile <- NULL
#' err <- decode_solve_request_v1(bad)
#' err$status
#' err$error$message
#' @export
decode_solve_request_v1 <- function(request) {
  rust_decode_solve_request_v1(request)
}

#' Solve a trajectory using the versioned explicit-SI `solve_v1` contract
#'
#' The same request and response as the CLI's `ballistics solve-json`. Every number is SI and
#' every field name says its unit.
#'
#' @param request A request list (build one with [solve_request_v1()]) or a JSON string.
#' @param return_envelope Logical; if `TRUE`, a failed request returns the error list
#'   instead of raising an R error.
#' @return On success, a list with `status = "ok"`:
#'   * `samples`: a `data.frame`, one row every `sampling$interval_m`: `distance_m`,
#'     `time_s`, `speed_mps`, `energy_j` (J), `drop_m` (below the line of sight, positive
#'     below), `windage_m` (positive right), `mach`, and `flags`, a list column of markers
#'     (`"transonic"`, `"subsonic"`, `"terminal"` on the last row, `"ground_threshold"`).
#'   * `summary`: `actual_range_m`, `maximum_height_m` (above the ground datum, not above the
#'     line of sight), `time_of_flight_s`, `terminal_speed_mps`, `terminal_energy_j`,
#'     `stability_factor` (the gyroscopic stability Sg at the muzzle), `termination`, and,
#'     when they apply, `spin_drift_m` (positive right), `equivalent_horizontal_range_m`
#'     (uphill or downhill shots) and `aerodynamic_jump_moa` (positive up).
#'   * `resolved_request`: the request with every default filled in, e.g. the solved
#'     `shot$muzzle_angle_rad` and `shot$target_height_m`, plus `shot$zero_frame` for an
#'     inclined zero (see [as_resolved_request()]).
#'   * `assumptions` and `warnings`: lists of notices, each with `code`, `message` and the
#'     `path` of the field it concerns (e.g. a default the engine applied).
#'   * `reticle_hold`: only when the request has a `reticle` block.
#'   * `schema_version`, `engine_version`.
#'
#'   On failure with `return_envelope = TRUE`, a list with `status = "error"` and `error`:
#'   `code` (e.g. `"missing_field"`), `message`, and `path` (e.g. `"$.projectile"`).
#' @examples
#' res <- solve_v1(solve_request_v1())
#' res$samples[, c("distance_m", "drop_m", "speed_mps")]
#' @export
solve_v1 <- function(request, return_envelope = FALSE) {
  res <- rust_solve_v1(request, isTRUE(return_envelope))
  if (identical(res[["status"]], "ok") && is.list(res[["samples"]]) && length(res[["samples"]]) > 0L &&
      !is.data.frame(res[["samples"]])) {
    res[["samples"]] <- .v1_samples_df(res[["samples"]])
  }
  if (is.list(res[["resolved_request"]])) {
    res[["resolved_request"]] <- as_resolved_request(res[["resolved_request"]])
  }
  res
}

#' Calculate the zero launch angle (radians)
#'
#' Finds the bore angle, above a level line of sight, at which the bullet crosses the line of
#' sight at `target_distance`: the CLI's `ballistics zero`. The result is in radians; the CLI
#' prints the same angle in degrees, MOA and mrad (see the conversions under Value).
#'
#' @param inputs Ballistic inputs list (see [ballistic_inputs()]); its `sight_height` sets the
#'   line of sight. Left out, that is 2 in in imperial and 0.05 m in metric, as the CLI's
#'   `zero`.
#' @param target_distance Zero distance (m in metric, yd in imperial). Left out (`NULL`), the
#'   `target_distance` of `inputs`, or, when that has none, 100 yd in imperial and 100 m in
#'   metric, the zero [solve_trajectory()] with `auto_zero = TRUE` flies. Given, it is used
#'   instead of the list's. (0.52.0 ignored the list's `target_distance` and zeroed at 100 in
#'   the unit system's distance unit.)
#' @param target_height Where the zero point sits relative to the line of sight at
#'   `target_distance`, positive above it (m in metric, in in imperial). `0` (the default)
#'   zeroes on the line of sight, as the CLI's `zero --target-height` does; `NULL` means `0`.
#'   To zero high or low, give the offset here or set `inputs$zero_poi_vertical_m`.
#' @param wind Optional wind conditions list (see [wind_conditions()]). Left out, the wind `inputs` names (`wind_speed`, `wind_angle`), or no wind if it names
#'   neither. Given, it is flown instead of the list's.
#' @param atmosphere Optional atmospheric conditions list (see [atmospheric_conditions()]).
#'   Left out, the air `inputs` names (`altitude`, `temperature`, `pressure`,
#'   `humidity_percent`), or standard sea-level air if it names none. Given, it is flown
#'   instead of the list's.
#' @param resolved Logical; if `TRUE`, treats `atmosphere` as already resolved.
#' @param units Unit system: `"metric"` (the default) or `"imperial"`.
#' @return Numeric scalar: the zero angle in radians. Multiply by `1000` for mrad, by
#'   `180 / pi` for degrees, or by `180 / pi * 60` for MOA.
#' @examples
#' load <- ballistic_inputs(muzzle_velocity = 2650, bc_value = 0.262, bc_type = "G7",
#'                          bullet_mass = 175, bullet_diameter = 0.308, sight_height = 1.5)
#' a <- calculate_zero_angle(load, target_distance = 100, units = "imperial")
#' c(rad = a, mrad = a * 1000, deg = a * 180 / pi, moa = a * 180 / pi * 60)
#' @export
calculate_zero_angle <- function(inputs = ballistic_inputs(),
                                 target_distance = NULL,
                                 target_height = 0,
                                 wind = NULL,
                                 atmosphere = NULL,
                                 resolved = FALSE,
                                 units = c("metric", "imperial")) {
  units <- match.arg(units)
  .check_flown_lists(inputs, wind, atmosphere)
  inp_si <- .to_si_inputs(.cli_sight_height(inputs, units), units)
  w_si <- .to_si_wind(wind, units)
  a_si <- .to_si_atmosphere(atmosphere, units)
  td_m <- .zero_distance_m(target_distance, inp_si, units)
  th_m <- .to_si_height(target_height, units)
  rust_calculate_zero_angle(inp_si, td_m, th_m, w_si, a_si, isTRUE(resolved))
}

#' Find near and far zero crossing distances from a launch angle
#'
#' @param inputs Ballistic inputs list (see [ballistic_inputs()]); its `sight_height` sets the
#'   line of sight. Left out, that is 2 in in imperial and 0.05 m in metric, as the CLI's
#'   `zero --from-angle`.
#' @param zero_angle_rad Launch angle in radians.
#' @param target_height Height relative to the line of sight whose crossings are wanted,
#'   positive above it (m in metric, in in imperial). `0` (the default) finds the
#'   line-of-sight crossings, as the CLI's `zero --from-angle` does; `NULL` means `0`.
#' @param wind Optional wind conditions list (see [wind_conditions()]). Left out, the wind `inputs` names (`wind_speed`, `wind_angle`), or no wind if it names
#'   neither. Given, it is flown instead of the list's.
#' @param atmosphere Optional atmospheric conditions list (see [atmospheric_conditions()]).
#'   Left out, the air `inputs` names (`altitude`, `temperature`, `pressure`,
#'   `humidity_percent`), or standard sea-level air if it names none. Given, it is flown
#'   instead of the list's.
#' @param resolved Logical; treat atmosphere as already resolved.
#' @param units Unit system: `"metric"` (the default) or `"imperial"`.
#' @return Named list with the near and far zero crossings: `near_m` and `far_m` in metric,
#'   `near_yd` and `far_yd` in imperial (`NULL` when there is no such crossing).
#' @examples
#' # .308 175 gr, G7 0.262, 2650 fps, 1.5 in sight height
#' load <- ballistic_inputs(bc_value = 0.262, bc_type = "G7", bullet_mass = 175,
#'                          muzzle_velocity = 2650, bullet_diameter = 0.308, sight_height = 1.5)
#' a <- calculate_zero_angle(load, target_distance = 100, units = "imperial")  # radians
#' # The near crossing, and the far one at 100 yd
#' calculate_zero_range(load, zero_angle_rad = a, units = "imperial")
#' # A 2 mrad bore angle
#' calculate_zero_range(load, zero_angle_rad = 2 / 1000, units = "imperial")
#' @export
calculate_zero_range <- function(inputs = ballistic_inputs(),
                                 zero_angle_rad,
                                 target_height = 0,
                                 wind = NULL,
                                 atmosphere = NULL,
                                 resolved = FALSE,
                                 units = c("metric", "imperial")) {
  units <- match.arg(units)
  .check_flown_lists(inputs, wind, atmosphere)
  inp_si <- .to_si_inputs(.cli_sight_height(inputs, units), units)
  w_si <- .to_si_wind(wind, units)
  a_si <- .to_si_atmosphere(atmosphere, units)
  th_m <- .to_si_height(target_height, units)
  res <- rust_calculate_zero_range_from_angle(
    inp_si, zero_angle_rad, th_m, w_si, a_si, isTRUE(resolved)
  )
  if (identical(units, "imperial")) {
    return(list(
      near_yd = if (is.null(res[["near_m"]])) NULL else res[["near_m"]] / 0.9144,
      far_yd = if (is.null(res[["far_m"]])) NULL else res[["far_m"]] / 0.9144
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
#' @param zero_range Optional zero range (m in metric, yd in imperial). Given, each drop is
#'   read as the drop below the line of sight of a rifle zeroed there, as a dope card gives
#'   it. Left out, each drop is read as the drop below the bore line (flat fire), as the CLI's
#'   `estimate-bc` without `--zero-range`.
#' @param sight_height Sight height above bore (m in metric, in in imperial).
#' @param units Unit system: `"metric"` (the default) or `"imperial"`.
#' @return Named list:
#'   * `bc`: the fitted ballistic coefficient, for `drag_model`.
#'   * `rms_error`: the fit's RMS miss across the points, in the unit of the points: inches
#'     of drop (`mode = "drop"`) or fps (`mode = "velocity"`) in imperial, as the CLI's
#'     `estimate-bc` prints it, and metres or m/s in metric. (0.52.0 gave it in metres or m/s
#'     in both.)
#'   * `drag_model`, `mode`: as given.
#'   * `at_bound`: `TRUE` when the fit ran to the edge of the BC search range, so the data
#'     did not determine a BC and `bc` is not an estimate (too few or too close points, or
#'     wrong units, air or zero).
#' @examples
#' # Drops (inches below the line of sight) measured with a rifle zeroed at 100 yd
#' # that has a 1.5 in sight height: 175 gr, .308 in, 2650 fps
#' drops <- data.frame(range_yd = c(300, 500, 700), drop_in = c(14.83, 59.85, 145.63))
#' fit <- estimate_bc(velocity = 2650, mass = 175, diameter = 0.308, points = drops,
#'                    drag_model = "G7", mode = "drop", zero_range = 100, sight_height = 1.5,
#'                    units = "imperial")
#' fit$bc
#' fit$rms_error  # the fit's RMS miss, inches
#' fit$at_bound
#' # Or from chronograph readings downrange (fps)
#' speeds <- data.frame(range_yd = c(0, 300, 600), velocity_fps = c(2650, 2154.7, 1715.3))
#' estimate_bc(velocity = 2650, mass = 175, diameter = 0.308, points = speeds,
#'             drag_model = "G7", mode = "velocity", units = "imperial")$bc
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
  .check_flown_lists(atmosphere = atmosphere)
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
  fit <- rust_estimate_bc_fit(
    velocity, mass, diameter, points, drag_model, mode, a_si, zero_range, sight_height
  )
  # The miss in the unit of the points, as the CLI's `estimate-bc` prints it.
  if (identical(units, "imperial")) {
    fit[["rms_error"]] <- fit[["rms_error"]] / if (mode == "drop") 0.0254 else 0.3048
  }
  fit
}

#' Interpolate a measured powder temperature-to-velocity curve
#'
#' @param curve 2-column `data.frame` or matrix of `(temperature_c, velocity_mps)`: powder
#'   temperatures in degrees Celsius and muzzle velocities in m/s.
#' @param temps_c Numeric vector of query temperatures in Celsius.
#' @return Numeric vector of interpolated muzzle velocities (m/s), linear between the curve's
#'   points. Outside the curve the velocity at its nearest end is returned (no extrapolation),
#'   as the CLI's `--powder-temp-curve`.
#' @examples
#' # Muzzle velocity measured at four powder temperatures (C, m/s)
#' curve <- data.frame(temperature_c = c(-10, 5, 21, 35),
#'                     velocity_mps = c(795, 801, 808, 815))
#' interpolate_powder_curve(curve, temps_c = c(0, 15, 30))
#' # Outside the measured range the end velocities are held
#' interpolate_powder_curve(curve, temps_c = c(-20, 45))
#' # A curve measured in F and fps: convert both, and convert the result back to fps
#' curve_f <- data.frame(temp_f = c(0, 40, 70, 100), vel_fps = c(2590, 2620, 2650, 2685))
#' curve_si <- data.frame((curve_f$temp_f - 32) * 5 / 9, curve_f$vel_fps * 0.3048)
#' interpolate_powder_curve(curve_si, temps_c = (55 - 32) * 5 / 9) / 0.3048  # fps at 55 F
#' @export
interpolate_powder_curve <- function(curve, temps_c) {
  rust_interpolate_powder_temp_curve(curve, as.double(temps_c))
}

#' Parse a powder temperature sweep specification
#'
#' @param spec Sweep string `"START:END:STEP"` (e.g. `"0:100:10"`), as the CLI's
#'   `powder --sweep`. `STEP` must be positive.
#' @return Numeric vector of temperatures from `START` in steps of `STEP`, up to `END` (`END`
#'   itself only when a whole number of steps reaches it). They are the numbers as given, in
#'   whichever temperature unit you use.
#' @examples
#' parse_powder_sweep("20:110:10")
#' parse_powder_sweep("0:100:30")  # stops at the last step not past 100
#' @export
parse_powder_sweep <- function(spec) {
  rust_parse_powder_sweep(spec)
}

#' Resolve powder-temperature-adjusted muzzle velocity (m/s)
#'
#' The CLI's `ballistics powder`. With the defaults it applies the CLI's linear model: 1 fps
#' per degree F (0.54864 m/s per degree C) away from a 70 F (21.1111 C) reference.
#'
#' @param base_velocity_mps Base muzzle velocity (m/s), the velocity at
#'   `powder_ref_temp_c`.
#' @param ambient_temp_c Ambient air temperature (C).
#' @param use_powder_sensitivity Logical; apply the linear powder sensitivity model.
#'   Default `TRUE`, as the CLI. `FALSE` returns `base_velocity_mps` unchanged (unless a
#'   curve is given).
#' @param powder_temp_sensitivity Linear slope (m/s per degree C). Default 0.54864, which is
#'   1 fps per degree F, as the CLI.
#' @param powder_ref_temp_c Reference powder temperature (C). Default 21.1111, which is 70 F,
#'   as the CLI.
#' @param powder_temp_curve Optional 2-column `(temp_c, velocity_mps)` curve: powder
#'   temperatures in degrees Celsius and muzzle velocities in m/s. When given it replaces the
#'   linear model.
#' @param powder_curve_temp_c Optional explicit powder temperature (C) for curve lookup.
#' @return Adjusted muzzle velocity in m/s.
#' @examples
#' # 2700 fps at 70 F, fired at 95 F: 25 fps faster, as `ballistics powder -v 2700
#' # --temperature 95` reports.
#' resolve_powder_velocity(2700 * 0.3048, (95 - 32) * 5 / 9) / 0.3048
#' @export
resolve_powder_velocity <- function(base_velocity_mps,
                                    ambient_temp_c,
                                    use_powder_sensitivity = TRUE,
                                    powder_temp_sensitivity = 0.54864,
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
#' @param inputs Ballistic inputs list, metric (see [ballistic_inputs()]).
#' @param initial_state Length-6 numeric vector `c(x, y, z, vx, vy, vz)`: the starting
#'   position (m) and velocity (m/s); x is downrange, y up, z right.
#' @param t_span Length-2 numeric vector `c(t_start, t_end)` (s).
#' @param horiz_m The downrange distance that ends the flight (m).
#' @param vert_m Target vertical height (m). Not read by the engine's fast integrator (only the
#'   horizontal target range ends the flight); kept for compatibility.
#' @param atmosphere Optional air. Either station air, a list of `temperature_c` (°C),
#'   `pressure_hpa` (station pressure, hPa), `humidity_percent` (0 to 100, default 50) and
#'   `altitude_m` (default 0), where an omitted temperature or pressure is the standard (ICAO)
#'   value at that altitude; or uniform air, a list of `density_kg_m3` and
#'   `speed_of_sound_mps`. Left out, the air `inputs` names (`altitude`, `temperature`,
#'   `pressure`, `humidity_percent`, resolved the same way), or sea-level standard air (15 °C,
#'   1013.25 hPa, 50 %) if it names none.
#' @param wind_segments Optional wind segments (`speed_kmh`, `angle_deg`, `until_m`, optional
#'   `vertical_mps`); see [wind_segments]. A segment with a speed beside `inputs`'
#'   `wind_layers` is an error: the layers are the wind. Left out, the wind `inputs` names
#'   (`wind_speed`, `wind_angle`) blows over the whole flight, or none if it names neither.
#' @param atmo_segments Optional air that changes with range: a `data.frame` of
#'   `temperature_c`, `pressure_hpa`, `humidity_percent` and `until_m`.
#' @param query_times Optional numeric vector of times (s) at which to interpolate the state.
#' @details `inputs`' wind shear is flown as in [ballistic_inputs()]. Shear that cannot be
#'   flown (`"ekman_spiral"` without a latitude at least 5 degrees from the equator,
#'   `"custom_layers"` without valid `wind_layers`, layers with another model or beside a wind
#'   speed) is an error, in the engine's words: the engine's fast integrator itself would
#'   return only the launch point.
#' @return A list:
#'   * `success`: `TRUE` when the integration finished.
#'   * `trajectory`: a `data.frame` of `t` (s), `x`, `y`, `z` (m) and `vx`, `vy`, `vz` (m/s),
#'     one row per step.
#'   * `t_events`: the times (s) of `target` (reaching `horiz_m`), `apex` (the highest point)
#'     and `ground`; each is empty when the event did not happen.
#'   * `interpolated`: the same columns at `query_times`, or `NULL` without them.
#' @examples
#' # SI throughout. The .308 175 gr load (G7 0.262, 2650 fps)
#' load <- ballistic_inputs(bc_value = 0.262, bc_type = "G7",
#'                          bullet_mass = 175 * 0.00006479891, muzzle_velocity = 2650 * 0.3048,
#'                          bullet_diameter = 0.308 * 0.0254, sight_height = 1.5 * 0.0254)
#' angle <- calculate_zero_angle(load, target_distance = 100 * 0.9144)  # 100 yd zero, radians
#' v0 <- 2650 * 0.3048
#' fl <- fast_integrate(load, initial_state = c(0, 0, 0, v0 * cos(angle), v0 * sin(angle), 0),
#'                      t_span = c(0, 2), horiz_m = 500 * 0.9144, query_times = c(0.25, 0.5))
#' fl$success
#' fl$t_events$target                # time of flight to 500 yd, s
#' tail(fl$trajectory, 1)            # at 500 yd; y is metres below the muzzle
#' fl$interpolated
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
  .check_flown_lists(inputs, atmosphere = atmosphere, kernel_air = TRUE)
  rust_fast_integrate(
    inputs, as.double(initial_state), t_span[1], t_span[2],
    horiz_m, vert_m, atmosphere, wind_segments, atmo_segments, query_times
  )
}

#' Compute aerodynamic-jump launch-angle offset (radians)
#'
#' The vertical jump a crosswind gives a spinning bullet as it leaves the muzzle, by Bryan
#' Litz's estimator from the bullet's gyroscopic stability, its length in calibres and the
#' crosswind. A right-hand twist jumps up in a wind from the right and down in one from the
#' left; a left-hand twist the other way. With `enable_aerodynamic_jump = TRUE`,
#' [fast_integrate()] turns its launch velocity up or down by this jump, and every solve flies
#' the same jump. [aerodynamic_jump()] gives it from the bullet's numbers alone.
#'
#' @param inputs Ballistic inputs list, metric (see [ballistic_inputs()]). It reads
#'   `enable_aerodynamic_jump`, which must be `TRUE`, `bullet_diameter` and `bullet_length`
#'   (m), `plastic_tip_length` (m, the Courtney & Miller correction to the stability), `twist_rate`
#'   (inches per turn) and `is_twist_right`, `bullet_mass` (kg),
#'   `muzzle_velocity` (m/s), and the crosswind from `wind_speed` (m/s) and `wind_angle`
#'   (radians, the direction the wind blows FROM: `pi / 2` = from the right).
#' @param atmosphere Optional air, as in [fast_integrate()]: left out, the air `inputs` names,
#'   or sea-level standard air if it names none.
#'   Only the temperature and pressure matter (they change the stability).
#' @return Numeric scalar: the launch angle offset in radians, positive up. Multiply by `1000`
#'   for mil or by `180 / pi * 60` for MOA. It is 0 when `enable_aerodynamic_jump` is not
#'   `TRUE`, without a crosswind, or without a twist rate, bullet length or diameter.
#' @examples
#' # SI inputs. A .308 175 gr bullet, 1.24 in long, from a 1:10 in right-hand twist,
#' # with a 10 mph wind from the right
#' load <- ballistic_inputs(bc_value = 0.262, bc_type = "G7",
#'                          bullet_mass = 175 * 0.00006479891, muzzle_velocity = 2650 * 0.3048,
#'                          bullet_diameter = 0.308 * 0.0254, bullet_length = 1.24 * 0.0254,
#'                          twist_rate = 10, wind_speed = 10 * 0.44704, wind_angle = pi / 2,
#'                          enable_aerodynamic_jump = TRUE)
#' j <- aerodynamic_jump_launch_offset(load)
#' c(rad = j, mil = j * 1000, moa = j * 180 / pi * 60)
#' # A wind from the left jumps the other way
#' load$wind_angle <- -pi / 2
#' aerodynamic_jump_launch_offset(load) * 180 / pi * 60
#' @export
aerodynamic_jump_launch_offset <- function(inputs = ballistic_inputs(), atmosphere = NULL) {
  .check_flown_lists(inputs, atmosphere = atmosphere, kernel_air = TRUE)
  rust_aerodynamic_jump_launch_offset_rad(inputs, atmosphere)
}

#' Low-level ODE trajectory integration (RK45 / RK4)
#'
#' Exposes `ballistics_engine::trajectory_integration::try_integrate_trajectory`.
#'
#' @param initial_state Length-6 numeric vector `c(x, y, z, vx, vy, vz)`: position (m) and
#'   velocity (m/s); x is downrange, y up, z right.
#' @param t_span Length-2 numeric vector `c(t_start, t_end)` (s).
#' @param params Named list of the projectile and the effects, all metric; every field is
#'   optional:
#'   * `mass_kg` (default 0.01), `bc` and `drag_model`, the BC and the drag model it was
#'     published for (`"G1"`, `"G7"`, ...), `bullet_diameter` (m, default 0.00782),
#'     `bullet_length` (m, plastic tip included), `plastic_tip_length` (m, part of
#'     `bullet_length`, default 0: the Courtney & Miller correction to the Sg, as in
#'     [ballistic_inputs()]; it needs `bullet_length` and must be shorter than it, or the call
#'     is an error), `twist_rate` (inches per turn, default 10), `is_twist_right` (default
#'     `TRUE`), `cd_scale` (default 1). A `bc` without `drag_model` is an error; left out
#'     together they are 0.5 and `"G1"`.
#'   * `custom_drag_table` (a [drag_table()] handle, or a `data.frame` of `mach`, `cd`);
#'     `bc_segments` (pairs of `mach`, `bc`); `bc_segments_data` (`velocity_min`,
#'     `velocity_max` in fps, `bc_value`), flown when given unless `use_bc_segments` is
#'     `FALSE`. BC segments without `drag_model` are an error too.
#'   * `atmosphere` (as in [fast_integrate()]), `atmo_segments`, `wind_segments` (see
#'     [wind_segments]), `shooter_altitude_m`, `shooting_angle` (rad), `omega_vector`
#'     (Earth's rotation, rad/s), `target_distance_m` (m, default 1000; the integration stops
#'     when the bullet reaches it downrange, the last row placed exactly there).
#'   * `enable_spin_drift`, `enable_magnus`, `enable_coriolis`, `enable_wind_shear`, each
#'     `FALSE` by default. `enable_spin_drift` adds Litz's spin drift, `1.25 (Sg + 1.2)
#'     t^1.83` inches, to `z` at every row, `t` the time since `t_span[1]`, right for a
#'     right-hand twist; `Sg` is the bullet's Miller stability at the launch speed (held at
#'     Miller's 1120 ft/s floor below it, with the plastic-tip correction) in the station air
#'     of `atmosphere`, as [effective_sg()] forms it and every solve flies it. As in every
#'     solve, the flight then flies no Magnus force even with `enable_magnus`: the empirical
#'     drift already holds the sideways throw of the Magnus force and the yaw of repose.
#'     Through engine 0.53.0 `enable_spin_drift` added no drift here; it only turned the
#'     Magnus force off. `wind_shear_model`, read when `enable_wind_shear` is `TRUE`:
#'     `"power_law"` (default, as the CLI's `--enable-wind-shear`), `"logarithmic"`,
#'     `"ekman_spiral"`, `"custom_layers"` or `"none"`, or any alias [ballistic_inputs()] lists
#'     for `wind_shear_model`, flown as there.
#'   * `latitude_deg`: degrees, positive north. `"ekman_spiral"` needs it, at least 5 degrees
#'     from the equator.
#'   * `wind_layers`: the layers `"custom_layers"` flies, a `data.frame` with the columns
#'     `altitude_m` (above the ground), `speed_mps` and `direction_deg` (the direction the wind
#'     blows FROM: 0 = headwind, 90 = from the right). They are the wind: a wind segment with
#'     a speed beside them is an error, as are layers without that model.
#'   * `ground_threshold`: metres; the flight stops below it (default -1000).
#'
#'   These names differ from an inputs list's ([ballistic_inputs()]): `mass_kg`, `bc`,
#'   `drag_model`, `enable_spin_drift`, `latitude_deg`, `target_distance_m`. Any other name
#'   (`use_enhanced_spin_drift`, `bc_value`) warns, naming the field it most likely meant, and
#'   does nothing; so does a name in `atmosphere` that list does not read.
#'
#'   Shear that cannot be flown (an unknown model, `"ekman_spiral"` without a usable latitude,
#'   `"custom_layers"` without valid layers) is an error, never flown as another model.
#' @param method Integrator method: `"RK45"` (adaptive Dormand-Prince, the default) or
#'   `"RK4"` (fixed steps, the smallest of `max_step`, 1 ms and a thousandth of the time
#'   span). The engine's kernel has no Euler method, so `"Euler"` is an error; in 0.52.0 it
#'   silently ran RK45. For Euler steps, solve with [solve_trajectory()] and
#'   `use_rk4 = FALSE` in the inputs.
#' @param tolerance Error tolerance for adaptive RK45, dimensionless: each step's error in a
#'   state component is measured against `1 + |value|`, so it acts as an absolute tolerance in
#'   that component's own unit (m or m/s) near zero and a relative one for large values.
#' @param max_step Maximum integration step size (s).
#' @return A `data.frame` with columns `t` (s), `x`, `y`, `z` (m) and `vx`, `vy`, `vz` (m/s),
#'   one row per saved state, the launch state first. The flight ends at `t_span[2]`, when the
#'   bullet reaches `target_distance_m` (that row placed exactly there) or when it falls below
#'   `ground_threshold`, whichever comes first.
#'   * `"RK4"` saves every step, so a flight that runs to `t_span[2]` ends with a row there.
#'   * `"RK45"` saves a row each time the bullet has gone another `target_distance_m / 50`
#'     downrange (20 m by default), the target crossing, and the state the flight ends in,
#'     at `t_span[2]` or below `ground_threshold`. Up to engine 0.52.0 that last state was a
#'     row only when it was one of the others, so the last row could fall up to
#'     `target_distance_m / 50` short of where the flight ended.
#' @examples
#' # SI throughout. The .308 175 gr load (G7 0.262) at 2650 fps, launched 1.137 mrad up
#' v0 <- 2650 * 0.3048
#' angle <- 1.137 / 1000
#' params <- list(mass_kg = 175 * 0.00006479891, bc = 0.262, drag_model = "G7",
#'                bullet_diameter = 0.308 * 0.0254)
#' tr <- integrate_trajectory(initial_state = c(0, 0, 0, v0 * cos(angle), v0 * sin(angle), 0),
#'                            t_span = c(0, 0.7), params = params)
#' head(tr, 3)
#' # Fixed 1 ms RK4 steps, stopped at 500 yd (457.2 m)
#' params$target_distance_m <- 500 * 0.9144
#' tr4 <- integrate_trajectory(c(0, 0, 0, v0 * cos(angle), v0 * sin(angle), 0),
#'                             t_span = c(0, 2), params = params, method = "RK4",
#'                             max_step = 0.001)
#' tail(tr4, 1)
#' @export
integrate_trajectory <- function(initial_state,
                                 t_span = c(0, 5),
                                 params = list(),
                                 method = c("RK45", "RK4"),
                                 tolerance = 1e-6,
                                 max_step = 0.01) {
  if (identical(method, "Euler")) {
    stop(paste0(
      "integrate_trajectory() has no Euler method: the engine's integration kernel runs ",
      "\"RK45\" and \"RK4\" only (0.52.0 ran RK45 for \"Euler\"). For Euler steps, solve with ",
      "solve_trajectory() and use_rk4 = FALSE in the inputs."
    ), call. = FALSE)
  }
  method <- match.arg(method)
  .require_list_model(params, c("bc", "bc_segments", "bc_segments_data"), "drag_model")
  .warn_unknown_fields(params, "integration_params")
  if (is.list(params)) {
    .warn_unknown_fields(params[["atmosphere"]], "kernel_atmosphere")
    .warn_if_degrees("shooting_angle", params[["shooting_angle"]], pi / 2)
  }
  rust_integrate_trajectory(
    as.double(initial_state), t_span[1], t_span[2], params, method, tolerance, max_step
  )
}

#' Compute instantaneous 6-DOF equations-of-motion derivatives
#'
#' @param pos Length-3 numeric vector `c(x, y, z)` (m).
#' @param vel Length-3 numeric vector `c(vx, vy, vz)` (m/s).
#' @param inputs Ballistic inputs list, metric (see [ballistic_inputs()]).
#' @param wind_vector Optional length-3 air velocity `c(x, y, z)` in m/s (x downrange, y up,
#'   z right), as [wind_vector()] returns it. Left out, the wind `inputs` names (`wind_speed`,
#'   `wind_angle`), or no wind if it names neither.
#' @param atmosphere Optional air, as in [fast_integrate()]: left out, the air `inputs` names,
#'   or sea-level standard air if it names none.
#' @param bc_used Effective ballistic coefficient to apply, in the drag model
#'   `inputs[["bc_type"]]`. Left out, the BC of `inputs` (0.5 if it has none). Given, it
#'   needs an `inputs` that names its `bc_type`, or it is an error.
#' @param omega_vector Optional Earth rotation vector `c(x, y, z)` (rad/s).
#' @param time_s Flight time (s).
#' @param atmo_segments Optional air that changes with range, as in [fast_integrate()].
#' @return Length-6 numeric vector `c(vx, vy, vz, ax, ay, az)`: the velocity (m/s) and the
#'   acceleration (m/s^2), x downrange, y up, z right.
#' @examples
#' # SI. The .308 175 gr load (G7 0.262) at the muzzle, 2650 fps level
#' load <- ballistic_inputs(bc_value = 0.262, bc_type = "G7",
#'                          bullet_mass = 175 * 0.00006479891, muzzle_velocity = 2650 * 0.3048,
#'                          bullet_diameter = 0.308 * 0.0254)
#' d <- compute_derivatives(pos = c(0, 0, 0), vel = c(2650 * 0.3048, 0, 0), inputs = load)
#' d
#' d[4] / 0.3048  # drag deceleration, fps per second
#' # A 10 mph wind from the right accelerates the bullet to the left (negative z)
#' compute_derivatives(c(0, 0, 0), c(2650 * 0.3048, 0, 0), inputs = load,
#'                     wind_vector = wind_vector(10 * 0.44704, pi / 2))[6]
#' @export
compute_derivatives <- function(pos,
                                vel,
                                inputs = ballistic_inputs(),
                                wind_vector = NULL,
                                atmosphere = NULL,
                                bc_used = inputs[["bc_value"]] %||% 0.5,
                                omega_vector = NULL,
                                time_s = 0,
                                atmo_segments = NULL) {
  if (!missing(bc_used) && (!is.list(inputs) || is.null(inputs[["bc_type"]]))) {
    .bc_without_model("bc_used", bc_used, "bc_type")
  }
  .check_flown_lists(inputs, atmosphere = atmosphere, kernel_air = TRUE)
  rust_compute_derivatives(
    as.double(pos), as.double(vel), inputs, wind_vector, atmosphere,
    bc_used, omega_vector, time_s, atmo_segments
  )
}

#' Interpolate Mach-keyed BC segments
#'
#' @param mach Numeric vector of Mach numbers.
#' @param segments 2-column `data.frame` or matrix of `(mach, bc)`, in any order.
#' @param inputs Optional `BallisticInputs` list. Read only when `segments` has no rows: the
#'   BC is then its `bc_value`.
#' @return Numeric vector of BCs, linear in Mach between the segments' points. Below the
#'   lowest and above the highest Mach the BC at that end is returned.
#' @examples
#' # A G7 BC that changes with the Mach number
#' segments <- data.frame(mach = c(1.0, 2.0, 3.0), bc = c(0.240, 0.262, 0.270))
#' derivatives_interpolated_bc(mach = c(1.5, 2.37), segments = segments)
#' # Outside the table the end BCs are held
#' derivatives_interpolated_bc(mach = c(0.8, 3.5), segments = segments)
#' @export
derivatives_interpolated_bc <- function(mach, segments, inputs = NULL) {
  .check_flown_lists(inputs)
  rust_derivatives_interpolated_bc(as.double(mach), segments, inputs)
}

#' Sample a solved state trajectory at regular distance intervals
#'
#' @param trajectory A `data.frame` or list containing `t` (or `times`), `x`, `y`,
#'   `z`, `vx`, `vy`, `vz`.
#' @param outputs Named list of `TrajectoryOutputs`, every field optional, all in metres:
#'   * `target_distance_horiz_m`: where the sampling stops. Left out, the last `x` of
#'     `trajectory`.
#'   * `sight_height_m`: the height of the line of sight above the bore's starting point at the
#'     muzzle. Left out, 0.05.
#'   * `target_vertical_height_m`: the line of sight's height at `target_distance_horiz_m`.
#'     Left out, `sight_height_m` (a level line of sight).
#'   * `time_of_flight_s`, `max_ord_dist_horiz_m`: accepted; the sampling does not read them.
#' @param step_m Distance step size in meters.
#' @param mass_kg Projectile mass in kg (for the energy).
#' @return A `data.frame`, one row every `step_m` from the muzzle, interpolated linearly in `x`
#'   between the rows of `trajectory`: `distance_m`, `drop_m` (below the line of sight,
#'   positive below), `wind_drift_m` (`z`, positive right), `velocity_mps`, `energy_j`,
#'   `time_s` and `flags` (comma-separated: `zero_crossing`, `apex`, `mach_transition`;
#'   `zero_crossing` marks the sample nearest each crossing of the line of sight). Its
#'   attribute `line_of_sight_crossings_m` holds the exact distances (m, ascending) where the
#'   path crosses the line of sight, found on `trajectory` itself, not between the samples
#'   (engine 0.54.0): read it with `attr(smp, "line_of_sight_crossings_m")`. Through 0.53.0 a
#'   crossing was found only where the drop changed sign between two samples, so two
#'   crossings between the same two samples flagged none.
#' @examples
#' # Integrate the .308 175 gr load (SI), then sample it every 100 yd (91.44 m)
#' v0 <- 2650 * 0.3048
#' angle <- 1.137 / 1000  # its 100 yd zero with a 1.5 in sight height, radians
#' mass <- 175 * 0.00006479891
#' tr <- integrate_trajectory(c(0, 0, 0, v0 * cos(angle), v0 * sin(angle), 0), t_span = c(0, 0.7),
#'                            params = list(mass_kg = mass, bc = 0.262, drag_model = "G7",
#'                                          bullet_diameter = 0.308 * 0.0254))
#' smp <- sample_trajectory(tr, outputs = list(sight_height_m = 1.5 * 0.0254,
#'                                             target_distance_horiz_m = 500 * 0.9144),
#'                          step_m = 100 * 0.9144, mass_kg = mass)
#' data.frame(yd = smp$distance_m / 0.9144, drop_in = smp$drop_m / 0.0254, flags = smp$flags)
#' # Where the path crosses the line of sight, in yards
#' attr(smp, "line_of_sight_crossings_m") / 0.9144
#' @export
sample_trajectory <- function(trajectory, outputs = list(), step_m = 50, mass_kg = 0.01) {
  rust_sample_trajectory(trajectory, outputs, step_m, mass_kg)
}
