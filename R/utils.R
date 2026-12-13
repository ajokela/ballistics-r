#' Mark a vector to always serialize as a JSON array (even when length 1)
#'
#' In R, scalars and length-1 vectors are identical. Wrap length-1 inputs in
#' `as_json_array()` (or base `I()`) when a Rust serde schema expects a JSON
#' array (such as `ranges_m`, `observations`, or `bc_segments`). Without it, a single number is
#' sent as a plain number, which a field that must be an array does not accept. Longer vectors
#' and unnamed lists are already sent as arrays.
#'
#' @param x An R vector or list. `NULL` is returned as `NULL`.
#' @return `x` with S3 class `"ballistics_array"` prepended (the values are unchanged, so it
#'   still works as the vector you gave). It affects only how this package turns `x` into JSON.
#' @examples
#' as_json_array(500)
#' @export
as_json_array <- function(x) {
  if (is.null(x)) return(NULL)
  class(x) <- unique(c("ballistics_array", class(x)))
  x
}

#' Mark an empty list to serialize as an empty JSON object `{}`
#'
#' An empty `list()` is normally sent as an empty JSON array `[]`. Some request fields must be an
#' object even when they have nothing in them (an "expected an object" error is the sign); wrap
#' the empty list in `as_json_object()`. A list with names is already sent as an object.
#'
#' @param x An R list (default `list()`).
#' @return `x` with S3 class `"ballistics_object"` prepended. The values are unchanged.
#' @examples
#' # solve_v1() needs `wind` as an object; an empty one is still air. A plain list() would be
#' # sent as [] and refused with "expected an object".
#' req <- solve_request_v1(mass_kg = 175 * 0.00006479891, diameter_m = 0.308 * 0.0254,
#'                         drag_model = "g7", ballistic_coefficient = 0.262,
#'                         muzzle_velocity_mps = 2650 * 0.3048)
#' req$wind <- as_json_object()
#' solve_v1(req)$status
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
#' @examples
#' engine_version()
#' packageVersion("ballistics")   # the engine's version, maybe with a fourth component
#' @export
engine_version <- function() {
  rust_engine_version()
}

#' Physical and numerical constants from `ballistics-engine`
#'
#' These are the fixed numbers the engine itself uses. They are for reference; changing nothing
#' here changes the engine.
#'
#' @return A named list of 35 numbers (all single numbers). The names and meanings are:
#'   * Gravity and unit factors: `G_ACCEL_MPS2` (standard gravity, 9.80665 m/s^2), `MPS_TO_FPS`
#'     (1 / 0.3048, feet per second in one m/s; 3.28084 before engine 0.53.0), `FPS_TO_MPS`
#'     (0.3048), `GRAINS_TO_KG` (kilograms per grain), `GRAMS_PER_GRAIN`, `GRAINS_PER_GRAM`.
#'   * Powder reference temperature: `DEFAULT_POWDER_REFERENCE_TEMP_F` (70 degrees Fahrenheit) and
#'     `DEFAULT_POWDER_REFERENCE_TEMP_C` (the same, in degrees Celsius).
#'   * Air and drag: `STANDARD_AIR_DENSITY` and `AIR_DENSITY_SEA_LEVEL` (both 1.225 kg/m^3),
#'     `SPEED_OF_SOUND_MPS` (340.29 m/s, the fixed value used only for some rough legacy
#'     estimates), `ICAO_DENSITY_LB_FT3` (ICAO standard air density, lb/ft^3), `ASM_DENSITY_LB_FT3`
#'     (Army Standard Metro density, lb/ft^3), `ASM_TO_ICAO_BC` (multiply an ASM-referenced
#'     ballistic coefficient by this to get an ICAO-referenced one; the ratio of the two densities)
#'     and `CD_TO_RETARD` (the constant that turns a drag coefficient into retardation).
#'   * Numerical guards: `NUMERICAL_TOLERANCE`, `MIN_VELOCITY_THRESHOLD` (m/s),
#'     `MIN_DIVISION_THRESHOLD`, `ROOT_FINDING_TOLERANCE`, `MIN_MACH_THRESHOLD`.
#'   * Fallback ballistic coefficients (a stand-in when none is given), by bullet weight:
#'     `BC_FALLBACK_ULTRA_LIGHT` (up to 50 grains), `BC_FALLBACK_LIGHT` (50 to 100),
#'     `BC_FALLBACK_MEDIUM` (100 to 150), `BC_FALLBACK_HEAVY` (150 to 200),
#'     `BC_FALLBACK_VERY_HEAVY` (over 200); by calibre: `BC_FALLBACK_SMALL_CALIBER` (.224 in and
#'     smaller), `BC_FALLBACK_MEDIUM_CALIBER` (.243), `BC_FALLBACK_LARGE_CALIBER` (.264 to .284),
#'     `BC_FALLBACK_XLARGE_CALIBER` (.308 and larger); and `BC_FALLBACK_CONSERVATIVE` (general).
#'   * Solver limits: `MAX_TRAJECTORY_POINTS` (250000, the most points one solve may keep; a
#'     solve that would need more is an error) and `MAX_TRAJECTORY_SAMPLES` (250000, the same
#'     ceiling for one sampling request), `DEFAULT_HIT_RADIUS_M` (0.3 m, the default hit radius
#'     around the point of aim), `TARGET_NOT_REACHED_SENTINEL_M` (-1e9 m, the marker for a
#'     Monte Carlo shot that never reached the target plane) and
#'     `ZERO_RANGE_FROM_ANGLE_MAX_RANGE_M` (2000 m, the solve range used when working out a zero
#'     range from a bore angle).
#' @examples
#' k <- ballistics_constants()
#' k$G_ACCEL_MPS2           # m/s^2
#' 175 * k$GRAINS_TO_KG     # 175 grains in kg
#' 2650 * k$FPS_TO_MPS      # 2650 ft/s in m/s
#' @export
ballistics_constants <- function() {
  rust_ballistics_constants()
}

#' Convert quantities between the CLI's input units and the engine's internal units
#'
#' Uses `ballistics_engine::terminal_commands::UnitConverter`, the CLI's own converter, so
#' conversions match the CLI bit-for-bit. "Metric" here is the CLI's METRIC INPUT units, not
#' SI: bullet mass in grams and diameter and sight height in millimetres. The "internal" column
#' is what the engine works in (note that temperature is degrees Celsius, not kelvin, and
#' pressure is hPa).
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
#' `temperature_delta` is a temperature DIFFERENCE (for example a powder sensitivity step), so it
#' has no 32 degree offset: 10 degrees Fahrenheit is 5.56 degrees Celsius.
#'
#' @param value Numeric vector of values to convert, in the unit `quantity`, `direction` and
#'   `units` name: the `units` column's unit for `"to_metric"`, the internal unit for
#'   `"from_metric"` (see the table above). `NA` stays `NA`.
#' @param quantity One of `"velocity"`, `"mass"`, `"distance"`, `"diameter"`,
#'   `"sight_height"`, `"wind"`, `"temperature"`, `"temperature_delta"`,
#'   `"pressure"`, `"altitude"`.
#' @param direction Either `"to_metric"` (from the `units` column into the internal units) or
#'   `"from_metric"` (back, from the internal units into the `units` column).
#' @param units The unit system of the `units` column: `"imperial"` or `"metric"`. With
#'   `"metric"`, quantities that are already internal (velocity, distance, wind, temperature,
#'   pressure, altitude) come back unchanged, and only mass, diameter and sight height change
#'   (g or mm to kg or m).
#' @return Converted numeric vector, the same length as `value`, in the unit named by `direction`.
#' @examples
#' unit_convert(2800, "velocity")                       # fps to m/s: 853.44
#' unit_convert(175, "mass")                            # grains to kg: 0.01134
#' unit_convert(59, "temperature")                      # 59 F to 15 C
#' unit_convert(0.0113, "mass", "from_metric", "metric") # kg to g: 11.3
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
#' @return A `data.frame` with one row per command and two character columns:
#'   * `name`: the command name as typed in the CLI (for example `"solve-json"`).
#'   * `availability`: where it runs. `"CliOnly"` means only the installed command-line program.
#'     A value starting `"Browser"` means the browser terminal (ballistics.rs) also runs it;
#'     `"Browser { feature: None }"` is always on and `"Browser { feature: Some(\"wasm-...\") }"`
#'     names the browser-build feature it needs.
#' @examples
#' cmds <- cli_commands()
#' head(cmds)
#' cmds$name[startsWith(cmds$availability, "Browser")]   # also in the browser terminal
#' @export
cli_commands <- function() {
  rust_cli_commands_table()
}

# Null-coalescing operator for R 4.2+ compatibility
`%||%` <- function(x, y) if (is.null(x)) y else x

# A BC means nothing without the drag model it was published for, so a BC given without its
# model is refused rather than read as some default model. `bc_key` and `model_key` are the
# names the caller used; `bc` is the value (a number, or BC segments, whose BCs are shown).
# The Rust side raises the same message for an inputs list (`bc_value` without `bc_type`).
.bc_without_model <- function(bc_key, bc, model_key) {
  stop(sprintf(paste0(
    "%s %s was given without %s; a BC means nothing without the drag model it was ",
    "published for, so pass %s (g1, g2, g5, g6, g7, g8, gi, gs or ra4)."
  ), bc_key, .bc_text(bc), model_key, model_key), call. = FALSE)
}

# Refuse a list (a load, a request, a config) that holds a BC under one of `bc_keys` but no
# drag model under any of `model_keys`. Keys are matched exactly.
.require_list_model <- function(x, bc_keys, model_keys) {
  if (!is.list(x)) return(invisible(x))
  for (k in model_keys) if (!is.null(x[[k]])) return(invisible(x))
  for (k in bc_keys) if (!is.null(x[[k]])) .bc_without_model(k, x[[k]], model_keys[[1]])
  invisible(x)
}

# The BCs in a number, or in BC segments (a data.frame or list of rows with `bc_value` or
# `bc`, or (mach, bc) pairs), as text: one BC as itself, several as `c(...)`.
.bc_text <- function(bc) {
  one <- function(row) {
    if (is.list(row)) row[["bc_value"]] %||% row[["bc"]] %||% row[[length(row)]] else row
  }
  v <- if (is.data.frame(bc)) {
    bc[["bc_value"]] %||% bc[["bc"]] %||% bc[[ncol(bc)]]
  } else if (is.matrix(bc)) {
    bc[, ncol(bc)]
  } else if (is.list(bc)) {
    unlist(lapply(bc, function(row) if (is.list(row)) one(row) else row[length(row)]))
  } else {
    bc
  }
  v <- suppressWarnings(as.double(unlist(v)))
  txt <- vapply(v, function(x) format(x, digits = 15), character(1))
  if (length(txt) == 1L) txt else paste0("c(", paste(txt, collapse = ", "), ")")
}

# The CLI's sight height for an inputs list that leaves it out: 2 in exactly in imperial (the
# CLI's `trajectory`, `zero` and `lead`), where the engine's own 0.05 m is 1.9685 in. Metric
# keeps 0.05 m, which is the CLI's 50 mm. (`run_monte_carlo()` takes it too; its results do
# not depend on the sight height.)
.cli_sight_height <- function(inputs, units) {
  if (!identical(units, "imperial")) return(inputs)
  if (is.null(inputs)) inputs <- list()
  if (is.list(inputs) && is.null(inputs[["sight_height"]])) inputs[["sight_height"]] <- 2
  inputs
}

# hPa in one inch of mercury: the engine's exact constants::HPA_PER_INHG (0.53.0), which its
# unit conversions use. A test holds it to unit_convert(1, "pressure", "to_metric", "imperial").
.HPA_PER_INHG <- 33.86388640341

# The zero distance in metres: `target_distance` (in the caller's units: yd in imperial, m in
# metric) when given, else the inputs list's own `target_distance` (`inp_si`, already in
# metres), else the CLI's default, 100 yd in imperial and 100 m in metric. Every function that
# zeroes an inputs list (calculate_zero_angle(), solve_trajectory(auto_zero = TRUE)) reads it.
.zero_distance_m <- function(target_distance, inp_si, units) {
  imperial <- identical(units, "imperial")
  if (!is.null(target_distance)) {
    return(if (imperial) target_distance * 0.9144 else target_distance)
  }
  if (!is.null(inp_si[["target_distance"]])) return(inp_si[["target_distance"]])
  if (imperial) 100 * 0.9144 else 100
}

# Whether an inputs list flies the "ekman_spiral" shear, which reads `latitude`: every alias of
# the model starts with "ekman" (any other name is refused when the list is read).
.ekman_reads_latitude <- function(inputs) {
  model <- inputs[["wind_shear_model"]]
  isTRUE(inputs[["enable_wind_shear"]]) && is.character(model) && length(model) == 1L &&
    startsWith(tolower(trimws(model)), "ekman")
}

# Angles this package takes in RADIANS, by how large each can be: a direction up to a full
# turn, a slope, launch angle, cant or aim offset (and the SD of one) up to a quarter turn.
.RADIAN_DIRECTIONS <- c("wind_angle", "shot_azimuth")
.RADIAN_TILTS <- c("muzzle_angle", "shooting_angle", "cant_angle", "azimuth_angle")

# Warn when an angle given in radians is larger than that angle can be, which is what an
# angle written in degrees looks like: in 0.53.0 `wind_angle = 90` flew a wind from 116.6
# degrees (90 radians less 14 whole turns), 89% of a full crosswind plus a tailwind, with no
# message. The value still flies as given, since an angle of a turn or more is legal in
# radians. This runs in R, not in the Rust mapper: R code evaluated from Rust runs in a
# top-level context, where suppressWarnings(), withCallingHandlers() and tryCatch() cannot
# see the warning.
.warn_if_degrees <- function(name, value, limit) {
  if (!is.numeric(value)) return(invisible(NULL))
  big <- value[is.finite(value) & abs(value) > limit]
  if (length(big) == 0L) return(invisible(NULL))
  v <- big[[1L]]
  deg <- v * 180 / pi
  read_as <- if (limit > pi) {
    sprintf("%.1f degrees once whole turns are taken out", deg %% 360)
  } else {
    sprintf("%.1f degrees, more than a quarter turn", deg)
  }
  given <- format(v, digits = 15)
  warning(sprintf(
    "%s = %s is read in radians (%s). If you meant %s degrees, give %s * pi / 180.",
    name, given, read_as, given, given
  ), call. = FALSE)
  invisible(NULL)
}

# The radian angles of an inputs list, a wind list (`wind_conditions()`) and Monte Carlo
# params, as the solvers read them.
.check_radian_angles <- function(inputs = NULL, wind = NULL, params = NULL) {
  if (is.list(inputs)) {
    for (k in .RADIAN_DIRECTIONS) .warn_if_degrees(k, inputs[[k]], 2 * pi)
    for (k in .RADIAN_TILTS) .warn_if_degrees(k, inputs[[k]], pi / 2)
    layers <- inputs[["wind_layers"]]
    if (is.list(layers)) {
      .warn_if_degrees("wind_layers$direction", layers[["direction"]], 2 * pi)
    }
  }
  if (is.list(wind)) .warn_if_degrees("wind$direction", wind[["direction"]], 2 * pi)
  if (is.list(params)) {
    .warn_if_degrees("base_wind_direction", params[["base_wind_direction"]], 2 * pi)
    for (k in c("angle_std_dev", "azimuth_std_dev")) .warn_if_degrees(k, params[[k]], pi / 2)
  }
  invisible(NULL)
}

# The names each list is read by, exactly as the Rust mappers read them (src/rust/src/mappers.rs
# and mod_solver.rs). Any other name is ignored there, silently: in 0.53.0
# `ballistic_inputs(enable_spin_drift = TRUE)` (the name integrate_trajectory()'s params and the
# CLI's flag use) flew no spin drift, and `list(speed = 10, angle = pi / 2)` as a wind flew a
# headwind. A test holds each list to the fields the mapper reads.
.FIELDS <- list(
  inputs = c(
    "bc_value", "bc_type", "bc_reference_standard", "bullet_mass", "muzzle_velocity",
    "bullet_diameter", "bullet_length", "plastic_tip_length", "muzzle_angle", "target_distance",
    "azimuth_angle", "shot_azimuth", "shooting_angle", "cant_angle", "sight_height",
    "sight_offset_lateral_m",
    "muzzle_height", "target_height", "zero_poi_vertical_m", "zero_poi_horizontal_m",
    "ground_threshold", "altitude", "temperature", "pressure", "humidity_percent", "humidity",
    "latitude", "wind_speed", "wind_angle", "wind_layers", "twist_rate", "is_twist_right",
    "manufacturer", "bullet_model", "bullet_id", "bullet_cluster", "use_rk4",
    "use_adaptive_rk45", "enable_advanced_effects", "enable_magnus", "enable_coriolis",
    "use_powder_sensitivity", "powder_temp_sensitivity", "powder_temp", "powder_temp_curve",
    "powder_curve_temp_c", "tipoff_yaw", "tipoff_decay_distance", "cd_delta2", "bc_segments",
    "bc_segments_data", "use_bc_segments", "use_enhanced_spin_drift", "use_form_factor",
    "enable_wind_shear", "wind_shear_model", "enable_trajectory_sampling", "sample_interval",
    "drops_reference", "enable_pitch_damping", "enable_precession_nutation",
    "enable_aerodynamic_jump", "use_cluster_bc", "custom_drag_table", "cd_scale",
    "custom_drag_reference", "bc_type_str"
  ),
  wind = c("speed", "direction", "vertical_speed"),
  # `atmospheric_conditions()`, as the solves read it.
  atmosphere = c(
    "temperature", "pressure", "humidity", "humidity_percent", "altitude",
    "temperature_supplied", "pressure_supplied"
  ),
  # The integration kernels' air (fast_integrate(), compute_derivatives(), air_at(),
  # aerodynamic_jump_launch_offset(), integrate_trajectory()'s params$atmosphere).
  kernel_atmosphere = c(
    "temperature", "pressure", "humidity", "humidity_percent", "altitude",
    "temperature_supplied", "pressure_supplied", "temperature_c", "pressure_hpa", "altitude_m",
    "density_kg_m3", "speed_of_sound_mps", "density_ratio"
  ),
  mc_params = c(
    "num_simulations", "velocity_std_dev", "angle_std_dev", "bc_std_dev", "wind_speed_std_dev",
    "target_distance", "base_wind_speed", "base_wind_direction", "azimuth_std_dev"
  ),
  convergence = c("level", "target_half_width", "min_samples", "max_samples", "batch_size"),
  integration_params = c(
    "mass_kg", "bc", "drag_model", "wind_segments", "atmosphere", "omega_vector",
    "enable_spin_drift", "enable_magnus", "enable_coriolis", "target_distance_m",
    "enable_wind_shear", "wind_shear_model", "latitude_deg", "wind_layers",
    "shooter_altitude_m", "is_twist_right", "shooting_angle", "bullet_diameter",
    "bullet_length", "plastic_tip_length", "twist_rate", "custom_drag_table", "cd_scale",
    "custom_drag_reference",
    "bc_segments", "bc_segments_data", "use_bc_segments", "ground_threshold", "atmo_segments"
  )
)

# Names a reader is likely to try, from the CLI's flags and the package's other lists, and the
# field each list reads instead. A name not here is matched to the nearest field by edit
# distance.
.FIELD_HINTS <- list(
  inputs = c(
    enable_spin_drift = "use_enhanced_spin_drift", spin_drift = "use_enhanced_spin_drift",
    use_spin_drift = "use_enhanced_spin_drift",
    velocity = "muzzle_velocity", muzzle_velocity_mps = "muzzle_velocity", mv = "muzzle_velocity",
    mass = "bullet_mass", mass_kg = "bullet_mass", weight = "bullet_mass",
    diameter = "bullet_diameter", caliber = "bullet_diameter", length = "bullet_length",
    tip_length = "plastic_tip_length", plastic_tip = "plastic_tip_length",
    plastic_tip_length_m = "plastic_tip_length", tip = "plastic_tip_length",
    bc = "bc_value", ballistic_coefficient = "bc_value",
    drag_model = "bc_type", model = "bc_type",
    angle = "muzzle_angle", launch_angle = "muzzle_angle",
    zero_distance = "target_distance", zero_range = "target_distance",
    target_distance_m = "target_distance",
    wind_direction = "wind_angle", wind_dir = "wind_angle",
    bore_height = "muzzle_height", sight_offset = "sight_offset_lateral_m",
    zero_poi_up = "zero_poi_vertical_m", zero_poi_right = "zero_poi_horizontal_m",
    drag_table = "custom_drag_table", cant = "cant_angle",
    enable_precession = "enable_precession_nutation",
    twist_right = "is_twist_right", right_twist = "is_twist_right", twist = "twist_rate",
    shot_direction = "shot_azimuth", latitude_deg = "latitude",
    bc_segment = "bc_segments_data", wind_layer = "wind_layers",
    shooter_altitude_m = "altitude", elevation = "altitude",
    enable_powder_sensitivity = "use_powder_sensitivity",
    powder_sensitivity = "powder_temp_sensitivity",
    relative_humidity = "humidity_percent"
  ),
  wind = c(
    angle = "direction", wind_angle = "direction", wind_direction = "direction",
    direction_rad = "direction", wind_speed = "speed", vertical = "vertical_speed",
    wind_vertical = "vertical_speed", updraft = "vertical_speed"
  ),
  atmosphere = c(
    temperature_c = "temperature", temp = "temperature", temp_c = "temperature",
    pressure_hpa = "pressure", station_pressure = "pressure",
    altitude_m = "altitude", elevation = "altitude", relative_humidity = "humidity"
  ),
  kernel_atmosphere = c(
    temp = "temperature", temp_c = "temperature_c", station_pressure = "pressure_hpa",
    elevation = "altitude_m", relative_humidity = "humidity_percent",
    density = "density_kg_m3", rho = "density_kg_m3", speed_of_sound = "speed_of_sound_mps"
  ),
  mc_params = c(
    velocity_sd = "velocity_std_dev", mv_sd = "velocity_std_dev",
    velocity_std = "velocity_std_dev", bc_sd = "bc_std_dev", bc_std = "bc_std_dev",
    wind_sd = "wind_speed_std_dev", wind_std = "wind_speed_std_dev",
    wind_speed_sd = "wind_speed_std_dev", angle_sd = "angle_std_dev",
    angle_std = "angle_std_dev", azimuth_sd = "azimuth_std_dev",
    simulations = "num_simulations", n = "num_simulations", trials = "num_simulations",
    num_sims = "num_simulations", range = "target_distance", distance = "target_distance",
    wind_speed = "base_wind_speed", wind_direction = "base_wind_direction",
    wind_angle = "base_wind_direction"
  ),
  convergence = c(
    confidence = "level", half_width = "target_half_width", batch = "batch_size"
  ),
  integration_params = c(
    use_enhanced_spin_drift = "enable_spin_drift", spin_drift = "enable_spin_drift",
    bullet_mass = "mass_kg", mass = "mass_kg", bc_value = "bc", bc_type = "drag_model",
    latitude = "latitude_deg", target_distance = "target_distance_m",
    altitude = "shooter_altitude_m", wind_speed = "wind_segments", wind_angle = "wind_segments",
    tip_length = "plastic_tip_length", plastic_tip = "plastic_tip_length",
    plastic_tip_length_m = "plastic_tip_length", tip = "plastic_tip_length"
  )
)

# Names that are an argument of the function, not a field of the list.
.FIELD_ARGUMENTS <- list(
  inputs = c("max_range", "time_step", "auto_zero", "units", "wind_segments", "atmo_segments"),
  mc_params = c("wind_direction_std_dev", "seed", "hit_radius", "units")
)

.FIELD_LABELS <- c(
  inputs = "The inputs list", wind = "The wind list", atmosphere = "The atmosphere list",
  kernel_atmosphere = "The atmosphere list", mc_params = "The Monte Carlo params list",
  convergence = "The convergence list", integration_params = "integrate_trajectory()'s params list"
)

# The field of `kind` nearest to `name`: the same name in lower case with underscores, a hint,
# then the smallest edit distance among the fields that contain the name or are contained in
# it (`coriolis` and `enable_coriolis`, `altitude_ft` and `altitude`), else among all fields;
# the first in `.FIELDS` order on a tie.
.closest_field <- function(name, kind) {
  known <- .FIELDS[[kind]]
  key <- gsub("[-. ]", "_", tolower(name))
  if (key %in% known) return(key)
  hint <- .FIELD_HINTS[[kind]][key]
  if (!is.null(hint) && !is.na(hint)) return(unname(hint))
  related <- known[vapply(known, function(f) {
    grepl(key, f, fixed = TRUE) || grepl(f, key, fixed = TRUE)
  }, logical(1))]
  pool <- if (length(related)) related else known
  pool[[which.min(utils::adist(key, pool)[1L, ])]]
}

# Warn for each name of list `x` that the `kind` reader never reads, naming the field it most
# likely meant. A name read but always replaced (`caliber_inches`, `weight_grains`, which every
# solve derives from `bullet_diameter` and `bullet_mass`) warns too. Like the angle check, this
# runs in R so that suppressWarnings() and testthat can see it.
.warn_unknown_fields <- function(x, kind) {
  if (!is.list(x) || is.data.frame(x) || is.null(names(x))) return(invisible(NULL))
  label <- .FIELD_LABELS[[kind]]
  derived <- if (identical(kind, "inputs")) {
    c(caliber_inches = "bullet_diameter", weight_grains = "bullet_mass")
  } else {
    character()
  }
  for (name in names(x)) {
    if (!nzchar(name) || is.null(x[[name]]) || name %in% .FIELDS[[kind]]) next
    if (name %in% names(derived)) {
      warning(sprintf(paste0(
        "%s has `%s`, which every solve derives from `%s`, so the value given does nothing. ",
        "Give `%s` instead."
      ), label, name, derived[[name]], derived[[name]]), call. = FALSE)
    } else if (name %in% .FIELD_ARGUMENTS[[kind]]) {
      warning(sprintf(paste0(
        "%s has `%s`, which no function reads from the list, so it does nothing. ",
        "Give it as the function's own `%s` argument."
      ), label, name, name), call. = FALSE)
    } else {
      warning(sprintf(
        "%s has `%s`, which no function reads, so it does nothing. Did you mean `%s`?",
        label, name, .closest_field(name, kind)
      ), call. = FALSE)
    }
  }
  invisible(NULL)
}

# Every check a list gets when it is flown: names no reader reads, then angles in degrees.
# `kernel_air` says the atmosphere list goes to an integration kernel, which reads more names.
.check_flown_lists <- function(inputs = NULL, wind = NULL, atmosphere = NULL, params = NULL,
                               convergence = NULL, kernel_air = FALSE) {
  .warn_unknown_fields(inputs, "inputs")
  .warn_unknown_fields(wind, "wind")
  .warn_unknown_fields(atmosphere, if (kernel_air) "kernel_atmosphere" else "atmosphere")
  .warn_unknown_fields(params, "mc_params")
  .warn_unknown_fields(convergence, "convergence")
  .check_radian_angles(inputs, wind, params)
}

# Refuse a plastic tip the engine cannot fly, by the engine's one rule
# (`stability::plastic_tip_length_refusal`): a tip is part of the bullet's stated length, so it
# must be a finite length of at least 0 and shorter than a stated, positive `length` (`NULL`:
# none stated; an estimated length is a metal bullet's). A tip of 0 is no tip. `unit` and the
# names are the caller's, as the engine words it: "plastic_tip_length = 0.12 in with
# bullet_length = 0.1 in: <reason>".
.refuse_plastic_tip <- function(tip, length, unit, tip_name = "plastic_tip_length",
                                length_name = "bullet_length", fn = NULL) {
  if (is.null(tip)) return(invisible(NULL))
  if (!is.numeric(tip) || length(tip) != 1L) {
    stop(sprintf("%s%s must be one number, in %s.", if (is.null(fn)) "" else paste0(fn, ": "),
                 tip_name, unit), call. = FALSE)
  }
  stated <- !is.null(length) && length(length) == 1L && is.numeric(length) && !is.na(length)
  reason <- rust_plastic_tip_length_refusal(as.double(tip), if (stated) as.double(length) else 0)
  if (is.null(reason)) return(invisible(NULL))
  num <- function(v) format(v, digits = 15)
  stop(sprintf(
    "%s%s = %s %s %s: %s",
    if (is.null(fn)) "" else paste0(fn, ": "), tip_name, num(tip), unit,
    if (stated) sprintf("with %s = %s %s", length_name, num(length), unit)
    else sprintf("without %s", length_name),
    reason
  ), call. = FALSE)
}

# Internal helpers for imperial <-> SI unit conversion on high-level R wrappers
.to_si_inputs <- function(inputs, units) {
  # A tip is refused in the unit it was given in, before anything is converted.
  if (!is.null(inputs[["plastic_tip_length"]])) {
    .refuse_plastic_tip(inputs[["plastic_tip_length"]], inputs[["bullet_length"]],
                        if (identical(units, "imperial")) "in" else "m")
  }
  if (identical(units, "metric") || is.null(inputs)) return(inputs)
  out <- inputs
  if (!is.null(out[["muzzle_velocity"]])) out[["muzzle_velocity"]] <- out[["muzzle_velocity"]] * 0.3048
  if (!is.null(out[["bullet_mass"]])) out[["bullet_mass"]] <- out[["bullet_mass"]] * 0.00006479891
  if (!is.null(out[["bullet_diameter"]])) out[["bullet_diameter"]] <- out[["bullet_diameter"]] * 0.0254
  if (!is.null(out[["bullet_length"]])) out[["bullet_length"]] <- out[["bullet_length"]] * 0.0254
  if (!is.null(out[["plastic_tip_length"]])) {
    out[["plastic_tip_length"]] <- out[["plastic_tip_length"]] * 0.0254
  }
  if (!is.null(out[["sight_height"]])) out[["sight_height"]] <- out[["sight_height"]] * 0.0254
  if (!is.null(out[["muzzle_height"]])) out[["muzzle_height"]] <- out[["muzzle_height"]] * 0.0254
  if (!is.null(out[["target_height"]])) out[["target_height"]] <- out[["target_height"]] * 0.0254
  if (!is.null(out[["target_distance"]])) out[["target_distance"]] <- out[["target_distance"]] * 0.9144
  if (!is.null(out[["sample_interval"]])) out[["sample_interval"]] <- out[["sample_interval"]] * 0.9144
  if (!is.null(out[["altitude"]])) out[["altitude"]] <- out[["altitude"]] * 0.3048
  if (!is.null(out[["temperature"]])) out[["temperature"]] <- (out[["temperature"]] - 32.0) * 5.0 / 9.0
  if (!is.null(out[["pressure"]])) out[["pressure"]] <- out[["pressure"]] * .HPA_PER_INHG
  if (!is.null(out[["wind_speed"]])) out[["wind_speed"]] <- out[["wind_speed"]] * 0.44704
  # The custom_layers model's layers: heights in feet and speeds in mph, as the CLI's
  # `--wind-layer` in imperial. The direction is radians in both unit systems, as `wind_angle`.
  if (is.list(out[["wind_layers"]])) {
    layers <- out[["wind_layers"]]
    if (!is.null(layers[["height"]])) layers[["height"]] <- layers[["height"]] * 0.3048
    if (!is.null(layers[["speed"]])) layers[["speed"]] <- layers[["speed"]] * 0.44704
    out[["wind_layers"]] <- layers
  }
  # The powder model in imperial: reference temperature in °F, sensitivity in fps per °F, and
  # a curve of (°F, fps) pairs, as the CLI takes them. Fields whose name states a unit
  # (`*_m`, `*_c`, `*_mps`) are already in that unit and are left alone.
  if (!is.null(out[["powder_temp"]])) out[["powder_temp"]] <- (out[["powder_temp"]] - 32.0) * 5.0 / 9.0
  if (!is.null(out[["powder_temp_sensitivity"]])) {
    out[["powder_temp_sensitivity"]] <- out[["powder_temp_sensitivity"]] * 0.3048 * 9.0 / 5.0
  }
  if (!is.null(out[["powder_temp_curve"]])) {
    out[["powder_temp_curve"]] <- lapply(.as_pairs(out[["powder_temp_curve"]]), function(p) {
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
  if (!is.null(out[["speed"]])) out[["speed"]] <- out[["speed"]] * 0.44704
  if (!is.null(out[["vertical_speed"]])) out[["vertical_speed"]] <- out[["vertical_speed"]] * 0.44704
  out
}

.to_si_atmosphere <- function(atmosphere, units) {
  if (identical(units, "metric") || is.null(atmosphere)) return(atmosphere)
  out <- atmosphere
  if (!is.null(out[["temperature"]])) out[["temperature"]] <- (out[["temperature"]] - 32.0) * 5.0 / 9.0
  if (!is.null(out[["pressure"]])) out[["pressure"]] <- out[["pressure"]] * .HPA_PER_INHG
  if (!is.null(out[["altitude"]])) out[["altitude"]] <- out[["altitude"]] * 0.3048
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
    df[["flags"]] <- I(lapply(samples, function(s) as.character(unlist(s[["flags"]]))))
  }
  df
}

# Drop below the line of sight for every point, `line_of_sight_height_m - y` (positive below),
# the engine's own definition (the CLI's Drop column, solve_v1's drop_m). Called while
# `res$points` is still in meters.
.add_los_drop <- function(res) {
  if (is.data.frame(res[["points"]]) && !is.null(res[["line_of_sight_height_m"]])) {
    res[["points"]][["drop"]] <- res[["line_of_sight_height_m"]] - res[["points"]][["y"]]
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
  res[["max_range"]] <- res[["max_range"]] * m_to_yd
  # Heights in inches, as `points$y`.
  res[["max_height"]] <- res[["max_height"]] * m_to_in
  res[["impact_velocity"]] <- res[["impact_velocity"]] * mps_to_fps
  res[["impact_energy"]] <- res[["impact_energy"]] * j_to_ftlb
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
  res <- renamed(res, "line_of_sight_crossings_m", "line_of_sight_crossings_yd", m_to_yd)
  if (is.data.frame(res[["points"]])) {
    res[["points"]][["x"]] <- res[["points"]][["x"]] * m_to_yd
    res[["points"]][["y"]] <- res[["points"]][["y"]] * m_to_in
    res[["points"]][["z"]] <- res[["points"]][["z"]] * m_to_in
    if (!is.null(res[["points"]][["drop"]])) res[["points"]][["drop"]] <- res[["points"]][["drop"]] * m_to_in
    res[["points"]][["velocity_magnitude"]] <- res[["points"]][["velocity_magnitude"]] * mps_to_fps
    res[["points"]][["kinetic_energy"]] <- res[["points"]][["kinetic_energy"]] * j_to_ftlb
  }
  if (is.data.frame(res[["sampled_points"]])) {
    res[["sampled_points"]][["distance_m"]] <- res[["sampled_points"]][["distance_m"]] * m_to_yd
    res[["sampled_points"]][["drop_m"]] <- res[["sampled_points"]][["drop_m"]] * m_to_in
    res[["sampled_points"]][["wind_drift_m"]] <- res[["sampled_points"]][["wind_drift_m"]] * m_to_in
    res[["sampled_points"]][["velocity_mps"]] <- res[["sampled_points"]][["velocity_mps"]] * mps_to_fps
    res[["sampled_points"]][["energy_j"]] <- res[["sampled_points"]][["energy_j"]] * j_to_ftlb
    names(res[["sampled_points"]])[names(res[["sampled_points"]]) == "distance_m"] <- "distance_yd"
    names(res[["sampled_points"]])[names(res[["sampled_points"]]) == "drop_m"] <- "drop_in"
    names(res[["sampled_points"]])[names(res[["sampled_points"]]) == "wind_drift_m"] <- "wind_drift_in"
    names(res[["sampled_points"]])[names(res[["sampled_points"]]) == "velocity_mps"] <- "velocity_fps"
    names(res[["sampled_points"]])[names(res[["sampled_points"]]) == "energy_j"] <- "energy_ftlb"
  }
  attr(res, "units") <- "imperial"
  res
}

# A handle method that only changes the handle returns NULL. It returns it invisibly, so a call
# at the console prints nothing, as `x <- value` does. The `.Call` wrappers in
# extendr-wrappers.R are generated, so the methods are wrapped here, after that file has run
# (a package's R files run in name order). Every handle method that returns nothing is listed.
local({
  quiet <- list(
    BallisticsSolver = c("set_max_range", "set_time_step", "set_wind_segments",
                         "set_atmo_segments"),
    WelfordHandle = "push",
    ConfidenceSeqHandle = c("update", "update_batch"),
    TerminalCanvasHandle = "set"
  )
  for (cls in names(quiet)) {
    handle <- get(cls)
    for (m in quiet[[cls]]) {
      f <- handle[[m]]
      body(f) <- call("invisible", body(f))
      handle[[m]] <- f
    }
  }
})
