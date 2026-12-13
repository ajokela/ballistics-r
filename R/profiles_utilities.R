#' Validate a saved ballistic profile (`ProfileData`)
#'
#' Checks a profile the way the command line does when it loads one: the `units` text, the
#' humidity, whether the air can exist (for example, 100 percent humidity at 100 degrees C
#' cannot), the scope tracking factors, and the optic fields. It does not run a trajectory.
#' A profile that is not valid is still returned; read `warnings` to see why.
#'
#' @param profile A profile as a named list (or a JSON string). Required fields are `name`,
#'   `velocity`, `bc`, `mass`, `diameter` and `drag_model`; a missing one is an error
#'   ("missing field"). Units follow the profile's own `units` field:
#'
#'   * `name` (text, required): profile name.
#'   * `velocity` (required): muzzle velocity. fps (imperial) or m/s (metric).
#'   * `bc` (required): ballistic coefficient, in lb/in^2 and the same in both systems.
#'   * `mass` (required): bullet mass. Grains (imperial) or grams (metric).
#'   * `diameter` (required): bullet diameter. Inches (imperial) or millimetres (metric).
#'   * `drag_model` (text, required): `"G1"`, `"G7"` and so on. `"CUSTOM"` means `drag_curve`
#'     below holds the drag data.
#'   * `twist_rate` (optional): barrel twist as the length for one full turn. Inches per turn
#'     (imperial, 10 for a 1:10 barrel) or millimetres per turn (metric, 254 for 1:10).
#'   * `twist_right` (optional, logical): `TRUE` for a right-hand twist.
#'   * `bullet_length` (optional): the whole bullet, plastic tip included. Inches (imperial)
#'     or millimetres (metric). A stored 0 is no length; a negative or non-finite one is
#'     reported as a warning (engine 0.54.0).
#'   * `plastic_tip_length` (optional): the plastic tip's length, part of `bullet_length`, in
#'     the same unit (engine 0.54.0): a run flies the Courtney & Miller correction to the
#'     stability with it. It needs a `bullet_length` and must be at least 0 and shorter than
#'     it; otherwise [validate_profile()] reports a warning. Absent (every profile saved before
#'     0.54.0), no tip.
#'   * `sight_height` (optional): height of the scope axis above the bore. Inches (imperial) or
#'     millimetres (metric).
#'   * `zero_distance` (optional) and `auto_zero` (optional): the range the rifle is zeroed at.
#'     Yards (imperial) or metres (metric).
#'   * `units` (text, default `"imperial"`): `"imperial"` or `"metric"`. Anything else is
#'     reported as a warning by [validate_profile()].
#'   * `temperature`: air temperature. Degrees F (imperial) or C (metric). Left out, the
#'     standard 59 F in an imperial profile and 15 C in a metric one. (0.52.0 read an omitted
#'     temperature as 59 in either, so 59 C in a metric profile.)
#'   * `pressure`: air pressure. Inches of mercury (imperial) or hPa (metric). Left out, the
#'     standard 29.92 inHg in an imperial profile and 1013.25 hPa in a metric one. (0.52.0 read
#'     an omitted pressure as 29.92 in either, so 29.92 hPa in a metric profile, air that cannot
#'     exist, which [validate_profile()] refused and [export_a7p()] could not write.) At a
#'     real `altitude`, an omitted temperature or pressure flies the standard value there.
#'   * `temperature_supplied`, `pressure_supplied` (optional, logical): `TRUE` when the stored
#'     temperature or pressure was a real reading, not the default. If absent, a default-looking
#'     value at a real altitude is treated as the standard atmosphere for that altitude.
#'   * `humidity`: relative humidity as a PERCENT from 0 to 100 (50 means 50 percent) in BOTH
#'     unit systems. The default is 50. A reading a little outside 0 to 100 (a sensor error) is
#'     kept and flown as 0 or 100. A value well outside is refused.
#'   * `altitude` (default 0): feet (imperial) or metres (metric).
#'   * `density_altitude` (optional): the density altitude, same units as `altitude`. When set
#'     it replaces `altitude` and `pressure`.
#'   * `pressure_reference` (optional): `"absolute"` (the default) or `"qnh"` (a pressure
#'     corrected to sea level, as weather reports give it).
#'   * `bc_reference` (optional): `"icao"` (the default) or `"army-standard-metro"`, the
#'     standard atmosphere the BC is quoted in.
#'   * `wind_speed` (optional): mph (imperial) or m/s (metric).
#'   * `wind_direction` (optional): degrees, the direction the wind blows FROM, as the command
#'     line's `--wind-direction`: 0 is a headwind, 90 from the right, 180 a tailwind, 270 from
#'     the left.
#'   * `shooting_angle` (optional): degrees, positive uphill, negative downhill.
#'   * `elevation_click`, `windage_click` (optional, text): turret click size such as `"0.1mil"`
#'     or `"0.25moa"`. It is the same in both unit systems.
#'   * `bc_segments` (optional): a list of velocity-banded BCs, each `list(bc =, velocity_mps =)`.
#'     `velocity_mps` is ALWAYS metres per second, whatever `units` says.
#'   * `drag_curve` (optional): a custom drag curve, a list of `list(mach =, cd =)` points. Both
#'     are plain numbers with no unit.
#'   * `use_bc_segments` (optional, logical), `bullet_name`, `created` (optional text).
#'   * `zero_poi_up_m`, `zero_poi_right_m` (optional): a deliberate offset of the point of
#'     impact at the zero range, in METRES whatever `units` says. Positive is up and right.
#'   * `sight_offset_lateral_m` (optional): sideways offset of the scope from the bore, in
#'     METRES whatever `units` says. Positive means the sight is to the right of the bore.
#'   * `elevation_cf`, `windage_cf` (optional): scope tracking correction factors, no unit, each
#'     between 0.5 and 1.5 (0.95 means the scope moves 5 percent less than dialed).
#'   * Optic fields (optional, see [profile_optic()]): `clicks_per_revolution`, `zero_stop`,
#'     `elevation_travel_up_mil`, `elevation_travel_down_mil`, `windage_travel_left_mil`,
#'     `windage_travel_right_mil`, `turret_elevation_dialed_mil`, `turret_windage_dialed_mil`,
#'     `hold_bound_up_mil`, `hold_bound_down_mil`, `hold_bound_left_mil`, `hold_bound_right_mil`.
#'     All angles are in milliradians (mil), whatever `units` says.
#'   * Also accepted: `zero_sets`, `dsf_points`, `reticle`.
#'
#' @return A named list:
#'   * `valid`: `TRUE` when there are no warnings.
#'   * `warnings`: character vector, one message per problem (empty when valid).
#'   * `air_refusal`: `NULL` when the air is fine. Otherwise a list with `path` (where the bad
#'     value is, for example `"$.humidity"`), `message` and `reason` (a short code such as
#'     `"HumidityPercentOutOfRange"` or `"AtOrBelowAbsoluteZero"`).
#'   * `flown_humidity`: the humidity in percent a flight of this profile would use, or `NULL`
#'     if the humidity is refused.
#'   * `flown_humidity_note`: only set when the stored humidity is slightly outside 0 to 100
#'     and gets clamped: it holds the value used (0 or 100). Otherwise `NULL`.
#' @examples
#' validate_profile(list(name = "my 308", velocity = 2650, bc = 0.5, mass = 175,
#'                       diameter = 0.308, drag_model = "G7"))$valid
#' @export
validate_profile <- function(profile) {
  rust_profile_validate(profile)
}

#' Extract a validated `OpticProfile` from a `ProfileData` list
#'
#' Gathers the turret and reticle fields of a profile into one list. Pairs must come together:
#' if you give `elevation_travel_up_mil` you must also give `elevation_travel_down_mil`, and
#' the same for the windage travel, the two dialed turret offsets, and the four hold bounds
#' (all four or none). Without an `elevation_click` none of the other optic fields may be set.
#' Otherwise an error names the missing field.
#'
#' @param profile A profile as a named list (see [validate_profile()] for every field and its
#'   unit). The optic fields are:
#'   * `elevation_click`, `windage_click` (text such as `"0.1mil"` or `"0.25moa"`): the angle
#'     one click moves the point of impact. If only one is given, the other copies it.
#'   * `clicks_per_revolution` (whole number, optional): clicks in one full turn of the turret.
#'   * `zero_stop` (logical, optional): `TRUE` if the elevation turret stops at its zero.
#'   * `elevation_travel_up_mil`, `elevation_travel_down_mil` (mil): turret travel left from
#'     the current zero, up and down.
#'   * `windage_travel_left_mil`, `windage_travel_right_mil` (mil): travel left and right.
#'   * `turret_elevation_dialed_mil`, `turret_windage_dialed_mil` (mil, signed): where the
#'     turret is dialed now. Positive is up for elevation and right for windage.
#'   * `hold_bound_up_mil`, `hold_bound_down_mil`, `hold_bound_left_mil`,
#'     `hold_bound_right_mil` (mil): how far the reticle can be used for a hold from the
#'     centre, as true angle.
#'   All of these are in milliradians (mil) and are not changed by the profile's `units`.
#' @return `NULL` if no optic fields are set. Otherwise a named list with:
#'   * `elevation_click`, `windage_click`: click sizes as text (`"0.1mil"`).
#'   * `clicks_per_revolution`: whole number or `NULL`.
#'   * `zero_stop`: logical (`FALSE` when not given).
#'   * `elevation_travel`, `windage_travel`: `NULL` or a list with `down_mil` and `up_mil`
#'     (mil, never negative). For windage, `down_mil` is the LEFT travel and `up_mil` the
#'     RIGHT travel.
#'   * `turret_state`: `NULL` or a list with `elevation_mil` and `windage_mil` (mil, signed).
#'   * `reticle_hold_bounds`: `NULL` or a list with `up_mil`, `down_mil`, `left_mil` and
#'     `right_mil` (mil).
#' @examples
#' prof <- list(name = "308 175 SMK", units = "imperial", velocity = 2650, bc = 0.262,
#'              drag_model = "G7", mass = 175, diameter = 0.308,
#'              elevation_click = "0.1mil", clicks_per_revolution = 100, zero_stop = TRUE,
#'              elevation_travel_up_mil = 25, elevation_travel_down_mil = 1,
#'              windage_travel_left_mil = 8, windage_travel_right_mil = 8)
#' optic <- profile_optic(prof)
#' optic$windage_click  # copied from elevation_click
#' str(optic$elevation_travel)
#' validate_optic(optic)
#' @export
profile_optic <- function(profile) {
  rust_profile_optic(profile)
}

#' Import an ArcherBC2 `.a7p` binary ballistic profile
#'
#' An `.a7p` file is a ballistic profile exported by the ArcherBC2 app and by some rifle
#' scopes. The file's checksum is checked first. A file with the wrong checksum, one that is
#' too short, or one with air that cannot exist is refused with an error.
#'
#' @param bytes An R `raw` vector holding the bytes of the `.a7p` file (or give `file`).
#' @param file Optional path to a `.a7p` file. If given, `bytes` is ignored and the file is
#'   read from disk.
#' @param name_override Optional text. Replaces the profile name stored in the file.
#' @param zero_click Optional text such as `"0.1mil"` or `"0.25moa"`: the click size of the
#'   device that made the file. The file stores the zero as device clicks, and this lets them be
#'   turned into a distance offset.
#' @return A named list:
#'   * `profile`: the profile as a named list in METRIC units (`units = "metric"`: `velocity`
#'     in m/s, `mass` in grams, `diameter`, `bullet_length` and `sight_height` in millimetres,
#'     `twist_rate` in millimetres per turn, `zero_distance` in metres, `temperature` in
#'     degrees C, `pressure` in hPa, `humidity` in percent). It can have `bc_segments` (with
#'     `velocity_mps` in m/s) or a `drag_curve`. See [validate_profile()] for every field.
#'   * `envelope`: how the file was wrapped, as text (for example `"Verified"`).
#'   * `unknown_field_count`: whole number, how many fields in the file the importer did not
#'     recognise.
#'   * `report`: a list with `mapped` (a `data.frame` with one row per value carried over:
#'     `source` (file field), `raw_value` and `converted_value` (both as text) and
#'     `destination` (profile field)), `unmapped` (a `data.frame` of `source` and
#'     `explanation`, for what could not be carried over, such as powder temperature
#'     sensitivity) and `warnings` (character vector).
#' @examples
#' # An .a7p to read, made with export_a7p() from a .308 175 gr profile
#' prof <- list(name = "308 175 SMK", units = "imperial", velocity = 2650, bc = 0.262,
#'              drag_model = "G7", mass = 175, diameter = 0.308, bullet_length = 1.24,
#'              twist_rate = 10, sight_height = 1.5, zero_distance = 100)
#' bytes <- export_a7p(prof)$bytes
#' im <- import_a7p(bytes)
#' im$envelope
#' str(im$profile[c("units", "velocity", "mass", "diameter", "zero_distance")])  # metric
#' im$report$mapped[c("source", "converted_value", "destination")]
#' # From a file
#' f <- tempfile(fileext = ".a7p")
#' writeBin(bytes, f)
#' import_a7p(file = f, name_override = "Range rifle")$profile$name
#' unlink(f)
#' @export
import_a7p <- function(bytes = NULL, file = NULL, name_override = NULL, zero_click = NULL) {
  if (!is.null(file)) {
    bytes <- readBin(file, what = "raw", n = file.info(file)[["size"]])
  }
  rust_import_a7p(bytes, name_override, zero_click)
}

#' Export a `ProfileData` list to an ArcherBC2 `.a7p` binary file
#'
#' The format needs a `bullet_length`, so an error is raised if the profile has none. The format
#' also stores velocity in steps of 0.1 m/s, so values are rounded and a warning says so.
#'
#' @param profile A profile as a named list (see [validate_profile()] for every field and its
#'   unit; imperial and metric profiles are both accepted). The air must be possible, as
#'   [validate_profile()] checks.
#' @param file Optional output path. If given, the bytes are also written to this file.
#' @return A named list:
#'   * `bytes`: an R `raw` vector, the file contents.
#'   * `dropped_fields`: character vector of profile fields that could not be stored in the
#'     file (for example `"temperature_supplied"`).
#'   * `not_carried`: a list with one entry for each profile field the file cannot hold (34
#'     fields, such as `altitude`, `wind_speed`, `elevation_click` and, from engine 0.54.0,
#'     `plastic_tip_length`), whether or not this profile sets it. Each entry is a list of
#'     `field` (the profile field), `populated` (`TRUE` if this profile sets it), `value` (its
#'     value, or `NULL`) and `reason` (why the file cannot hold it).
#'   * `warnings`: character vector, such as velocity rounding.
#' @examples
#' prof <- list(name = "308 175 SMK", units = "imperial", velocity = 2650, bc = 0.262,
#'              drag_model = "G7", mass = 175, diameter = 0.308, bullet_length = 1.24,
#'              twist_rate = 10, sight_height = 1.5, zero_distance = 100)
#' f <- file.path(tempdir(), "308-175.a7p")
#' out <- export_a7p(prof, file = f)
#' file.size(f)  # the same bytes as out$bytes
#' out$dropped_fields
#' out$warnings[1]  # 2650 fps does not fit the file's 0.1 m/s grid
#' import_a7p(file = f)$profile$velocity  # read back, m/s
#' unlink(f)
#' @export
export_a7p <- function(profile, file = NULL) {
  res <- rust_export_a7p(profile)
  if (!is.null(file)) {
    writeBin(res[["bytes"]], file)
  }
  res
}

#' Sanitize a profile name for safe filesystem storage
#'
#' Replaces characters that are not safe in a file name (such as `/`, `:` and `?`) with an
#' underscore. For example `"My Rifle/308: test?"` becomes `"My Rifle_308_ test_"`.
#'
#' @param raw Character scalar: the name you typed.
#' @return A character string: the name that is safe to use as a file name.
#' @examples
#' sanitize_profile_name("My Rifle/308: test?")
#' @export
sanitize_profile_name <- function(raw) {
  rust_sanitize_profile_name(raw)
}

#' List `ProfileData` fields carried by the `.a7p` export format
#'
#' These are the profile fields [export_a7p()] writes into the file. Other profile fields are
#' not stored in an `.a7p` file.
#'
#' @return Character vector of profile field names (19 names such as `"velocity"`, `"bc"`,
#'   `"mass"`, `"diameter"`, `"twist_rate"`, `"bc_segments"` and `"drag_curve"`).
#' @examples
#' a7p_carried_fields()
#' # The fields of a profile that an .a7p file would not keep
#' prof <- list(name = "308 175 SMK", units = "imperial", velocity = 2650, bc = 0.262,
#'              drag_model = "G7", mass = 175, diameter = 0.308, bullet_length = 1.24,
#'              elevation_click = "0.1mil", wind_speed = 5, altitude = 4000)
#' setdiff(names(prof), a7p_carried_fields())
#' @export
a7p_carried_fields <- function() {
  rust_a7p_carried_fields()
}

#' Compute moving-target lead components from an explicit time of flight
#'
#' The lead is how far ahead of a moving target to hold. It is the sideways distance the target
#' moves while the bullet is in the air. This function does no trajectory solve: you give it the
#' time of flight. Wind drift is not part of the lead.
#'
#' @param speed_mps Target speed, in metres per second (0 or more).
#' @param angle_deg Direction the target is TRAVELLING, in degrees, relative to your line of
#'   sight: 0 is directly away, 90 is crossing left to right (the default), 180 is directly
#'   toward you and 270 is crossing right to left.
#' @param tof_s Bullet time of flight, in seconds.
#' @param range_m Target range, in metres. Under 1 m the angular leads are 0.
#' @return A named list. Positive means hold in the target's direction of travel (to the right
#'   for a 90 degree target, to the left for 270):
#'   * `lead_m`: lead in metres (the target's sideways speed times `tof_s`).
#'   * `lead_mil`: the same as an angle in milliradians (`lead_m / range_m * 1000`).
#'   * `lead_moa`: the same in minutes of angle (`lead_m / range_m * 3438`).
#' @examples
#' lead_from_tof(speed_mps = 5, angle_deg = 90, tof_s = 1.2, range_m = 500)
#' @export
lead_from_tof <- function(speed_mps, angle_deg = 90, tof_s, range_m) {
  rust_lead_from_tof(speed_mps, angle_deg, tof_s, range_m)
}

#' Compute moving-target uncertainty ring radius
#'
#' The ring is the circle a target could reach during the time of flight if it moved in any
#' direction at the given speed. It shows how far off a hold can be if you do not know which way
#' the target will go.
#'
#' @param target_speed_mps Target speed, in metres per second.
#' @param time_s Time of flight, in seconds.
#' @param downrange_m Distance to the target, in metres.
#' @return A named list: `radius_m` (the target speed times `time_s`, in metres) and
#'   `radius_mil` (that radius as an angle at `downrange_m`, in milliradians; `NULL` when
#'   `downrange_m` is 0).
#' @examples
#' # A target that may walk 1.5 m/s in any direction, 500 yd (457.2 m) away,
#' # with a 0.677 s time of flight
#' mover_ring(target_speed_mps = 1.5, time_s = 0.677, downrange_m = 500 * 0.9144)
#' @export
mover_ring <- function(target_speed_mps, time_s, downrange_m) {
  rust_mover_ring(target_speed_mps, time_s, downrange_m)
}

#' Solve wind-aware moving-target intercept lead
#'
#' Runs a trajectory to get the time of flight, then works out the lead. If the target moves
#' toward or away from you, the range changes while the bullet flies, so the range is adjusted
#' and the solve repeated until the change is under 0.1 m. It gives the lead the CLI's `lead`
#' prints at one range, in every unit it offers: MIL, MOA, SMOA, IPHY and, given a click
#' graduation, turret clicks. [lead_table()] gives the CLI's table over a series of ranges.
#'
#' @param inputs A `BallisticInputs` list from [ballistic_inputs()]. Its numbers must be in the
#'   unit system named by `units` (for `"imperial"`: fps, grains, inches, yards, degrees F, inHg,
#'   feet and mph, as [ballistic_inputs()] describes).
#' @param speed Target speed (required): m/s when `units = "metric"`, mph when `"imperial"`.
#' @param angle_deg Direction the target is TRAVELLING relative to your line of sight, in
#'   degrees: 0 is directly away, 90 is crossing left to right (the default), 180 is directly
#'   toward you and 270 is crossing right to left.
#' @param range Distance to the target: metres when `units = "metric"`, yards when
#'   `"imperial"` (default 500).
#' @param wind Optional `WindConditions` list. Its `speed` and `vertical_speed` are in m/s
#'   (metric) or mph (imperial). See [wind_conditions()] for the other fields. Left out, the
#'   wind `inputs` names (`wind_speed`, `wind_angle`), or no wind if it names neither. Given, it
#'   is flown instead of the list's.
#' @param atmosphere Optional `AtmosphericConditions` list. `temperature` is in degrees C
#'   (metric) or F (imperial), `pressure` in hPa (metric) or inHg (imperial), `altitude` in
#'   metres (metric) or feet (imperial) and `humidity` is a percent from 0 to 100 in both.
#'   Left out, the air `inputs` names (`altitude`, `temperature`, `pressure`,
#'   `humidity_percent`), or standard sea-level air if it names none. Given, it is flown
#'   instead of the list's.
#' @param units Unit system of the inputs above: `"metric"` (the default) or `"imperial"`.
#'   The returned `_m` and `time_of_flight_s` values are the same in both.
#' @param windage_cf The scope's windage tracking correction factor from a tall-target test
#'   (see [tall_target()]): measured travel over dialed travel, dimensionless, strictly between
#'   0.5 and 1.5 (default 1, a scope that tracks true), as the CLI's `--windage-cf`. The lead
#'   is a dialed (or held) quantity, so every angular lead and the clicks are divided by it; the
#'   linear lead (`lead_m`, `lead_in`) is not.
#' @param windage_click_value Optional turret click graduation, as text with its unit:
#'   `"0.1mil"`, `"0.25moa"`, `"0.125smoa"` or `"0.25iphy"`, as the CLI's
#'   `--windage-click-value`. Given, the result carries `lead_clicks`. A malformed one is an
#'   error.
#' @param target_length Optional length of the target along its direction of travel, for a
#'   hold in body lengths: inches when `units = "imperial"`, millimetres when `"metric"`, from
#'   0.001 to 10000, as the CLI's `--target-length`. Given, the result carries `bodies`.
#' @return A named list. Positive lead means hold in the target's direction of travel. It is
#'   an error if the target would reach you before the shot, or the iteration does not settle.
#'   * `time_of_flight_s`: bullet time of flight to the intercept range, in seconds.
#'   * `lead_m`: lead in metres.
#'   * `lead_mil`: lead in milliradians, divided by `windage_cf`.
#'   * `lead_moa`: lead in minutes of angle (`lead_m / corrected_range_m * 3438`), divided by
#'     `windage_cf`.
#'   * `corrected_range_m`: the range at the point of intercept, in metres. It equals `range`
#'     (in metres) when the target moves straight across.
#'   * `iterations`: whole number of repeats used (0 when the target has no motion toward or
#'     away from you).
#'   * With `units = "imperial"`: `lead_in` (lead in inches) and `corrected_range_yd` (yards).
#'   * `lead_smoa`: lead in shooter's MOA (1 inch at 100 yards), `lead_mil * 3.6`, divided by
#'     `windage_cf`.
#'   * `lead_iphy`: lead in inches per hundred yards, the same number as `lead_smoa`.
#'   * `lead_clicks` (only with `windage_click_value`): the lead in whole turret clicks (an
#'     integer), from the linear lead over `range`, divided by `windage_cf`, as the CLI's
#'     `--adjustment-unit clicks`.
#'   * `bodies` (only with `target_length`): the lead in target lengths (dimensionless).
#'
#'   These are the numbers the CLI's `lead --start R --end R` prints for the range `R` (it
#'   prints the dial value to 3 decimals, the linear lead and bodies to 2).
#' @seealso [lead_table()] for the CLI's table over a series of ranges, [lead_from_tof()]
#'   for a lead from a known time of flight.
#' @examples
#' # .308 175 gr, G7 0.262, 2650 fps, 1.5 in sight height, zeroed at 100 yd
#' load <- ballistic_inputs(bc_value = 0.262, bc_type = "G7", bullet_mass = 175,
#'                          muzzle_velocity = 2650, bullet_diameter = 0.308, sight_height = 1.5,
#'                          target_distance = 100)
#' # A target crossing left to right at 5 mph, 400 yd away
#' r <- calculate_lead(load, speed = 5, angle_deg = 90, range = 400, units = "imperial")
#' r$lead_mil
#' r$lead_moa
#' r$lead_in
#' r$time_of_flight_s
#' # Walking away at 45 degrees: the range grows while the bullet flies
#' r45 <- calculate_lead(load, speed = 5, angle_deg = 45, range = 400, units = "imperial")
#' r45[c("lead_mil", "corrected_range_yd", "iterations")]
#' # In SMOA, in 1/4 MOA clicks on a scope that tracks 3 % short, and in lengths of a
#' # 30 in target
#' rc <- calculate_lead(load, speed = 5, range = 400, units = "imperial", windage_cf = 0.97,
#'                      windage_click_value = "0.25moa", target_length = 30)
#' rc[c("lead_smoa", "lead_clicks", "bodies")]
#' @export
calculate_lead <- function(inputs = ballistic_inputs(),
                           speed,
                           angle_deg = 90,
                           range = 500,
                           wind = NULL,
                           atmosphere = NULL,
                           units = c("metric", "imperial"),
                           windage_cf = 1,
                           windage_click_value = NULL,
                           target_length = NULL) {
  units <- match.arg(units)
  .check_flown_lists(inputs, wind, atmosphere)
  inp_si <- .to_si_inputs(.cli_sight_height(inputs, units), units)
  w_si <- .to_si_wind(wind, units)
  a_si <- .to_si_atmosphere(atmosphere, units)
  spd_mps <- if (units == "imperial") speed * 0.44704 else speed
  res <- rust_calculate_lead(inp_si, w_si, a_si, spd_mps, angle_deg, range, units,
                             windage_cf, windage_click_value, target_length)
  if (units == "imperial") {
    first <- c("time_of_flight_s", "lead_m", "lead_mil", "lead_moa", "corrected_range_m",
               "iterations")
    res <- c(res[first],
             list(lead_in = res[["lead_m"]] / 0.0254,
                  corrected_range_yd = res[["corrected_range_m"]] / 0.9144),
             res[setdiff(names(res), first)])
  }
  res
}

#' Moving-target lead table over a series of ranges, as the CLI's `lead`
#'
#' The table the CLI's `lead` prints: for each range from `start` to `end` in steps of
#' `step`, the time of flight, the linear lead, the lead in one dial unit, the intercept range
#' and, given a target length, the lead in target lengths. Each row is the lead
#' [calculate_lead()] gives at that range, the same numbers.
#'
#' @inheritParams calculate_lead
#' @param start,end,step The ranges: from `start` while the range is at most `end + 0.1`,
#'   stepping `step`, as the CLI's `--start`, `--end` and `--step` (defaults 100, 600 and 100):
#'   yards when `units = "imperial"`, metres when `"metric"`. `step` is from 0.001 to 100000.
#' @param adjustment_unit The unit of the dial column, as the CLI's `--adjustment-unit`:
#'   `"mil"` (the default), `"moa"`, `"smoa"`, `"iphy"` or `"clicks"`. `"clicks"` needs
#'   `windage_click_value` and is an error without it.
#' @param windage_click_value Turret click graduation for `adjustment_unit = "clicks"`, as
#'   text with its unit: `"0.1mil"`, `"0.25moa"`, `"0.125smoa"` or `"0.25iphy"`, as the CLI's
#'   `--windage-click-value`. A malformed one is an error whatever the unit.
#' @return A `data.frame`, one row per range, with the CLI's `lead -o csv` columns, `<d>` being
#'   `yd` in imperial and `m` in metric and `<unit>` the `adjustment_unit`:
#'   * `range_<d>`: the range.
#'   * `tof_s`: time of flight to the intercept, seconds.
#'   * `lead_<d>`: the linear lead, in yards or metres (not divided by `windage_cf`).
#'   * `lead_<unit>`: the lead in the dial unit, divided by `windage_cf`: milliradians, MOA,
#'     shooter's MOA or inches per hundred yards (the same number), or whole clicks.
#'   * `intercept_<d>`: the range at the point of intercept.
#'   * `iterations`: the whole number of repeats the intercept took.
#'   * `bodies` (only with `target_length`): the lead in target lengths (dimensionless).
#'   * `error`: `NA`, or why the row has no solution (its numbers are then `NA`), as the
#'     CLI prints a row it cannot solve.
#'
#'   Positive lead means hold in the target's direction of travel. The CLI prints the dial
#'   column to 3 decimals, the leads and bodies to 2, the intercept to 1 and the time to 3.
#' @seealso [calculate_lead()] for one range in every unit.
#' @examples
#' load <- ballistic_inputs(bc_value = 0.262, bc_type = "G7", bullet_mass = 175,
#'                          muzzle_velocity = 2650, bullet_diameter = 0.308, sight_height = 1.5)
#' # A 5 mph crossing target from 100 to 600 yd, in MIL (the CLI's `lead` defaults)
#' lead_table(load, speed = 5, units = "imperial")
#' # In 1/4 MOA clicks, holding in lengths of a 30 in target
#' lead_table(load, speed = 5, start = 200, end = 500, units = "imperial",
#'            adjustment_unit = "clicks", windage_click_value = "0.25moa", target_length = 30)
#' @export
lead_table <- function(inputs = ballistic_inputs(),
                       speed,
                       angle_deg = 90,
                       start = 100,
                       end = 600,
                       step = 100,
                       wind = NULL,
                       atmosphere = NULL,
                       units = c("metric", "imperial"),
                       adjustment_unit = c("mil", "moa", "smoa", "iphy", "clicks"),
                       windage_click_value = NULL,
                       windage_cf = 1,
                       target_length = NULL) {
  units <- match.arg(units)
  adjustment_unit <- match.arg(adjustment_unit)
  .check_flown_lists(inputs, wind, atmosphere)
  inp_si <- .to_si_inputs(.cli_sight_height(inputs, units), units)
  w_si <- .to_si_wind(wind, units)
  a_si <- .to_si_atmosphere(atmosphere, units)
  spd_mps <- if (units == "imperial") speed * 0.44704 else speed
  res <- rust_lead_table(inp_si, w_si, a_si, spd_mps, angle_deg, start, end, step, units,
                         adjustment_unit, windage_cf, windage_click_value, target_length)
  d <- if (units == "imperial") "yd" else "m"
  cols <- res[c("range", "tof_s", "lead", "lead_adj", "intercept", "iterations")]
  names(cols) <- c(paste0("range_", d), "tof_s", paste0("lead_", d),
                   paste0("lead_", res[["unit_label"]]), paste0("intercept_", d), "iterations")
  if (isTRUE(res[["has_bodies"]])) cols[["bodies"]] <- res[["bodies"]]
  cols[["error"]] <- res[["error"]]
  as.data.frame(cols, stringsAsFactors = FALSE)
}

#' SAAMI free-recoil momentum-balance calculator
#'
#' Free recoil is the recoil of a gun that is not held against anything. It follows from
#' conservation of momentum: the gun moves back as fast as the bullet and the powder gas go
#' forward. The gas speed is taken as a multiple of the muzzle velocity, from the SAAMI
#' (the American ammunition industry's standards body) tables, unless you give your own.
#'
#' @param bullet_mass Bullet mass: kilograms (`units = "metric"`) or grains (`"imperial"`).
#' @param charge_mass Powder charge mass: kilograms (metric) or grains (imperial).
#' @param muzzle_velocity Muzzle velocity: m/s (metric) or fps (imperial).
#' @param firearm_mass Mass of the firearm with scope and accessories: kilograms (metric) or
#'   pounds (imperial).
#' @param firearm_type Picks the gas-speed multiple: `"rifle"` (the default, 1.75 times the
#'   muzzle velocity), `"pistol"` (1.50), `"shotgun_average"` (1.50) or `"shotgun_long"` (1.25).
#'   `"handgun"` and `"shotgun"` are also accepted. Not used if you give a gas velocity
#'   below.
#' @param gas_velocity_factor Optional custom multiple of the muzzle velocity for the gas speed
#'   (no unit). It replaces the `firearm_type` value.
#' @param gas_velocity_fixed Optional fixed gas speed: m/s (metric) or fps (imperial). It
#'   beats both `gas_velocity_factor` and `firearm_type`.
#' @param units Unit system of the inputs above: `"metric"` (the default) or `"imperial"`.
#' @return A named list. These are always in SI:
#'   * `recoil_velocity_mps`: speed the firearm moves back at, in m/s.
#'   * `recoil_energy_j`: recoil energy in joules.
#'   * `impulse_ns`: recoil momentum in newton-seconds.
#'   * `gas_velocity_mps`: the gas speed used, in m/s.
#'   With `units = "imperial"` these are added: `recoil_velocity_fps` (fps) and
#'   `recoil_energy_ftlb` (foot-pounds).
#' @examples
#' # 175 gr bullet, 43 gr of powder, 2600 fps, 8.5 lb rifle
#' free_recoil(175, 43, 2600, 8.5, units = "imperial")
#' @export
free_recoil <- function(bullet_mass,
                        charge_mass,
                        muzzle_velocity,
                        firearm_mass,
                        firearm_type = c("rifle", "pistol", "shotgun_average", "shotgun_long"),
                        gas_velocity_factor = NULL,
                        gas_velocity_fixed = NULL,
                        units = c("metric", "imperial")) {
  units <- match.arg(units)
  firearm_type <- match.arg(firearm_type)
  bm_kg <- if (units == "imperial") bullet_mass * 0.00006479891 else bullet_mass
  cm_kg <- if (units == "imperial") charge_mass * 0.00006479891 else charge_mass
  mv_mps <- if (units == "imperial") muzzle_velocity * 0.3048 else muzzle_velocity
  fm_kg <- if (units == "imperial") firearm_mass * 0.45359237 else firearm_mass
  gv_mps <- if (is.null(gas_velocity_fixed)) {
    NULL
  } else if (units == "imperial") {
    gas_velocity_fixed * 0.3048
  } else {
    gas_velocity_fixed
  }
  res <- rust_free_recoil(
    bm_kg, cm_kg, mv_mps, fm_kg, firearm_type, gas_velocity_factor, gv_mps
  )
  if (units == "imperial") {
    res[["recoil_velocity_fps"]] <- res[["recoil_velocity_mps"]] / 0.3048
    res[["recoil_energy_ftlb"]] <- res[["recoil_energy_j"]] * 0.73756214927727
  }
  res
}

#' Compute competition power factor (`weight_gr * velocity_fps / 1000`, vectorized)
#'
#' Power factor is a number handgun and action-shooting competitions use to rank how hard a
#' load hits. Give vectors of the same length, or one of length 1 to repeat it.
#'
#' @param weight_gr Numeric vector of bullet weights, in grains.
#' @param velocity_fps Numeric vector of muzzle velocities, in feet per second.
#' @param scored Logical. If `FALSE` (the default) the exact value is returned. If `TRUE` the
#'   value is rounded DOWN to a whole number, as the rule books do (165.57 scores as 165).
#' @return Numeric vector of power factors (no unit), as long as the longer input. An `NA` in
#'   either input gives `NA`. Vectors of other lengths are an error.
#' @examples
#' # Three 9 mm loads: grains and fps
#' power_factor(weight_gr = c(115, 124, 147), velocity_fps = c(1150, 1100, 870))
#' # Scored as the rule books do, rounded down
#' power_factor(weight_gr = 124, velocity_fps = c(1050, 1100, 1150), scored = TRUE)
#' @export
power_factor <- function(weight_gr, velocity_fps, scored = FALSE) {
  rust_power_factor(as.double(weight_gr), as.double(velocity_fps), isTRUE(scored))
}

#' Evaluate bullet load against all USPSA, IDPA, and SASS power-factor divisions
#'
#' @param weight_gr Bullet weight, in grains (one number).
#' @param velocity_fps Muzzle velocity, in feet per second (one number).
#' @return A `data.frame` with one row per division (10 rows) and columns:
#'   * `organization`: `"USPSA"`, `"IDPA"` or `"SASS"`.
#'   * `class`: the division name.
#'   * `min_pf`: the minimum power factor for it (no unit).
#'   * `pf_pass`: logical, `TRUE` if the load meets `min_pf`.
#'   * `min_velocity_fps`, `max_velocity_fps`: velocity limits in fps. `NA` where the division
#'     has none (only the SASS rows have them).
#'   * `velocity_pass`: logical, `TRUE` if the velocity is inside the limits; `NA` when there
#'     are no limits.
#'   * `pass`: logical, `TRUE` if the load passes everything that division checks.
#' @examples
#' # A 147 gr 9 mm load at 900 fps
#' pf <- evaluate_power_factor(weight_gr = 147, velocity_fps = 900)
#' pf[c("organization", "class", "min_pf", "pass")]
#' @export
evaluate_power_factor <- function(weight_gr, velocity_fps) {
  rust_power_factor_evaluate(weight_gr, velocity_fps)
}

#' Invoke the unified versioned JSON command bridge (`ballistics_engine::bridge`)
#'
#' The bridge is one entry point that runs many engine commands from a request in a standard
#' envelope and returns a response in a standard envelope. It runs inside R, with no other
#' program involved. Ask for `list(api_version = 1L, command = "meta.capabilities", request =
#' list())` to see the commands this build supports (24 in this version, among them
#' `meta.version`, `solve`, `atmosphere.density_altitude`, `card.*`, `profile.*`, `reticle.*`,
#' `true.*` and `bc5d.info`). An unknown command gives `ok = FALSE` and a message that lists
#' the ones that exist. Each command's own `request` fields and units are the engine's, in
#' SI units unless that command says otherwise; they are not converted by this package.
#'
#' One check is the package's own: a `card.*` request that holds a BC
#' (`ballistic_coefficient` or `bc_segments`) but no `drag_model` is an R error, not sent.
#' The engine's card service flies such a card as G7, so that stored cards reprint, but a BC
#' means nothing without the drag model it was published for, so give it (`drag_model =
#' "g7"` reprints a stored request that left it out), as in [card_request].
#'
#' @param request Either a named list or one JSON text string, in the envelope form:
#'   * `api_version`: whole number, `1L`.
#'   * `command`: text, the command name (for example `"meta.version"`).
#'   * `request`: a list of that command's arguments. Use an empty named list for no arguments
#'     (a plain `list()` is sent as `[]`, an array, not an object; see [as_json_object()]).
#' @param raw_json Logical. If `TRUE`, `request` must be a single JSON string, and the reply is
#'   returned as the raw JSON string, not parsed. Default `FALSE`.
#' @return With `raw_json = FALSE`, a named list (the response envelope):
#'   * `ok`: logical, `TRUE` if the command worked.
#'   * `api_version`: whole number.
#'   * `engine_version`: text, the engine version, for example `"0.51.0"`.
#'   * `command`: text, the command that ran (not set for an unknown command).
#'   * `result`: the command's answer (when `ok` is `TRUE`).
#'   * `error`: when `ok` is `FALSE`, a list with `code` (text such as `"unknown_command"`)
#'     and `message`.
#'   With `raw_json = TRUE`, a JSON string with the same fields.
#' @examples
#' req <- list(api_version = 1L, command = "meta.version", request = setNames(list(), character(0)))
#' bridge_call(req)$result
#' @export
bridge_call <- function(request, raw_json = FALSE) {
  if (isTRUE(raw_json)) {
    if (!is.character(request) || length(request) != 1L) {
      stop("`raw_json = TRUE` requires `request` to be a length-1 JSON character string")
    }
    return(rust_bridge_call_json(request))
  }
  rust_bridge_call(request)
}
