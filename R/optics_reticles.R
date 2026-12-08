#' Angular conversion factor for a click base unit (`mil`, `moa`, `smoa`)
#'
#' The number that turns a drop-to-range ratio into an angle: `angle = drop / range * factor`,
#' with drop and range in the same length unit. The factors are 1000 for `"mil"`, 3438 for
#' `"moa"` (true minutes of angle; a fixed constant of this package, not the exact 3437.75) and
#' 3600 for `"smoa"` (shooter's MOA, exactly one inch per 100 yards). `"iphy"` (inches per 100
#' yards) is the same unit as `"smoa"`, but this function only accepts `"smoa"`.
#'
#' @param base One of `"mil"`, `"moa"`, `"smoa"`.
#' @return A number: the factor (no unit), 1000, 3438 or 3600.
#' @seealso [drop_to_adjustment()], [parse_click_value()]
#' @examples
#' adjustment_factor("mil")
#' adjustment_factor("moa")
#' # 14.83 in of drop at 300 yd as an angle: put both lengths in inches (300 yd = 10800 in)
#' 14.83 / (300 * 36) * adjustment_factor("mil")
#' @export
adjustment_factor <- function(base = c("mil", "moa", "smoa")) {
  base <- match.arg(base)
  rust_adjustment_factor(base)
}

#' Parse a turret click graduation specification (e.g. `"0.1mil"`, `"0.25moa"`)
#'
#' A click graduation is the size of one turret click, written as a number followed by its
#' unit with no space: `"0.1mil"`, `"0.25moa"`, `"0.125smoa"`. The unit suffix is required and
#' may be `mil`, `moa`, `smoa` or `iphy` (`iphy` is read as `smoa`), in any letter case. The
#' size must be above 0. Fractions such as `"1/8moa"` are not accepted; write `"0.125moa"`.
#'
#' @param spec Click graduation string.
#' @return A named list:
#' * `size`: the click size, in `base` units.
#' * `base`: `"mil"`, `"moa"` or `"smoa"`.
#' * `size_mil`: the click size converted to mil (using the factors of [adjustment_factor()]).
#' @seealso [quantize_angle()], [clicks_for()]
#' @examples
#' parse_click_value("0.1mil")
#' # One quarter-MOA click, in mil
#' parse_click_value("0.25moa")$size_mil
#' @export
parse_click_value <- function(spec) {
  rust_parse_click_value(spec)
}

#' Quantize an angular correction onto a turret click detent lattice
#'
#' Rounds an angle to a whole number of turret clicks and reports what is left over. Rounding
#' is to the nearest click, and a tie goes away from zero (so -2.5 clicks becomes -3).
#'
#' @param angle Angle in the click's own base unit: mil for `"0.1mil"`, MOA for `"0.25moa"`, and
#'   so on. The sign is kept (positive for up or right dial).
#' @param click_spec Click graduation string such as `"0.1mil"` (the default); see
#'   [parse_click_value()].
#' @return A named list:
#' * `clicks`: the whole number of clicks, signed (stored as a number).
#' * `residual`: the angle left over, in the same base unit as `angle`, so that
#'   `angle = clicks * size + residual`. Its size is at most half a click.
#' @examples
#' # 3.27 mil of elevation on a 0.1 mil turret
#' q <- quantize_angle(3.27, click_spec = "0.1mil")
#' q$clicks
#' q$clicks * 0.1 + q$residual  # back to 3.27 mil
#' # 9.6 MOA on a 1/4 MOA turret
#' quantize_angle(9.6, click_spec = "0.25moa")
#' @export
quantize_angle <- function(angle, click_spec = "0.1mil") {
  rust_quantize_angle(angle, click_spec)
}

#' Compute whole turret clicks for a linear drop at a range
#'
#' Turns a linear drop (for example inches or yards below the line of sight) at a range into a
#' whole number of clicks, in the click's own base unit, rounded to the nearest click (ties
#' away from zero).
#'
#' @param drop_yd Linear drop, in the same length unit as `range_yd`. Positive is below the line
#'   of sight, which gives a positive (up) click count. Only the ratio of drop to range matters.
#' @param range_yd Range, in the same length unit as `drop_yd`. A range under 1 gives 0 clicks.
#' @param click_spec Click graduation string such as `"0.1mil"` (the default); see
#'   [parse_click_value()].
#' @return A signed click count (a number). The sign of `drop_yd` is kept.
#' @seealso [quantize_angle()], [adjustment_display()]
#' @examples
#' # A .308 175 gr load zeroed at 100 yd drops 59.85 in at 500 yd. Give the drop and the
#' # range in one unit: 59.85 in / 36 = 1.6625 yd.
#' clicks_for(drop_yd = 59.85 / 36, range_yd = 500, click_spec = "0.1mil")
#' clicks_for(drop_yd = 59.85 / 36, range_yd = 500, click_spec = "0.25moa")
#' @export
clicks_for <- function(drop_yd, range_yd, click_spec = "0.1mil") {
  rust_clicks_for(drop_yd, range_yd, click_spec)
}

#' Convert linear drop and range into angular turret adjustment (vectorized)
#'
#' Computes `drop / range * factor`, where the factor is 1000 for mil, 3438 for MOA and 3600
#' for SMOA and IPHY (see [adjustment_factor()]). It does not apply any tracking correction.
#'
#' @param drop_yd Numeric vector of linear drops, in the same length unit as `range_yd`
#'   (positive below the line of sight). Length 1 or the same length as `range_yd`.
#' @param range_yd Numeric vector of ranges, in the same length unit as `drop_yd`. Length 1 or
#'   the same length as `drop_yd`. A range under 1 gives 0. `NA` gives `NA`.
#' @param unit Unit of the result: `"mil"`, `"moa"`, `"smoa"` or `"iphy"` (`"iphy"` equals
#'   `"smoa"`, the number of inches per 100 yards).
#' @return A numeric vector of angular adjustments in `unit`, positive for an up correction.
#' @examples
#' # Drops in inches of a .308 175 gr load zeroed at 100 yd, at 300, 500 and 700 yd;
#' # divide by 36 so that drop and range are both in yards
#' drop_in <- c(14.83, 59.85, 145.63)
#' range_yd <- c(300, 500, 700)
#' drop_to_adjustment(drop_in / 36, range_yd, unit = "mil")
#' drop_to_adjustment(drop_in / 36, range_yd, unit = "moa")
#' @export
drop_to_adjustment <- function(drop_yd, range_yd, unit = c("mil", "moa", "smoa", "iphy")) {
  unit <- match.arg(unit)
  rust_drop_to_adjustment(as.double(drop_yd), as.double(range_yd), unit)
}

#' Format an angular or quantized-click adjustment with optional bias and tracking CF
#'
#' Converts a drop at a range into the number to show on a dial. The steps, in this order, are:
#' 1. Convert the drop to an angle in `unit`.
#' 2. Add the zero-set bias `bias_mil` (converted to `unit`).
#' 3. Divide by the tracking correction factor `cf`.
#' 4. For `unit = "clicks"` only, round to whole clicks.
#'
#' For clicks, the bias and the CF are applied to the drop first and the result is then
#' quantized, so the click count includes both.
#'
#' @param drop_yd Linear drop, in the same length unit as `range_yd` (positive below the line of
#'   sight, which gives a positive up adjustment).
#' @param range_yd Range, in the same length unit as `drop_yd`. A range under 1 gives 0.
#' @param unit Unit of the result: `"mil"`, `"moa"`, `"smoa"`, `"iphy"` (same as `"smoa"`) or
#'   `"clicks"`.
#' @param click_spec Click graduation string such as `"0.1mil"`. Required when
#'   `unit = "clicks"` (it is an error to leave it `NULL`) and ignored for any other unit.
#' @param bias_mil Zero-set angular bias, in mil, added to the true angle before the CF is
#'   applied (default 0). It is converted to `unit` first, so it is always given in mil.
#' @param cf Tracking correction factor, no unit (default 1), from [tall_target()]. The angle is
#'   divided by it, so a scope that under-tracks (`cf` below 1) shows a larger number.
#' @return A named list:
#' * `value`: the dial number in `unit`; a whole number of clicks when `unit = "clicks"`.
#' * `unit_label`: `"MIL"`, `"MOA"`, `"SMOA"`, `"IPHY"` or `"CLICKS"`.
#' * `quantized`: `NULL` unless `unit = "clicks"`. Then a list of `clicks` (the whole clicks)
#'   and `residual` (the angle left over, in the click's own base unit).
#' @seealso [clicks_for()], [tracking_cf_in_range()]
#' @examples
#' # 59.85 in of drop at 500 yd (both in yards), in mil
#' adjustment_display(drop_yd = 59.85 / 36, range_yd = 500, unit = "mil")$value
#' # The same in 0.1 mil clicks, on a scope that moves 3 % less than dialed (CF 0.97)
#' d <- adjustment_display(59.85 / 36, 500, unit = "clicks", click_spec = "0.1mil", cf = 0.97)
#' d$value
#' d$quantized$residual  # mil left over after the whole clicks
#' @export
adjustment_display <- function(drop_yd,
                               range_yd,
                               unit = c("mil", "moa", "smoa", "iphy", "clicks"),
                               click_spec = NULL,
                               bias_mil = 0,
                               cf = 1.0) {
  unit <- match.arg(unit)
  rust_adjustment_display(drop_yd, range_yd, unit, click_spec, bias_mil, cf)
}

#' Check whether a scope tracking correction factor is within the valid physical range
#'
#' A real scope does not mistrack by half, so a factor outside the range most likely means the
#' tall-target test went wrong ([tall_target()]).
#'
#' @param value Numeric scalar tracking correction factor (no unit).
#' @return `TRUE` if `value` is finite and strictly between 0.5 and 1.5, otherwise `FALSE`
#'   (0.5 and 1.5 themselves give `FALSE`).
#' @examples
#' tracking_cf_in_range(0.97)  # moves 3 % less than dialed: plausible
#' tracking_cf_in_range(0.4)   # a tall-target test gone wrong
#' @export
tracking_cf_in_range <- function(value) {
  rust_tracking_cf_in_range(value)
}

#' Compute zero-banner dial readouts `(moa, mil)` adjusted by elevation CF
#'
#' Gives the dial setting that holds the rifle's zero angle, in MOA and in mil. The zero angle
#' is the angle between the bore line and the line of sight. The setting is the true angle
#' divided by the elevation tracking correction factor (CF), so a scope that under-tracks (CF
#' below 1) needs more dial.
#'
#' @param angle_deg Zero angle in degrees.
#' @param angle_rad The same zero angle in radians. It is not checked against `angle_deg`, so
#'   pass the same angle (the default is `angle_deg` converted).
#' @param elevation_cf Elevation tracking correction factor, no unit (default 1); see
#'   [tall_target()].
#' @return A named list:
#' * `moa`: `angle_deg * 60 / elevation_cf`, true MOA (60 per degree, not the 3438 factor of
#'   [adjustment_factor()]).
#' * `mil`: `angle_rad * 1000 / elevation_cf`.
#' @examples
#' # The zero angle of a .308 175 gr load (G7 0.262, 2650 fps, 1.5 in sight height) at 100 yd
#' load <- ballistic_inputs(bc_value = 0.262, bc_type = "G7", bullet_mass = 175,
#'                          muzzle_velocity = 2650, bullet_diameter = 0.308, sight_height = 1.5)
#' a <- calculate_zero_angle(load, target_distance = 100, units = "imperial")  # radians
#' zero_banner_dial_values(angle_deg = a * 180 / pi, angle_rad = a)
#' # On a scope that moves 3 % less than dialed
#' zero_banner_dial_values(angle_deg = a * 180 / pi, angle_rad = a, elevation_cf = 0.97)
#' @export
zero_banner_dial_values <- function(angle_deg, angle_rad = angle_deg * pi / 180, elevation_cf = 1.0) {
  rust_zero_banner_dial_values(angle_deg, angle_rad, elevation_cf)
}

#' Validate an `OpticProfile` configuration
#'
#' Checks that an optic profile is self-consistent: sizes and limits are finite and sensible,
#' and the current turret setting is within the declared travel. It cannot check that the
#' profile matches a real scope.
#'
#' @section Optic profile:
#' `optic` is a named list that describes a scope's turrets and reticle. Angles are in mil.
#' Turret values are in DIAL space (the numbers engraved on the turret), while
#' `reticle_hold_bounds` is in TRUE angle. A tracking CF links the two: true angle = dial
#' value times CF. Unknown field names are an error.
#' * `elevation_click`, `windage_click` (required): the size of one click as a string such as
#'   `"0.1mil"` or `"0.25moa"`; see [parse_click_value()]. The size must be above 0.
#' * `zero_stop` (required): `TRUE` or `FALSE`, whether the elevation turret stops at zero. It
#'   is a note only: [plan_corrections()] does not read it.
#' * `clicks_per_revolution` (optional): whole number of clicks, 1 or more, in one full turret
#'   turn. Needed to report `end_revolution` in a plan.
#' * `elevation_travel` (optional): `list(down_mil = , up_mil = )`. How far the turret can
#'   still turn below (`down_mil`) and above (`up_mil`) the current zero, in dial mil. Both are
#'   0 or more.
#' * `windage_travel` (optional): the same, where `down_mil` is the travel to the LEFT and
#'   `up_mil` the travel to the RIGHT of the current zero.
#' * `turret_state` (optional): `list(elevation_mil = , windage_mil = )`. Where the turret is
#'   set now, in dial mil from zero. Signed: positive is dialed up or right. When a travel is
#'   also given, the setting must lie within it.
#' * `reticle_hold_bounds` (optional):
#'   `list(up_mil = , down_mil = , left_mil = , right_mil = )`. How far from the reticle
#'   centre you can usefully hold, in true mil. Each is 0 or more. Give it from the scope's
#'   specification, not from the marks of a reticle drawing.
#'
#' A missing optional field means "not known", not "unlimited": [plan_corrections()] says so in
#' `limits_hit` instead of assuming.
#'
#' @param optic Named list as described above.
#' @return `TRUE` if valid. An invalid profile raises an error naming the problem.
#' @seealso [plan_corrections()], [dial_plan()]
#' @examples
#' optic <- list(
#'   elevation_click = "0.1mil", windage_click = "0.1mil", zero_stop = TRUE,
#'   clicks_per_revolution = 100,
#'   elevation_travel = list(down_mil = 1, up_mil = 25),  # dial mil from the zero
#'   windage_travel = list(down_mil = 8, up_mil = 8),     # left, right
#'   turret_state = list(elevation_mil = 3.2, windage_mil = 0)
#' )
#' validate_optic(optic)
#' # A turret dialed past its travel is refused
#' optic$turret_state$elevation_mil <- 30
#' try(validate_optic(optic))
#' @export
validate_optic <- function(optic) {
  rust_optic_validate(optic)
}

#' Compute turret revolution annotation `(revolution, remainder_clicks)`
#'
#' Splits a number of clicks from zero into full turret turns and the clicks left over, as in
#' "1 turn and 50 clicks".
#'
#' @param clicks_from_zero Signed whole clicks from zero (positive is up or right).
#' @param clicks_per_rev Clicks in one full turret turn, 1 or more.
#' @return A named list `list(revolution, remainder_clicks)`: full turns completed and clicks
#'   into the current turn (both whole numbers). `NULL` when `clicks_from_zero` is negative or
#'   `clicks_per_rev` is 0, since a turn count is not meaningful then.
#' @examples
#' # 150 clicks up on a 100-click turret: one full turn and 50 clicks
#' revolution_annotation(clicks_from_zero = 150, clicks_per_rev = 100)
#' # Below the zero there is no turn count
#' revolution_annotation(clicks_from_zero = -5, clicks_per_rev = 100)
#' @export
revolution_annotation <- function(clicks_from_zero, clicks_per_rev) {
  rust_optic_revolution_annotation(clicks_from_zero, clicks_per_rev)
}

#' Plan dial, hold, or hybrid engagement corrections for an optic
#'
#' Takes a correction in true mil and works out three ways to deliver it with a real scope:
#' * `dial_all`: dial the whole correction in whole clicks, hold nothing.
#' * `hold_all`: dial nothing, hold the whole correction in the reticle.
#' * `hybrid`: dial the whole clicks the turret can reach, hold the exact rest in the reticle.
#'
#' The plans are returned best first: plans that fit the declared limits (`feasible`) come
#' first, then the smaller `residual_linear_at_range_m`, then your `preferences`. Nothing is
#' silently clamped: a dial that runs out of travel is cut to the travel and recorded in
#' `limits_hit`.
#'
#' @section Tracking factors:
#' A tracking correction factor (CF, from [tall_target()]) divides going from a true angle to a
#' dial setting: the dial target is `correction / cf`, and it is rounded to whole clicks in dial
#' space. The angle the dial then really delivers is `clicks * click size * cf`. Holds are true
#' angles and are never scaled by a CF.
#'
#' @section Signs:
#' Corrections are in CORRECTION space: positive means the point of impact must move up or
#' right. Reticle space, used by [reticle_by_id()] and the reticle functions, is the opposite
#' way on both axes: a mark `down_mil` below the centre is positive, and a mark to the right
#' has positive `right_mil`. To make an UP correction by holding, you aim with a mark BELOW
#' the centre, so it uses the optic's `down_mil` hold bound. A RIGHT correction uses a mark to
#' the LEFT of centre, so it uses `left_mil`.
#'
#' @inheritSection validate_optic Optic profile
#'
#' @section Result fields:
#' * `schema_version`: 1. `method`: `"dial_space_quantization_v1"`.
#' * `assumptions`: character vector of the simplifications made, in plain text.
#' * `range_m`: the range, metres.
#' * `plans`: list of three plans, best first. Each is a list of:
#'   * `strategy`: `"dial_all"`, `"hold_all"` or `"hybrid"`.
#'   * `feasible`: `TRUE` if the plan fits what the optic declares. A `dial_all` plan is
#'     infeasible when its dial target is beyond the travel, or the travel is not declared. A
#'     `hold_all` plan is infeasible when its hold is beyond the hold limit, or no limit is
#'     declared. A `hybrid` plan is infeasible only because of its hold; running out of travel
#'     is recorded in `limits_hit` but does not by itself make it infeasible.
#'   * `residual_linear_at_range_m`: the miss left after executing the plan, in metres at
#'     `range_m`, both axes combined (small-angle approximation).
#'   * `limits_hit`: list (empty if none) of `axis` (`"elevation"` or `"windage"`), `kind`
#'     (`"travel_exceeded"`, `"hold_bound_exceeded"`, `"no_travel_data"` or
#'     `"no_hold_bound_data"`), `needed_mil` (signed, before any clamp: dial mil for the travel
#'     kinds, true mil for the hold kinds) and `available_mil` (the declared limit, or `NULL`
#'     when none was declared).
#'   * `instructions`: list of two, elevation first and windage second, each a list of:
#'     * `axis`: `"elevation"` or `"windage"`.
#'     * `direction`: `"up"`, `"down"`, `"left"` or `"right"`: the way the dial turns for
#'       `delta_clicks`. It means nothing when `delta_clicks` is 0.
#'     * `delta_clicks`: clicks to turn from the current `turret_state` (from zero if none);
#'       positive is up or right.
#'     * `target_clicks_from_zero`: the dial setting to end at, in clicks from zero.
#'     * `end_revolution`: `c(turns, clicks)` for that setting, or `NULL` when
#'       `clicks_per_revolution` is unknown or the setting is negative.
#'     * `dial_mil_true`: the true mil the dial delivers (0 for `hold_all`).
#'     * `hold_mil`: the true mil to hold, in correction space (0 for `dial_all`). A positive
#'       value means the point of impact still needs to move up or right.
#'     * `residual_mil`: correction minus `dial_mil_true` minus `hold_mil`, in true mil. Exactly
#'       0 for `hybrid`.
#'
#' @param correction Named list `list(elevation_mil = , windage_mil = )`, both required. True
#'   angles in mil. `elevation_mil` is positive when the impact must move UP (the bullet landed
#'   low), `windage_mil` positive when it must move RIGHT. Not scaled by any CF.
#' @param optic Named list matching `OpticProfile`; see "Optic profile" above.
#' @param range_m Target range in metres (not yards; [dial_plan()] takes yards), 0 or more.
#'   Default 500. It only sets the size of `residual_linear_at_range_m`.
#' @param elevation_cf Elevation tracking correction factor, no unit, above 0 (default 1).
#' @param windage_cf Windage tracking correction factor, no unit, above 0 (default 1).
#' @param preferences `NULL` (default: prefer dialing, no extra hold cap) or a named list
#'   `list(prefer_hold = , max_hold_mil = )`. `prefer_hold` (required if a list is given):
#'   `TRUE` to prefer holding when plans tie, `FALSE` to prefer dialing. `max_hold_mil`
#'   (optional): a cap on any single hold, in true mil, used together with `reticle_hold_bounds`
#'   (the tighter one wins).
#' @return A named list (`DialPlanReportV1`) with the fields under "Result fields".
#' @examples
#' optic <- list(
#'   elevation_click = "0.1mil", windage_click = "0.1mil", clicks_per_revolution = 100,
#'   zero_stop = FALSE,
#'   elevation_travel = list(down_mil = 2, up_mil = 6),
#'   windage_travel = list(down_mil = 5, up_mil = 5),
#'   reticle_hold_bounds = list(up_mil = 3, down_mil = 6, left_mil = 3, right_mil = 3)
#' )
#' # The impact must move 7.3 mil up and 0.6 mil left, at 700 m.
#' plan <- plan_corrections(list(elevation_mil = 7.3, windage_mil = -0.6), optic, range_m = 700)
#' plan$plans[[1]]$strategy
#' plan$plans[[1]]$instructions[[1]]$delta_clicks
#' plan$plans[[1]]$instructions[[1]]$hold_mil
#' @seealso [dial_plan()], [validate_optic()], [tall_target()]
#' @export
plan_corrections <- function(correction,
                             optic,
                             range_m = 500,
                             elevation_cf = 1.0,
                             windage_cf = 1.0,
                             preferences = NULL) {
  rust_plan_corrections(correction, optic, range_m, elevation_cf, windage_cf, preferences)
}

#' List all built-in named reticles in `reticle_catalog`
#'
#' These are generic reticles. None copies a manufacturer's layout. Get one with
#' [reticle_by_id()].
#'
#' @return A `data.frame` with one row per reticle and the columns `id` (the name to give
#'   [reticle_by_id()]), `display_name`, `source` (text on where the geometry comes from) and
#'   `notes`.
#' @examples
#' catalog <- reticle_catalog()
#' catalog[, c("id", "display_name")]
#' reticle_by_id(catalog$id[1])$name
#' @export
reticle_catalog <- function() {
  rust_reticle_catalog()
}

#' Fetch a built-in reticle description by catalog ID
#'
#' @section Reticle description:
#' A reticle is a named list (`ReticleDescription`), and every reticle function takes and
#' returns this shape.
#' * `name`: text.
#' * `focal_plane`: `"ffp"` (first focal plane: marks subtend the same angle at any
#'   magnification) or `"sfp"` (second focal plane: marks grow and shrink with magnification).
#' * `reference_magnification`: the magnification at which an `"sfp"` reticle's marks are true.
#'   Used only for `"sfp"` (it is 1 for built-in `"ffp"` reticles), but it must be present when
#'   you build a reticle yourself. At magnification `m` the true size of an `"sfp"` mark is its
#'   size times `reference_magnification / m`.
#' * `marks`: list of marks (at least 1, at most 4096), each a list of `down_mil`, `right_mil`,
#'   `kind` and `label`. Angles are in mil, from the optical centre. `down_mil` is positive
#'   BELOW the centre (negative above). `right_mil` is positive to the RIGHT (negative left).
#'   A holdover mark is at positive `down_mil`. `kind` is `"dot"`, `"hash"`, `"post"` or
#'   `"center"`, only for drawing (default `"dot"`). `label` is optional text, such as
#'   `"300 m"`; it is absent when the mark has none.
#'
#' @param id Catalog ID, a value of the `id` column of [reticle_catalog()]. An unknown ID is an
#'   error.
#' @return Named list (`ReticleDescription`), see "Reticle description".
#' @examples
#' r <- reticle_by_id("mil-dot")
#' r$name
#' r$focal_plane
#' length(r$marks)
#' str(r$marks[[2]])  # the first dot below the centre
#' @export
reticle_by_id <- function(id) {
  rust_reticle_by_id(id)
}

#' Generate a standard parametric mil-dot reticle
#'
#' Dots on a cross, one mil apart, with a centre mark at 0. Each dot is labelled such as
#' `"2 mil down"`. The result is first focal plane.
#'
#' @inheritSection reticle_by_id Reticle description
#'
#' @param dots_per_side Number of dots on each of the four arms (up, down, left, right), 1 or
#'   more (default 5). Dot `n` is `n` mil from the centre.
#' @return Named list (`ReticleDescription`), with `1 + 4 * dots_per_side` marks.
#' @examples
#' r <- reticle_mil_dot(dots_per_side = 5)
#' length(r$marks)  # the centre and 5 dots on each of the 4 arms
#' head(reticle_scaled_marks(r))
#' @export
reticle_mil_dot <- function(dots_per_side = 5) {
  rust_reticle_mil_dot(dots_per_side)
}

#' Generate a uniform MIL hash grid reticle
#'
#' A cross, not a filled grid: hash marks along the vertical and horizontal lines, every
#' `spacing_mil`, out to `extent_mil`, plus a centre mark. The result is first focal plane.
#'
#' @inheritSection reticle_by_id Reticle description
#'
#' @param spacing_mil Mark spacing in mil, above 0 (default 0.5).
#' @param extent_mil Distance of the outermost mark from the centre, in mil. At least
#'   `spacing_mil` (default 10). Marks sit at multiples of `spacing_mil` up to this.
#' @return Named list (`ReticleDescription`).
#' @examples
#' g <- reticle_mil_grid(spacing_mil = 0.5, extent_mil = 5)
#' length(g$marks)
#' m <- reticle_scaled_marks(g)
#' m[m$right_mil == 0 & m$down_mil > 0, c("down_mil", "kind")]  # the marks below the centre
#' @export
reticle_mil_grid <- function(spacing_mil = 0.5, extent_mil = 10.0) {
  rust_reticle_mil_grid(spacing_mil, extent_mil)
}

#' Generate a Christmas-tree holdover reticle
#'
#' A generic widening tree: a centre mark, then `rows` rows below it. Row `n` has a hash on the
#' vertical line and dots at `+/- k * spread_step_mil` for `k = 1` to `n`, so the tree gets
#' wider with depth. The result is first focal plane.
#'
#' @inheritSection reticle_by_id Reticle description
#'
#' @param rows Number of rows below the centre, 1 or more (default 10).
#' @param row_spacing_mil Vertical distance between rows, in mil, above 0 (default 1). Row `n`
#'   is `n * row_spacing_mil` mil below the centre.
#' @param spread_step_mil Horizontal distance between windage dots in a row, in mil, above 0
#'   (default 0.5).
#' @return Named list (`ReticleDescription`).
#' @examples
#' tree <- reticle_tree(rows = 5, row_spacing_mil = 1, spread_step_mil = 0.5)
#' m <- reticle_scaled_marks(tree)
#' m[m$down_mil == 3, ]  # row 3: a hash and 3 dots each side, 0.5 mil apart
#' @export
reticle_tree <- function(rows = 10, row_spacing_mil = 1.0, spread_step_mil = 0.5) {
  rust_reticle_tree(rows, row_spacing_mil, spread_step_mil)
}

#' Generate a BDC reticle from `(range, drop_mil)` pairs
#'
#' Builds a bullet-drop-compensator ladder from drops you have already solved: one hash on the
#' vertical line per pair, labelled with its range (such as `"300 m"`), plus a centre mark. It
#' solves nothing itself, so the ladder is only right for the load, air and zero you used. The
#' result is first focal plane.
#'
#' @inheritSection reticle_by_id Reticle description
#'
#' @param drops Two columns, the first the range in metres (above 0) and the second the drop in
#'   mil (positive below the line of sight; it becomes `down_mil`). A `data.frame`, a numeric
#'   matrix with 2 columns, or a list of length-2 numeric pairs. At least one pair.
#' @return Named list (`ReticleDescription`).
#' @examples
#' # Drops in mil of a .308 175 gr load zeroed at 100 yd, solved with solve_trajectory()
#' drops <- data.frame(range_m = c(300, 400, 500, 600), drop_mil = c(1.62, 2.67, 3.85, 5.19))
#' bdc <- reticle_bdc_from_drops(drops)
#' cat(format_reticle_description(bdc))
#' @export
reticle_bdc_from_drops <- function(drops) {
  rust_reticle_bdc_from_drops(drops)
}

#' Validate a `ReticleDescription`
#'
#' Checks that a reticle has between 1 and 4096 marks, that every mark position is finite, and
#' that a second focal plane reticle has a `reference_magnification` above 0.
#'
#' @inheritSection reticle_by_id Reticle description
#'
#' @param reticle Named list (`ReticleDescription`), see "Reticle description". The fields
#'   `name`, `focal_plane`, `reference_magnification` and `marks` are required, and so are
#'   `down_mil` and `right_mil` in each mark.
#' @return `TRUE` if valid. An invalid reticle raises an error naming the problem.
#' @examples
#' validate_reticle(reticle_mil_dot())
#' # A reticle you build yourself: a second focal plane ladder, true at 10x
#' ladder <- list(
#'   name = "Ladder", focal_plane = "sfp", reference_magnification = 10,
#'   marks = list(list(down_mil = 0, right_mil = 0, kind = "center"),
#'                list(down_mil = 2, right_mil = 0, kind = "hash", label = "2 mil"))
#' )
#' validate_reticle(ladder)
#' ladder$reference_magnification <- 0
#' try(validate_reticle(ladder))
#' @export
validate_reticle <- function(reticle) {
  rust_reticle_validate(reticle)
}

#' Scale reticle marks for an explicit magnification (FFP or SFP)
#'
#' Gives the true angle each mark covers at a magnification. For a first focal plane reticle
#' the marks are unchanged. For a second focal plane reticle they are multiplied by
#' `reference_magnification / magnification`, so a 2 mil mark on a reticle true at 10x covers
#' 4 mil at 5x and 1 mil at 20x.
#'
#' @inheritSection reticle_by_id Reticle description
#'
#' @param reticle Named list (`ReticleDescription`), see "Reticle description".
#' @param magnification Scope magnification, no unit, above 0 (checked even for a first focal
#'   plane reticle, where it changes nothing). Default 10.
#' @return A `data.frame` with one row per mark, in the order of `reticle$marks`, and columns
#'   `down_mil` and `right_mil` (true mil from the centre; below and right are positive),
#'   `kind` and `label` (`""` when the mark has none).
#' @examples
#' # A mil-dot reticle in the second focal plane, true at 10x
#' sfp <- reticle_mil_dot(dots_per_side = 2)
#' sfp$focal_plane <- "sfp"
#' sfp$reference_magnification <- 10
#' reticle_scaled_marks(sfp, magnification = 10)
#' reticle_scaled_marks(sfp, magnification = 5)  # at 5x each mark covers twice the angle
#' @export
reticle_scaled_marks <- function(reticle, magnification = 10) {
  rust_reticle_scaled_marks(reticle, magnification)
}

#' Locate a `(drop_mil, wind_mil)` hold point within a reticle
#'
#' Shows where a firing solution lands in a reticle: which mark is nearest and whether the
#' hold has run off the marked part of the reticle. The hold itself is just your solution
#' carried through, because a hold is a true angle: you put the point `drop_mil` below and
#' `wind_mil` right of the centre on the target. For a second focal plane reticle the marks
#' are scaled to the magnification before the nearest one is found.
#'
#' @inheritSection reticle_by_id Reticle description
#'
#' @param drop_mil Required holdover in true mil, positive below the line of sight (the
#'   bullet's drop as an angle).
#' @param wind_mil Required wind hold in true mil, positive when the wind pushes the bullet to
#'   the right (so the hold point is right of the centre).
#' @param magnification Scope magnification, no unit, above 0 (default 10). It only changes the
#'   result for a second focal plane reticle.
#' @param reticle Named list (`ReticleDescription`), see "Reticle description".
#' @param format `NULL` (default) returns the list. `"table"` or `"json"` returns text.
#' @return With `format = NULL`, a named list:
#' * `down_mil`, `right_mil`: the hold point, true mil from the centre (equal to `drop_mil` and
#'   `wind_mil`).
#' * `nearest_mark`: the position of the nearest mark in `reticle$marks`, counted from ZERO.
#'   The mark itself is `reticle$marks[[nearest_mark + 1]]`.
#' * `nearest_mark_distance_mil`: distance from the hold point to that mark, true mil.
#' * `off_reticle`: `TRUE` if the hold lies outside the area covered by the marks, enlarged by
#'   20 percent of its width and height. If every mark has the same `right_mil` (a ladder with
#'   no windage marks), any wind hold counts as off the reticle.
#' * `mark_scale`: the factor applied to the marks: `reference_magnification / magnification`
#'   for second focal plane, exactly 1 for first.
#'
#' With `format` set, a character string.
#' @examples
#' # Hold 3.3 mil over, and 0.4 mil right for a wind that pushes the bullet right
#' r <- reticle_mil_dot()
#' h <- hold_point_in_reticle(drop_mil = 3.3, wind_mil = 0.4, reticle = r)
#' h$off_reticle
#' r$marks[[h$nearest_mark + 1]]$label  # the nearest mark
#' h$nearest_mark_distance_mil
#' cat(hold_point_in_reticle(3.3, 0.4, reticle = r, format = "table"))
#' @export
hold_point_in_reticle <- function(drop_mil, wind_mil, magnification = 10, reticle, format = NULL) {
  rust_hold_point_in_reticle(drop_mil, wind_mil, magnification, reticle, format)
}

#' Format a `ReticleDescription` as table or JSON text
#'
#' @inheritSection reticle_by_id Reticle description
#'
#' @param reticle Named list (`ReticleDescription`), see "Reticle description".
#' @param format `"table"` (default; one line per mark with its kind, down and right in mil, and
#'   label) or `"json"`.
#' @return A character scalar with the text.
#' @examples
#' r <- reticle_mil_dot(dots_per_side = 2)
#' cat(format_reticle_description(r))
#' cat(format_reticle_description(r, format = "json"))
#' @export
format_reticle_description <- function(reticle, format = c("table", "json")) {
  format <- match.arg(format)
  rust_format_reticle_description(reticle, format)
}

#' Import a Ventum JSON reticle specification
#'
#' Reads a reticle drawn in the Ventum tool and turns it into a `ReticleDescription` that the
#' other reticle functions accept. Nothing is dropped silently: whatever could not become a
#' mark is counted in the report.
#'
#' @inheritSection reticle_by_id Reticle description
#'
#' @section Ventum fields:
#' `json` is one JSON object with these keys, all optional:
#' * `name`: text.
#' * `plane`: `"ffp"` (default) or `"sfp"`.
#' * `ref_magnification`: number, default 1. Used only for `"sfp"`.
#' * `unit`: `"mil"` (default) or `"moa"`. Every coordinate is in this unit; MOA is converted
#'   to mil at 0.2908882 mil per MOA.
#' * `spec`: a list of drawing elements (or a string holding that list). Positions are `x`,
#'   positive to the right, and `y`, positive downward, from the centre, so no sign change is
#'   needed. A `dot` becomes a `"dot"` mark and a `tick` a `"hash"` mark. A `text` element near
#'   a mark (within 1 mil) becomes that mark's label. `line`, `circle`, `rect`, `grid` and any
#'   other element are decoration and are dropped. A circle with a start and end angle is
#'   counted as `"arc"`.
#'
#' @param json JSON string (or pass `file` to read from disk).
#' @param file Optional path to a Ventum JSON reticle file. When given, it is used instead of
#'   `json`.
#' @return A named list:
#' * `reticle`: the `ReticleDescription` (marks in mil from the centre).
#' * `report`: list of `is_empty` (`TRUE` if nothing was dropped), `tally` (text such as
#'   `"arc x1, line x3"`, `""` if nothing was dropped) and `dropped_element_types` (a
#'   `data.frame` with columns `element_type` and `count`).
#' @seealso [import_reticle_document()]
#' @examples
#' json <- '{"name": "Ladder", "plane": "ffp", "unit": "mil", "spec": [
#'   {"type": "tick", "x": 0, "y": 2}, {"type": "text", "x": 0.6, "y": 2, "text": "2"},
#'   {"type": "tick", "x": 0, "y": 4}, {"type": "text", "x": 0.6, "y": 4, "text": "4"},
#'   {"type": "line", "x1": -10, "y1": 0, "x2": 10, "y2": 0}]}'
#' v <- import_ventum_reticle(json)
#' cat(format_reticle_description(v$reticle))
#' v$report$tally  # the line is decoration, so it was dropped
#' # From a file
#' f <- tempfile(fileext = ".json")
#' writeLines(json, f)
#' length(import_ventum_reticle(file = f)$reticle$marks)
#' unlink(f)
#' @export
import_ventum_reticle <- function(json = NULL, file = NULL) {
  if (!is.null(file)) {
    json <- paste(readLines(file, warn = FALSE), collapse = "\n")
  }
  rust_import_ventum_reticle(json)
}

#' Import a third-party `.reticle` XML drawing document
#'
#' Reads a `.reticle` XML drawing and turns it into a `ReticleDescription`. Only the `<bdc>`
#' entries become marks (as `"hash"` marks with no label). Everything under `<elements>`
#' (lines, circles, rectangles, paths) is the picture, not an aiming point, so it is dropped
#' and counted in the report. Windage marks are normally drawn as lines, so an imported
#' reticle usually has marks on the vertical line only.
#'
#' @inheritSection reticle_by_id Reticle description
#'
#' @section Document details:
#' Every value in the file carries its unit as a suffix, such as `"96moa"` or `"1.5mil"`
#' (`mil`, `mils`, `mrad` and `moa` are read); a value with no suffix is an error. In the file
#' `position-y` is positive UP, and the importer flips it so that `down_mil` is positive below
#' the centre. The format has no focal plane, so the result is always `"ffp"` with
#' `reference_magnification` 1. If the real reticle is `"sfp"`, set both fields yourself
#' before using it.
#'
#' @param xml XML string (or pass `file` to read from disk).
#' @param file Optional path to a `.reticle` XML file. When given, it is used instead of `xml`.
#' @return A named list:
#' * `reticle`: the `ReticleDescription`.
#' * `report`: list of `drawing_elements_dropped` (number of drawing tags skipped),
#'   `dropped_element_tags` (a `data.frame` with columns `tag` and `count`), `canvas_mil`
#'   (`list(width_mil, height_mil)`, the drawing's extent, or `NULL`) and `zero_in_canvas_mil`
#'   (`list(x_mil, y_mil)`, where the centre sits in that canvas measured from its top-left, or
#'   `NULL`). The canvas values are for drawing only and do not move any mark.
#' @seealso [import_ventum_reticle()]
#' @examples
#' xml <- '<?xml version="1.0" encoding="utf-8"?>
#' <reticle name="Ladder MOA" size-x="40moa" size-y="40moa" zero-x="20moa" zero-y="20moa">
#'   <elements>
#'     <reticle-line start-x="0moa" start-y="0moa" end-x="0moa" end-y="-9moa" line-width="0.2moa" />
#'   </elements>
#'   <bdc>
#'     <bdc position-x="0moa" position-y="-2moa" />
#'     <bdc position-x="0moa" position-y="-5moa" />
#'   </bdc>
#' </reticle>'
#' d <- import_reticle_document(xml)
#' # The two <bdc> holds, 2 and 5 MOA below the centre, now in mil
#' vapply(d$reticle$marks, function(m) m$down_mil, numeric(1))
#' d$report$dropped_element_tags
#' @export
import_reticle_document <- function(xml = NULL, file = NULL) {
  if (!is.null(file)) {
    xml <- paste(readLines(file, warn = FALSE), collapse = "\n")
  }
  rust_import_reticle_document(xml)
}
