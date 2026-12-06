#' Angular conversion factor for a click base unit (`mil`, `moa`, `smoa`)
#'
#' @param base One of `"mil"`, `"moa"`, `"smoa"`.
#' @return Numeric scalar conversion factor.
#' @export
adjustment_factor <- function(base = c("mil", "moa", "smoa")) {
  base <- match.arg(base)
  rust_adjustment_factor(base)
}

#' Parse a turret click graduation specification (e.g. `"0.1mil"`, `"0.25moa"`, `"1/8moa"`)
#'
#' @param spec Click graduation string.
#' @return Named list with `size`, `base`, and `size_mil`.
#' @export
parse_click_value <- function(spec) {
  rust_parse_click_value(spec)
}

#' Quantize an angular correction onto a turret click detent lattice
#'
#' @param angle Angle in the click's own base unit.
#' @param click_spec Click graduation string (e.g. `"0.1mil"`).
#' @return Named list with `clicks` and `residual`.
#' @export
quantize_angle <- function(angle, click_spec = "0.1mil") {
  rust_quantize_angle(angle, click_spec)
}

#' Compute whole turret clicks for a linear drop at a range
#'
#' @param drop_yd Linear drop (in the same length unit as `range_yd`).
#' @param range_yd Range (same length unit as `drop_yd`).
#' @param click_spec Click graduation string.
#' @return Signed click count.
#' @export
clicks_for <- function(drop_yd, range_yd, click_spec = "0.1mil") {
  rust_clicks_for(drop_yd, range_yd, click_spec)
}

#' Convert linear drop and range into angular turret adjustment (vectorized)
#'
#' @param drop_yd Numeric vector of drops (same unit as `range_yd`).
#' @param range_yd Numeric vector of ranges.
#' @param unit One of `"mil"`, `"moa"`, `"smoa"`, `"iphy"`.
#' @return Numeric vector of angular adjustments.
#' @export
drop_to_adjustment <- function(drop_yd, range_yd, unit = c("mil", "moa", "smoa", "iphy")) {
  unit <- match.arg(unit)
  rust_drop_to_adjustment(as.double(drop_yd), as.double(range_yd), unit)
}

#' Format an angular or quantized-click adjustment with optional bias and tracking CF
#'
#' @param drop_yd Linear drop (same unit as `range_yd`).
#' @param range_yd Range.
#' @param unit One of `"mil"`, `"moa"`, `"smoa"`, `"iphy"`, `"clicks"`.
#' @param click_spec Optional click graduation string (required for quantized clicks).
#' @param bias_mil Optional zero-set angular bias in MIL.
#' @param cf Tracking correction factor (default `1.0`).
#' @return Named list with `value`, `unit_label`, and `quantized`.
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
#' @param value Numeric scalar tracking CF.
#' @return Logical scalar.
#' @export
tracking_cf_in_range <- function(value) {
  rust_tracking_cf_in_range(value)
}

#' Compute zero-banner dial readouts `(moa, mil)` adjusted by elevation CF
#'
#' @param angle_deg Zero angle in degrees.
#' @param angle_rad Zero angle in radians.
#' @param elevation_cf Elevation tracking correction factor.
#' @return Named list with `moa` and `mil`.
#' @export
zero_banner_dial_values <- function(angle_deg, angle_rad = angle_deg * pi / 180, elevation_cf = 1.0) {
  rust_zero_banner_dial_values(angle_deg, angle_rad, elevation_cf)
}

#' Validate an `OpticProfile` configuration
#'
#' @param optic Named list matching `OpticProfile`.
#' @return `TRUE` if valid; raises an error otherwise.
#' @export
validate_optic <- function(optic) {
  rust_optic_validate(optic)
}

#' Compute turret revolution annotation `(revolution, remainder_clicks)`
#'
#' @param clicks_from_zero Signed clicks from zero.
#' @param clicks_per_rev Clicks per turret revolution.
#' @return Named list with `revolution` and `remainder_clicks`, or `NULL`.
#' @export
revolution_annotation <- function(clicks_from_zero, clicks_per_rev) {
  rust_optic_revolution_annotation(clicks_from_zero, clicks_per_rev)
}

#' Plan dial, hold, or hybrid engagement corrections for an optic
#'
#' @param correction Named list `list(elevation_mil = ..., windage_mil = ...)`.
#' @param optic Named list matching `OpticProfile`.
#' @param range_m Target range (m).
#' @param elevation_cf Elevation tracking CF (default `1.0`).
#' @param windage_cf Windage tracking CF (default `1.0`).
#' @param preferences Optional `Preferences` list: `prefer_hold` (logical) and `max_hold_mil`.
#' @return Named list (`DialPlanReportV1`).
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
#' @return A `data.frame` with columns `id`, `display_name`, `source`, `notes`.
#' @export
reticle_catalog <- function() {
  rust_reticle_catalog()
}

#' Fetch a built-in reticle description by catalog ID
#'
#' @param id Catalog ID (see [reticle_catalog()]).
#' @return Named list (`ReticleDescription`).
#' @export
reticle_by_id <- function(id) {
  rust_reticle_by_id(id)
}

#' Generate a standard parametric mil-dot reticle
#'
#' @param dots_per_side Number of mil dots per side (default `5`).
#' @return Named list (`ReticleDescription`).
#' @export
reticle_mil_dot <- function(dots_per_side = 5) {
  rust_reticle_mil_dot(dots_per_side)
}

#' Generate a uniform MIL hash grid reticle
#'
#' @param spacing_mil Mark spacing in MIL.
#' @param extent_mil Maximum extent in MIL.
#' @return Named list (`ReticleDescription`).
#' @export
reticle_mil_grid <- function(spacing_mil = 0.5, extent_mil = 10.0) {
  rust_reticle_mil_grid(spacing_mil, extent_mil)
}

#' Generate a Christmas-tree holdover reticle
#'
#' @param rows Number of elevation rows.
#' @param row_spacing_mil Vertical spacing between rows (MIL).
#' @param spread_step_mil Horizontal windage hash spacing (MIL).
#' @return Named list (`ReticleDescription`).
#' @export
reticle_tree <- function(rows = 10, row_spacing_mil = 1.0, spread_step_mil = 0.5) {
  rust_reticle_tree(rows, row_spacing_mil, spread_step_mil)
}

#' Generate a BDC reticle from `(range, drop_mil)` pairs
#'
#' @param drops 2-column `data.frame`, matrix, or list of `(range, drop_mil)`.
#' @return Named list (`ReticleDescription`).
#' @export
reticle_bdc_from_drops <- function(drops) {
  rust_reticle_bdc_from_drops(drops)
}

#' Validate a `ReticleDescription`
#'
#' @param reticle Named list (`ReticleDescription`).
#' @return `TRUE` if valid; raises an error otherwise.
#' @export
validate_reticle <- function(reticle) {
  rust_reticle_validate(reticle)
}

#' Scale reticle marks for an explicit magnification (FFP or SFP)
#'
#' @param reticle Named list (`ReticleDescription`).
#' @param magnification Scope magnification.
#' @return A `data.frame` with columns `down_mil`, `right_mil`, `kind`, `label`.
#' @export
reticle_scaled_marks <- function(reticle, magnification = 10) {
  rust_reticle_scaled_marks(reticle, magnification)
}

#' Locate a `(drop_mil, wind_mil)` hold point within a reticle
#'
#' @param drop_mil Required holdover (MIL, positive down).
#' @param wind_mil Required wind hold (MIL, positive right).
#' @param magnification Scope magnification.
#' @param reticle Named list (`ReticleDescription`).
#' @param format Optional text format (`NULL` for structured list, or `"table"` / `"json"`).
#' @return Named list (`ReticleHold`) or formatted string.
#' @export
hold_point_in_reticle <- function(drop_mil, wind_mil, magnification = 10, reticle, format = NULL) {
  rust_hold_point_in_reticle(drop_mil, wind_mil, magnification, reticle, format)
}

#' Format a `ReticleDescription` as table or JSON text
#'
#' @param reticle Named list (`ReticleDescription`).
#' @param format `"table"` or `"json"`.
#' @return Character scalar.
#' @export
format_reticle_description <- function(reticle, format = c("table", "json")) {
  format <- match.arg(format)
  rust_format_reticle_description(reticle, format)
}

#' Import a Ventum JSON reticle specification
#'
#' @param json JSON string (or pass `file` to read from disk).
#' @param file Optional path to a Ventum JSON reticle file.
#' @return Named list with `reticle` (`ReticleDescription`) and `report`.
#' @export
import_ventum_reticle <- function(json = NULL, file = NULL) {
  if (!is.null(file)) {
    json <- paste(readLines(file, warn = FALSE), collapse = "\n")
  }
  rust_import_ventum_reticle(json)
}

#' Import a third-party `.reticle` XML drawing document
#'
#' @param xml XML string (or pass `file` to read from disk).
#' @param file Optional path to a `.reticle` XML file.
#' @return Named list with `reticle` (`ReticleDescription`) and `report`.
#' @export
import_reticle_document <- function(xml = NULL, file = NULL) {
  if (!is.null(file)) {
    xml <- paste(readLines(file, warn = FALSE), collapse = "\n")
  }
  rust_import_reticle_document(xml)
}
