#' Construct a custom or reference `DragTable` handle
#'
#' @param mach Numeric vector of Mach numbers (when constructing directly).
#' @param cd Numeric vector of drag coefficients (when constructing directly).
#' @param csv Optional CSV string with Mach/Cd columns.
#' @param file Optional file path to load a drag table from.
#' @param reference Optional built-in reference drag model (`"G1"`, `"G7"`, etc.).
#' @return An opaque handle of class `"DragTableHandle"`.
#' @export
drag_table <- function(mach = NULL,
                       cd = NULL,
                       csv = NULL,
                       file = NULL,
                       reference = NULL) {
  if (!is.null(reference)) {
    return(DragTableHandle$from_reference(reference))
  }
  if (!is.null(file)) {
    return(DragTableHandle$from_file(file))
  }
  if (!is.null(csv)) {
    return(DragTableHandle$from_csv_str(csv))
  }
  DragTableHandle$new(as.double(mach), as.double(cd))
}

#' Evaluate standard reference drag coefficient Cd(Mach) (vectorized)
#'
#' @param mach Numeric vector of Mach numbers.
#' @param drag_model One of `"G1"`, `"G2"`, `"G5"`, `"G6"`, `"G7"`, `"G8"`,
#'   `"GI"`, `"GS"`, `"RA4"`.
#' @return Numeric vector of drag coefficients.
#' @export
drag_coefficient <- function(mach, drag_model = "G7") {
  rust_drag_coefficient(as.double(mach), drag_model)
}

#' Evaluate drag coefficient with optional transonic and Reynolds corrections
#'
#' @param mach Numeric vector of Mach numbers.
#' @param drag_model Drag model string.
#' @param apply_transonic_correction Logical; kept for compatibility. It has no effect on the
#'   reference G tables, which already include transonic drag (the engine does not add it a
#'   second time, MBA-1155).
#' @param apply_reynolds_correction Logical; include low-Reynolds correction.
#' @param projectile_shape Optional shape (`"spitzer"`, `"round_nose"`, `"flat_base"`, `"boat_tail"`).
#' @param caliber_in Optional bullet diameter in inches.
#' @param weight_grains Optional bullet weight in grains.
#' @param velocity_mps Optional velocity in m/s (for Reynolds calculation).
#' @param air_density_kg_m3 Optional air density in kg/m^3.
#' @param temperature_c Optional temperature in Celsius.
#' @return Numeric vector of corrected drag coefficients.
#' @export
drag_coefficient_full <- function(mach,
                                  drag_model = "G7",
                                  apply_transonic_correction = FALSE,
                                  apply_reynolds_correction = FALSE,
                                  projectile_shape = NULL,
                                  caliber_in = NULL,
                                  weight_grains = NULL,
                                  velocity_mps = NULL,
                                  air_density_kg_m3 = NULL,
                                  temperature_c = NULL) {
  rust_drag_coefficient_full(
    as.double(mach), drag_model,
    isTRUE(apply_transonic_correction), isTRUE(apply_reynolds_correction),
    projectile_shape, caliber_in, weight_grains, velocity_mps,
    air_density_kg_m3, temperature_c
  )
}

#' Retrieve a built-in reference `(mach, cd)` drag table as a `data.frame`
#'
#' @param drag_model Drag model string (`"G1"`, `"G7"`, etc.).
#' @return A `data.frame` with columns `mach` and `cd`.
#' @export
reference_drag_table <- function(drag_model = "G7") {
  rust_reference_drag_table(drag_model)
}

#' Format a built-in reference drag curve as table, CSV, or JSON text
#'
#' @param drag_model Drag model string.
#' @param format One of `"table"`, `"csv"`, `"json"`.
#' @return Character scalar.
#' @export
format_reference_drag_curve <- function(drag_model = "G7", format = c("table", "csv", "json")) {
  format <- match.arg(format)
  rust_format_reference_drag_curve(drag_model, format)
}

#' Parse a `.drg` Doppler drag-curve text file or string
#'
#' @param text `.drg` file contents as a string (or set `file` to read from disk).
#' @param file Optional path to a `.drg` file.
#' @return Named list with `name` and `points` (`data.frame(mach, cd)`).
#' @export
parse_drg <- function(text = NULL, file = NULL) {
  if (!is.null(file)) {
    text <- paste(readLines(file, warn = FALSE), collapse = "\n")
  }
  rust_parse_drg(text)
}

#' Detect whether text looks like a `.drg` Doppler drag file
#'
#' @param text Character scalar.
#' @return Logical scalar.
#' @export
looks_like_drg <- function(text) {
  rust_looks_like_drg(text)
}

#' Transonic wave-drag rise factor vs. Mach (vectorized)
#'
#' @param mach Numeric vector of Mach numbers.
#' @param shape Projectile shape (`"spitzer"`, `"boat_tail"`, `"flat_base"`, `"round_nose"`).
#' @return Numeric vector of transonic drag rise factors.
#' @export
transonic_drag_rise <- function(mach, shape = "boat_tail") {
  rust_transonic_drag_rise(as.double(mach), shape)
}

#' Apply transonic wave-drag correction to base Cd (vectorized)
#'
#' @param mach Numeric vector of Mach numbers.
#' @param base_cd Numeric vector of base drag coefficients.
#' @param shape Projectile shape string.
#' @param include_wave_drag Logical; add the wave-drag rise. A raw primitive: a `base_cd` read
#'   from a reference G table (e.g. [drag_coefficient()]) already includes transonic drag, so
#'   adding wave drag to it counts it twice.
#' @return Numeric vector of corrected drag coefficients.
#' @export
transonic_correction <- function(mach, base_cd, shape = "boat_tail", include_wave_drag = TRUE) {
  rust_transonic_correction(as.double(mach), as.double(base_cd), shape, isTRUE(include_wave_drag))
}

#' Infer projectile shape from model name, caliber, weight, and drag model
#'
#' @param bullet_model Optional bullet model name.
#' @param caliber_in Bullet diameter (inches).
#' @param weight_grains Bullet mass (grains).
#' @param drag_model Drag model string.
#' @return Character scalar shape name.
#' @export
resolve_projectile_shape <- function(bullet_model = NULL,
                                     caliber_in = 0.308,
                                     weight_grains = 168,
                                     drag_model = "G7") {
  rust_resolve_projectile_shape(bullet_model, caliber_in, weight_grains, drag_model)
}

#' Apply low-Reynolds-number drag correction
#'
#' @param base_cd Base drag coefficient.
#' @param velocity_mps Velocity (m/s).
#' @param diameter_inches Projectile diameter (inches).
#' @param air_density_kg_m3 Air density (kg/m^3).
#' @param temperature_c Ambient temperature (C).
#' @param mach Mach number.
#' @return Corrected drag coefficient.
#' @export
apply_reynolds_correction <- function(base_cd,
                                      velocity_mps,
                                      diameter_inches,
                                      air_density_kg_m3,
                                      temperature_c,
                                      mach) {
  rust_apply_reynolds_correction(
    base_cd, velocity_mps, diameter_inches, air_density_kg_m3, temperature_c, mach
  )
}

#' Get legacy default form factor by bullet name and drag model
#'
#' @param bullet_name Bullet name string.
#' @param drag_model Drag model string.
#' @return Numeric form factor.
#' @export
default_form_factor <- function(bullet_name, drag_model = "G1") {
  rust_get_default_form_factor(bullet_name, drag_model)
}

#' Apply form factor to a base drag coefficient
#'
#' @param cd_base Base drag coefficient.
#' @param bullet_name Optional bullet name string.
#' @param drag_model Drag model string.
#' @param use_form_factor Logical.
#' @return Adjusted drag coefficient.
#' @export
apply_form_factor <- function(cd_base, bullet_name = NULL, drag_model = "G1", use_form_factor = TRUE) {
  rust_apply_form_factor_to_drag(cd_base, bullet_name, drag_model, isTRUE(use_form_factor))
}

#' Convert a scalar BC between drag-model families at a given Mach number
#'
#' @param source_bc Source ballistic coefficient.
#' @param source_model Source drag model (e.g. `"G1"`).
#' @param target_model Target drag model (e.g. `"G7"`).
#' @param mach Mach number.
#' @return Named list (`ScalarBcConversionV1`).
#' @export
convert_bc_at_mach <- function(source_bc, source_model = "G1", target_model = "G7", mach = 2.0) {
  rust_convert_bc_at_mach(source_bc, source_model, target_model, mach)
}

#' Convert a scalar BC between drag-model families at a given velocity (fps)
#'
#' @param source_bc Source ballistic coefficient.
#' @param source_model Source drag model.
#' @param target_model Target drag model.
#' @param velocity_fps Velocity in feet per second.
#' @param speed_of_sound_fps Speed of sound in feet per second (default ICAO standard,
#'   `340.29 / 0.3048`, about 1116.437 fps, as the CLI's `bc-convert`).
#' @return Named list (`ScalarBcConversionV1`).
#' @export
convert_bc_at_velocity <- function(source_bc,
                                   source_model = "G1",
                                   target_model = "G7",
                                   velocity_fps = 2650,
                                   speed_of_sound_fps = 340.29 / 0.3048) {
  rust_convert_bc_at_velocity(source_bc, source_model, target_model, velocity_fps, speed_of_sound_fps)
}

#' Convert velocity-banded BC segments between reference drag families
#'
#' @param segments A `data.frame` or list of `{velocity_min, velocity_max, bc_value}`.
#' @param source_model Source drag model.
#' @param target_model Target drag model.
#' @param speed_of_sound_fps Speed of sound in fps.
#' @return Named list (`BandedBcConversionV1`).
#' @export
convert_bc_segments <- function(segments,
                                source_model = "G1",
                                target_model = "G7",
                                speed_of_sound_fps = 340.29 / 0.3048) {
  rust_convert_bc_segments(segments, source_model, target_model, speed_of_sound_fps)
}

#' Recommend the best-fitting reference drag family for velocity-banded BC segments
#'
#' @param segments Velocity-banded BC segments `data.frame`/list.
#' @param source_model Source drag model.
#' @param candidates Character vector of candidate drag models.
#' @param speed_of_sound_fps Speed of sound in fps.
#' @return Named list (`BcFamilyRecommendationV1`).
#' @export
recommend_bc_family <- function(segments,
                                source_model = "G1",
                                candidates = c("G1", "G7", "G8"),
                                speed_of_sound_fps = 340.29 / 0.3048) {
  rust_recommend_bc_family(segments, source_model, as.character(candidates), speed_of_sound_fps)
}

#' Convert and analyze velocity-banded BC segments with family recommendation
#'
#' @param segments Velocity-banded BC segments `data.frame`/list.
#' @param source_model Source drag model.
#' @param target_model Target drag model.
#' @param candidates Character vector of candidate drag models.
#' @param speed_of_sound_fps Speed of sound in fps.
#' @param format Optional output format (`NULL` for list, or `"table"`, `"csv"`, `"json"`).
#' @return Named list (`BcSegmentAnalysisV1`) or formatted string.
#' @export
analyze_bc_segments <- function(segments,
                                source_model = "G1",
                                target_model = "G7",
                                candidates = c("G1", "G7", "G8"),
                                speed_of_sound_fps = 340.29 / 0.3048,
                                format = NULL) {
  rust_analyze_bc_segments(
    segments, source_model, target_model, as.character(candidates), speed_of_sound_fps, format
  )
}

#' Empirically estimate velocity-banded BC segments from bullet characteristics
#'
#' @param base_bc Nominal BC.
#' @param caliber_in Bullet diameter (inches).
#' @param weight_grains Bullet mass (grains).
#' @param model Bullet model string (e.g. `"ELD-M"`, `"SMK"`).
#' @param drag_model Drag model string (e.g. `"G7"`).
#' @return A `data.frame` with columns `velocity_min`, `velocity_max`, `bc_value`.
#' @export
estimate_bc_segments <- function(base_bc,
                                 caliber_in = 0.308,
                                 weight_grains = 168,
                                 model = "Match",
                                 drag_model = "G7") {
  rust_estimate_bc_segments(base_bc, caliber_in, weight_grains, model, drag_model)
}

#' Identify bullet type classification, sectional density, and degradation factors
#'
#' @param model Bullet model string.
#' @param weight_grains Bullet weight (grains).
#' @param caliber_in Bullet diameter (inches).
#' @param bc_value Optional BC value.
#' @param drag_model Drag model string.
#' @return Named list with `bullet_type`, `sectional_density`, `drop`, `transition_curve`.
#' @export
identify_bullet_type <- function(model = "Match",
                                 weight_grains = 168,
                                 caliber_in = 0.308,
                                 bc_value = NULL,
                                 drag_model = "G7") {
  rust_identify_bullet_type(model, weight_grains, caliber_in, bc_value, drag_model)
}

#' Predict empirical BC degradation cluster and optional velocity-adjusted BC
#'
#' @param caliber_in Bullet diameter (inches).
#' @param weight_grains Bullet mass (grains).
#' @param bc Nominal ballistic coefficient.
#' @param drag_model Drag model string (any case).
#' @param velocity_fps Optional velocity (fps) to compute multiplier & corrected BC.
#' @return Named list with `cluster_id`, `cluster_name`, `multiplier`, `corrected_bc`. The
#'   correction is G7-only (its velocity ladders are G7-derived): for any other drag model the
#'   BC comes back unchanged and `multiplier` is 1.
#' @export
cluster_bc_predict <- function(caliber_in,
                               weight_grains,
                               bc,
                               drag_model = "G1",
                               velocity_fps = NULL) {
  rust_cluster_bc_predict(caliber_in, weight_grains, bc, drag_model, velocity_fps)
}

#' Load a legacy offline binary BC correction table (`BcCorrectionTable`)
#'
#' @param path File path to the binary BC table.
#' @return An opaque handle of class `"BcTableHandle"`.
#' @export
bc_table_load <- function(path) {
  BcTableHandle$load(path)
}

#' Load a caliber-specific 5D ML BC table (`Bc5dTable`) from disk
#'
#' @param path File path to a `.bin` / `.bc5d` table file.
#' @param verified Logical; use verified path cache (`bc_table_5d::path_cache`).
#' @param caliber_in Optional expected caliber in inches (used when `verified = TRUE`).
#' @return An opaque handle of class `"Bc5dTableHandle"`.
#' @export
bc5d_table_load <- function(path, verified = FALSE, caliber_in = NULL) {
  if (isTRUE(verified)) {
    Bc5dTableHandle$load_verified(path, caliber_in)
  } else {
    Bc5dTableHandle$load(path)
  }
}

#' Parse a 5D ML BC table (`Bc5dTable`) from raw bytes
#'
#' @param bytes An R `raw` vector.
#' @return An opaque handle of class `"Bc5dTableHandle"`.
#' @export
bc5d_table_from_bytes <- function(bytes) {
  Bc5dTableHandle$from_bytes(bytes)
}

#' Create a directory-backed 5D BC table manager (`Bc5dTableManager`)
#'
#' @param table_dir Optional directory containing caliber-specific 5D BC tables
#'   (if `NULL`, creates an empty manager).
#' @return An opaque handle of class `"Bc5dManagerHandle"`.
#' @export
bc5d_manager <- function(table_dir = NULL) {
  if (is.null(table_dir)) {
    Bc5dManagerHandle$empty()
  } else {
    Bc5dManagerHandle$new(table_dir)
  }
}

#' Convert a caliber in inches to its integer 5D table key
#'
#' @param caliber_in Caliber in inches (e.g. `0.308`).
#' @return Integer caliber key.
#' @export
bc5d_caliber_to_key <- function(caliber_in) {
  rust_bc5d_caliber_to_key(caliber_in)
}
