#' Construct a custom or reference `DragTable` handle
#'
#' A drag table is a curve of drag coefficient (Cd, no unit; lower means less air drag) against
#' Mach number (speed divided by the speed of sound). Give ONE source. If several are given the
#' first that applies is used, in this order: `reference`, `file`, `csv`, then `mach` with `cd`.
#'
#' @param mach Numeric vector of Mach numbers (when constructing directly). Needs at least 2
#'   points, finite, 0 or more, and strictly increasing.
#' @param cd Numeric vector of drag coefficients (when constructing directly), the same length
#'   as `mach`, all above 0.
#' @param csv Optional CSV text with two columns, `mach,cd`, one point per line. Blank lines and
#'   lines starting with `#` are ignored, and one header row (such as `mach,cd`) is skipped.
#' @param file Optional path to a text file in the same two-column format as `csv`.
#' @param reference Optional built-in reference drag model: `"G1"`, `"G2"`, `"G5"`, `"G6"`,
#'   `"G7"`, `"G8"`, `"GI"`, `"GS"` or `"RA4"` (any case).
#' @return A handle of class `"DragTableHandle"`. Call its methods with `$`:
#'   * `interpolate(mach)`: drag coefficient at each Mach number in the numeric vector `mach`
#'     (no unit). It interpolates in a straight line between points and holds the first or last
#'     value outside the table's Mach range. `NA` gives `NA`.
#'   * `as_data_frame()`: the table as a `data.frame` with columns `mach` and `cd`.
#'   Pass the handle itself, or that data frame, wherever a custom drag table is accepted, for
#'   example `custom_drag_table` in [ballistic_inputs()] or [compute_wez()] (0.52.0 refused the
#'   handle). A custom table replaces the drag model and the BC: its Cd is your bullet's own
#'   drag.
#' @examples
#' # A built-in reference curve
#' g7 <- drag_table(reference = "G7")
#' g7$interpolate(c(0.9, 1.0, 2.0))   # Cd at Mach 0.9, 1 and 2
#'
#' # Your bullet's own curve, e.g. measured by Doppler radar: Cd at each Mach number
#' mine <- drag_table(mach = c(0.5, 0.9, 1.0, 1.2, 2.0, 2.5, 3.0),
#'                    cd   = c(0.125, 0.150, 0.375, 0.395, 0.305, 0.275, 0.250))
#' mine$interpolate(2650 / 1116.437)  # Cd at the muzzle, 2650 ft/s in standard air
#'
#' # Fly it: pass the data frame as custom_drag_table (no BC is needed)
#' load <- ballistic_inputs(bullet_mass = 175, muzzle_velocity = 2650,      # gr, ft/s
#'                          bullet_diameter = 0.308, sight_height = 1.5,    # in, in
#'                          target_distance = 100,                          # zero, yd
#'                          custom_drag_table = mine$as_data_frame())
#' tr <- solve_trajectory(load, max_range = 600, units = "imperial", auto_zero = TRUE)
#' tail(tr$points[, c("x", "drop", "velocity_magnitude")], 1)  # yd, in, ft/s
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
#' @param mach Numeric vector of Mach numbers (speed divided by the speed of sound). Outside the
#'   table's range the first or last value is held.
#' @param drag_model One of `"G1"`, `"G2"`, `"G5"`, `"G6"`, `"G7"`, `"G8"`,
#'   `"GI"`, `"GS"`, `"RA4"` (any case).
#' @return Numeric vector of drag coefficients (no unit), one per `mach`. `NA` gives `NA`.
#' @examples
#' mach <- c(0.8, 1.0, 1.2, 2650 / 1116.437)   # the last is 2650 ft/s in standard air
#' drag_coefficient(mach, drag_model = "G7")
#' drag_coefficient(mach, drag_model = "G1")
#' @export
drag_coefficient <- function(mach, drag_model = "G7") {
  rust_drag_coefficient(as.double(mach), drag_model)
}

#' Evaluate drag coefficient with optional transonic and Reynolds corrections
#'
#' The Reynolds correction only changes anything for slow, low-Reynolds-number flow (Reynolds
#' number below 10,000). For the normal speeds of a bullet it leaves the table value unchanged.
#' It is only tried when `mach` is below 1 and ALL of `caliber_in`, `velocity_mps`,
#' `air_density_kg_m3` and `temperature_c` are given.
#'
#' @param mach Numeric vector of Mach numbers.
#' @param drag_model Drag model string: `"G1"`, `"G2"`, `"G5"`, `"G6"`, `"G7"`, `"G8"`, `"GI"`,
#'   `"GS"` or `"RA4"`.
#' @param apply_transonic_correction Logical; kept for compatibility. It has no effect on the
#'   reference G tables, which already include transonic drag (the engine does not add it a
#'   second time, MBA-1155).
#' @param apply_reynolds_correction Logical; include low-Reynolds correction.
#' @param projectile_shape Optional shape (`"spitzer"`, `"round_nose"`, `"flat_base"`, `"boat_tail"`).
#'   Only used with the transonic correction, which has no effect on the G tables.
#' @param caliber_in Optional bullet diameter, in inches.
#' @param weight_grains Optional bullet weight, in grains.
#' @param velocity_mps Optional velocity, in m/s (for the Reynolds calculation). The one value
#'   `mach` does not carry; it is a single number applied to every `mach`.
#' @param air_density_kg_m3 Optional air density, in kg/m^3.
#' @param temperature_c Optional temperature, in degrees Celsius.
#' @return Numeric vector of corrected drag coefficients (no unit), one per `mach`.
#' @examples
#' mach <- c(0.8, 1.0, 2.0)
#' # At a bullet's speeds both corrections leave the G7 table unchanged
#' drag_coefficient_full(mach, drag_model = "G7", apply_transonic_correction = TRUE,
#'                       projectile_shape = "boat_tail")
#' drag_coefficient(mach, drag_model = "G7")
#'
#' # The Reynolds correction only acts on very slow flow: here 1 m/s
#' drag_coefficient_full(0.003, drag_model = "G7", apply_reynolds_correction = TRUE,
#'                       caliber_in = 0.308, velocity_mps = 1,
#'                       air_density_kg_m3 = 1.225, temperature_c = 15)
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
#' @param drag_model Drag model string: `"G1"`, `"G2"`, `"G5"`, `"G6"`, `"G7"`, `"G8"`, `"GI"`,
#'   `"GS"` or `"RA4"` (any case).
#' @return A `data.frame` with columns `mach` (Mach number) and `cd` (drag coefficient, no
#'   unit), one row per table point, in increasing Mach order.
#' @examples
#' g7 <- reference_drag_table("G7")
#' nrow(g7)
#' g7[g7$mach >= 0.9 & g7$mach <= 1.2, ]   # the transonic rise
#' plot(g7$mach, g7$cd, type = "l", xlab = "Mach", ylab = "Cd")
#' @export
reference_drag_table <- function(drag_model = "G7") {
  rust_reference_drag_table(drag_model)
}

#' Format a built-in reference drag curve as table, CSV, or JSON text
#'
#' @param drag_model Drag model string: `"G1"`, `"G2"`, `"G5"`, `"G6"`, `"G7"`, `"G8"`, `"GI"`,
#'   `"GS"` or `"RA4"`.
#' @param format One of `"table"` (a readable text table), `"csv"` (columns `mach,cd`) or
#'   `"json"` (an object with `drag_model`, `mach_min`, `mach_max`, `point_count` and `points`,
#'   a list of `mach` and `cd`).
#' @return Character scalar holding the formatted curve.
#' @examples
#' cat(format_reference_drag_curve("G1", format = "table"))   # as the CLI's drag-curve
#'
#' csv <- format_reference_drag_curve("G7", format = "csv")   # writeLines() it to save it
#' head(read.csv(text = csv))
#' @export
format_reference_drag_curve <- function(drag_model = "G7", format = c("table", "csv", "json")) {
  format <- match.arg(format)
  rust_format_reference_drag_curve(drag_model, format)
}

#' Parse a `.drg` Doppler drag-curve text file or string
#'
#' A `.drg` file is a small vendor text format for a drag curve measured by Doppler radar. Any
#' leading title or header lines are skipped; after that, every line must be two numbers
#' separated by whitespace, a comma or a semicolon. The columns may be in either order (the one
#' that always increases is Mach). The decimal separator must be a point. It needs 2 to 4096
#' rows.
#'
#' @param text `.drg` file contents as a string (or set `file` to read from disk).
#' @param file Optional path to a `.drg` file.
#' @return A named list with `name` (the first skipped header line, or `NULL` when the file has
#'   none) and `points` (a `data.frame` with columns `mach` and `cd`, in increasing Mach order;
#'   `cd` has no unit).
#' @examples
#' drg <- c("175 gr .308 match bullet, Doppler drag",   # a title line, skipped
#'          "0.50 0.125", "0.90 0.150", "1.00 0.375",     # Mach, Cd
#'          "1.20 0.395", "2.00 0.305", "2.50 0.275")
#' f <- file.path(tempdir(), "bullet.drg")
#' writeLines(drg, f)
#' curve <- parse_drg(file = f)
#' curve$name
#' curve$points   # pass as custom_drag_table in ballistic_inputs() to fly it
#' unlink(f)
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
#' @return Logical scalar: `TRUE` when the text parses as a `.drg` drag curve (see [parse_drg()]).
#' @examples
#' looks_like_drg("Doppler drag\n0.50 0.125\n1.00 0.375\n2.00 0.305")
#' looks_like_drg("this is not a drag curve")
#' @export
looks_like_drg <- function(text) {
  rust_looks_like_drg(text)
}

#' Transonic wave-drag rise factor vs. Mach (vectorized)
#'
#' How much extra drag the shock waves add near the speed of sound, as a multiplier on Cd. It is
#' 1 below a critical Mach number and above the transonic band, and peaks near Mach 1.
#'
#' @param mach Numeric vector of Mach numbers.
#' @param shape Projectile shape (`"spitzer"`, `"boat_tail"`, `"flat_base"`, `"round_nose"`). An
#'   unrecognised name is treated as `"spitzer"`.
#' @return Numeric vector of transonic drag rise factors (no unit, 1 or more), one per `mach`.
#' @examples
#' mach <- c(0.7, 0.9, 1.0, 1.1, 1.3)
#' transonic_drag_rise(mach, shape = "boat_tail")
#' transonic_drag_rise(mach, shape = "round_nose")
#' @export
transonic_drag_rise <- function(mach, shape = "boat_tail") {
  rust_transonic_drag_rise(as.double(mach), shape)
}

#' Apply transonic wave-drag correction to base Cd (vectorized)
#'
#' @param mach Numeric vector of Mach numbers.
#' @param base_cd Numeric vector of base drag coefficients (no unit). `mach` and `base_cd` must
#'   have the same length, or one of them length 1.
#' @param shape Projectile shape string: `"spitzer"`, `"boat_tail"`, `"flat_base"` or
#'   `"round_nose"` (an unrecognised name is treated as `"spitzer"`).
#' @param include_wave_drag Logical; add the wave-drag rise. A raw primitive: a `base_cd` read
#'   from a reference G table (e.g. [drag_coefficient()]) already includes transonic drag, so
#'   adding wave drag to it counts it twice. With `FALSE`, `base_cd` is returned unchanged.
#' @return Numeric vector of corrected drag coefficients (no unit). With
#'   `include_wave_drag = TRUE` that is `base_cd` times [transonic_drag_rise()], plus a
#'   separate wave-drag term that is 0 below Mach 0.8 and 0.1 at Mach 1.
#' @examples
#' # A Cd of 0.125 measured only at subsonic speed, carried through the transonic band
#' mach <- c(0.7, 0.9, 1.0, 1.2, 2.0)
#' transonic_correction(mach, base_cd = 0.125, shape = "boat_tail")
#' @export
transonic_correction <- function(mach, base_cd, shape = "boat_tail", include_wave_drag = TRUE) {
  rust_transonic_correction(as.double(mach), as.double(base_cd), shape, isTRUE(include_wave_drag))
}

#' Infer projectile shape from model name, caliber, weight, and drag model
#'
#' A bullet-model name wins when it contains `boat` or `bt` (boat tail), `round` or `rn` (round
#' nose), or `flat` or `fb` (flat base). Otherwise the shape is guessed: `"boat_tail"` for G7, or
#' when the weight in grains divided by the caliber in inches is above 500; else `"spitzer"` for
#' calibers under .35 inch and `"round_nose"` for larger.
#'
#' @param bullet_model Optional bullet model name.
#' @param caliber_in Bullet diameter, in inches.
#' @param weight_grains Bullet mass, in grains.
#' @param drag_model Drag model string (e.g. `"G7"`; any case).
#' @return Character scalar shape name: `"spitzer"`, `"round_nose"`, `"flat_base"` or
#'   `"boat_tail"`.
#' @examples
#' # The name decides when it says the shape: "BT" is a boat tail
#' resolve_projectile_shape("175gr HPBT Match", caliber_in = 0.308, weight_grains = 175,
#'                          drag_model = "G7")
#' resolve_projectile_shape("230gr FMJ RN", caliber_in = 0.452, weight_grains = 230,
#'                          drag_model = "G1")
#' # With no name it is guessed from the drag model, weight and caliber
#' resolve_projectile_shape(caliber_in = 0.308, weight_grains = 110, drag_model = "G1")
#' @export
resolve_projectile_shape <- function(bullet_model = NULL,
                                     caliber_in = 0.308,
                                     weight_grains = 168,
                                     drag_model = "G7") {
  rust_resolve_projectile_shape(bullet_model, caliber_in, weight_grains, drag_model)
}

#' Apply low-Reynolds-number drag correction
#'
#' Returns `base_cd` unchanged for ordinary bullet speeds (Reynolds number 10,000 or more, and
#' always above 1000 m/s or Mach 3).
#'
#' @param base_cd Base drag coefficient (no unit).
#' @param velocity_mps Velocity, in m/s.
#' @param diameter_inches Projectile diameter, in inches.
#' @param air_density_kg_m3 Air density, in kg/m^3.
#' @param temperature_c Ambient temperature, in degrees Celsius.
#' @param mach Mach number.
#' @return Corrected drag coefficient (no unit).
#' @examples
#' # A .308 bullet at 2650 ft/s in standard air (340.29 m/s speed of sound): unchanged
#' v <- 2650 * 0.3048                                    # m/s
#' cd <- drag_coefficient(v / 340.29, drag_model = "G7")
#' apply_reynolds_correction(cd, velocity_mps = v, diameter_inches = 0.308,
#'                           air_density_kg_m3 = 1.225, temperature_c = 15,
#'                           mach = v / 340.29)
#' cd
#' # A .177 pellet crawling at 1 m/s: low Reynolds number, more drag
#' cd <- drag_coefficient(1 / 340.29, drag_model = "G1")
#' apply_reynolds_correction(cd, velocity_mps = 1, diameter_inches = 0.177,
#'                           air_density_kg_m3 = 1.225, temperature_c = 15,
#'                           mach = 1 / 340.29)
#' cd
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
#' A rough shape multiplier guessed from the bullet's name (for example `"SMK"` or `"VLD"`). The
#' solvers do not use it. For a name it does not know the factor is 1.00 with G1 and 1.05 with G7,
#' and it is always 1.00 for drag models other than G1 and G7.
#'
#' @param bullet_name Bullet name string (matched without regard to case; e.g. `"168gr SMK"`).
#' @param drag_model Drag model string.
#' @return Numeric form factor (no unit), for example 0.90 for a G1 match bullet or 1.10 for a G1
#'   FMJ.
#' @examples
#' default_form_factor("175gr SMK", drag_model = "G1")   # a match bullet
#' default_form_factor("150gr FMJ", drag_model = "G1")
#' default_form_factor("Some new bullet", drag_model = "G7")   # name not known
#' @export
default_form_factor <- function(bullet_name, drag_model = "G1") {
  rust_get_default_form_factor(bullet_name, drag_model)
}

#' Apply form factor to a base drag coefficient
#'
#' Multiplies `cd_base` by [default_form_factor()]. The solvers do not use it.
#'
#' @param cd_base Base drag coefficient (no unit), one number.
#' @param bullet_name Optional bullet name string. With `NULL` no correction is made.
#' @param drag_model Drag model string.
#' @param use_form_factor Logical; with `FALSE` `cd_base` is returned unchanged.
#' @return Adjusted drag coefficient (no unit).
#' @examples
#' cd <- drag_coefficient(2.0, drag_model = "G1")   # G1 Cd at Mach 2
#' apply_form_factor(cd, bullet_name = "175gr SMK", drag_model = "G1")
#' cd * default_form_factor("175gr SMK", drag_model = "G1")   # the same
#' @export
apply_form_factor <- function(cd_base, bullet_name = NULL, drag_model = "G1", use_form_factor = TRUE) {
  rust_apply_form_factor_to_drag(cd_base, bullet_name, drag_model, isTRUE(use_form_factor))
}

#' Convert a scalar BC between drag-model families at a given Mach number
#'
#' A ballistic coefficient (BC) is only meaningful against a drag model, such as G1 or G7. The
#' same bullet has a different number in each. This gives the BC in the target model that matches
#' the source one at ONE Mach number (it is not exact at other speeds; for a velocity-banded
#' schedule use [convert_bc_segments()]).
#'
#' @param source_bc Source ballistic coefficient, in lb/in^2 (the usual small-arms unit).
#' @param source_model The drag model `source_bc` was published for (e.g. `"G1"`). Required:
#'   a BC without its drag model is an error.
#' @param target_model Target drag model (e.g. `"G7"`). Default `"G7"`.
#' @param mach Mach number (speed divided by the speed of sound) where the two match.
#' @return A named list (`ScalarBcConversionV1`) of:
#'   * `schema_version`: integer, currently `1`.
#'   * `source_drag_model`, `target_drag_model`: the model names as the engine spells them.
#'   * `source_bc`, `target_bc`: the BC in each model, lb/in^2.
#'   * `mach`: the Mach number used.
#'   * `source_cd`, `target_cd`: the drag coefficient of each model at that Mach (no unit).
#'   * `conversion_ratio`: `target_cd / source_cd`. The BCs scale by the same ratio:
#'     `target_bc = source_bc * conversion_ratio` (a G1 BC of 0.5 is about 0.25 in G7 at Mach 2).
#' @examples
#' # A G7 BC of 0.262 in G1 terms, at the muzzle (2650 ft/s in standard air) and at Mach 1.2
#' r <- convert_bc_at_mach(0.262, source_model = "G7", target_model = "G1",
#'                         mach = 2650 / 1116.437)
#' r$target_bc
#' convert_bc_at_mach(0.262, source_model = "G7", target_model = "G1", mach = 1.2)$target_bc
#' @export
convert_bc_at_mach <- function(source_bc, source_model, target_model = "G7", mach = 2.0) {
  if (missing(source_model) && !missing(source_bc)) {
    .bc_without_model("source_bc", source_bc, "source_model")
  }
  rust_convert_bc_at_mach(source_bc, source_model, target_model, mach)
}

#' Convert a scalar BC between drag-model families at a given velocity (fps)
#'
#' Like [convert_bc_at_mach()], with the speed given as a velocity. The Mach number used is
#' `velocity_fps / speed_of_sound_fps`.
#'
#' @param source_bc Source ballistic coefficient, in lb/in^2.
#' @param source_model The drag model `source_bc` was published for (e.g. `"G1"`). Required:
#'   a BC without its drag model is an error.
#' @param target_model Target drag model (e.g. `"G7"`). Default `"G7"`.
#' @param velocity_fps Velocity, in feet per second. Always fps, whatever unit system you work in.
#' @param speed_of_sound_fps Speed of sound, in feet per second (default ICAO standard,
#'   `340.29 / 0.3048`, about 1116.437 fps, as the CLI's `bc-convert`).
#' @return A named list (`ScalarBcConversionV1`), the same as [convert_bc_at_mach()] with one
#'   extra field, `velocity_fps` (the velocity you passed, fps). Its `mach` is
#'   `velocity_fps / speed_of_sound_fps`. Fields: `schema_version`, `source_drag_model`,
#'   `target_drag_model`, `source_bc` and `target_bc` (lb/in^2), `mach`, `velocity_fps`,
#'   `source_cd`, `target_cd` (no unit) and `conversion_ratio` (`target_cd / source_cd`).
#' @examples
#' # What is a G1 BC of 0.50 in G7 terms for a bullet at 2650 fps?
#' r <- convert_bc_at_velocity(0.50, "G1", "G7", velocity_fps = 2650)
#' r$target_bc
#' r$mach
#' @export
convert_bc_at_velocity <- function(source_bc,
                                   source_model,
                                   target_model = "G7",
                                   velocity_fps = 2650,
                                   speed_of_sound_fps = 340.29 / 0.3048) {
  if (missing(source_model) && !missing(source_bc)) {
    .bc_without_model("source_bc", source_bc, "source_model")
  }
  rust_convert_bc_at_velocity(source_bc, source_model, target_model, velocity_fps, speed_of_sound_fps)
}

#' Convert velocity-banded BC segments between reference drag families
#'
#' Takes a BC that changes with velocity (a list of velocity bands, each with its own BC) in one
#' drag model, and gives each band a constant BC in another model that behaves the same over the
#' band.
#'
#' @param segments A `data.frame`, or a list of named lists, with one row (or element) per band
#'   and these required fields:
#'   * `velocity_min`: lower edge of the band, in feet per second.
#'   * `velocity_max`: upper edge of the band, in feet per second (above `velocity_min`).
#'   * `bc_value`: ballistic coefficient over the band, lb/in^2, above 0. (`bc` is accepted as an
#'     alias.)
#'
#'   Velocities are ALWAYS fps, with no unit-system option. Bands must not overlap and may be
#'   given in any order. The bands must lie inside both drag tables' Mach range.
#' @param source_model The drag model the `bc_value`s were published for. Required: BC
#'   segments without their drag model are an error.
#' @param target_model Target drag model. Default `"G7"`.
#' @param speed_of_sound_fps Speed of sound, in feet per second, used to turn velocity into Mach
#'   (default about 1116.437 fps).
#' @return A named list (`BandedBcConversionV1`) of:
#'   * `schema_version`: integer, currently `1`.
#'   * `source_drag_model`, `target_drag_model`: model names.
#'   * `speed_of_sound_fps`: the value used, fps.
#'   * `mach_min`, `mach_max`: the Mach range the bands cover.
#'   * `segments`: a list, one per input band, in the order you gave them, each a list of
#'     `velocity_min_fps`, `velocity_max_fps` (fps), `source_bc` (your BC), `target_bc` (the
#'     converted BC, lb/in^2) and `relative_rms` (how well the one constant `target_bc` matches the
#'     source over that band: the root-mean-square relative error in retardation, 0 is perfect).
#'   * `relative_rms`: the same error across all bands together.
#'   * `integration_evaluations`: integer count of the model evaluations used.
#' @examples
#' # A 175 gr bullet's G1 BC, published in velocity bands (ft/s)
#' bands <- data.frame(velocity_min = c(2800, 1800, 1400),
#'                     velocity_max = c(3200, 2800, 1800),
#'                     bc_value     = c(0.505, 0.496, 0.485))
#' g7 <- convert_bc_segments(bands, source_model = "G1", target_model = "G7")
#' out <- do.call(rbind, lapply(g7$segments, as.data.frame))   # one row per band
#' out[c("velocity_min_fps", "velocity_max_fps", "source_bc", "target_bc", "relative_rms")]
#' @export
convert_bc_segments <- function(segments,
                                source_model,
                                target_model = "G7",
                                speed_of_sound_fps = 340.29 / 0.3048) {
  if (missing(source_model) && !missing(segments)) {
    .bc_without_model("segments", segments, "source_model")
  }
  rust_convert_bc_segments(segments, source_model, target_model, speed_of_sound_fps)
}

#' Recommend the best-fitting reference drag family for velocity-banded BC segments
#'
#' For each candidate drag model, finds the single constant BC that best matches your banded
#' schedule, and ranks the candidates. The best fit is the model whose curve shape is closest to
#' how your bullet's BC varies with speed.
#'
#' @param segments Velocity-banded BC segments: a `data.frame` or list with `velocity_min` and
#'   `velocity_max` (both fps, always) and `bc_value` (lb/in^2). See [convert_bc_segments()].
#' @param source_model The drag model the `bc_value`s were published for. Required: BC
#'   segments without their drag model are an error.
#' @param candidates Character vector of candidate drag models to try. Default
#'   `c("G1", "G7")`, the two the CLI's `bc-convert` tries (0.52.0 also tried G8 by default;
#'   pass `c("G1", "G7", "G8")` for that).
#' @param speed_of_sound_fps Speed of sound, in feet per second.
#' @return A named list (`BcFamilyRecommendationV1`) of:
#'   * `schema_version`: integer, currently `1`.
#'   * `source_drag_model`, `speed_of_sound_fps`, `mach_min`, `mach_max`: as in
#'     [convert_bc_segments()].
#'   * `fits`: a list, one per candidate, best fit first, each a list of `candidate_drag_model`,
#'     `fitted_bc` (the best constant BC in that model, lb/in^2), `relative_rms` (the
#'     root-mean-square relative retardation error; 0 is perfect) and `integration_evaluations`.
#'   * `recommended`: the first entry of `fits`, the best candidate.
#' @examples
#' # A 175 gr bullet's G1 BC, published in velocity bands (ft/s)
#' bands <- data.frame(velocity_min = c(2800, 1800, 1400),
#'                     velocity_max = c(3200, 2800, 1800),
#'                     bc_value     = c(0.505, 0.496, 0.485))
#' rec <- recommend_bc_family(bands, source_model = "G1", candidates = c("G1", "G7"))
#' rec$recommended$candidate_drag_model
#' do.call(rbind, lapply(rec$fits, as.data.frame))   # best fit first
#' @export
recommend_bc_family <- function(segments,
                                source_model,
                                candidates = c("G1", "G7"),
                                speed_of_sound_fps = 340.29 / 0.3048) {
  if (missing(source_model) && !missing(segments)) {
    .bc_without_model("segments", segments, "source_model")
  }
  rust_recommend_bc_family(segments, source_model, as.character(candidates), speed_of_sound_fps)
}

#' Convert and analyze velocity-banded BC segments with family recommendation
#'
#' Does [convert_bc_segments()] and [recommend_bc_family()] in one call.
#'
#' @param segments Velocity-banded BC segments: a `data.frame` or list with `velocity_min` and
#'   `velocity_max` (both fps, always) and `bc_value` (lb/in^2). See [convert_bc_segments()].
#' @param source_model The drag model the `bc_value`s were published for. Required: BC
#'   segments without their drag model are an error.
#' @param target_model Target drag model for the conversion. Default `"G7"`.
#' @param candidates Character vector of candidate drag models for the recommendation.
#'   Default `c("G1", "G7")`, the two the CLI's `bc-convert` tries (0.52.0 also tried G8 by
#'   default; pass `c("G1", "G7", "G8")` for that).
#' @param speed_of_sound_fps Speed of sound, in feet per second.
#' @param format Optional output format. `NULL` returns a list; `"table"`, `"csv"` or `"json"`
#'   returns the report as text.
#' @return With `format = NULL`, a named list (`BcSegmentAnalysisV1`) of two parts: `conversion`
#'   (the result of [convert_bc_segments()]) and `recommendation` (the result of
#'   [recommend_bc_family()]). Otherwise a character string.
#' @examples
#' # A 175 gr bullet's G1 BC, published in velocity bands (ft/s)
#' bands <- data.frame(velocity_min = c(2800, 1800, 1400),
#'                     velocity_max = c(3200, 2800, 1800),
#'                     bc_value     = c(0.505, 0.496, 0.485))
#' # The CLI's bc-convert --bc-segment report
#' cat(analyze_bc_segments(bands, source_model = "G1", target_model = "G7",
#'                         candidates = c("G1", "G7"), format = "table"))
#' a <- analyze_bc_segments(bands, source_model = "G1")
#' a$recommendation$recommended$candidate_drag_model
#' @export
analyze_bc_segments <- function(segments,
                                source_model,
                                target_model = "G7",
                                candidates = c("G1", "G7"),
                                speed_of_sound_fps = 340.29 / 0.3048,
                                format = NULL) {
  if (missing(source_model) && !missing(segments)) {
    .bc_without_model("segments", segments, "source_model")
  }
  rust_analyze_bc_segments(
    segments, source_model, target_model, as.character(candidates), speed_of_sound_fps, format
  )
}

#' Empirically estimate velocity-banded BC segments from bullet characteristics
#'
#' Builds a plausible velocity-banded BC schedule from one nominal BC, using the bullet's type
#' (guessed from the model name, weight, caliber and BC), because a real bullet's BC drops as it
#' slows. It is an estimate, not a measurement.
#'
#' @param base_bc Nominal BC (the published value), lb/in^2.
#' @param caliber_in Bullet diameter, in inches. Default 0.308.
#' @param weight_grains Bullet mass, in grains. Default 168.
#' @param model Bullet model string (e.g. `"ELD-M"`, `"SMK"`), which the type guess reads.
#'   Default `""`, no model name, as the CLI: the type is then guessed from the weight,
#'   caliber and BC alone.
#' @param drag_model The drag model `base_bc` was published for, such as `"G1"` or `"G7"`.
#'   Required: a BC without its drag model is an error. (The CLI's `generate-bc-segments`
#'   reads `-b` without `--drag-model` as G1.)
#' @return A `data.frame` with one row per band, the fastest first, and columns `velocity_min`
#'   and `velocity_max` (feet per second, always) and `bc_value` (lb/in^2). To fly it, pass it
#'   as `bc_segments_data` in [ballistic_inputs()] together with `use_bc_segments = TRUE`;
#'   without that switch the segments are ignored.
#' @examples
#' segs <- estimate_bc_segments(0.262, caliber_in = 0.308, weight_grains = 175,
#'                              model = "SMK", drag_model = "G7")
#' segs   # as the CLI's generate-bc-segments
#'
#' load <- ballistic_inputs(bc_value = 0.262, bc_type = "G7", bullet_mass = 175,  # gr
#'                          muzzle_velocity = 2650, bullet_diameter = 0.308,       # ft/s, in
#'                          sight_height = 1.5, target_distance = 100,             # in, yd zero
#'                          bc_segments_data = segs, use_bc_segments = TRUE)
#' tr <- solve_trajectory(load, max_range = 1000, units = "imperial", auto_zero = TRUE)
#' tail(tr$points[, c("x", "drop")], 1)   # yd, in
#' @export
estimate_bc_segments <- function(base_bc,
                                 caliber_in = 0.308,
                                 weight_grains = 168,
                                 model = "",
                                 drag_model) {
  if (missing(drag_model) && !missing(base_bc)) {
    .bc_without_model("base_bc", base_bc, "drag_model")
  }
  rust_estimate_bc_segments(base_bc, caliber_in, weight_grains, model, drag_model)
}

#' Identify bullet type classification, sectional density, and degradation factors
#'
#' @param model Bullet model string.
#' @param weight_grains Bullet weight, in grains.
#' @param caliber_in Bullet diameter, in inches.
#' @param bc_value Optional BC value, lb/in^2, in the `drag_model`. Give `drag_model` with
#'   it: a BC without its drag model is an error.
#' @param drag_model The drag model `bc_value` was published for. Required with `bc_value`;
#'   the default `"G7"` applies only when no BC is given.
#' @return A named list with:
#'   * `bullet_type`: a class name such as `"MatchBoatTail"`, `"MatchFlatBase"`,
#'     `"HuntingBoatTail"`, `"HuntingFlatBase"`, `"VldHighBc"`, `"Hybrid"`, `"FMJ"`,
#'     `"RoundNose"` or `"Unknown"`.
#'   * `sectional_density`: weight in pounds divided by the diameter in inches squared (lb/in^2).
#'   * `drop`: the fraction of BC the estimator lets a bullet of this type lose as it slows
#'     (for example 0.075 is 7.5 percent), no unit.
#'   * `transition_curve`: a shape number for how that loss is spread over velocity (no unit).
#' @examples
#' b <- identify_bullet_type("SMK", weight_grains = 175, caliber_in = 0.308,
#'                           bc_value = 0.262, drag_model = "G7")
#' b$bullet_type
#' b$sectional_density   # lb/in^2
#' b$drop                # BC fraction it may lose as it slows
#' @export
identify_bullet_type <- function(model = "Match",
                                 weight_grains = 168,
                                 caliber_in = 0.308,
                                 bc_value = NULL,
                                 drag_model = "G7") {
  if (missing(drag_model) && !is.null(bc_value)) {
    .bc_without_model("bc_value", bc_value, "drag_model")
  }
  rust_identify_bullet_type(model, weight_grains, caliber_in, bc_value, drag_model)
}

#' Predict empirical BC degradation cluster and optional velocity-adjusted BC
#'
#' Puts a bullet in one of four groups by caliber, weight and BC, and (when a velocity is given)
#' returns a multiplier for how much its BC has fallen at that speed.
#'
#' @param caliber_in Bullet diameter, in inches.
#' @param weight_grains Bullet mass, in grains.
#' @param bc Nominal ballistic coefficient, lb/in^2.
#' @param drag_model The drag model `bc` was published for (any case). Required: a BC without
#'   its drag model is an error.
#' @param velocity_fps Optional velocity, in feet per second, to compute the multiplier and
#'   corrected BC. With `NULL`, `multiplier` and `corrected_bc` are `NULL`.
#' @return A named list with `cluster_id` (integer 0 to 3), `cluster_name` (`"Standard
#'   Long-Range"`, `"Low-Drag Specialty"`, `"Light Varmint/Target"` or `"Heavy Magnum"`),
#'   `multiplier` (the BC correction factor at `velocity_fps`, no unit) and `corrected_bc` (`bc`
#'   times `multiplier`, lb/in^2). The correction is G7-only (its velocity ladders are
#'   G7-derived): for any other drag model the BC comes back unchanged and `multiplier` is 1.
#' @examples
#' cl <- cluster_bc_predict(caliber_in = 0.308, weight_grains = 175, bc = 0.262,
#'                          drag_model = "G7", velocity_fps = 1800)
#' cl$cluster_name
#' cl$multiplier
#' cl$corrected_bc   # the G7 BC at 1800 ft/s
#' @export
cluster_bc_predict <- function(caliber_in,
                               weight_grains,
                               bc,
                               drag_model,
                               velocity_fps = NULL) {
  if (missing(drag_model) && !missing(bc)) .bc_without_model("bc", bc, "drag_model")
  rust_cluster_bc_predict(caliber_in, weight_grains, bc, drag_model, velocity_fps)
}

#' Load a legacy offline binary BC correction table (`BcCorrectionTable`)
#'
#' An older table of BC correction factors by BC, bullet mass, bullet length and velocity.
#'
#' @param path File path to the binary BC table.
#' @return A handle of class `"BcTableHandle"`. Methods (call with `$`):
#'   * `lookup(bc, bc_type, mass, length, velocity)`: the correction factor (no unit) to multiply
#'     the published BC by. `bc` is the published BC (lb/in^2), `bc_type` is `"G1"` or `"G7"`,
#'     `mass` is in grains, `length` is the bullet length in inches and `velocity` is the
#'     current velocity in feet per second.
#'   * `lookup_with_caliber(bc, bc_type, mass_grains, caliber_inches, velocity_fps)`: the same,
#'     with the bullet length estimated from the mass and caliber (inches).
#'   * `info()`: a named list of `version` (integer), `total_cells` (number of table entries) and
#'     `dimensions` (text of the form `BCxMASSxLENGTHxVELOCITYxTYPES`, the number of bins on each axis).
#' @examples
#' # A tiny table so the example runs: one BC (0.262), mass (175 gr) and length (1.24 in),
#' # two velocities (1000 and 3000 ft/s) and both drag types. A checksum of 0 is not checked.
#' path <- file.path(tempdir(), "bc_corrections.bin")
#' con <- file(path, "wb")
#' writeBin(charToRaw("BCCR"), con)
#' writeBin(c(1L, 0L, 1L, 1L, 1L, 2L, 2L), con, size = 4, endian = "little")  # version, flags, bins
#' writeBin(raw(28), con)                                # timestamp, checksum, reserved
#' writeBin(c(0.262, 175, 1.24, 1000, 3000,              # bins: BC, mass, length, velocities
#'            0.95, 1, 0.90, 1),                         # factors: G1, then G7
#'          con, size = 4, endian = "little")
#' close(con)
#'
#' tab <- bc_table_load(path)
#' tab$info()$dimensions
#' tab$lookup(bc = 0.262, bc_type = "G7", mass = 175, length = 1.24, velocity = 2000)
#' tab$lookup_with_caliber(bc = 0.262, bc_type = "G7", mass_grains = 175,
#'                         caliber_inches = 0.308, velocity_fps = 2000)
#' unlink(path)
#' @export
bc_table_load <- function(path) {
  BcTableHandle$load(path)
}

#' Load a caliber-specific 5D ML BC table (`Bc5dTable`) from disk
#'
#' A 5D table gives the factor by which a bullet's BC changes with speed, for one caliber, by
#' bullet weight, BC, muzzle velocity, current velocity and drag model (G1 or G7).
#'
#' @param path File path to a `.bin` / `.bc5d` table file.
#' @param verified Logical; use verified path cache (`bc_table_5d::path_cache`), which also checks
#'   the file's header and checksum and keeps the parsed table in memory. In WebAssembly (webR),
#'   where the engine has no path cache, the file gets the same checks and is read on every call.
#' @param caliber_in Optional expected caliber in inches (used when `verified = TRUE`). An
#'   error is raised if the table is for a different caliber (to the nearest 0.001 inch).
#' @return A handle of class `"Bc5dTableHandle"`. Methods (call with `$`):
#'   * `lookup(weight_grains, base_bc, muzzle_velocity_fps, current_velocity_fps, drag_type)`:
#'     the correction factor (no unit, kept between 0.5 and 1.5) to multiply `base_bc` by.
#'     `drag_type` is `"G1"` or `"G7"`; weight is in grains and velocities are in feet per second.
#'   * `get_effective_bc(weight_grains, base_bc, muzzle_velocity_fps, current_velocity_fps,
#'     drag_type)`: `base_bc` times that factor.
#'   * `generate_segments(base_bc, drag_type, weight_grains, muzzle_velocity_fps)`: a velocity-banded
#'     BC schedule (`data.frame` of `velocity_min`, `velocity_max` in fps and `bc_value`) sampled from
#'     the table from 500 fps up to the muzzle velocity, or `NULL` when the table changes nothing for
#'     this bullet. `muzzle_velocity_fps` may be `NULL`.
#'   * `ensure_caliber_matches(shot_caliber_in)`: `TRUE` when the table is for that caliber
#'     (inches, to the nearest 0.001), otherwise an error.
#'   * `info()`: a named list of `caliber` (inches), `caliber_key` (integer, the caliber in
#'     thousandths of an inch), `version`, `api_version`, `timestamp` (the number the table's header
#'     stores as its generation time), `total_cells`, `bin_counts` (integer vector: weight, BC,
#'     muzzle velocity, current velocity, drag types), `dimensions` (text), `weight_range` (grains,
#'     `c(min, max)`) and `velocity_range` (`c(min, max)`, feet per second).
#' @examples
#' # Real tables are the files the CLI's --bc-table-auto downloads. This builds a tiny .308
#' # one so the example runs: 175 gr, BC 0.262, 2650 ft/s, its BC falling to 96 percent (G1)
#' # or 92 percent (G7) of the published value by 1000 ft/s.
#' f32 <- function(x) writeBin(as.double(x), raw(), size = 4, endian = "little")
#' u32 <- function(x) writeBin(as.integer(x), raw(), size = 4, endian = "little")
#' body <- c(f32(c(175, 0.262, 2650, 1000, 2650)),   # bins: weight, BC, MV, 2 velocities
#'           f32(c(0.96, 1, 0.92, 1)))               # factors: G1, then G7
#' gz <- tempfile(); con <- gzfile(gz, "wb"); writeBin(body, con); close(con)
#' g <- readBin(gz, "raw", file.size(gz)); unlink(gz)
#' crc <- g[length(g) - 7:4]   # a gzip file ends with the CRC-32 of its contents
#' path <- file.path(tempdir(), "bc5d_308.bin")
#' writeBin(c(charToRaw("BC5D"), u32(2), f32(0.308), u32(c(0, 0, 1, 1, 1, 2, 2)),
#'            raw(8), crc, raw(28), body), path)
#'
#' tab <- bc5d_table_load(path, verified = TRUE, caliber_in = 0.308)
#' tab$get_effective_bc(weight_grains = 175, base_bc = 0.262, muzzle_velocity_fps = 2650,
#'                      current_velocity_fps = 1800, drag_type = "G7")
#' head(tab$generate_segments(base_bc = 0.262, drag_type = "G7", weight_grains = 175,
#'                            muzzle_velocity_fps = 2650))
#' unlink(path)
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
#' @param bytes An R `raw` vector holding the contents of a 5D table file.
#' @return A handle of class `"Bc5dTableHandle"`, with the same methods as the one from
#'   [bc5d_table_load()].
#' @examples
#' # The bytes of a tiny .308 table: 175 gr, BC 0.262, 2650 ft/s, its BC falling to
#' # 96 percent (G1) or 92 percent (G7) of the published value by 1000 ft/s.
#' f32 <- function(x) writeBin(as.double(x), raw(), size = 4, endian = "little")
#' u32 <- function(x) writeBin(as.integer(x), raw(), size = 4, endian = "little")
#' body <- c(f32(c(175, 0.262, 2650, 1000, 2650)),   # bins: weight, BC, MV, 2 velocities
#'           f32(c(0.96, 1, 0.92, 1)))               # factors: G1, then G7
#' gz <- tempfile(); con <- gzfile(gz, "wb"); writeBin(body, con); close(con)
#' g <- readBin(gz, "raw", file.size(gz)); unlink(gz)
#' crc <- g[length(g) - 7:4]   # a gzip file ends with the CRC-32 of its contents
#' bytes <- c(charToRaw("BC5D"), u32(2), f32(0.308), u32(c(0, 0, 1, 1, 1, 2, 2)),
#'            raw(8), crc, raw(28), body)
#'
#' tab <- bc5d_table_from_bytes(bytes)
#' tab$info()[c("caliber", "dimensions")]
#' tab$lookup(weight_grains = 175, base_bc = 0.262, muzzle_velocity_fps = 2650,
#'            current_velocity_fps = 1800, drag_type = "G7")
#' @export
bc5d_table_from_bytes <- function(bytes) {
  Bc5dTableHandle$from_bytes(bytes)
}

#' Create a directory-backed 5D BC table manager (`Bc5dTableManager`)
#'
#' Keeps one 5D table per caliber in a directory (files named `bc5d_<key>.bin`, with `<key>` the
#' caliber in thousandths of an inch, such as `bc5d_308.bin`), and loads each when first needed.
#'
#' @param table_dir Optional directory containing caliber-specific 5D BC tables
#'   (if `NULL`, creates an empty manager that has no tables).
#' @return A handle of class `"Bc5dManagerHandle"`. Methods (call with `$`):
#'   * `has_table(caliber)`: `TRUE` when a table file exists for `caliber` (inches).
#'   * `available_calibers()`: numeric vector of the calibers (inches) found in the directory,
#'     ascending.
#'   * `lookup(caliber, weight_grains, base_bc, muzzle_velocity_fps, current_velocity_fps,
#'     drag_type)`: the correction factor for that bullet, as for `lookup` in
#'     [bc5d_table_load()], from the table for `caliber` (inches); an error when there is none.
#'   * `get_effective_bc(caliber, weight_grains, base_bc, muzzle_velocity_fps,
#'     current_velocity_fps, drag_type)`: `base_bc` times that factor.
#' @examples
#' # A directory holding one tiny .308 table (real ones are the files the CLI's
#' # --bc-table-auto downloads): 175 gr, BC 0.262, 2650 ft/s, its BC falling to
#' # 96 percent (G1) or 92 percent (G7) of the published value by 1000 ft/s.
#' f32 <- function(x) writeBin(as.double(x), raw(), size = 4, endian = "little")
#' u32 <- function(x) writeBin(as.integer(x), raw(), size = 4, endian = "little")
#' body <- c(f32(c(175, 0.262, 2650, 1000, 2650)),   # bins: weight, BC, MV, 2 velocities
#'           f32(c(0.96, 1, 0.92, 1)))               # factors: G1, then G7
#' gz <- tempfile(); con <- gzfile(gz, "wb"); writeBin(body, con); close(con)
#' g <- readBin(gz, "raw", file.size(gz)); unlink(gz)
#' crc <- g[length(g) - 7:4]   # a gzip file ends with the CRC-32 of its contents
#' dir <- tempfile("bc5d"); dir.create(dir)
#' writeBin(c(charToRaw("BC5D"), u32(2), f32(0.308), u32(c(0, 0, 1, 1, 1, 2, 2)),
#'            raw(8), crc, raw(28), body),
#'          file.path(dir, sprintf("bc5d_%d.bin", bc5d_caliber_to_key(0.308))))
#'
#' m <- bc5d_manager(dir)
#' m$available_calibers()
#' m$has_table(0.264)
#' m$get_effective_bc(caliber = 0.308, weight_grains = 175, base_bc = 0.262,
#'                    muzzle_velocity_fps = 2650, current_velocity_fps = 1800,
#'                    drag_type = "G7")
#' unlink(dir, recursive = TRUE)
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
#' @param caliber_in Caliber in inches, one number (e.g. `0.308`).
#' @return Integer caliber key: the caliber in thousandths of an inch, rounded (`0.308` gives
#'   `308`).
#' @examples
#' bc5d_caliber_to_key(0.308)
#' bc5d_caliber_to_key(6.5 / 25.4)   # 6.5 mm
#' sprintf("bc5d_%d.bin", bc5d_caliber_to_key(0.308))   # its file name in bc5d_manager()
#' @export
bc5d_caliber_to_key <- function(caliber_in) {
  rust_bc5d_caliber_to_key(caliber_in)
}
