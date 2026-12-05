#' Validate a saved ballistic profile (`ProfileData`)
#'
#' @param profile Named list matching `ProfileData` (or JSON string).
#' @return Named list with `valid`, `warnings`, `air_refusal`, `flown_humidity`,
#'   and `flown_humidity_note`.
#' @export
validate_profile <- function(profile) {
  rust_profile_validate(profile)
}

#' Extract a validated `OpticProfile` from a `ProfileData` list
#'
#' @param profile Named list matching `ProfileData`.
#' @return Named list (`OpticProfile`), or `NULL` if no optic fields are set.
#' @export
profile_optic <- function(profile) {
  rust_profile_optic(profile)
}

#' Import an ArcherBC2 `.a7p` binary ballistic profile
#'
#' @param bytes An R `raw` vector of `.a7p` file bytes (or supply `file`).
#' @param file Optional file path to read `.a7p` bytes from disk.
#' @param name_override Optional replacement profile name.
#' @param zero_click Optional source-device click graduation (e.g. `"0.1mil"`) to
#'   convert stored device zero clicks into linear POI offsets.
#' @return Named list with `profile`, `envelope`, `unknown_field_count`, and
#'   `report` (`mapped`, `unmapped`, `warnings`).
#' @export
import_a7p <- function(bytes = NULL, file = NULL, name_override = NULL, zero_click = NULL) {
  if (!is.null(file)) {
    bytes <- readBin(file, what = "raw", n = file.info(file)$size)
  }
  rust_import_a7p(bytes, name_override, zero_click)
}

#' Export a `ProfileData` list to an ArcherBC2 `.a7p` binary file
#'
#' @param profile Named list matching `ProfileData`.
#' @param file Optional output file path to write the `.a7p` bytes to disk.
#' @return Named list with `bytes` (R `raw`), `dropped_fields`, `not_carried`,
#'   and `warnings`.
#' @export
export_a7p <- function(profile, file = NULL) {
  res <- rust_export_a7p(profile)
  if (!is.null(file)) {
    writeBin(res$bytes, file)
  }
  res
}

#' Sanitize a profile name for safe filesystem storage
#'
#' @param raw Character scalar.
#' @return Sanitized profile name string.
#' @export
sanitize_profile_name <- function(raw) {
  rust_sanitize_profile_name(raw)
}

#' List `ProfileData` fields carried by the `.a7p` export format
#'
#' @return Character vector of carried field names.
#' @export
a7p_carried_fields <- function() {
  rust_a7p_carried_fields()
}

#' Compute moving-target lead components from an explicit time of flight
#'
#' @param speed_mps Target speed (m/s).
#' @param angle_deg Target heading angle relative to line of sight (degrees; `90` = crossing).
#' @param tof_s Bullet time of flight (s).
#' @param range_m Target range (m).
#' @return Named list with `lead_m`, `lead_mil`, `lead_moa`.
#' @export
lead_from_tof <- function(speed_mps, angle_deg = 90, tof_s, range_m) {
  rust_lead_from_tof(speed_mps, angle_deg, tof_s, range_m)
}

#' Compute moving-target uncertainty ring radius
#'
#' @param target_speed_mps Target speed (m/s).
#' @param time_s Time of flight (s).
#' @param downrange_m Downrange distance (m).
#' @return Named list with `radius_m` and `radius_mil`.
#' @export
mover_ring <- function(target_speed_mps, time_s, downrange_m) {
  rust_mover_ring(target_speed_mps, time_s, downrange_m)
}

#' Solve wind-aware moving-target intercept lead
#'
#' @param inputs `BallisticInputs` list.
#' @param speed Target speed (m/s in metric, mph in imperial).
#' @param angle_deg Target travel angle relative to line of sight (degrees; `90` = crossing).
#' @param range Target range (m in metric, yd in imperial).
#' @param wind Optional `WindConditions` list.
#' @param atmosphere Optional `AtmosphericConditions` list.
#' @param units Unit system (`"metric"` or `"imperial"`).
#' @return Named list with `time_of_flight_s`, `lead_m`, `lead_mil`, `lead_moa`,
#'   `corrected_range_m`, `iterations` (plus imperial equivalents when `units = "imperial"`).
#' @export
calculate_lead <- function(inputs = ballistic_inputs(),
                           speed,
                           angle_deg = 90,
                           range = 500,
                           wind = NULL,
                           atmosphere = NULL,
                           units = c("metric", "imperial")) {
  units <- match.arg(units)
  inp_si <- .to_si_inputs(inputs, units)
  w_si <- .to_si_wind(wind, units)
  a_si <- .to_si_atmosphere(atmosphere, units)
  spd_mps <- if (units == "imperial") speed * 0.44704 else speed
  rng_m <- if (units == "imperial") range * 0.9144 else range
  res <- rust_calculate_lead(inp_si, w_si, a_si, spd_mps, angle_deg, rng_m)
  if (units == "imperial") {
    res$lead_in <- res$lead_m / 0.0254
    res$corrected_range_yd <- res$corrected_range_m / 0.9144
  }
  res
}

#' SAAMI free-recoil momentum-balance calculator
#'
#' @param bullet_mass Bullet mass (kg in metric, grains in imperial).
#' @param charge_mass Propellant charge mass (kg in metric, grains in imperial).
#' @param muzzle_velocity Muzzle velocity (m/s in metric, fps in imperial).
#' @param firearm_mass Firearm mass including optic/accessories (kg in metric, lb in imperial).
#' @param firearm_type SAAMI gas-velocity preset: `"rifle"`, `"pistol"`,
#'   `"shotgun_average"`, or `"shotgun_long"`.
#' @param gas_velocity_factor Optional custom multiplier on muzzle velocity.
#' @param gas_velocity_fixed Optional fixed gas velocity (m/s in metric, fps in imperial).
#' @param units Unit system (`"metric"` or `"imperial"`).
#' @return Named list with `recoil_velocity_mps`, `recoil_energy_j`,
#'   `impulse_ns`, `gas_velocity_mps` (plus imperial equivalents when `units = "imperial"`).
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
    res$recoil_velocity_fps <- res$recoil_velocity_mps / 0.3048
    res$recoil_energy_ftlb <- res$recoil_energy_j * 0.73756214927727
  }
  res
}

#' Compute competition power factor (`weight_gr * velocity_fps / 1000`, vectorized)
#'
#' @param weight_gr Numeric vector of bullet weights in grains.
#' @param velocity_fps Numeric vector of muzzle velocities in fps.
#' @param scored Logical; if `TRUE`, applies competition truncation rules.
#' @return Numeric vector of power factors.
#' @export
power_factor <- function(weight_gr, velocity_fps, scored = FALSE) {
  rust_power_factor(as.double(weight_gr), as.double(velocity_fps), isTRUE(scored))
}

#' Evaluate bullet load against all USPSA, IDPA, and SASS power-factor divisions
#'
#' @param weight_gr Bullet weight in grains.
#' @param velocity_fps Muzzle velocity in fps.
#' @return A `data.frame` with `organization`, `class`, `min_pf`, `pf_pass`,
#'   `min_velocity_fps`, `max_velocity_fps`, `velocity_pass`, `pass`.
#' @export
evaluate_power_factor <- function(weight_gr, velocity_fps) {
  rust_power_factor_evaluate(weight_gr, velocity_fps)
}

#' Invoke the unified versioned JSON command bridge (`ballistics_engine::bridge`)
#'
#' Exposes all 23+ bridge commands (`meta.capabilities`, `meta.version`, `solve`,
#' `atmosphere.density_altitude`, `card.*`, `profile.*`, `reticle.*`, `true.*`,
#' `bc5d.info`) in-process without subprocess or C-FFI overhead.
#'
#' @param request Either a named R list (e.g. `list(api_version = 1L, command = "meta.capabilities")`)
#'   or a raw UTF-8 JSON envelope string.
#' @param raw_json Logical; if `TRUE` and `request` is a JSON string, returns
#'   the raw JSON response string directly without parsing into R objects.
#' @return Parsed R list response envelope (with `ok`, `api_version`,
#'   `engine_version`, `command`, `result` / `error`), or a JSON string if
#'   `raw_json = TRUE`.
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
