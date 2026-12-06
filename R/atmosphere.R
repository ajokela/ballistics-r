#' Create a validated `StationAir` handle
#'
#' @param altitude_m Station altitude in meters.
#' @param temperature_c Ambient temperature in Celsius.
#' @param pressure_hpa Absolute station pressure in hPa (mb).
#' @param humidity_percent Relative humidity percent (`0..100`; sensor band `-5..105`).
#' @param density_ratio Optional explicit density ratio override.
#' @return An opaque handle of class `"StationAirHandle"`.
#' @export
station_air <- function(altitude_m = 0,
                        temperature_c = 15,
                        pressure_hpa = 1013.25,
                        humidity_percent = 50,
                        density_ratio = NULL) {
  if (is.null(density_ratio)) {
    StationAirHandle$new(altitude_m, temperature_c, pressure_hpa, humidity_percent)
  } else {
    StationAirHandle$with_density_ratio(
      altitude_m, temperature_c, pressure_hpa, density_ratio, humidity_percent
    )
  }
}

#' Create a downrange atmosphere-segment (`AtmoSock`) handle
#'
#' @param segments A `data.frame` or list with columns/fields `temperature_c`,
#'   `pressure_hpa`, `humidity_percent`, and `until_m`.
#' @return An opaque handle of class `"AtmoSockHandle"`.
#' @export
atmo_sock <- function(segments) {
  AtmoSockHandle$new(segments)
}

#' Calculate air density and speed of sound at one or more altitudes
#'
#' @param altitude_m Numeric vector of altitudes in meters.
#' @param temp_override_c Optional temperature override in Celsius.
#' @param press_override_hpa Optional station pressure override in hPa.
#' @param humidity_percent Relative humidity percent (default `50`).
#' @return A `data.frame` with `altitude_m`, `density_kg_m3`, and `speed_of_sound_mps`.
#' @export
calculate_atmosphere <- function(altitude_m = 0,
                                 temp_override_c = NULL,
                                 press_override_hpa = NULL,
                                 humidity_percent = 50) {
  rust_atmosphere_calculate(
    as.double(altitude_m), temp_override_c, press_override_hpa, humidity_percent
  )
}

#' CIPM moist-air density calculation (vectorized)
#'
#' @param temp_c Temperature in Celsius (numeric vector).
#' @param pressure_hpa Station pressure in hPa (numeric vector).
#' @param humidity_percent Relative humidity percent `0..100` (numeric vector).
#' @return Numeric vector of air densities in kg/m^3.
#' @export
air_density_cipm <- function(temp_c = 15, pressure_hpa = 1013.25, humidity_percent = 50) {
  rust_air_density_cipm(as.double(temp_c), as.double(pressure_hpa), as.double(humidity_percent))
}

#' Moist-air speed of sound (vectorized)
#'
#' @param temp_k Temperature in Kelvin (numeric vector).
#' @param pressure_pa Pressure in Pascals (numeric vector).
#' @param humidity_percent Relative humidity percent `0..100` (numeric vector).
#' @return Numeric vector of speeds of sound in m/s.
#' @export
moist_speed_of_sound <- function(temp_k = 288.15, pressure_pa = 101325, humidity_percent = 50) {
  rust_moist_speed_of_sound(as.double(temp_k), as.double(pressure_pa), as.double(humidity_percent))
}

#' Local atmosphere lapse from base station conditions
#'
#' @param altitude_m Target altitude (m).
#' @param base_alt_m Base station altitude (m).
#' @param base_temp_c Base station temperature (C).
#' @param base_press_hpa Base station pressure (hPa).
#' @param base_ratio Base station density ratio.
#' @param humidity_percent Optional relative humidity percent (if `NULL`, uses dry legacy path).
#' @return Named list with `density_kg_m3` and `speed_of_sound_mps`.
#' @export
local_atmosphere <- function(altitude_m,
                             base_alt_m = 0,
                             base_temp_c = 15,
                             base_press_hpa = 1013.25,
                             base_ratio = 1.0,
                             humidity_percent = 50) {
  rust_get_local_atmosphere(
    altitude_m, base_alt_m, base_temp_c, base_press_hpa, base_ratio, humidity_percent
  )
}

#' Evaluate local air properties aloft and downrange (`atmosphere::air_at`)
#'
#' @param atmosphere Named list specifying either station air (`altitude_m`,
#'   `temperature_c`, `pressure_hpa`, `humidity_percent`) or uniform air
#'   (`density_kg_m3`, `speed_of_sound_mps`).
#' @param downrange_m Numeric vector of downrange distances (m).
#' @param altitude_m Numeric vector of altitudes above MEAN SEA LEVEL (m), not above the
#'   station: the default 0 is sea level, so for a station at 1500 m pass 1500 to read the
#'   station's own air.
#' @param atmo_segments Optional downrange atmosphere segments (`temperature_c`,
#'   `pressure_hpa`, `humidity_percent`, `until_m`).
#' @return A `data.frame` with `density_kg_m3`, `speed_of_sound_mps`,
#'   `temperature_k`, and `pressure_pa`.
#' @export
air_at <- function(atmosphere = NULL,
                   downrange_m = 0,
                   altitude_m = 0,
                   atmo_segments = NULL) {
  rust_air_at(atmosphere, atmo_segments, as.double(downrange_m), as.double(altitude_m))
}

#' Reduce sea-level QNH altimeter pressure to local station pressure
#'
#' @param qnh_hpa Sea-level QNH pressure in hPa (numeric vector).
#' @param altitude_m Station altitude in meters (numeric vector).
#' @return Numeric vector of local station pressures in hPa.
#' @export
reduce_qnh <- function(qnh_hpa, altitude_m) {
  rust_reduce_qnh_to_station_pressure(as.double(qnh_hpa), as.double(altitude_m))
}

#' Resolve station temperature and pressure honoring presence and pressure mode
#'
#' @param temperature_c Temperature in Celsius.
#' @param pressure_hpa Pressure in hPa.
#' @param altitude_m Station altitude in meters.
#' @param pressure_mode `"absolute"` or `"qnh"`.
#' @param temperature_supplied Logical; whether temperature was explicitly supplied.
#' @param pressure_supplied Logical; whether pressure was explicitly supplied.
#' @return Named list with resolved `temperature_c` and `pressure_hpa`.
#' @export
resolve_station_conditions <- function(temperature_c = 15,
                                       pressure_hpa = 1013.25,
                                       altitude_m = 0,
                                       pressure_mode = c("absolute", "qnh"),
                                       temperature_supplied = FALSE,
                                       pressure_supplied = FALSE) {
  pressure_mode <- match.arg(pressure_mode)
  rust_resolve_station_conditions(
    temperature_c, pressure_hpa, altitude_m, pressure_mode,
    isTRUE(temperature_supplied), isTRUE(pressure_supplied)
  )
}

#' Check plausibility of a station pressure reading at an altitude
#'
#' @param station_pressure_pa Station pressure in Pascals.
#' @param altitude_m Station altitude in meters.
#' @return Named list with `icao_standard_pa`, `ratio`, and `implausible`.
#' @export
station_pressure_plausibility <- function(station_pressure_pa, altitude_m) {
  rust_station_pressure_plausibility(station_pressure_pa, altitude_m)
}

#' Pressure altitude from station pressure
#'
#' @param station_pressure_hpa Numeric vector of station pressures in hPa.
#' @param method `"icao"` (layered ICAO in meters) or `"nws_ft"` (NWS troposphere formula in feet).
#' @return Numeric vector of pressure altitudes (m for `"icao"`, ft for `"nws_ft"`).
#' @export
pressure_altitude <- function(station_pressure_hpa, method = c("icao", "nws_ft")) {
  method <- match.arg(method)
  if (method == "icao") {
    rust_pressure_altitude_m(as.double(station_pressure_hpa))
  } else {
    rust_nws_pressure_altitude_ft(as.double(station_pressure_hpa))
  }
}

#' FAA-rule density altitude (feet)
#'
#' @param station_pressure_hpa Station pressure in hPa.
#' @param temperature_f Ambient temperature in degrees Fahrenheit.
#' @return Density altitude in feet.
#' @export
faa_density_altitude <- function(station_pressure_hpa, temperature_f) {
  rust_faa_rule_density_altitude_ft(station_pressure_hpa, temperature_f)
}

#' Density-matched standard altitude (meters)
#'
#' @param temperature_c Ambient temperature in Celsius.
#' @param station_pressure_hpa Station pressure in hPa.
#' @param humidity_percent Relative humidity percent (`0..100`).
#' @return Density-matched standard altitude in meters.
#' @export
density_matched_altitude <- function(temperature_c, station_pressure_hpa, humidity_percent = 50) {
  rust_density_matched_altitude_m(temperature_c, station_pressure_hpa, humidity_percent)
}

#' Resolve a physical station `(altitude_m, temperature_c, pressure_hpa)` from density altitude
#'
#' @param density_altitude_m Target density altitude in meters.
#' @param explicit_temperature_c Optional explicit temperature override in Celsius.
#' @return Named list with `altitude_m`, `temperature_c`, `pressure_hpa`.
#' @export
station_for_density_altitude <- function(density_altitude_m, explicit_temperature_c = NULL) {
  rust_station_for_density_altitude(density_altitude_m, explicit_temperature_c)
}

#' Validate a relative humidity reading (with sensor-band tolerance)
#'
#' @param value Humidity value (`0..100` percent, or `0..1` fraction if `is_fraction = TRUE`).
#' @param is_fraction Logical; `TRUE` for `0..1` fraction wire unit.
#' @return Named list with flown `percent` and `fraction`.
#' @export
validate_relative_humidity <- function(value, is_fraction = FALSE) {
  rust_validate_relative_humidity(value, isTRUE(is_fraction))
}

#' Validate combined station air conditions
#'
#' @param temperature_c Ambient temperature (C).
#' @param pressure_hpa Station pressure (hPa).
#' @param humidity_percent Relative humidity percent (`-5..105`).
#' @param altitude_m Station altitude (m).
#' @return Named list with `valid`, `density_kg_m3`, `speed_of_sound_mps`,
#'   `density_ratio`, and `flown_humidity_percent`.
#' @export
check_station_air <- function(temperature_c = 15,
                              pressure_hpa = 1013.25,
                              humidity_percent = 50,
                              altitude_m = 0) {
  rust_check_station_air(temperature_c, pressure_hpa, humidity_percent, altitude_m)
}

#' Run the versioned `atmosphere.density_altitude` v1 service
#'
#' @param request Named list conforming to `DensityAltitudeRequestV1` (containing
#'   `atmosphere` with explicit-SI `temperature_k`, `pressure_pa`,
#'   `relative_humidity` fraction `0..1`, `altitude_m`, `pressure_reference`).
#' @return Named list representing `DensityAltitudeResponseV1`.
#' @export
density_altitude <- function(request) {
  rust_density_altitude_v1(request)
}
