#' Create a validated `StationAir` handle
#'
#' Builds a "station air" object: the air at the place you are shooting, from the weather you
#' measured there. Use it to ask for the air density and speed of sound, or to check that the
#' numbers describe air that can exist. Bad inputs (for example a negative pressure) raise an
#' error.
#'
#' @param altitude_m Station altitude above mean sea level, in metres (both unit systems; this
#'   package's atmosphere functions are metric only).
#' @param temperature_c Air temperature at the station, in degrees Celsius.
#' @param pressure_hpa ABSOLUTE station pressure in hectopascals (hPa, the same as millibars).
#'   This is the pressure your gauge reads where you stand, not a sea-level "QNH" altimeter
#'   setting. Use [reduce_qnh()] to turn a QNH into station pressure first.
#' @param humidity_percent Relative humidity in percent, `0..100`. A sensor reading from `-5`
#'   to `105` is accepted and treated as `0` or `100`. Anything further out is an error.
#' @param density_ratio Optional. Air density divided by the standard sea-level density of
#'   1.225 kg/m^3 (so `1` is standard air). When given, it replaces the density worked out from
#'   the temperature, pressure and humidity. It must be above 0 and below 2.
#' @return A handle of class `"StationAirHandle"`. Call its methods with `$`, for example
#'   `s <- station_air(1500, 10, 850, 40); s$density_kg_m3()`. The methods take no arguments
#'   unless shown:
#'   * `altitude_m()`: station altitude, m.
#'   * `temperature_c()`: temperature, degrees Celsius.
#'   * `pressure_hpa()`: absolute station pressure, hPa.
#'   * `humidity_percent()`: relative humidity as flown, percent `0..100` (a sensor reading
#'     just outside the range comes back clamped).
#'   * `humidity_fraction()`: the same humidity as a fraction `0..1`.
#'   * `density_ratio()`: air density divided by 1.225 kg/m^3 (`1` is standard sea-level air).
#'   * `density_kg_m3()`: air density, kg/m^3.
#'   * `speed_of_sound_mps()`: speed of sound in moist air, m/s.
#'   * `as_list()`: a named list of `altitude_m`, `temperature_c`, `pressure_hpa`,
#'     `humidity_percent`, `density_ratio`, `density_kg_m3` and `speed_of_sound_mps`, in the
#'     units above.
#'   * `air_at(downrange_m, altitude_m)`: the air at another altitude above sea level
#'     (`altitude_m`, m), worked out from this station. `downrange_m` (m) is required but a
#'     lone station has no downrange variation, so it does not change the answer. Returns a
#'     named list of `density_kg_m3` (kg/m^3), `speed_of_sound_mps` (m/s), `temperature_k`
#'     (kelvin) and `pressure_pa` (pascals).
#' @examples
#' # A range at 5000 ft: 50 F, station pressure 25.0 inHg, 40 % humidity.
#' # The atmosphere functions are metric, so convert first.
#' s <- station_air(altitude_m = 5000 * 0.3048, temperature_c = (50 - 32) * 5 / 9,
#'                  pressure_hpa = 25.0 * 33.86388640341, humidity_percent = 40)
#' s$density_kg_m3()        # kg/m^3
#' s$density_ratio()        # 1 is standard sea-level air
#' s$speed_of_sound_mps()   # m/s
#' str(s$as_list())
#' # The air 300 m above the station
#' s$air_at(downrange_m = 0, altitude_m = 5000 * 0.3048 + 300)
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
#' An "atmosphere sock" lets the air change along the shot, in steps: for example thinner,
#' colder air over the first 300 m of a canyon shot and different air beyond. Each step is a
#' zone with its own weather. Zones are given in the order of their `until_m`, and they can be
#' passed in any order, because they are sorted for you.
#'
#' A zone applies to every distance LESS than its `until_m`. Beyond the last zone's `until_m`
#' the last zone keeps applying (the air never "ends", unlike a wind segment). Each zone's
#' temperature, pressure and humidity are the weather at the station's own altitude; the engine
#' lapses them up or down from there for the bullet's actual height.
#'
#' @param segments A `data.frame`, or a list of named lists, with one row (or element) per zone
#'   and these four required fields:
#'   * `temperature_c`: temperature in degrees Celsius.
#'   * `pressure_hpa`: absolute station pressure in hPa.
#'   * `humidity_percent`: relative humidity, percent (`0..100`; a sensor reading from `-5` to
#'     `105` is accepted).
#'   * `until_m`: distance downrange, in metres, where the zone ends. Must be above 0; `Inf` is
#'     allowed. The unit is metres in both unit systems.
#'
#'   The old unit-less names (`temperature`, `pressure`, `humidity`, `until`) are refused.
#' @return A handle of class `"AtmoSockHandle"` with these methods:
#'   * `is_empty()`: `TRUE` when there are no zones (which means "use the station's own air").
#'   * `atmo_for_range(downrange_m)`: the zone that applies at `downrange_m` (metres). Returns a
#'     named list of `temperature_c` (degrees Celsius), `pressure_hpa` (hPa) and
#'     `humidity_percent` (percent). An empty handle returns standard sea-level air
#'     (15 C, 1013.25 hPa, 50 percent).
#'
#'   Pass the handle's zones to [air_at()] through its `atmo_segments` argument.
#' @examples
#' # Cold canyon air for the first 300 m, then warmer air (metres in both unit systems)
#' zones <- data.frame(temperature_c = c(5, 12), pressure_hpa = c(870, 900),
#'                     humidity_percent = c(60, 40), until_m = c(300, Inf))
#' sock <- atmo_sock(zones)
#' str(sock$atmo_for_range(100))   # the first zone
#' str(sock$atmo_for_range(500))   # the second zone
#' # The air the bullet meets 100 m and 500 m downrange, for a station at 1200 m
#' air_at(list(altitude_m = 1200), downrange_m = c(100, 500), altitude_m = 1200,
#'        atmo_segments = zones)
#' @export
atmo_sock <- function(segments) {
  AtmoSockHandle$new(segments)
}

#' Calculate air density and speed of sound at one or more altitudes
#'
#' For each altitude the function uses the ICAO standard atmosphere (the "textbook" air for
#' that height) unless you override the temperature or the pressure. It then returns the humid
#' air density and speed of sound.
#'
#' @param altitude_m Numeric vector of altitudes above mean sea level, in metres. `NA` gives
#'   `NA`.
#' @param temp_override_c Optional temperature in degrees Celsius, used at EVERY altitude
#'   instead of the standard temperature for that altitude.
#' @param press_override_hpa Optional pressure in hPa, used at EVERY altitude instead of the
#'   standard pressure for that altitude. It is applied as given (it is not lapsed with
#'   altitude).
#' @param humidity_percent Relative humidity in percent, `0..100` (default `50`). A single
#'   number, used for every altitude. A value outside `0..100` is clamped, not refused.
#' @return A `data.frame` with one row per altitude and three numeric columns:
#'   * `altitude_m`: the altitude you passed, m.
#'   * `density_kg_m3`: moist-air density, kg/m^3.
#'   * `speed_of_sound_mps`: speed of sound in moist air, m/s.
#' @examples
#' # Standard air at sea level, 5000 ft and 10000 ft
#' calculate_atmosphere(altitude_m = c(0, 5000, 10000) * 0.3048)
#' # The same heights on a 30 C day at 80 % humidity
#' calculate_atmosphere(c(0, 5000, 10000) * 0.3048, temp_override_c = 30,
#'                      humidity_percent = 80)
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
#' Air density from the CIPM-2007 formula, the one the whole engine uses. Damp air is lighter
#' than dry air, so a higher humidity gives a slightly lower density.
#'
#' @param temp_c Temperature in degrees Celsius (numeric vector).
#' @param pressure_hpa Absolute station pressure in hPa (numeric vector).
#' @param humidity_percent Relative humidity in percent, `0..100` (numeric vector). A value
#'   outside `0..100` is clamped, not refused.
#' @return Numeric vector of air densities in kg/m^3. The three inputs are recycled when one of
#'   them has length 1; any other length mismatch is an error. An `NA` input gives `NA`.
#' @examples
#' # 59 F and 90 F at a station pressure of 29.92 inHg, 50 % humidity (kg/m^3)
#' air_density_cipm(temp_c = (c(59, 90) - 32) * 5 / 9, pressure_hpa = 29.92 * 33.86388640341,
#'                  humidity_percent = 50)
#' # Damp air is lighter than dry air
#' air_density_cipm(temp_c = 25, pressure_hpa = 1013.25, humidity_percent = c(0, 100))
#' @export
air_density_cipm <- function(temp_c = 15, pressure_hpa = 1013.25, humidity_percent = 50) {
  rust_air_density_cipm(as.double(temp_c), as.double(pressure_hpa), as.double(humidity_percent))
}

#' Moist-air speed of sound (vectorized)
#'
#' Speed of sound in humid air. It rises with temperature and, slightly, with humidity.
#'
#' @param temp_k Temperature in kelvin (numeric vector). `288.15` is 15 degrees Celsius.
#' @param pressure_pa Pressure in pascals (numeric vector). `101325` is 1013.25 hPa. Note the
#'   unit: most other functions in this package take hPa.
#' @param humidity_percent Relative humidity in percent, `0..100` (numeric vector). A value
#'   outside `0..100` is clamped, not refused.
#' @return Numeric vector of speeds of sound in m/s. The three inputs are recycled when one of
#'   them has length 1; any other length mismatch is an error. An `NA` input gives `NA`.
#' @examples
#' # 0 C and 30 C, at 850 hPa (85000 Pa) and 50 % humidity (m/s)
#' moist_speed_of_sound(temp_k = c(0, 30) + 273.15, pressure_pa = 850 * 100,
#'                      humidity_percent = 50)
#' # A 90 F day at standard pressure, in ft/s
#' moist_speed_of_sound(temp_k = (90 - 32) * 5 / 9 + 273.15) / 0.3048
#' @export
moist_speed_of_sound <- function(temp_k = 288.15, pressure_pa = 101325, humidity_percent = 50) {
  rust_moist_speed_of_sound(as.double(temp_k), as.double(pressure_pa), as.double(humidity_percent))
}

#' Local atmosphere lapse from base station conditions
#'
#' Starts from the air at a base (station) altitude and works out the air at another altitude
#' above sea level, using the standard fall of temperature and pressure with height. This is
#' the older "give me a base density ratio" interface. Prefer [station_air()] and
#' `$air_at()`, or [air_at()], for new code.
#'
#' @param altitude_m The altitude you want the air at, in metres above mean sea level.
#' @param base_alt_m Base station altitude, in metres above mean sea level.
#' @param base_temp_c Base station temperature, in degrees Celsius.
#' @param base_press_hpa Base station absolute pressure, in hPa.
#' @param base_ratio Base station air density divided by 1.225 kg/m^3 (`1` is standard
#'   sea-level air). You must supply the value that matches the base temperature, pressure and
#'   humidity; it is used as given, not recomputed. [station_air()] will compute it for you.
#' @param humidity_percent Relative humidity at the base station, percent `0..100` (default
#'   `50`). Pass `NULL` for the older dry-air calculation.
#' @return A named list with `density_kg_m3` (air density at `altitude_m`, kg/m^3) and
#'   `speed_of_sound_mps` (m/s).
#' @examples
#' # Base station at 1500 m: 10 C, 850 hPa, 40 % humidity. The air 300 m higher:
#' base <- station_air(altitude_m = 1500, temperature_c = 10, pressure_hpa = 850,
#'                     humidity_percent = 40)
#' str(local_atmosphere(altitude_m = 1800, base_alt_m = 1500, base_temp_c = 10,
#'                      base_press_hpa = 850, base_ratio = base$density_ratio(),
#'                      humidity_percent = 40))
#' # The newer interface gives the same air
#' str(base$air_at(downrange_m = 0, altitude_m = 1800))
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
#' Gives the air density and speed of sound at a given downrange distance and altitude. The
#' "station" is where you stand; the function lapses the air up or down from it, and (when you
#' pass `atmo_segments`) switches to a different zone's weather at the right distance.
#'
#' @param atmosphere A named list, or `NULL` (standard sea-level air: 0 m, 15 C, 1013.25 hPa,
#'   50 percent). It takes one of two forms.
#'
#'   Station air (all fields optional):
#'   * `altitude_m`: station altitude above mean sea level, m (default `0`).
#'   * `temperature_c`: degrees Celsius. If left out, the standard temperature for the altitude
#'     is used.
#'   * `pressure_hpa`: ABSOLUTE station pressure, hPa. If left out, the standard pressure for
#'     the altitude is used.
#'   * `humidity_percent`: percent `0..100` (default `50`).
#'   * `density_ratio`: optional, air density divided by 1.225 kg/m^3; overrides the computed
#'     density.
#'   * `temperature_supplied`, `pressure_supplied`: optional logicals. By default a field is
#'     "supplied" when you included it. Set one to `FALSE` to have the engine treat the value
#'     as a placeholder and use the standard value for the altitude instead.
#'
#'   Uniform air (both fields required; the air is the same everywhere):
#'   * `density_kg_m3`: air density, kg/m^3.
#'   * `speed_of_sound_mps`: speed of sound, m/s.
#' @param downrange_m Numeric vector of distances downrange, in metres. Only matters when
#'   `atmo_segments` is given.
#' @param altitude_m Numeric vector of altitudes above MEAN SEA LEVEL, in metres, not above the
#'   station: the default 0 is sea level, so for a station at 1500 m pass 1500 to read the
#'   station's own air. `downrange_m` and `altitude_m` must have the same length, or one of
#'   them must have length 1.
#' @param atmo_segments Optional downrange atmosphere zones, a `data.frame` or list of named
#'   lists with the fields `temperature_c` (Celsius), `pressure_hpa` (hPa),
#'   `humidity_percent` (percent) and `until_m` (metres downrange where the zone ends). See
#'   [atmo_sock()] for how zones apply. Ignored for uniform air.
#' @return A `data.frame` with one row per query and these columns:
#'   * `density_kg_m3`: air density, kg/m^3.
#'   * `speed_of_sound_mps`: speed of sound, m/s.
#'   * `temperature_k`: air temperature, kelvin.
#'   * `pressure_pa`: air pressure, pascals (not hPa).
#'
#'   For uniform air, `pressure_pa` is `NA` (uniform air has no pressure) and `temperature_k`
#'   is the dry-air temperature that gives its speed of sound.
#' @examples
#' # A station at 1500 m: 10 C, 850 hPa, 40 % humidity. The air at the muzzle and 100 m
#' # higher (altitudes above sea level, not above the station):
#' stn <- list(altitude_m = 1500, temperature_c = 10, pressure_hpa = 850,
#'             humidity_percent = 40)
#' air_at(stn, downrange_m = 0, altitude_m = c(1500, 1600))
#' # Standard sea-level air
#' air_at()
#' # Uniform air, the same everywhere
#' air_at(list(density_kg_m3 = 1.1, speed_of_sound_mps = 340))
#' @export
air_at <- function(atmosphere = NULL,
                   downrange_m = 0,
                   altitude_m = 0,
                   atmo_segments = NULL) {
  .check_flown_lists(atmosphere = atmosphere, kernel_air = TRUE)
  rust_air_at(atmosphere, atmo_segments, as.double(downrange_m), as.double(altitude_m))
}

#' Reduce sea-level QNH altimeter pressure to local station pressure
#'
#' Weather reports and airport (METAR) data give pressure as a QNH, the pressure "corrected to
#' sea level". The engine needs the actual pressure where you stand (station pressure), which
#' is lower the higher you are. This function does the conversion with the altimeter-setting
#' relation on ICAO standard constants. The result for a QNH of 1013.25 hPa is the standard
#' station pressure for that altitude.
#'
#' @param qnh_hpa Sea-level QNH pressure in hPa (numeric vector).
#' @param altitude_m Station altitude above mean sea level, in metres (numeric vector).
#' @return Numeric vector of absolute station pressures in hPa. Length 1 inputs are recycled;
#'   any other length mismatch is an error. An `NA` input gives `NA`.
#' @examples
#' # The airport reports a QNH (altimeter setting) of 30.12 inHg; you shoot at 5000 ft.
#' p <- reduce_qnh(qnh_hpa = 30.12 * 33.86388640341, altitude_m = 5000 * 0.3048)
#' p             # station pressure, hPa
#' p / 33.86388640341   # the same in inHg
#' # A QNH of 1013.25 hPa gives the standard station pressure at each altitude
#' reduce_qnh(1013.25, altitude_m = c(0, 1000, 2000))
#' @export
reduce_qnh <- function(qnh_hpa, altitude_m) {
  rust_reduce_qnh_to_station_pressure(as.double(qnh_hpa), as.double(altitude_m))
}

#' Resolve station temperature and pressure honoring presence and pressure mode
#'
#' Decides which temperature and pressure a shot will really fly. If you did not supply a
#' value, the engine treats it as missing and uses the standard value for the altitude (about
#' 6.5 C colder per 1000 m). If you did supply it, it flies exactly as given, even if it
#' happens to equal the sea-level default. A pressure declared as a QNH is first reduced to
#' station pressure (see [reduce_qnh()]).
#'
#' @param temperature_c Temperature in degrees Celsius.
#' @param pressure_hpa Pressure in hPa. Absolute station pressure when `pressure_mode` is
#'   `"absolute"`, a sea-level QNH when it is `"qnh"`.
#' @param altitude_m Station altitude above mean sea level, in metres.
#' @param pressure_mode `"absolute"` (the default) or `"qnh"`.
#' @param temperature_supplied Logical; `TRUE` when `temperature_c` is a real reading. When
#'   `FALSE`, a temperature equal to the sea-level default (15 C, within 0.1) at an altitude
#'   above 1 m is replaced by the standard temperature for the altitude.
#' @param pressure_supplied Logical; `TRUE` when `pressure_hpa` is a real reading. When
#'   `FALSE`, a pressure equal to the sea-level default (1013.25 hPa, within 0.5) at an
#'   altitude above 1 m is replaced by the standard pressure for the altitude.
#' @return A named list with the resolved `temperature_c` (degrees Celsius) and `pressure_hpa`
#'   (absolute station pressure, hPa).
#' @examples
#' # Readings you took at 1500 m fly as given, even 15 C and 1013.25 hPa
#' str(resolve_station_conditions(temperature_c = 15, pressure_hpa = 1013.25,
#'                                altitude_m = 1500, temperature_supplied = TRUE,
#'                                pressure_supplied = TRUE))
#' # Defaults you did not supply become the standard air at 1500 m
#' str(resolve_station_conditions(altitude_m = 1500))
#' # A QNH of 1020 hPa is reduced to the station pressure
#' str(resolve_station_conditions(temperature_c = 10, pressure_hpa = 1020, altitude_m = 1500,
#'                                pressure_mode = "qnh", temperature_supplied = TRUE,
#'                                pressure_supplied = TRUE))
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
#' A common mistake is to enter a sea-level pressure (or a QNH) as the station pressure at a
#' high altitude. This compares your pressure with the ICAO standard pressure at that altitude
#' and flags a gross mismatch. It changes nothing; use it to warn.
#'
#' @param station_pressure_pa Absolute station pressure in pascals (not hPa).
#' @param altitude_m Station altitude above mean sea level, in metres.
#' @return A named list with:
#'   * `icao_standard_pa`: the standard pressure at `altitude_m`, pascals.
#'   * `ratio`: `station_pressure_pa` divided by `icao_standard_pa` (`1` is standard).
#'   * `implausible`: `TRUE` when `ratio` is below 0.85 or above 1.08, or is not finite.
#'     Recorded weather stays inside that band, so `TRUE` means the pressure probably belongs
#'     to a different altitude. It is a coarse check: 101325 Pa passes up to about 645 m.
#' @examples
#' # A sea-level pressure entered as the station pressure at 1500 m is flagged
#' str(station_pressure_plausibility(station_pressure_pa = 1013.25 * 100, altitude_m = 1500))
#' # A real station reading there passes
#' station_pressure_plausibility(850 * 100, altitude_m = 1500)$implausible
#' @export
station_pressure_plausibility <- function(station_pressure_pa, altitude_m) {
  rust_station_pressure_plausibility(station_pressure_pa, altitude_m)
}

#' Pressure altitude from station pressure
#'
#' Pressure altitude is the height in the standard atmosphere that has your station pressure.
#' It is the altitude an aircraft altimeter reads when set to 1013.25 hPa.
#'
#' @param station_pressure_hpa Numeric vector of absolute station pressures in hPa.
#' @param method `"icao"` (the default; layered ICAO standard atmosphere, answer in metres) or
#'   `"nws_ft"` (the National Weather Service troposphere formula, answer in feet). The two
#'   agree to within rounding for ordinary pressures once the units are converted.
#' @return Numeric vector of pressure altitudes: metres for `"icao"`, feet for `"nws_ft"`.
#'   An `NA` input gives `NA`.
#' @examples
#' pressure_altitude(c(1013.25, 850))                     # metres
#' pressure_altitude(c(1013.25, 850), method = "nws_ft")  # feet
#' # From a station pressure read in inHg
#' pressure_altitude(25.0 * 33.86388640341, method = "nws_ft")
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
#' Density altitude is the height in the standard atmosphere where the air is as thin as the
#' air you are in. The FAA rule of thumb takes the NWS pressure altitude and adds 120 ft for
#' every degree Celsius the temperature is above standard. It ignores humidity. For a figure
#' that includes humidity use [density_matched_altitude()].
#'
#' @param station_pressure_hpa Absolute station pressure in hPa (a single number).
#' @param temperature_f Ambient temperature in degrees FAHRENHEIT (a single number).
#' @return Density altitude in feet (a single number).
#' @examples
#' # Station pressure 25.0 inHg on an 85 F day (feet)
#' faa_density_altitude(station_pressure_hpa = 25.0 * 33.86388640341, temperature_f = 85)
#' # Standard sea-level air
#' faa_density_altitude(1013.25, 59)
#' @export
faa_density_altitude <- function(station_pressure_hpa, temperature_f) {
  rust_faa_rule_density_altitude_ft(station_pressure_hpa, temperature_f)
}

#' Density-matched standard altitude (meters)
#'
#' The height in the standard atmosphere that has the same actual air density as your air,
#' humidity included. It is the physically exact way to state density altitude, and it differs
#' a little from the FAA rule of thumb ([faa_density_altitude()]).
#'
#' @param temperature_c Ambient temperature in degrees Celsius (a single number).
#' @param station_pressure_hpa Absolute station pressure in hPa (a single number).
#' @param humidity_percent Relative humidity in percent, `0..100` (default `50`). A value
#'   outside `0..100` is clamped, not refused.
#' @return Density-matched standard altitude, in metres (a single number).
#' @examples
#' # 10 C, 850 hPa, 40 % humidity
#' da <- density_matched_altitude(temperature_c = 10, station_pressure_hpa = 850,
#'                                humidity_percent = 40)
#' da            # metres
#' da / 0.3048   # feet
#' # The FAA rule of thumb for the same air, in feet (it ignores humidity)
#' faa_density_altitude(850, temperature_f = 10 * 9 / 5 + 32)
#' @export
density_matched_altitude <- function(temperature_c, station_pressure_hpa, humidity_percent = 50) {
  rust_density_matched_altitude_m(temperature_c, station_pressure_hpa, humidity_percent)
}

#' Resolve a physical station `(altitude_m, temperature_c, pressure_hpa)` from density altitude
#'
#' The reverse of [faa_density_altitude()]: given a density altitude, find a station (altitude,
#' temperature and pressure) that has it by the FAA rule. With no temperature, the standard
#' temperature for that altitude is used, so the station's altitude equals the density altitude.
#' An error is raised for a density altitude no air has (for example 50 000 m with no hot
#' temperature given).
#'
#' @param density_altitude_m Target density altitude, in metres.
#' @param explicit_temperature_c Optional temperature in degrees Celsius. When given, the
#'   pressure (and so the station altitude) is solved to match the density altitude at that
#'   temperature.
#' @return A named list with `altitude_m` (station altitude, m), `temperature_c` (degrees
#'   Celsius) and `pressure_hpa` (absolute station pressure, hPa).
#' @examples
#' # A density altitude of 1500 m at the standard temperature
#' str(station_for_density_altitude(1500))
#' # 8000 ft density altitude on a 95 F day
#' st <- station_for_density_altitude(8000 * 0.3048, explicit_temperature_c = (95 - 32) * 5 / 9)
#' st$altitude_m / 0.3048     # station altitude, feet
#' st$pressure_hpa / 33.86388640341  # station pressure, inHg
#' # The FAA rule gives the 8000 ft back
#' faa_density_altitude(st$pressure_hpa, temperature_f = 95)
#' @export
station_for_density_altitude <- function(density_altitude_m, explicit_temperature_c = NULL) {
  rust_station_for_density_altitude(density_altitude_m, explicit_temperature_c)
}

#' Validate a relative humidity reading (with sensor-band tolerance)
#'
#' Checks a humidity number and returns it both ways. Sensors can read slightly outside the
#' possible range (above 100 in fog, below 0 in very dry air), so a reading within 5 percentage
#' points of the range is accepted and clamped. A value further out is almost always a unit
#' mistake (a percent given as a fraction, or the reverse) and is an error.
#'
#' @param value Humidity: percent `0..100` (accepted from `-5` to `105`), or a fraction `0..1`
#'   (accepted from `-0.05` to `1.05`) when `is_fraction = TRUE`.
#' @param is_fraction Logical; `TRUE` when `value` is a `0..1` fraction instead of a percent.
#' @return A named list with `percent` (`0..100`) and `fraction` (`0..1`), both clamped into
#'   range, so a reading of `103` percent returns `percent = 100`, `fraction = 1`.
#' @examples
#' str(validate_relative_humidity(45))                        # a percent
#' str(validate_relative_humidity(0.45, is_fraction = TRUE))  # a fraction
#' str(validate_relative_humidity(103))                       # fog: read as 100
#' # Too far out to be a sensor reading
#' try(validate_relative_humidity(120))
#' @export
validate_relative_humidity <- function(value, is_fraction = FALSE) {
  rust_validate_relative_humidity(value, isTRUE(is_fraction))
}

#' Validate combined station air conditions
#'
#' Checks that a temperature, pressure, humidity and altitude describe air that can exist, and
#' reports its density and speed of sound. Raises an error if not (for example a temperature
#' at or below absolute zero, a pressure of 0 or less, or a humidity far outside `0..100`).
#'
#' @param temperature_c Ambient temperature, degrees Celsius.
#' @param pressure_hpa Absolute station pressure, hPa.
#' @param humidity_percent Relative humidity, percent (accepted from `-5` to `105`; the value
#'   is clamped into `0..100`).
#' @param altitude_m Station altitude above mean sea level, metres.
#' @return A named list with:
#'   * `valid`: always `TRUE` (a problem raises an error instead).
#'   * `density_kg_m3`: air density, kg/m^3.
#'   * `speed_of_sound_mps`: speed of sound, m/s.
#'   * `density_ratio`: density divided by 1.225 kg/m^3 (`1` is standard sea-level air).
#'   * `flown_humidity_percent`: the humidity actually used, percent, after clamping.
#' @examples
#' # 50 F, station pressure 25.0 inHg, 40 % humidity, at 5000 ft
#' a <- check_station_air(temperature_c = (50 - 32) * 5 / 9, pressure_hpa = 25.0 * 33.86388640341,
#'                        humidity_percent = 40, altitude_m = 5000 * 0.3048)
#' a$density_kg_m3        # kg/m^3
#' a$speed_of_sound_mps   # m/s
#' a$density_ratio
#' # Air that cannot exist is an error
#' try(check_station_air(pressure_hpa = 0))
#' @export
check_station_air <- function(temperature_c = 15,
                              pressure_hpa = 1013.25,
                              humidity_percent = 50,
                              altitude_m = 0) {
  rust_check_station_air(temperature_c, pressure_hpa, humidity_percent, altitude_m)
}

#' Run the versioned `atmosphere.density_altitude` v1 service
#'
#' Reports the pressure altitude, both kinds of density altitude and the air density for one
#' station, using the same rules as a full trajectory solve. Every field you leave out is
#' filled in the way a solve would fill it, and the response lists what it filled in.
#'
#' @param request A named list with one element, `atmosphere`, itself a named list. All of its
#'   fields are optional, and all are in SI units (note: humidity is a FRACTION here, not a
#'   percent; sending `50` is refused):
#'   * `altitude_m`: station altitude above mean sea level, metres (default `0`).
#'   * `temperature_k`: temperature, KELVIN (default: the standard temperature for the
#'     altitude).
#'   * `pressure_pa`: pressure, PASCALS (default: the standard pressure for the altitude).
#'   * `relative_humidity`: fraction `0..1` (default `0.5`).
#'   * `pressure_reference`: `"absolute"` (default; `pressure_pa` is station pressure) or
#'     `"qnh"` (`pressure_pa` is a sea-level altimeter setting, reduced to station pressure
#'     before use).
#'
#'   Unknown field names (for example `temperature_c`) are refused. An empty `atmosphere`
#'   (`list(atmosphere = list())`, which is also the default request) fills in every field:
#'   standard sea-level air. A request without `atmosphere`, such as a plain `list()`, is
#'   refused.
#' @return A named list (`DensityAltitudeResponseV1`) with:
#'   * `atmosphere`: the air after resolution, a list of `altitude_m` (m), `temperature_k` (K),
#'     `pressure_pa` (Pa, station pressure, already reduced if a QNH was sent),
#'     `relative_humidity` (fraction) and, when you sent it, `pressure_reference` (echoed as
#'     you sent it; do not feed the response back in as a request).
#'   * `pressure_altitude`: a list of `m` (metres) and `ft` (feet), the NWS pressure altitude
#'     of the station pressure.
#'   * `density_altitude`: a list of two figures, each a list of `m` and `ft`:
#'     `faa_rule` (pressure altitude plus 120 ft per degree Celsius above standard; ignores
#'     humidity) and `density_matched` (the standard-atmosphere height with the same real air
#'     density, humidity included).
#'   * `air_density_kg_m3`: moist-air density, kg/m^3, the density the solver uses at the
#'     muzzle.
#'   * `assumptions`: a list (empty when you gave everything) of notes about each default
#'     applied or QNH reduction made, each with `code`, `message` and `path` (where in the
#'     request it applied, for example `"$.atmosphere.temperature_k"`).
#' @examples
#' # A shooter at 1500 m, 288 K, 840 hPa, 50 percent humidity
#' r <- density_altitude(list(atmosphere = list(
#'   altitude_m = 1500, temperature_k = 288.15, pressure_pa = 84000,
#'   relative_humidity = 0.5
#' )))
#' r$density_altitude$faa_rule$ft
#' r$density_altitude$density_matched$m
#' r$air_density_kg_m3
#' # With every field left out: standard sea-level air, and what was filled in
#' d <- density_altitude(list(atmosphere = list()))
#' d$density_altitude$faa_rule$ft
#' vapply(d$assumptions, `[[`, "", "path")
#' @export
density_altitude <- function(request = list(atmosphere = as_json_object())) {
  # An empty R list() has no names, so it would travel as a JSON array; the request and its
  # `atmosphere` are both objects, so send an empty one as an object.
  if (is.list(request) && length(request) == 0L) request <- as_json_object()
  if (is.list(request) && is.list(request[["atmosphere"]]) && length(request[["atmosphere"]]) == 0L) {
    request[["atmosphere"]] <- as_json_object()
  }
  rust_density_altitude_v1(request)
}
