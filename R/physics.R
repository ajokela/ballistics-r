#' Litz spin drift approximation (vectorized)
#'
#' Spin drift is the slow sideways push a spinning bullet gets as it flies. A right-hand twist
#' barrel pushes the bullet to the right, and a left-hand twist pushes it to the left. This uses
#' Bryan Litz's fit, `drift (inches) = 1.25 * (Sg + 1.2) * t^1.83`. It is the same model the
#' trajectory solver uses.
#'
#' @param sg Numeric vector of gyroscopic stability factors (Sg, no unit). Sg above 1 means the
#'   bullet is gyroscopically stable; 1.5 or more is considered good.
#' @param t_s Numeric vector of times of flight, in seconds. `sg` and `t_s` are recycled when one
#'   has length 1; any other length mismatch is an error.
#' @param is_twist_right Logical; `TRUE` for right-hand twist. Only used when
#'   `units = "metric"`.
#' @param units `"metric"` (signed drift in metres) or `"imperial"` (unsigned drift in inches).
#' @return Numeric vector of spin drift. With `"metric"`, metres, positive to the RIGHT of the line
#'   of fire for a right-hand twist and negative (to the left) for a left-hand twist. With
#'   `"imperial"`, inches, always positive (a size only; the twist direction is not applied).
#' @examples
#' # Sg 2.0 bullet, 1.5 s of flight
#' litz_spin_drift(2, 1.5)                     # metres, + is right
#' litz_spin_drift(2, 1.5, units = "imperial") # inches
#' @export
litz_spin_drift <- function(sg, t_s, is_twist_right = TRUE, units = c("metric", "imperial")) {
  units <- match.arg(units)
  if (units == "metric") {
    rust_litz_drift_meters(as.double(sg), as.double(t_s), isTRUE(is_twist_right))
  } else {
    rust_litz_drift_inches(as.double(sg), as.double(t_s))
  }
}

#' Compute effective gyroscopic stability factor (Sg) from `BallisticInputs`
#'
#' Miller stability for a bullet at the muzzle, using the engine's own correction for muzzle
#' velocity and for temperature and pressure (a dry-air rule; humidity does not change it). If the
#' bullet length is missing or not above 0, it is estimated from the diameter and mass. This is the
#' Sg the engine feeds to Litz spin drift.
#'
#' Below 1120 ft/s the velocity correction keeps its 1120 ft/s value (engine 0.54.0; Miller
#' 2005, Courtney & Miller 2012). Through 0.53.0 it kept falling below the speed of sound, so a
#' subsonic load read less stable than it is: a 300 BLK 220 gr, 1.5 in long, from a 1:8 in
#' twist at 1000 ft/s gives 2.049, where it gave 1.973.
#'
#' @param inputs A named list as built by [ballistic_inputs()], in SI units. Fields used:
#'   * `bullet_mass`: kg.
#'   * `bullet_diameter`: m.
#'   * `bullet_length`: m (estimated when missing or 0).
#'   * `plastic_tip_length`: m, part of `bullet_length`: the Courtney & Miller plastic-tip
#'     correction, which takes the bullet's moment of inertia from its metal length. It needs a
#'     stated `bullet_length` and must be shorter than it; see [ballistic_inputs()].
#'   * `twist_rate`: inches per turn, the one non-SI field (its sign is ignored).
#'   * `muzzle_velocity`: m/s.
#'
#'   The list is NOT unit-converted here: pass SI values even if you built it for imperial use. A
#'   twist rate of 0 gives Sg `0`.
#' @param temp_c Air temperature in degrees Celsius. Left out, the air `inputs` names (its
#'   `temperature`, or the standard value at its `altitude`), or 15 °C if it names none.
#' @param press_hpa Absolute station pressure in hPa. Left out, the air `inputs` names (its
#'   `pressure`, or the standard value at its `altitude`), or 1013.25 hPa if it names none.
#' @return A single number: Miller's Sg (no unit). Above 1 is stable; 1.5 or more is good.
#' @examples
#' # .308, 175 gr, 1.24 in long, 2650 ft/s, 1:10 in twist. The list is SI, so convert.
#' inp <- ballistic_inputs(bc_value = 0.262, bc_type = "G7",
#'                         bullet_mass = 175 * 0.00006479891, # grains to kg
#'                         muzzle_velocity = 2650 * 0.3048,   # ft/s to m/s
#'                         bullet_diameter = 0.308 * 0.0254,  # inches to m
#'                         bullet_length = 1.24 * 0.0254,     # inches to m
#'                         twist_rate = 10)                   # inches per turn (not converted)
#' effective_sg(inp)                                  # 15 C, 1013.25 hPa: about 2.42
#' effective_sg(inp, temp_c = (20 - 32) * 5 / 9)      # a 20 F day: about 2.23
#'
#' # A tipped 178 gr .308, 1.40 in long with a 0.12 in plastic tip, 2650 ft/s, 1:10 in twist
#' tipped <- ballistic_inputs(bullet_mass = 178 * 0.00006479891,
#'                            muzzle_velocity = 2650 * 0.3048,
#'                            bullet_diameter = 0.308 * 0.0254,
#'                            bullet_length = 1.40 * 0.0254, twist_rate = 10)
#' effective_sg(tipped)                                                   # about 1.73
#' effective_sg(modifyList(tipped, list(plastic_tip_length = 0.12 * 0.0254)))  # about 2.05
#' @export
effective_sg <- function(inputs = ballistic_inputs(), temp_c = NULL, press_hpa = NULL) {
  .check_flown_lists(inputs)
  rust_effective_sg_from_inputs(inputs, temp_c, press_hpa)
}

#' Compute bullet spin rate from velocity and barrel twist
#'
#' @param velocity_mps Bullet velocity in metres per second.
#' @param twist_rate_inches Barrel twist in inches per turn (for a 1:10 barrel, `10`). A twist of 0
#'   or less gives a spin rate of 0.
#' @return A named list with `rps` (revolutions per second) and `rad_s` (radians per second).
#' @examples
#' # 2650 ft/s from a 1:10 in barrel
#' s <- spin_rate(velocity_mps = 2650 * 0.3048, twist_rate_inches = 10)
#' s$rps    # revolutions per second
#' s$rad_s  # radians per second
#' @export
spin_rate <- function(velocity_mps, twist_rate_inches) {
  rust_calculate_spin_rate(velocity_mps, twist_rate_inches)
}

#' Dynamic gyroscopic stability from bullet geometry and spin rate
#'
#' Miller stability at the CURRENT speed, using the spin rate you give (the twist is worked back
#' from the spin and the speed). It includes the engine's velocity correction (relative to 2800 fps,
#' and below 1120 ft/s kept at its 1120 ft/s value from engine 0.54.0, as in [effective_sg()])
#' and a correction for air density (relative to 1.225 kg/m^3).
#'
#' @param bullet_mass_grains Bullet weight, in grains.
#' @param velocity_mps Current velocity, in m/s.
#' @param spin_rate_rad_s Spin rate, in radians per second (see [spin_rate()]). A spin of 0 gives
#'   `0`.
#' @param caliber_inches Bullet diameter, in inches.
#' @param length_inches Bullet length, in inches.
#' @param air_density_kg_m3 Air density, in kg/m^3 (default 1.225, standard sea-level air).
#' @return A single number: the stability factor Sg (no unit). Above 1 is stable.
#' @examples
#' # .308, 175 gr, 1.24 in long, at 2650 ft/s from a 1:10 in barrel
#' v <- 2650 * 0.3048                          # ft/s to m/s
#' spin <- spin_rate(v, 10)$rad_s
#' dynamic_stability_spin(bullet_mass_grains = 175, velocity_mps = v, spin_rate_rad_s = spin,
#'                        caliber_inches = 0.308, length_inches = 1.24)
#' # Thinner air is more stable
#' dynamic_stability_spin(175, v, spin, 0.308, 1.24, air_density_kg_m3 = 1.0)
#' @export
dynamic_stability_spin <- function(bullet_mass_grains, velocity_mps, spin_rate_rad_s,
                                   caliber_inches, length_inches, air_density_kg_m3 = 1.225) {
  rust_calculate_dynamic_stability_spin(
    bullet_mass_grains, velocity_mps, spin_rate_rad_s,
    caliber_inches, length_inches, air_density_kg_m3
  )
}

#' Equilibrium yaw of repose and convergence rate
#'
#' The yaw of repose is the small, steady angle between a spinning bullet's nose and its direction
#' of travel, caused by gravity bending the flight path down. It is what makes spin drift happen.
#' The value is the flat-fire size of that angle (a magnitude, always positive). Wind does not
#' change it: crosswind yaw is a short transient that this model leaves out.
#'
#' @param stability_factor Gyroscopic stability Sg (no unit). At 1 or below the result is 0.
#' @param velocity_mps Velocity, in m/s.
#' @param spin_rate_rad_s Spin rate, in radians per second. A spin of 0 gives 0.
#' @param wind_velocity_mps Crosswind in m/s. Accepted for compatibility; it does not change the
#'   result.
#' @param pitch_rate_rad_s Pitch rate, in radians per second. Only used for the convergence rate
#'   when `use_pitch_damping = TRUE`.
#' @param air_density_kg_m3 Air density, in kg/m^3.
#' @param caliber_inches Bullet diameter, in inches.
#' @param length_inches Bullet length, in inches.
#' @param mass_grains Bullet weight, in grains.
#' @param mach Mach number (velocity divided by the speed of sound). Pitch damping is only used
#'   when above 0.
#' @param bullet_type Bullet type: `"match"` (default), `"hunting"`, `"fmj"` or `"vld"`.
#'   Any other name is an error. It picks the pitch-damping coefficients.
#' @param use_pitch_damping Logical. When `TRUE` (and `mach` is above 0) the convergence rate is
#'   worked out from pitch damping. When `FALSE` it is `0`.
#' @return A named list with `yaw_rad` (the yaw of repose, radians, a magnitude) and
#'   `convergence_rate` (1/s: positive means a disturbance dies out, negative means it grows; `0.1`
#'   is returned when `pitch_rate_rad_s` is 0).
#' @examples
#' # .308, 175 gr, 1.24 in long, Sg 2.42, at 2650 ft/s from a 1:10 in barrel
#' v <- 2650 * 0.3048                          # ft/s to m/s
#' y <- yaw_of_repose(stability_factor = 2.42, velocity_mps = v,
#'                    spin_rate_rad_s = spin_rate(v, 10)$rad_s, pitch_rate_rad_s = 0.5,
#'                    caliber_inches = 0.308, length_inches = 1.24, mass_grains = 175,
#'                    mach = v / 340.29)       # 340.29 m/s: the speed of sound at 15 C
#' y$yaw_rad           # radians
#' y$convergence_rate  # 1/s; positive, so a disturbance dies out
#' @export
yaw_of_repose <- function(stability_factor, velocity_mps, spin_rate_rad_s,
                          wind_velocity_mps = 0, pitch_rate_rad_s = 0,
                          air_density_kg_m3 = 1.225, caliber_inches = 0.308,
                          length_inches = 1.24, mass_grains = 168, mach = 2.0,
                          bullet_type = "match", use_pitch_damping = TRUE) {
  rust_calculate_yaw_of_repose(
    stability_factor, velocity_mps, spin_rate_rad_s, wind_velocity_mps,
    pitch_rate_rad_s, air_density_kg_m3, caliber_inches, length_inches,
    mass_grains, mach, bullet_type, isTRUE(use_pitch_damping)
  )
}

#' Magnus lateral drift component (meters)
#'
#' The part of spin drift that comes from the Magnus force (the sideways force on a spinning body
#' in a crossflow). It is an unsigned size; apply the twist direction yourself (right-hand twist
#' drifts right).
#'
#' @param velocity_mps Velocity, in m/s.
#' @param spin_rate_rad_s Spin rate, in radians per second.
#' @param yaw_rad Yaw angle, in radians (see [yaw_of_repose()]).
#' @param air_density_kg_m3 Air density, in kg/m^3.
#' @param caliber_inches Bullet diameter, in inches.
#' @param time_s Time of flight, in seconds.
#' @param mass_grains Bullet weight, in grains.
#' @return Magnus drift component, in metres (not signed).
#' @examples
#' # .308, 175 gr at 2650 ft/s, 1:10 in twist, Sg 2.42, after 1.68 s (its flight to 1000 yd)
#' v <- 2650 * 0.3048                          # ft/s to m/s
#' spin <- spin_rate(v, 10)$rad_s
#' yaw <- yaw_of_repose(2.42, v, spin, caliber_inches = 0.308, length_inches = 1.24,
#'                      mass_grains = 175)$yaw_rad
#' magnus_drift(velocity_mps = v, spin_rate_rad_s = spin, yaw_rad = yaw,
#'              air_density_kg_m3 = 1.225, caliber_inches = 0.308, time_s = 1.68,
#'              mass_grains = 175)             # metres
#' @export
magnus_drift <- function(velocity_mps, spin_rate_rad_s, yaw_rad,
                         air_density_kg_m3, caliber_inches, time_s, mass_grains) {
  rust_calculate_magnus_drift_component(
    velocity_mps, spin_rate_rad_s, yaw_rad,
    air_density_kg_m3, caliber_inches, time_s, mass_grains
  )
}

#' Pure gyroscopic spin drift component (meters)
#'
#' The gyroscopic part of spin drift. It is the Litz fit (see [litz_spin_drift()]): the result
#' depends only on `stability_factor`, `time_s` and the twist hand. `yaw_rad` and `velocity_mps`
#' are accepted for compatibility and do not change the result. It is 0 when `stability_factor` is
#' 1 or below, or `time_s` is 0 or below.
#'
#' @param stability_factor Gyroscopic stability Sg (no unit).
#' @param yaw_rad Yaw angle, in radians. Ignored.
#' @param velocity_mps Velocity, in m/s. Ignored.
#' @param time_s Time of flight, in seconds.
#' @param is_right_twist Logical; `TRUE` for right-hand twist.
#' @return Gyroscopic drift in metres, positive to the right for a right-hand twist and negative
#'   (left) for a left-hand twist.
#' @examples
#' # Sg 2.42 after 1.68 s of flight (a .308 175 gr at 2650 ft/s, to 1000 yd)
#' gyroscopic_drift(stability_factor = 2.42, yaw_rad = 0, velocity_mps = 0, time_s = 1.68)
#' gyroscopic_drift(2.42, 0, 0, 1.68, is_right_twist = FALSE)  # left-hand twist: to the left
#' litz_spin_drift(2.42, 1.68)                                 # the same number
#' @export
gyroscopic_drift <- function(stability_factor, yaw_rad, velocity_mps, time_s, is_right_twist = TRUE) {
  rust_calculate_gyroscopic_drift(stability_factor, yaw_rad, velocity_mps, time_s, isTRUE(is_right_twist))
}

#' Full enhanced spin drift decomposition (`SpinDriftComponents`)
#'
#' A legacy, step-by-step model of spin drift. The trajectory solver does NOT use it (it uses the
#' Litz fit, [litz_spin_drift()], so using both would count the drift twice). It is kept for study
#' and compatibility. It treats `velocity_mps` as the muzzle velocity, applies spin decay for
#' a match bullet, and then works out each part.
#'
#' @param bullet_mass_grains Bullet mass, in grains.
#' @param velocity_mps Velocity, in m/s (taken as the muzzle velocity).
#' @param twist_rate_in Barrel twist, in inches per turn.
#' @param bullet_diameter_in Bullet diameter, in inches.
#' @param bullet_length_in Bullet length, in inches.
#' @param is_twist_right Logical; `TRUE` for right-hand twist.
#' @param time_s Time of flight, in seconds.
#' @param air_density_kg_m3 Air density, in kg/m^3.
#' @param crosswind_mps Crosswind, in m/s.
#' @param pitch_rate_rad_s Pitch rate, in radians per second.
#' @param use_pitch_damping Logical; include pitch damping.
#' @return A named list of 11 numbers:
#'   * `spin_rate_rps`: spin rate after decay, revolutions per second.
#'   * `spin_rate_rad_s`: the same, radians per second.
#'   * `stability_factor`: Sg at that time (no unit).
#'   * `yaw_of_repose_rad`: yaw of repose, radians.
#'   * `drift_rate_mps`: average sideways speed, `total_drift_m / time_s`, m/s.
#'   * `total_drift_m`: sideways drift, metres, positive right for a right-hand twist.
#'   * `magnus_component_m`: Magnus part, metres (unsigned).
#'   * `gyroscopic_component_m`: gyroscopic part, metres (signed like `total_drift_m`).
#'   * `pitch_damping_moment`: pitch-damping moment, newton-metres (0 when `use_pitch_damping` is
#'     `FALSE`).
#'   * `yaw_convergence_rate`: 1/s; positive means a disturbance dies out, negative means it
#'     grows.
#'   * `pitch_rate_rad_s`: the `pitch_rate_rad_s` you passed in, rad/s.
#' @examples
#' # .308, 175 gr, 1.24 in long, 2650 ft/s, 1:10 in twist, after 1.68 s of flight
#' d <- enhanced_spin_drift(bullet_mass_grains = 175, velocity_mps = 2650 * 0.3048,
#'                          twist_rate_in = 10, bullet_diameter_in = 0.308,
#'                          bullet_length_in = 1.24, time_s = 1.68)
#' d$total_drift_m                                       # metres, + is right
#' d[c("gyroscopic_component_m", "magnus_component_m")]
#' d$stability_factor
#' @export
enhanced_spin_drift <- function(bullet_mass_grains, velocity_mps, twist_rate_in,
                                bullet_diameter_in, bullet_length_in,
                                is_twist_right = TRUE, time_s = 1.0,
                                air_density_kg_m3 = 1.225, crosswind_mps = 0,
                                pitch_rate_rad_s = 0, use_pitch_damping = TRUE) {
  rust_calculate_enhanced_spin_drift(
    bullet_mass_grains, velocity_mps, twist_rate_in, bullet_diameter_in, bullet_length_in,
    isTRUE(is_twist_right), time_s, air_density_kg_m3, crosswind_mps,
    pitch_rate_rad_s, isTRUE(use_pitch_damping)
  )
}

#' Simplified enhanced spin drift (meters)
#'
#' Gives the same number as [gyroscopic_drift()] for the same `stability` and `time_s`: the Litz
#' gyroscopic drift. `velocity_mps` and `twist_rate` do not change the result (they only drive
#' intermediate steps that do not reach it), except that a `twist_rate` of 0 or less gives 0. The
#' drift is also 0 when `stability` is 1 or below.
#'
#' @param time_s Time of flight, in seconds.
#' @param stability Gyroscopic stability Sg (no unit).
#' @param velocity_mps Velocity, in m/s.
#' @param twist_rate Twist rate, in inches per turn.
#' @param is_twist_right Logical; `TRUE` for right-hand twist.
#' @param caliber Ignored: the engine's simple model does not use the caliber. Kept for
#'   compatibility.
#' @return Spin drift in metres, positive to the right for a right-hand twist, negative for left.
#' @examples
#' # Sg 2.42, 1:10 in twist, 1.68 s of flight
#' enhanced_spin_drift_simple(time_s = 1.68, stability = 2.42,
#'                            velocity_mps = 2650 * 0.3048, twist_rate = 10)  # metres
#' gyroscopic_drift(2.42, 0, 0, 1.68)                                         # the same
#' @export
enhanced_spin_drift_simple <- function(time_s, stability, velocity_mps, twist_rate,
                                       is_twist_right = TRUE, caliber = 0.00782) {
  rust_compute_enhanced_spin_drift_simple(
    time_s, stability, velocity_mps, twist_rate, isTRUE(is_twist_right), caliber
  )
}

#' Bullet-type advanced spin drift (meters)
#'
#' Despite the name, this is the Litz fit (see [litz_spin_drift()]). Only `stability_factor`,
#' `time_of_flight_s` and `is_right_twist` change the answer. The other arguments are kept for
#' compatibility. `muzzle_velocity_mps` and `air_density_kg_m3` must be above 0, or the result
#' is 0, and the result is also 0 when `stability_factor` is 1 or below or the time is 0 or below.
#'
#' @param stability_factor Gyroscopic stability Sg (no unit).
#' @param time_of_flight_s Time of flight, in seconds.
#' @param velocity_mps Current velocity, in m/s. Ignored.
#' @param muzzle_velocity_mps Muzzle velocity, in m/s. Must be above 0.
#' @param spin_rate_rad_s Spin rate, in radians per second. Ignored.
#' @param caliber_m Bullet diameter, in metres. Ignored.
#' @param mass_kg Bullet mass, in kilograms. Ignored.
#' @param air_density_kg_m3 Air density, in kg/m^3. Must be above 0.
#' @param is_right_twist Logical; `TRUE` for right-hand twist.
#' @param bullet_type Bullet type: `"match"` (or `"bthp"`, `"boat_tail"`), `"vld"`,
#'   `"hybrid"` or `"flat_base"`. Any other name is an error. It does not change the result.
#' @return Spin drift in metres, positive to the right for a right-hand twist, negative for left.
#' @examples
#' # .308, 175 gr, 2650 ft/s, 1:10 in twist, Sg 2.42; at 1000 yd: 1.68 s and 1202 ft/s
#' v0 <- 2650 * 0.3048                         # ft/s to m/s
#' advanced_spin_drift(stability_factor = 2.42, time_of_flight_s = 1.68,
#'                     velocity_mps = 1202 * 0.3048, muzzle_velocity_mps = v0,
#'                     spin_rate_rad_s = spin_rate(v0, 10)$rad_s,
#'                     caliber_m = 0.308 * 0.0254,           # inches to m
#'                     mass_kg = 175 * 0.00006479891)        # grains to kg; result in metres
#' litz_spin_drift(2.42, 1.68)                               # the same
#' @export
advanced_spin_drift <- function(stability_factor, time_of_flight_s, velocity_mps,
                                muzzle_velocity_mps, spin_rate_rad_s, caliber_m,
                                mass_kg, air_density_kg_m3 = 1.225,
                                is_right_twist = TRUE, bullet_type = "match") {
  rust_calculate_advanced_spin_drift(
    stability_factor, time_of_flight_s, velocity_mps, muzzle_velocity_mps,
    spin_rate_rad_s, caliber_m, mass_kg, air_density_kg_m3,
    isTRUE(is_right_twist), bullet_type
  )
}

#' Legacy advanced yaw of repose helper
#'
#' Retained for compatibility and deprecated in the engine. It returns the yaw of repose of a
#' fixed reference projectile (a 175 grain .308 style bullet), worked out from `velocity_mps`,
#' `spin_rate_rad_s` and `stability_factor`. `crosswind_mps`, `air_density_kg_m3` and `caliber_m`
#' are ignored. For a projectile of your own use [limit_cycle_yaw()] with its inertias.
#'
#' @param stability_factor Gyroscopic stability Sg (no unit).
#' @param velocity_mps Velocity, in m/s.
#' @param crosswind_mps Crosswind, in m/s. Ignored.
#' @param spin_rate_rad_s Spin rate, in radians per second.
#' @param air_density_kg_m3 Air density, in kg/m^3. Ignored.
#' @param caliber_m Bullet diameter, in metres. Ignored.
#' @return Yaw of repose, in radians (a magnitude).
#' @examples
#' # Sg 2.42 at 2650 ft/s from a 1:10 in barrel
#' v <- 2650 * 0.3048                          # ft/s to m/s
#' advanced_yaw_of_repose(stability_factor = 2.42, velocity_mps = v, crosswind_mps = 0,
#'                        spin_rate_rad_s = spin_rate(v, 10)$rad_s)   # radians
#' limit_cycle_yaw(v, spin_rate(v, 10)$rad_s, 2.42)                   # the same
#' @export
advanced_yaw_of_repose <- function(stability_factor, velocity_mps, crosswind_mps,
                                   spin_rate_rad_s, air_density_kg_m3 = 1.225, caliber_m = 0.00782) {
  rust_calculate_advanced_yaw_of_repose(
    stability_factor, velocity_mps, crosswind_mps, spin_rate_rad_s, air_density_kg_m3, caliber_m
  )
}

#' Apply empirical ML correction to spin drift
#'
#' Despite the name, there is no machine-learning model here yet: it multiplies the drift by simple
#' rule-of-thumb factors, and leaves it unchanged when none apply:
#' * times 0.92 when `stability` is above 2.5 and `mach` is below 1;
#' * times 1.08 when `time_s` is above 2 and `mach` is below 0.9;
#' * times 0.88 when `caliber_inches` is below 0.264 and `mass_grains` is below 100.
#'
#' More than one can apply. The solver does not use this.
#'
#' @param base_drift Base spin drift, in metres.
#' @param stability Gyroscopic stability Sg (no unit).
#' @param mach Mach number.
#' @param time_s Time of flight, in seconds.
#' @param caliber_inches Bullet diameter, in inches.
#' @param mass_grains Bullet weight, in grains.
#' @return Corrected spin drift, in metres (the same sign as `base_drift`).
#' @examples
#' base <- litz_spin_drift(2.42, 1.68)         # metres
#' # A .308 175 gr still supersonic at 1000 yd (1202 ft/s): no rule applies
#' spin_drift_ml_correction(base, stability = 2.42, mach = 1202 * 0.3048 / 340.29,
#'                          time_s = 1.68, caliber_inches = 0.308, mass_grains = 175)
#' # Sg 2.6, subsonic, 2.2 s: the first two rules apply
#' spin_drift_ml_correction(base, stability = 2.6, mach = 0.85, time_s = 2.2,
#'                          caliber_inches = 0.308, mass_grains = 175) / base  # 0.92 * 1.08
#' @export
spin_drift_ml_correction <- function(base_drift, stability, mach, time_s,
                                     caliber_inches, mass_grains) {
  rust_spin_drift_apply_ml_correction(base_drift, stability, mach, time_s, caliber_inches, mass_grains)
}

#' Aerodynamic spin-damping moment (N*m)
#'
#' The twisting force of the air that slows a bullet's spin. It is a size (never negative).
#'
#' @param spin_rate_rad_s Spin rate, in radians per second.
#' @param velocity_mps Velocity, in m/s.
#' @param air_density_kg_m3 Air density, in kg/m^3.
#' @param caliber_m Bullet diameter, in metres.
#' @param length_m Bullet length, in metres.
#' @param bullet_type Spin-decay bullet type: `"match"`, `"hunting"`, `"fmj"` or `"cast"`. Any
#'   other name is an error.
#' @return Spin-damping moment, in newton-metres (zero or positive).
#' @examples
#' # .308, 175 gr, 1.24 in long, at 2650 ft/s from a 1:10 in barrel
#' v <- 2650 * 0.3048                          # ft/s to m/s
#' spin_damping_moment(spin_rate_rad_s = spin_rate(v, 10)$rad_s, velocity_mps = v,
#'                     air_density_kg_m3 = 1.225,
#'                     caliber_m = 0.308 * 0.0254, length_m = 1.24 * 0.0254)  # N*m
#' @export
spin_damping_moment <- function(spin_rate_rad_s, velocity_mps, air_density_kg_m3,
                                caliber_m, length_m, bullet_type = "match") {
  rust_calculate_spin_damping_moment(
    spin_rate_rad_s, velocity_mps, air_density_kg_m3, caliber_m, length_m, bullet_type
  )
}

#' Axial moment of inertia Ix (kg*m^2)
#'
#' How hard the bullet is to spin about its own long axis. It is a simple shape model:
#' `Ix = k * mass * (caliber / 2)^2` with `k` = 0.5 (cylinder), 0.4 (ogive) or 0.35
#' (boat tail). The length does not enter.
#'
#' @param mass_kg Mass, in kilograms.
#' @param caliber_m Bullet diameter, in metres.
#' @param length_m Bullet length, in metres. Not used by this model; kept for compatibility.
#' @param shape Shape for the moment of inertia: `"cylinder"`, `"ogive"` or `"boat_tail"`.
#'   Any other name is an error.
#' @return Axial moment of inertia, in kg*m^2.
#' @examples
#' # .308, 175 gr, 1.24 in long (inches and grains to SI)
#' moment_of_inertia(mass_kg = 175 * 0.00006479891, caliber_m = 0.308 * 0.0254,
#'                   length_m = 1.24 * 0.0254)                      # boat tail, kg*m^2
#' moment_of_inertia(175 * 0.00006479891, 0.308 * 0.0254, 1.24 * 0.0254, shape = "cylinder")
#' @export
moment_of_inertia <- function(mass_kg, caliber_m, length_m, shape = "boat_tail") {
  rust_calculate_moment_of_inertia(mass_kg, caliber_m, length_m, shape)
}

#' Spin decay angular deceleration rate (rad/s^2)
#'
#' How fast the air is slowing the spin right now. The sign is opposite to the spin, so a
#' positive (right-hand) spin gives a negative rate.
#'
#' @param spin_rate_rad_s Spin rate, in radians per second.
#' @param velocity_mps Velocity, in m/s.
#' @param air_density_kg_m3 Air density, in kg/m^3.
#' @param mass_grains Mass, in grains.
#' @param caliber_inches Bullet diameter, in inches.
#' @param length_inches Bullet length, in inches.
#' @param bullet_type Spin-decay bullet type: `"match"`, `"hunting"`, `"fmj"` or `"cast"`.
#' @param bullet_shape Shape for the moment of inertia: `"cylinder"`, `"ogive"` or
#'   `"boat_tail"`. Any other name is an error.
#' @return Spin decay rate, in rad/s^2 (negative for a positive spin).
#' @examples
#' # .308, 175 gr, 1.24 in long, at 2650 ft/s from a 1:10 in barrel
#' v <- 2650 * 0.3048                          # ft/s to m/s
#' spin_decay_rate(spin_rate_rad_s = spin_rate(v, 10)$rad_s, velocity_mps = v,
#'                 air_density_kg_m3 = 1.225, mass_grains = 175,
#'                 caliber_inches = 0.308, length_inches = 1.24)  # rad/s^2, negative: slowing
#' @export
spin_decay_rate <- function(spin_rate_rad_s, velocity_mps, air_density_kg_m3,
                            mass_grains, caliber_inches, length_inches,
                            bullet_type = "match", bullet_shape = "boat_tail") {
  rust_calculate_spin_decay_rate(
    spin_rate_rad_s, velocity_mps, air_density_kg_m3, mass_grains,
    caliber_inches, length_inches, bullet_type, bullet_shape
  )
}

#' Update projectile spin rate after elapsed flight time
#'
#' Applies an empirical exponential decay to the spin. The bullet never keeps less than 50
#' percent of its spin, however long the time. A match bullet decays more slowly than the others.
#'
#' @param initial_spin_rad_s Initial spin rate, in radians per second.
#' @param time_elapsed_s Elapsed time, in seconds. At 0 or below the initial spin is returned.
#' @param velocity_mps Velocity, in m/s.
#' @param air_density_kg_m3 Air density, in kg/m^3.
#' @param mass_grains Mass, in grains.
#' @param caliber_inches Bullet diameter, in inches.
#' @param length_inches Bullet length, in inches.
#' @param bullet_type Optional spin-decay bullet type: `"match"`, `"hunting"`, `"fmj"` or
#'   `"cast"`. With `NULL` the general (non-match) decay rate is used.
#' @return Updated spin rate, in radians per second.
#' @examples
#' # A .308 175 gr match bullet from a 1:10 in barrel at 2650 ft/s, after 1.68 s
#' v <- 2650 * 0.3048                          # ft/s to m/s
#' spin0 <- spin_rate(v, 10)$rad_s
#' spin <- update_spin_rate(spin0, time_elapsed_s = 1.68, velocity_mps = v,
#'                          air_density_kg_m3 = 1.225, mass_grains = 175,
#'                          caliber_inches = 0.308, length_inches = 1.24, bullet_type = "match")
#' spin / (2 * pi)   # revolutions per second
#' spin / spin0      # the fraction kept, as spin_decay_correction_factor()
#' @export
update_spin_rate <- function(initial_spin_rad_s, time_elapsed_s, velocity_mps,
                             air_density_kg_m3, mass_grains, caliber_inches,
                             length_inches, bullet_type = NULL) {
  rust_update_spin_rate(
    initial_spin_rad_s, time_elapsed_s, velocity_mps, air_density_kg_m3,
    mass_grains, caliber_inches, length_inches, bullet_type
  )
}

#' Spin-rate retention factor (`0..1`) over elapsed flight time
#'
#' The fraction of the muzzle spin left after the elapsed time (1 means none lost). It is
#' [update_spin_rate()] divided by the starting spin, so it is never below 0.5.
#'
#' @param time_elapsed_s Elapsed time, in seconds. At 0 or below the factor is 1.
#' @param velocity_mps Velocity, in m/s.
#' @param air_density_kg_m3 Air density, in kg/m^3.
#' @param mass_grains Mass, in grains.
#' @param caliber_inches Bullet diameter, in inches.
#' @param length_inches Bullet length, in inches.
#' @param bullet_type Optional spin-decay bullet type: `"match"`, `"hunting"`, `"fmj"` or
#'   `"cast"`. With `NULL` the general (non-match) decay rate is used.
#' @return Spin retention factor in `[0.5, 1]` (no unit).
#' @examples
#' # A .308 175 gr match bullet at 2650 ft/s, after 1.68 s of flight
#' spin_decay_correction_factor(time_elapsed_s = 1.68, velocity_mps = 2650 * 0.3048,
#'                              air_density_kg_m3 = 1.225, mass_grains = 175,
#'                              caliber_inches = 0.308, length_inches = 1.24,
#'                              bullet_type = "match")   # about 0.96 of the muzzle spin left
#' @export
spin_decay_correction_factor <- function(time_elapsed_s, velocity_mps, air_density_kg_m3,
                                         mass_grains, caliber_inches, length_inches,
                                         bullet_type = NULL) {
  rust_calculate_spin_decay_correction_factor(
    time_elapsed_s, velocity_mps, air_density_kg_m3,
    mass_grains, caliber_inches, length_inches, bullet_type
  )
}

#' Pitch damping coefficient `C_mq + C_m_alpha_dot` vs. Mach (vectorized)
#'
#' How strongly the air damps the bullet's nodding motion. Negative means damping. For most bullet
#' types it turns positive (destabilizing) in the transonic and low supersonic band; the `"vld"`
#' set stays negative. Below Mach 0.8 it is a constant for the bullet type.
#'
#' @param mach Numeric vector of Mach numbers (velocity divided by the speed of sound).
#' @param bullet_type Pitch-damping bullet type: `"match"` (the match boat-tail set),
#'   `"match_boat_tail"`, `"match_flat_base"`, `"vld"`, `"hunting"` or `"fmj"`. Any other
#'   name is an error.
#' @return Numeric vector of pitch damping coefficients (no unit), one per `mach`. `NA` gives
#'   `NA`.
#' @examples
#' # From subsonic up to the muzzle Mach of a 2650 ft/s load
#' mach <- c(0.7, 0.9, 1.0, 1.2, 1.5, 2650 * 0.3048 / 340.29)
#' pitch_damping_coefficient(mach)                       # positive at Mach 1.2
#' pitch_damping_coefficient(mach, bullet_type = "vld")  # stays negative
#' @export
pitch_damping_coefficient <- function(mach, bullet_type = "match") {
  rust_calculate_pitch_damping_coefficient(as.double(mach), bullet_type)
}

#' Pitch damping aerodynamic moment (N*m)
#'
#' The twisting force of the air that opposes the bullet's nodding. Its sign is opposite to
#' `pitch_rate_rad_s` (it opposes the motion), and it is 0 when the pitch rate or velocity is 0.
#'
#' @param pitch_rate_rad_s Pitch rate, in radians per second.
#' @param velocity_mps Velocity, in m/s.
#' @param air_density_kg_m3 Air density, in kg/m^3.
#' @param caliber_m Bullet diameter, in metres.
#' @param length_m Bullet length, in metres. Not used; kept for compatibility.
#' @param mach Mach number.
#' @param bullet_type Pitch-damping bullet type: `"match"` (the match boat-tail set),
#'   `"match_boat_tail"`, `"match_flat_base"`, `"vld"`, `"hunting"` or `"fmj"`. Any other
#'   name is an error.
#' @return Pitch damping moment, in newton-metres.
#' @examples
#' # .308, 175 gr, 1.24 in long, at 2650 ft/s, nodding at 0.5 rad/s
#' v <- 2650 * 0.3048                          # ft/s to m/s
#' pitch_damping_moment(pitch_rate_rad_s = 0.5, velocity_mps = v, air_density_kg_m3 = 1.225,
#'                      caliber_m = 0.308 * 0.0254, length_m = 1.24 * 0.0254,
#'                      mach = v / 340.29)     # N*m, negative: it opposes the nod
#' @export
pitch_damping_moment <- function(pitch_rate_rad_s, velocity_mps, air_density_kg_m3,
                                 caliber_m, length_m, mach, bullet_type = "match") {
  rust_calculate_pitch_damping_moment(
    pitch_rate_rad_s, velocity_mps, air_density_kg_m3, caliber_m, length_m, mach, bullet_type
  )
}

#' Transverse moment of inertia Iy (kg*m^2)
#'
#' How hard the bullet is to tumble end over end. For a cylinder
#' `Iy = mass * (3 * (caliber / 2)^2 + length^2) / 12`. An ogive is 0.85 of that and a boat tail
#' is 0.80 of that.
#'
#' @param mass_kg Mass, in kilograms.
#' @param caliber_m Bullet diameter, in metres.
#' @param length_m Bullet length, in metres.
#' @param shape Bullet shape: `"cylinder"`, `"ogive"` or `"boat_tail"`. Any other name is an
#'   error.
#' @return Transverse moment of inertia, in kg*m^2.
#' @examples
#' # .308, 175 gr, 1.24 in long boat tail (inches and grains to SI)
#' m <- 175 * 0.00006479891; d <- 0.308 * 0.0254; len <- 1.24 * 0.0254
#' Iy <- transverse_moment_of_inertia(mass_kg = m, caliber_m = d, length_m = len)
#' Iy                                  # kg*m^2
#' Iy / moment_of_inertia(m, d, len)   # Iy over Ix
#' @export
transverse_moment_of_inertia <- function(mass_kg, caliber_m, length_m, shape = "boat_tail") {
  rust_calculate_transverse_moment_of_inertia(mass_kg, caliber_m, length_m, shape)
}

#' Angular acceleration `moment / moment_of_inertia` (rad/s^2)
#'
#' @param moment Moment, in newton-metres.
#' @param moment_of_inertia Moment of inertia, in kg*m^2. At 0 or below the result is 0.
#' @return Angular acceleration, in rad/s^2 (the sign of `moment`).
#' @examples
#' # The pitch-damping moment on a .308 175 gr at 2650 ft/s, over its transverse inertia
#' v <- 2650 * 0.3048
#' m <- 175 * 0.00006479891; d <- 0.308 * 0.0254; len <- 1.24 * 0.0254
#' moment <- pitch_damping_moment(0.5, v, 1.225, d, len, mach = v / 340.29)
#' angular_acceleration(moment = moment,
#'                      moment_of_inertia = transverse_moment_of_inertia(m, d, len))  # rad/s^2
#' @export
angular_acceleration <- function(moment, moment_of_inertia) {
  rust_calculate_angular_acceleration(moment, moment_of_inertia)
}

#' Damped yaw of repose and convergence rate
#'
#' The yaw of repose (see [yaw_of_repose()]) together with how quickly a pitch disturbance dies
#' out, from pitch damping. Wind does not change the yaw (crosswind yaw is a short transient left
#' out of this model).
#'
#' @param stability_factor Gyroscopic stability Sg (no unit). At 1 or below the result is 0.
#' @param velocity_mps Velocity, in m/s.
#' @param spin_rate_rad_s Spin rate, in radians per second. A spin of 0 gives 0.
#' @param wind_velocity_mps Crosswind, in m/s. Accepted for compatibility; it does not change the
#'   result.
#' @param pitch_rate_rad_s Pitch rate, in radians per second.
#' @param air_density_kg_m3 Air density, in kg/m^3.
#' @param caliber_inches Bullet diameter, in inches.
#' @param length_inches Bullet length, in inches.
#' @param mass_grains Bullet weight, in grains.
#' @param mach Mach number.
#' @param bullet_type Pitch-damping bullet type: `"match"` (the match boat-tail set),
#'   `"match_boat_tail"`, `"match_flat_base"`, `"vld"`, `"hunting"` or `"fmj"`. Any other
#'   name is an error.
#' @return A named list with `yaw_rad` (yaw of repose, radians, a magnitude) and
#'   `convergence_rate` (1/s: positive means a disturbance dies out, negative means it grows; `0.1`
#'   is returned when `pitch_rate_rad_s` is 0).
#' @examples
#' # .308, 175 gr, 1.24 in long, Sg 2.42, at 2650 ft/s from a 1:10 in barrel
#' v <- 2650 * 0.3048                          # ft/s to m/s
#' y <- damped_yaw_of_repose(stability_factor = 2.42, velocity_mps = v,
#'                           spin_rate_rad_s = spin_rate(v, 10)$rad_s, pitch_rate_rad_s = 0.5,
#'                           caliber_inches = 0.308, length_inches = 1.24, mass_grains = 175,
#'                           mach = v / 340.29)
#' y$yaw_rad           # radians
#' y$convergence_rate  # 1/s
#' @export
damped_yaw_of_repose <- function(stability_factor, velocity_mps, spin_rate_rad_s,
                                 wind_velocity_mps = 0, pitch_rate_rad_s = 0,
                                 air_density_kg_m3 = 1.225, caliber_inches = 0.308,
                                 length_inches = 1.24, mass_grains = 168,
                                 mach = 2.0, bullet_type = "match") {
  rust_calculate_damped_yaw_of_repose(
    stability_factor, velocity_mps, spin_rate_rad_s, wind_velocity_mps,
    pitch_rate_rad_s, air_density_kg_m3, caliber_inches, length_inches,
    mass_grains, mach, bullet_type
  )
}

#' Precession frequency helper from `pitch_damping`
#'
#' A legacy name for the slow-mode precession frequency: the rate at which the bullet's nose
#' circles slowly around its path. Damping does not change it. Returns 0 when `stability_factor`
#' is 1 or below.
#'
#' @param spin_rate_rad_s Spin rate, in radians per second.
#' @param spin_inertia Axial moment of inertia Ix, in kg*m^2 (see [moment_of_inertia()]).
#' @param transverse_inertia Transverse moment of inertia Iy, in kg*m^2 (see
#'   [transverse_moment_of_inertia()]).
#' @param stability_factor Gyroscopic stability Sg (no unit).
#' @return Precession frequency, in radians per second. Same as `precession_rad_s` from
#'   [epicyclic_frequencies()].
#' @examples
#' # .308, 175 gr, 1.24 in long, Sg 2.42, at 2650 ft/s from a 1:10 in barrel
#' m <- 175 * 0.00006479891; d <- 0.308 * 0.0254; len <- 1.24 * 0.0254  # to SI
#' precession_with_damping(spin_rate_rad_s = spin_rate(2650 * 0.3048, 10)$rad_s,
#'                         spin_inertia = moment_of_inertia(m, d, len),
#'                         transverse_inertia = transverse_moment_of_inertia(m, d, len),
#'                         stability_factor = 2.42)   # rad/s
#' @export
precession_with_damping <- function(spin_rate_rad_s, spin_inertia, transverse_inertia, stability_factor) {
  rust_calculate_precession_with_damping(
    spin_rate_rad_s, spin_inertia, transverse_inertia, stability_factor
  )
}

#' Epicyclic precession and nutation frequencies (rad/s)
#'
#' A spinning bullet's nose moves in two circles at once: a slow one (precession) and a fast,
#' small one (nutation). Both are zero when `stability_factor` is 1 or below (the bullet is not
#' gyroscopically stable) or `transverse_inertia` is 0.
#'
#' @param spin_inertia Axial moment of inertia Ix, in kg*m^2.
#' @param transverse_inertia Transverse moment of inertia Iy, in kg*m^2.
#' @param spin_rate_rad_s Spin rate, in radians per second.
#' @param stability_factor Gyroscopic stability Sg (no unit).
#' @return A named list with `precession_rad_s` (the slow mode) and `nutation_rad_s` (the fast
#'   mode), both in radians per second.
#' @examples
#' # .308, 175 gr, 1.24 in long, Sg 2.42, at 2650 ft/s from a 1:10 in barrel
#' m <- 175 * 0.00006479891; d <- 0.308 * 0.0254; len <- 1.24 * 0.0254  # to SI
#' f <- epicyclic_frequencies(spin_inertia = moment_of_inertia(m, d, len),
#'                            transverse_inertia = transverse_moment_of_inertia(m, d, len),
#'                            spin_rate_rad_s = spin_rate(2650 * 0.3048, 10)$rad_s,
#'                            stability_factor = 2.42)
#' f$precession_rad_s / (2 * pi)   # slow mode, cycles per second
#' f$nutation_rad_s / (2 * pi)     # fast mode, cycles per second
#' @export
epicyclic_frequencies <- function(spin_inertia, transverse_inertia, spin_rate_rad_s, stability_factor) {
  rust_epicyclic_frequencies(spin_inertia, transverse_inertia, spin_rate_rad_s, stability_factor)
}

#' Damped nutation amplitude at time `t`
#'
#' The size of the fast nodding motion, which dies out exponentially. The result never exceeds 0.1
#' rad, and is 0 if `nutation_frequency` or `spin_rate_rad_s` is 0.
#'
#' @param initial_disturbance_rad Initial disturbance, in radians.
#' @param time_s Time, in seconds.
#' @param nutation_frequency Nutation frequency, in radians per second (see
#'   [epicyclic_frequencies()]).
#' @param damping_factor Damping fraction (no unit); the decay rate is
#'   `damping_factor * nutation_frequency`, per second.
#' @param spin_rate_rad_s Spin rate, in radians per second.
#' @return Nutation amplitude, in radians.
#' @examples
#' # A 10 mrad tip-off on a .308 175 gr (2650 ft/s, 1:10 in twist), 5 ms after the muzzle
#' m <- 175 * 0.00006479891; d <- 0.308 * 0.0254; len <- 1.24 * 0.0254  # to SI
#' spin <- spin_rate(2650 * 0.3048, 10)$rad_s
#' f <- epicyclic_frequencies(moment_of_inertia(m, d, len),
#'                            transverse_moment_of_inertia(m, d, len), spin, 2.42)
#' nutation_amplitude(initial_disturbance_rad = 0.01, time_s = 0.005,
#'                    nutation_frequency = f$nutation_rad_s, damping_factor = 0.05,
#'                    spin_rate_rad_s = spin)   # radians
#' @export
nutation_amplitude <- function(initial_disturbance_rad, time_s, nutation_frequency,
                               damping_factor, spin_rate_rad_s) {
  rust_calculate_nutation_amplitude(
    initial_disturbance_rad, time_s, nutation_frequency, damping_factor, spin_rate_rad_s
  )
}

#' Advance combined precession/nutation `AngularState` by one step `dt`
#'
#' Moves the bullet's angular state forward by one small time step.
#'
#' @param params A named list describing the projectile and the flight conditions. Every field is
#'   optional; a missing field (or `NULL` for the whole list) takes the default shown, a
#'   175 grain .308 bullet:
#'   * `mass_kg`: mass, kg (0.01134).
#'   * `caliber_m`: diameter, m (0.00782).
#'   * `length_m`: length, m (0.033).
#'   * `spin_rate_rad_s`: spin rate, rad/s (17522).
#'   * `spin_inertia`: axial inertia Ix, kg*m^2 (6.94e-8).
#'   * `transverse_inertia`: transverse inertia Iy, kg*m^2 (9.13e-7).
#'   * `velocity_mps`: velocity, m/s (850).
#'   * `air_density_kg_m3`: air density, kg/m^3 (1.225).
#'   * `mach`: Mach number (2.48).
#'   * `pitch_damping_coeff`: pitch damping coefficient, no unit, negative (-8).
#'   * `nutation_damping_factor`: fraction of critical damping, no unit (0.05).
#'
#'   If `transverse_inertia`, `velocity_mps` or `length_m` is 0, or the air density is not above 0,
#'   the state is returned unchanged.
#' @param angular_state A named list of the current state. Every field is optional and defaults
#'   to 0:
#'   * `pitch_angle`: angle between the bullet axis and its velocity, radians.
#'   * `yaw_angle`: angle in the plane across the velocity, radians.
#'   * `pitch_rate`: rate of change of `pitch_angle`, rad/s.
#'   * `yaw_rate`: rate of change of `yaw_angle`, rad/s.
#'   * `precession_angle`: accumulated precession angle, radians.
#'   * `nutation_phase`: phase of the nutation oscillation, radians.
#' @param time_s Current flight time, in seconds.
#' @param dt Time step, in seconds.
#' @param initial_disturbance Initial tip-off disturbance, in radians.
#' @return The updated state: a named list with the same six fields as `angular_state`, in the
#'   same units. Feed it back in as `angular_state` for the next step.
#' @examples
#' # The default 175 gr .308 at 2650 ft/s from a 1:10 in barrel, starting with a 1 rad/s
#' # pitch rate, stepped 0.1 ms at a time for 1 ms
#' v <- 2650 * 0.3048                          # ft/s to m/s
#' p <- list(velocity_mps = v, spin_rate_rad_s = spin_rate(v, 10)$rad_s, mach = v / 340.29)
#' st <- list(pitch_rate = 1)
#' for (i in 0:9) st <- combined_angular_motion(p, st, time_s = i * 1e-4, dt = 1e-4)
#' st$yaw_angle    # radians
#' st$pitch_rate   # rad/s, slowed by pitch damping
#' @export
combined_angular_motion <- function(params, angular_state, time_s, dt, initial_disturbance = 0.01) {
  rust_calculate_combined_angular_motion(params, angular_state, time_s, dt, initial_disturbance)
}

#' Compute instantaneous epicyclic `(pitch_rad, yaw_rad)` at time `t`
#'
#' The nose position at time `time_s` for a stable bullet that starts with a yaw disturbance and
#' no initial rate. If `stability_factor` is 1 or below, or the spin is 0, both values equal
#' `initial_yaw_rad`.
#'
#' @param spin_inertia Ix, in kg*m^2.
#' @param transverse_inertia Iy, in kg*m^2.
#' @param spin_rate_rad_s Spin rate, in radians per second.
#' @param stability_factor Gyroscopic stability Sg (no unit).
#' @param time_s Time, in seconds.
#' @param initial_yaw_rad Initial yaw, in radians.
#' @return A named list with `pitch_rad` and `yaw_rad`, both in radians.
#' @examples
#' # .308, 175 gr, 1.24 in long, Sg 2.42, 1:10 in twist; 10 mrad of yaw at the muzzle
#' m <- 175 * 0.00006479891; d <- 0.308 * 0.0254; len <- 1.24 * 0.0254  # to SI
#' e <- epicyclic_motion(spin_inertia = moment_of_inertia(m, d, len),
#'                       transverse_inertia = transverse_moment_of_inertia(m, d, len),
#'                       spin_rate_rad_s = spin_rate(2650 * 0.3048, 10)$rad_s,
#'                       stability_factor = 2.42, time_s = 0.01, initial_yaw_rad = 0.01)
#' e$pitch_rad   # radians, 10 ms after the muzzle
#' e$yaw_rad
#' @export
epicyclic_motion <- function(spin_inertia, transverse_inertia, spin_rate_rad_s,
                             stability_factor, time_s, initial_yaw_rad) {
  rust_calculate_epicyclic_motion(
    spin_inertia, transverse_inertia, spin_rate_rad_s, stability_factor, time_s, initial_yaw_rad
  )
}

#' Limit-cycle yaw angle (radians)
#'
#' The steady (equilibrium) yaw angle of a stable bullet, a magnitude. Crosswind does not enter.
#' With both inertias it is `4 * Iy * Sg * g / (Ix * spin * velocity)`. Without them it uses a
#' reference 175 grain .308 style projectile's inertias. It is 0 when `stability_factor` is below 1.
#'
#' @param velocity_mps Velocity, in m/s.
#' @param spin_rate_rad_s Spin rate, in radians per second.
#' @param stability_factor Gyroscopic stability Sg (no unit).
#' @param spin_inertia Optional Ix, in kg*m^2. Used only if `transverse_inertia` is also given.
#' @param transverse_inertia Optional Iy, in kg*m^2. Used only if `spin_inertia` is also given.
#' @return Limit-cycle yaw angle, in radians (positive).
#' @examples
#' # Sg 2.42 at 2650 ft/s from a 1:10 in barrel
#' v <- 2650 * 0.3048                          # ft/s to m/s
#' spin <- spin_rate(v, 10)$rad_s
#' limit_cycle_yaw(velocity_mps = v, spin_rate_rad_s = spin, stability_factor = 2.42)
#' # With this bullet's own inertias (.308, 175 gr, 1.24 in long)
#' m <- 175 * 0.00006479891; d <- 0.308 * 0.0254; len <- 1.24 * 0.0254
#' limit_cycle_yaw(v, spin, 2.42, spin_inertia = moment_of_inertia(m, d, len),
#'                 transverse_inertia = transverse_moment_of_inertia(m, d, len))   # radians
#' @export
limit_cycle_yaw <- function(velocity_mps, spin_rate_rad_s, stability_factor,
                            spin_inertia = NULL, transverse_inertia = NULL) {
  rust_calculate_limit_cycle_yaw(
    velocity_mps, spin_rate_rad_s, stability_factor, spin_inertia, transverse_inertia
  )
}

#' Litz crosswind aerodynamic-jump estimator (MOA)
#'
#' Aerodynamic jump is the small up-or-down shift in impact a crosswind causes. This is Bryan
#' Litz's fit, `jump = (0.01 * Sg - 0.0024 * length_calibers + 0.032) * crosswind_mph` in MOA,
#' and it is the model the trajectory solver uses. It is accurate mainly near Sg of 1.75.
#'
#' @param sg Gyroscopic stability factor Sg (no unit).
#' @param length_calibers Bullet length in calibers (length divided by diameter, no unit).
#' @param crosswind_from_right_mph Signed crosswind speed, in miles per hour. POSITIVE for a wind
#'   blowing from the RIGHT, negative for a wind from the left.
#' @param is_right_twist Logical; `TRUE` for right-hand twist.
#' @return Vertical aerodynamic jump in MOA, positive UP. A right-hand twist jumps up in a wind
#'   from the right and down in a wind from the left; a left-hand twist is the reverse.
#' @examples
#' # .308, 175 gr, 1.24 in long, Sg 2.42, right-hand twist
#' litz_crosswind_jump(sg = 2.42, length_calibers = 1.24 / 0.308,
#'                     crosswind_from_right_mph = 10)    # 10 mph from the right: up, MOA
#' litz_crosswind_jump(2.42, 1.24 / 0.308, -10)          # from the left: down
#' @export
litz_crosswind_jump <- function(sg, length_calibers, crosswind_from_right_mph, is_right_twist = TRUE) {
  rust_litz_crosswind_jump_moa(sg, length_calibers, crosswind_from_right_mph, isTRUE(is_right_twist))
}

#' Aerodynamic jump of a bullet in a crosswind, as the solvers fly it
#'
#' The small up-or-down shift in impact a crosswind gives a spinning bullet as it leaves the
#' muzzle: the jump every solve adds to the launch angle with `enable_aerodynamic_jump = TRUE`.
#' It is Bryan Litz's estimator ([litz_crosswind_jump()]) on the bullet's Miller stability
#' factor, computed as [effective_sg()] computes it (with the plastic-tip correction), so for
#' the same bullet, twist, velocity and air its `vertical_jump_moa` is the jump a solve flies.
#' Litz's estimator is a regression, most accurate near an `Sg` of 1.75.
#'
#' Through 0.53.0 this ran an older heuristic no solver used, which gave about a seventh of the
#' solver's jump and barely changed with the twist: for a 175 gr .308, 1.24 in long, at 2650
#' ft/s from a 1:10 twist in a 10 mph wind from the right, 0.070 MOA where the solver flies
#' 0.465 MOA. It now gives 0.465 MOA for that bullet, and 0.477 MOA when the length is left out
#' (the engine's estimate from the mass and caliber is 1.222 in).
#'
#' @param muzzle_velocity_mps Muzzle velocity, in m/s.
#' @param spin_rate_rad_s Not used: the twist and the velocity set the spin. Giving it warns.
#'   Kept so calls that pass it positionally still work.
#' @param crosswind_mps Crosswind speed, in m/s. POSITIVE for a wind from the RIGHT.
#' @param caliber_m Bullet diameter, in metres.
#' @param mass_kg Bullet mass, in kilograms.
#' @param barrel_length_m Not used: Litz's estimator has no barrel term. Giving it warns.
#' @param twist_rate_calibers Twist rate in calibers per turn (twist length divided by bullet
#'   diameter; 1:10 inch on a .308 bullet is about 32.5). Default 32.5, used when
#'   `twist_rate_inches` is left out too. Give this or `twist_rate_inches`, not both.
#' @param is_right_twist Logical; `TRUE` for right-hand twist.
#' @param initial_yaw_rad Not used: Litz's estimator is a crosswind regression with no yaw term
#'   (a solve models tip-off yaw separately). Giving it warns.
#' @param air_density_kg_m3 Air density, in kg/m^3 (default 1.225, the 15 °C, 1013.25 hPa air
#'   Miller's rule is referenced to). Thinner air raises `Sg` and so the jump.
#' @param twist_rate_inches Barrel twist in inches per turn (10 for a 1:10 barrel), the unit
#'   every other twist argument in the package takes. Give this or `twist_rate_calibers`, not
#'   both. It is converted with the bullet's diameter: `twist_rate_calibers =
#'   twist_rate_inches * 0.0254 / caliber_m`.
#' @param bullet_length_m The bullet's whole length, plastic tip included, in metres. Left out,
#'   the engine's estimate from `mass_kg` and `caliber_m`, the length a solve flies when none is
#'   given. Give the length to match a solve that states it.
#' @param plastic_tip_length_m The plastic tip's length, in metres, part of `bullet_length_m`
#'   (default 0, no tip): the Courtney & Miller correction, as `plastic_tip_length` in
#'   [ballistic_inputs()]. It needs `bullet_length_m` and must be shorter than it, or the call
#'   is an error.
#' @return A named list of 6 numbers (all 0 when the velocity, caliber, mass, twist or air
#'   density is 0 or below, or the length is negative):
#'   * `vertical_jump_moa`: the jump, in MOA, positive UP. A right-hand twist jumps up in a
#'     wind from the right and down in one from the left; a left-hand twist the other way.
#'   * `horizontal_jump_moa`: 0. The estimator is a vertical jump only.
#'   * `jump_angle_rad`: the size of the jump, radians (never negative).
#'   * `magnus_component_moa`, `yaw_component_moa`: 0. Through 0.53.0 these split the old
#'     heuristic's jump 80/20; Litz's estimator has no such parts.
#'   * `stabilization_factor`: `Sg / 1.5`, kept between 0 and 1.
#' @seealso [crosswind_jump_sensitivity()] for the jump per unit of crosswind,
#'   [aerodynamic_jump_launch_offset()] for the jump from an inputs list.
#' @examples
#' # 175 gr .308, 1.24 in long, at 2650 ft/s (807.7 m/s), 1:10 twist, 10 mph wind from the right
#' v <- 2650 * 0.3048
#' j <- aerodynamic_jump(muzzle_velocity_mps = v, crosswind_mps = 10 * 0.44704,
#'                       caliber_m = 0.308 * 0.0254, mass_kg = 175 * 0.00006479891,
#'                       twist_rate_inches = 10, bullet_length_m = 1.24 * 0.0254)
#' j$vertical_jump_moa  # about 0.465 MOA up: the shot lands higher
#' # A faster twist is more stable and jumps more
#' sapply(c(8, 10, 14), function(t) {
#'   aerodynamic_jump(muzzle_velocity_mps = v, crosswind_mps = 10 * 0.44704,
#'                    caliber_m = 0.308 * 0.0254, mass_kg = 175 * 0.00006479891,
#'                    twist_rate_inches = t, bullet_length_m = 1.24 * 0.0254)$vertical_jump_moa
#' })
#' # Left out, the length is the engine's estimate (1.222 in here)
#' aerodynamic_jump(muzzle_velocity_mps = v, crosswind_mps = 10 * 0.44704,
#'                  caliber_m = 0.308 * 0.0254, mass_kg = 175 * 0.00006479891,
#'                  twist_rate_inches = 10)$vertical_jump_moa
#' @export
aerodynamic_jump <- function(muzzle_velocity_mps, spin_rate_rad_s = NULL, crosswind_mps,
                             caliber_m, mass_kg, barrel_length_m = NULL,
                             twist_rate_calibers = 32.5, is_right_twist = TRUE,
                             initial_yaw_rad = NULL, air_density_kg_m3 = 1.225,
                             twist_rate_inches = NULL, bullet_length_m = NULL,
                             plastic_tip_length_m = 0) {
  .warn_unused_jump_args("aerodynamic_jump()", list(
    spin_rate_rad_s = spin_rate_rad_s, barrel_length_m = barrel_length_m,
    initial_yaw_rad = initial_yaw_rad
  ))
  # The default 32.5 calibers stands only when neither twist is given.
  calibers <- if (missing(twist_rate_calibers) && !is.null(twist_rate_inches)) {
    NULL
  } else {
    twist_rate_calibers
  }
  twist_calibers <- .twist_calibers("aerodynamic_jump()", calibers, twist_rate_inches,
                                    caliber_m)
  len <- .jump_bullet_length("aerodynamic_jump()", bullet_length_m, plastic_tip_length_m)
  rust_calculate_aerodynamic_jump(
    muzzle_velocity_mps, crosswind_mps, caliber_m, mass_kg, len[["length"]], len[["tip"]],
    twist_calibers, isTRUE(is_right_twist), air_density_kg_m3
  )
}

# Warn for each argument of a jump helper that Litz's estimator does not use and the caller
# gave (not NULL): it is ignored, so a caller who varies it must learn it changes nothing.
.warn_unused_jump_args <- function(fn, given) {
  given <- given[!vapply(given, is.null, logical(1))]
  if (length(given) == 0L) return(invisible(NULL))
  why <- c(
    spin_rate_rad_s = "the twist and the velocity set the spin",
    barrel_length_m = "Litz's estimator has no barrel term",
    initial_yaw_rad = "Litz's estimator has no yaw term"
  )
  warning(sprintf(
    "%s ignores %s: %s. Leave %s out.",
    fn, paste(names(given), collapse = ", "),
    paste(why[names(given)], collapse = "; "),
    if (length(given) == 1L) "it" else "them"
  ), call. = FALSE)
  invisible(NULL)
}

# The bullet length and plastic tip a jump helper passes the engine, metres: a length left out
# is 0, the engine's estimate from mass and caliber; a tip is refused as a solve refuses it.
.jump_bullet_length <- function(fn, bullet_length_m, plastic_tip_length_m) {
  if (!is.null(bullet_length_m) &&
      (!is.numeric(bullet_length_m) || length(bullet_length_m) != 1L || is.na(bullet_length_m))) {
    stop(sprintf("%s: bullet_length_m must be one number, metres.", fn), call. = FALSE)
  }
  tip <- if (is.null(plastic_tip_length_m)) 0 else plastic_tip_length_m
  .refuse_plastic_tip(tip, bullet_length_m, "m", tip_name = "plastic_tip_length_m",
                      length_name = "bullet_length_m", fn = fn)
  list(length = if (is.null(bullet_length_m)) 0 else as.double(bullet_length_m),
       tip = as.double(tip))
}

#' Sight correction (elevation_rad, windage_rad) for aerodynamic jump
#'
#' The aim change that cancels a jump: the opposite of the jump. It does not depend on the zero
#' range or the sight height (both only need to be valid; a `zero_range_m` of 0 or below gives 0).
#'
#' @param jump_components The list returned by [aerodynamic_jump()] (fields `vertical_jump_moa`
#'   and `horizontal_jump_moa` are used; a missing field counts as 0).
#' @param zero_range_m Zero range, in metres. Must be above 0, otherwise the correction is 0.
#' @param sight_height_m Sight height, in metres. Not used; kept for compatibility.
#' @return A named list with `elevation_rad` (`-vertical_jump_moa` converted to radians, so a
#'   jump up gives a negative correction, meaning aim lower) and `windage_rad`
#'   (`-horizontal_jump_moa` converted to radians). Both are in RADIANS: 1 MOA = pi / 10800 rad,
#'   so multiply by `10800 / pi` for MOA.
#' @examples
#' # The jump of a .308 175 gr, 1.24 in long, at 2650 ft/s (1:10 in twist) in a 10 mph wind
#' # from the right
#' j <- aerodynamic_jump(muzzle_velocity_mps = 2650 * 0.3048, crosswind_mps = 10 * 0.44704,
#'                       caliber_m = 0.308 * 0.0254, mass_kg = 175 * 0.00006479891,
#'                       twist_rate_inches = 10, bullet_length_m = 1.24 * 0.0254)
#' corr <- sight_correction_for_jump(j, zero_range_m = 100 * 0.9144)  # 100 yd zero
#' corr$elevation_rad                  # radians, negative: aim lower
#' corr$elevation_rad * 10800 / pi     # in MOA: -j$vertical_jump_moa
#' @export
sight_correction_for_jump <- function(jump_components, zero_range_m = 100, sight_height_m = 0.05) {
  rust_calculate_sight_correction_for_jump(jump_components, zero_range_m, sight_height_m)
}

#' Crosswind aerodynamic-jump sensitivity (MOA per m/s)
#'
#' How much vertical jump each m/s of crosswind adds, as the solvers fly it: the size of
#' [aerodynamic_jump()]'s `vertical_jump_moa` per m/s of crosswind (Litz's estimator on the
#' bullet's Miller `Sg`). It is a size, never negative.
#'
#' Through 0.53.0 this ran the older heuristic [aerodynamic_jump()] used to, about a seventh of
#' the solver's: 0.0154 MOA per m/s (0.0069 MOA per mph) for a 175 gr .308 at 2650 ft/s from a
#' 1:10 twist, where it now gives 0.1040 MOA per m/s (0.0465 per mph) for a stated 1.24 in
#' length, and 0.1066 (0.0477 per mph) with the length left out.
#'
#' @param muzzle_velocity_mps Muzzle velocity, in m/s.
#' @param spin_rate_rad_s Not used: the twist and the velocity set the spin. Giving it warns.
#'   Kept so calls that pass it positionally still work.
#' @param caliber_m Bullet diameter, in metres.
#' @param mass_kg Bullet mass, in kilograms.
#' @param twist_rate_calibers Twist rate in calibers per turn (twist length divided by bullet
#'   diameter). Give this or `twist_rate_inches`, exactly one.
#' @param is_right_twist Logical; `TRUE` for right-hand twist.
#' @param twist_rate_inches Barrel twist in inches per turn (10 for a 1:10 barrel), the unit
#'   every other twist argument in the package takes. Give this or `twist_rate_calibers`,
#'   exactly one. It is converted with the bullet's diameter: `twist_rate_calibers =
#'   twist_rate_inches * 0.0254 / caliber_m`.
#' @param bullet_length_m The bullet's whole length, plastic tip included, in metres. Left out,
#'   the engine's estimate from `mass_kg` and `caliber_m`, as in [aerodynamic_jump()].
#' @param plastic_tip_length_m The plastic tip's length, in metres (default 0, no tip); see
#'   [aerodynamic_jump()].
#' @param air_density_kg_m3 Air density, in kg/m^3 (default 1.225, sea-level standard air).
#' @return Vertical jump in MOA per m/s of crosswind (the engine evaluates 1 mph and the
#'   jump is linear in the crosswind). Never negative; 0 for inputs [aerodynamic_jump()] gives
#'   no jump for.
#' @examples
#' # .308, 175 gr, 1.24 in long, at 2650 ft/s from a 1:10 in barrel. Every other input is SI,
#' # so convert from ft/s, inches and grains.
#' s <- crosswind_jump_sensitivity(
#'   muzzle_velocity_mps = 2650 * 0.3048,                # ft/s to m/s
#'   caliber_m = 0.308 * 0.0254,                         # inches to m
#'   mass_kg = 175 * 0.00006479891,                      # grains to kg
#'   twist_rate_inches = 10,                             # 1:10 in, inches per turn
#'   bullet_length_m = 1.24 * 0.0254)                    # inches to m
#' s                    # MOA per m/s of crosswind
#' s * 10 * 0.44704     # MOA of jump in a 10 mph crosswind: about 0.465
#' @export
crosswind_jump_sensitivity <- function(muzzle_velocity_mps, spin_rate_rad_s = NULL, caliber_m,
                                       mass_kg, twist_rate_calibers = NULL, is_right_twist = TRUE,
                                       twist_rate_inches = NULL, bullet_length_m = NULL,
                                       plastic_tip_length_m = 0, air_density_kg_m3 = 1.225) {
  .warn_unused_jump_args("crosswind_jump_sensitivity()",
                         list(spin_rate_rad_s = spin_rate_rad_s))
  twist_calibers <- .twist_calibers("crosswind_jump_sensitivity()", twist_rate_calibers,
                                    twist_rate_inches, caliber_m)
  len <- .jump_bullet_length("crosswind_jump_sensitivity()", bullet_length_m,
                             plastic_tip_length_m)
  rust_calculate_crosswind_jump_sensitivity(
    muzzle_velocity_mps, caliber_m, mass_kg, len[["length"]], len[["tip"]],
    twist_calibers, isTRUE(is_right_twist), air_density_kg_m3
  )
}

# The twist in calibers per turn for the jump functions, which take it either way: as
# `calibers` (calibers per turn, given as is) or as `inches` (inches per turn, the unit of every
# other twist argument), converted with the bullet's diameter `caliber_m` by the exact inch,
# 0.0254 m. Exactly one of the two; `fn` names the caller.
.twist_calibers <- function(fn, calibers, inches, caliber_m) {
  if (is.null(calibers) && is.null(inches)) {
    stop(sprintf(paste0(
      "%s needs the barrel twist: give twist_rate_inches (inches per turn, 10 for a 1:10 ",
      "barrel) or twist_rate_calibers (calibers per turn)."
    ), fn), call. = FALSE)
  }
  if (!is.null(calibers) && !is.null(inches)) {
    stop(sprintf(paste0(
      "%s got both twist_rate_calibers and twist_rate_inches; give one. twist_rate_calibers ",
      "is twist_rate_inches * 0.0254 / caliber_m."
    ), fn), call. = FALSE)
  }
  if (!is.null(calibers)) return(calibers)
  if (!is.numeric(inches) || length(inches) != 1L || is.na(inches)) {
    stop(sprintf("%s: twist_rate_inches must be one number, inches per turn (10 for 1:10).",
                 fn), call. = FALSE)
  }
  inches * 0.0254 / caliber_m
}

#' Brent's method 1D root finder backed by Rust (`angle_calculations::brent_root_find`)
#'
#' Finds `x` between `a` and `b` where `f(x)` is 0. `f(a)` and `f(b)` must have opposite signs
#' (the root must be "bracketed"), or an error is raised. An error inside `f`, or a result that is
#' not a single number, also raises an error.
#'
#' @param f An R function taking a single numeric argument and returning a numeric scalar.
#' @param a Lower bracket bound (same unit as the `x` that `f` takes).
#' @param b Upper bracket bound (same unit as `a`).
#' @param x_tolerance Convergence tolerance on `x`, in the same unit as `a` and `b`.
#' @param max_iterations Maximum iterations.
#' @return A named list with `angle_rad` (the root, in the unit of `x`; the name is historical),
#'   `iterations_used` (integer), `final_error` (`abs(f(angle_rad))`, in the unit of `f`'s
#'   result) and `success` (`TRUE` when it converged).
#' @examples
#' # What flight time gives 10 cm of spin drift at Sg 2.42?
#' r <- brent_root_find(function(t) litz_spin_drift(2.42, t) - 0.10, a = 0.1, b = 3)
#' r$angle_rad   # the root, here in seconds (the unit of the x that f takes)
#' r$success
#' @export
brent_root_find <- function(f, a, b, x_tolerance = 1e-8, max_iterations = 100) {
  rust_brent_root_find(f, a, b, x_tolerance, max_iterations)
}

#' Adjusted muzzle velocity: the muzzle velocity corrected for powder temperature
#'
#' Muzzle velocity corrected for how hot or cold the powder is. The result is
#' `muzzle_velocity + powder_temp_sensitivity * (temperature - powder_temp)` when
#' `use_powder_sensitivity` is `TRUE`, and the plain `muzzle_velocity` otherwise.
#'
#' @param inputs A named list as built by [ballistic_inputs()], in SI units (not unit-converted
#'   here). Fields used:
#'   * `muzzle_velocity`: m/s.
#'   * `use_powder_sensitivity`: logical; must be `TRUE` for any adjustment (default off).
#'   * `powder_temp_sensitivity`: velocity change per degree, in m/s per degree Celsius.
#'     Left out: 0.54864 (1 fps per degree F), as the CLI.
#'   * `powder_temp`: the temperature at which `muzzle_velocity` was measured, degrees Celsius.
#'     Left out: 21.1111 (70 F), as the CLI.
#'   * `temperature`: the current temperature, degrees Celsius.
#' @return Adjusted muzzle velocity, in m/s.
#' @examples
#' # 2650 ft/s measured at 70 F (the default), fired on a 20 F day, 1 fps per F (the default)
#' inp <- ballistic_inputs(muzzle_velocity = 2650 * 0.3048,   # ft/s to m/s
#'                         temperature = (20 - 32) * 5 / 9,   # F to C
#'                         use_powder_sensitivity = TRUE)
#' adjusted_muzzle_velocity(inp) / 0.3048     # ft/s: 2600, as the CLI's `powder`
#' inp$powder_temp_sensitivity <- 1.5 * 0.3048 * 9 / 5        # 1.5 fps per F, in m/s per C
#' adjusted_muzzle_velocity(inp) / 0.3048     # 2575
#' @export
adjusted_muzzle_velocity <- function(inputs = ballistic_inputs()) {
  .check_flown_lists(inputs)
  rust_adjusted_muzzle_velocity(inputs)
}

#' Fast ballistic drop approximation (inches)
#'
#' A rough bore-line drop for a horizontal shot in standard sea-level air, using a G1 ballistic
#' coefficient. The bullet mass does not change the result.
#'
#' @param muzzle_velocity_fps Muzzle velocity, in feet per second. At 0 or below the drop is 0.
#' @param distance_yards Range, in yards. At 0 or below the drop is 0.
#' @param bullet_mass_grains Bullet mass, in grains. Not used; kept for compatibility.
#' @param bc Ballistic coefficient, lb/in^2, a G1 BC.
#' @param drag_model The drag model `bc` was published for. Required, and it must be `"G1"`
#'   (any case), the only model this approximation knows: a BC without its drag model is an
#'   error, and so is a BC in another model. Convert one with [convert_bc_at_velocity()].
#' @return Estimated drop below the bore line, in INCHES (the engine gives metres and this
#'   function converts).
#' @examples
#' # .308, 175 gr, G7 0.262 at 2650 ft/s: this needs the G1 equivalent of the BC
#' bc_g1 <- convert_bc_at_velocity(0.262, "G7", "G1", velocity_fps = 2650)$target_bc
#' quick_drop_estimate(muzzle_velocity_fps = 2650, distance_yards = 500,
#'                     bullet_mass_grains = 175, bc = bc_g1, drag_model = "G1")  # inches
#' @export
quick_drop_estimate <- function(muzzle_velocity_fps, distance_yards, bullet_mass_grains, bc,
                                drag_model) {
  if (missing(drag_model) || is.null(drag_model)) .bc_without_model("bc", bc, "drag_model")
  if (!(is.character(drag_model) && length(drag_model) == 1L &&
        identical(toupper(drag_model), "G1"))) {
    stop(sprintf(paste0(
      "quick_drop_estimate() reads a G1 BC only, and drag_model is %s; convert the BC ",
      "to G1 with convert_bc_at_velocity() first."
    ), paste(deparse(drag_model), collapse = " ")), call. = FALSE)
  }
  # The engine returns meters.
  rust_quick_drop_estimate(muzzle_velocity_fps, distance_yards, bullet_mass_grains, bc) / 0.0254
}

#' Miller gyroscopic stability coefficient Sg
#'
#' Miller stability at the muzzle, with the engine's muzzle-velocity correction (below 1120
#' ft/s kept at its 1120 ft/s value from engine 0.54.0, as in [effective_sg()]) and a dry-air
#' temperature and pressure correction. A `bullet_length` left out of a list that gives
#' `bullet_mass` or `bullet_diameter` is estimated from them when the list is read, as for
#' [effective_sg()]. Unlike [effective_sg()], it does NOT estimate a length you give as 0: it
#' returns 0 when the bullet length, diameter or twist rate is 0.
#'
#' @param inputs A named list as built by [ballistic_inputs()], in SI units (not unit-converted
#'   here). Fields used:
#'   * `bullet_mass`: kg.
#'   * `bullet_diameter`: m.
#'   * `bullet_length`: m (estimated when left out, as described above; 0 gives Sg `0`).
#'   * `plastic_tip_length`: m, part of `bullet_length`: the Courtney & Miller plastic-tip
#'     correction; see [ballistic_inputs()].
#'   * `twist_rate`: inches per turn (its sign is ignored).
#'   * `muzzle_velocity`: m/s.
#' @param altitude_m Altitude in metres. Ignored.
#' @param temperature_c Temperature, degrees Celsius. Left out, the air `inputs` names (its
#'   `temperature`, or the standard value at its `altitude`), or 15 °C if it names none.
#' @param pressure_hpa Absolute station pressure, in hPa. Left out, the air `inputs` names (its
#'   `pressure`, or the standard value at its `altitude`), or 1013.25 hPa if it names none.
#' @param density_ratio Air density over the standard sea-level density, dimensionless.
#'   Ignored: the engine's Miller correction reads only the temperature and pressure. Kept for
#'   compatibility.
#' @return Gyroscopic stability factor Sg (no unit). Above 1 is stable; 1.5 or more is good.
#' @examples
#' # .308, 175 gr, 1.24 in long, 2650 ft/s, 1:10 in twist. The list is SI, so convert.
#' inp <- ballistic_inputs(bc_value = 0.262, bc_type = "G7",
#'                         bullet_mass = 175 * 0.00006479891, # grains to kg
#'                         muzzle_velocity = 2650 * 0.3048,   # ft/s to m/s
#'                         bullet_diameter = 0.308 * 0.0254,  # inches to m
#'                         bullet_length = 1.24 * 0.0254,     # inches to m
#'                         twist_rate = 10)                   # inches per turn (not converted)
#' stability_coefficient(inp)                                           # about 2.42
#' stability_coefficient(inp, temperature_c = -10, pressure_hpa = 850)  # cold, high: about 2.63
#' @export
stability_coefficient <- function(inputs = ballistic_inputs(),
                                  altitude_m = 0,
                                  temperature_c = NULL,
                                  pressure_hpa = NULL,
                                  density_ratio = 1.0) {
  .check_flown_lists(inputs)
  rust_compute_stability_coefficient(inputs, altitude_m, temperature_c, pressure_hpa, density_ratio)
}

#' Estimate bullet length (meters) from diameter and mass
#'
#' Assumes a bullet of constant density (7600 kg/m^3), and keeps the result between 1.2 and 6.5
#' calibers long. It returns 0 for a diameter or mass of 0 or below.
#'
#' @param diameter_m Bullet diameter, in metres.
#' @param mass_kg Bullet mass, in kilograms.
#' @return Estimated bullet length, in metres.
#' @examples
#' # .308, 175 gr
#' len <- estimate_bullet_length(diameter_m = 0.308 * 0.0254, mass_kg = 175 * 0.00006479891)
#' len            # metres
#' len / 0.0254   # inches
#' @export
estimate_bullet_length <- function(diameter_m, mass_kg) {
  rust_estimate_bullet_length_m(diameter_m, mass_kg)
}

#' Estimate default barrel twist rate (inches/turn) targeting Sg = 2.0
#'
#' The twist that would give the bullet a Miller stability of 2.0 in standard air. It returns 12
#' (a 1:12 twist) when the diameter, mass or velocity is 0 or below.
#'
#' @param diameter_m Bullet diameter, in metres.
#' @param mass_kg Bullet mass, in kilograms.
#' @param muzzle_velocity_mps Muzzle velocity, in m/s.
#' @return Twist rate, in inches per turn.
#' @examples
#' # .308, 175 gr at 2650 ft/s
#' default_twist_inches(diameter_m = 0.308 * 0.0254, mass_kg = 175 * 0.00006479891,
#'                      muzzle_velocity_mps = 2650 * 0.3048)   # about 11.2: a 1:11.2 in twist
#' @export
default_twist_inches <- function(diameter_m, mass_kg, muzzle_velocity_mps) {
  rust_default_twist_inches(diameter_m, mass_kg, muzzle_velocity_mps)
}

#' Spin drift with optional spin-decay factor (meters)
#'
#' Litz spin drift (see [litz_spin_drift()]). `twist_rate_in` only has to be non-zero (a twist of 0
#' or `stability_sg` of 0 gives 0, and so does a `time_s` of 0 or below); its value does not change
#' the drift.
#'
#' @param time_s Time of flight, in seconds.
#' @param stability_sg Gyroscopic stability factor Sg (no unit).
#' @param twist_rate_in Twist rate, in inches per turn.
#' @param is_twist_right Logical; `TRUE` for right-hand twist.
#' @param decay_factor Optional extra spin retention factor (`0..1`, no unit) that multiplies the
#'   drift. Leave it `NULL` for the standard model (the solver never applies one).
#' @return Spin drift in metres, positive to the right for a right-hand twist and negative (left)
#'   for a left-hand twist.
#' @examples
#' # Sg 2.42, 1:10 in twist, 1.68 s of flight (a .308 175 gr at 2650 ft/s, to 1000 yd)
#' spin_drift(time_s = 1.68, stability_sg = 2.42, twist_rate_in = 10)   # metres, + is right
#' spin_drift(1.68, 2.42, 10, decay_factor = 0.96)                      # 96 percent of it
#' spin_drift(1.68, 2.42, 10, is_twist_right = FALSE)                   # left-hand twist
#' @export
spin_drift <- function(time_s, stability_sg, twist_rate_in,
                       is_twist_right = TRUE, decay_factor = NULL) {
  rust_compute_spin_drift(time_s, stability_sg, twist_rate_in, isTRUE(is_twist_right), decay_factor)
}

#' Advanced gyroscopic stability accounting for bullet type and boat tail
#'
#' Miller stability with a nose-shape factor, the velocity correction and a density correction.
#' Below 1120 ft/s the velocity correction keeps its 1120 ft/s value (engine 0.54.0, as in
#' [effective_sg()]): a 220 gr .308, 1.5 in long, from a 1:8 in twist at 1000 ft/s gives
#' 1.793, where it gave 1.727.
#'
#' @param mass_grains Bullet weight, in grains.
#' @param velocity_fps Muzzle velocity, in feet per second.
#' @param twist_rate_inches Barrel twist, in inches per turn. A twist of 0 gives 0.
#' @param caliber_inches Caliber, in inches.
#' @param length_inches Total bullet length, in inches.
#' @param air_density_kg_m3 Air density, in kg/m^3. It carries all the weather effect, so pass the
#'   density for your temperature and pressure.
#' @param temperature_k Air temperature, in kelvin. Ignored by the engine's model; kept for
#'   compatibility.
#' @param bullet_type Bullet type: `"match"` (or `"bthp"`), `"vld"` (or `"very_low_drag"`),
#'   `"hybrid"` or `"hunting"`. Any other name is an error.
#' @param has_boat_tail Logical; the bullet has a boat tail.
#' @param has_plastic_tip Ignored by the engine's model; kept for compatibility. For a
#'   plastic-tipped bullet, pass this function's Sg to [courtney_miller_plastic_tip()], which
#'   needs the tip's length.
#' @return Stability factor Sg (no unit). Above 1 is stable; 1.5 or more is good.
#' @examples
#' # .308, 175 gr match boat tail, 1.24 in long, 2650 ft/s, 1:10 in twist
#' advanced_stability(mass_grains = 175, velocity_fps = 2650, twist_rate_inches = 10,
#'                    caliber_inches = 0.308, length_inches = 1.24)
#' advanced_stability(175, 2650, 10, 0.308, 1.24, air_density_kg_m3 = 1.0)   # thinner air
#' @export
advanced_stability <- function(mass_grains, velocity_fps, twist_rate_inches,
                               caliber_inches, length_inches,
                               air_density_kg_m3 = 1.225, temperature_k = 288.15,
                               bullet_type = "match", has_boat_tail = TRUE,
                               has_plastic_tip = FALSE) {
  rust_calculate_advanced_stability(
    mass_grains, velocity_fps, twist_rate_inches, caliber_inches, length_inches,
    air_density_kg_m3, temperature_k, bullet_type,
    isTRUE(has_boat_tail), isTRUE(has_plastic_tip)
  )
}

#' Courtney-Miller plastic-tip stability correction
#'
#' A plastic-tipped bullet is more stable than the standard Miller formula says, because the tip
#' adds length but almost no weight. Courtney & Miller (2012) keep the total length in the
#' formula's aerodynamic term and take the metal length for the moment of inertia, so the Sg is
#' multiplied by `(1 + L^2) / (1 + Lm^2)`, with `L` the total length and `Lm` the length without
#' the tip, both in calibers.
#'
#' This is the correction the `plastic_tip_length` of [ballistic_inputs()] and of
#' [stability_report()] applies: the same factor, by the same rule. So a tip is refused here as
#' it is there: a tip length that is negative, not finite, or not shorter than
#' `total_length_inches`, or a tip on a total length that is not positive, is an error (through
#' 0.53.0 it returned the Sg unchanged). A tip of 0 is no tip and returns the Sg unchanged, and
#' so does a caliber that is not positive and finite.
#'
#' Which Sg it corrects decides the answer. For a 178 gr .308, 1.40 in long with a 0.12 in tip,
#' at 2650 ft/s from a 1:10 twist, the factor is 1.186:
#' * Miller's rule, as [stability_report()], [effective_sg()] and every solve compute it:
#'   1.73 without the tip, 2.05 with it. This is what `plastic_tip_length` gives.
#' * [advanced_stability()] with `bullet_type = "hunting"`, which adds a nose-shape factor:
#'   1.59 without the tip, 1.89 with it.
#'
#' @param uncorrected_sg Uncorrected Miller Sg (no unit).
#' @param caliber_inches Caliber, in inches.
#' @param total_length_inches Total length including tip, in inches.
#' @param tip_length_inches Plastic tip length, in inches.
#' @return Corrected Sg (no unit).
#' @references Courtney, E. and Miller, D. (2012), "A Stability Formula for Plastic-Tipped
#'   Bullets", arXiv:1410.5340.
#' @examples
#' # A tipped .308 178 gr, 1.40 in long of which 0.12 in is the plastic tip; 2650 ft/s, 1:10 in.
#' # Miller's rule, as the stability report computes it: 1.73, corrected to 2.05
#' sg <- read.csv(text = stability_report(178, 0.308, 1.40, 10, 2650, units = "imperial",
#'                                        format = "csv"))$sg
#' courtney_miller_plastic_tip(uncorrected_sg = sg, caliber_inches = 0.308,
#'                             total_length_inches = 1.40, tip_length_inches = 0.12)
#' # ... which the report gives itself with the tip:
#' cat(stability_report(178, 0.308, 1.40, 10, 2650, units = "imperial",
#'                      plastic_tip_length = 0.12))
#' # The advanced model's Sg for a hunting nose: 1.59, corrected to 1.89
#' sg_adv <- advanced_stability(178, 2650, 10, caliber_inches = 0.308, length_inches = 1.40,
#'                              bullet_type = "hunting")
#' courtney_miller_plastic_tip(sg_adv, 0.308, 1.40, 0.12)
#' @export
courtney_miller_plastic_tip <- function(uncorrected_sg, caliber_inches,
                                        total_length_inches, tip_length_inches) {
  .refuse_plastic_tip(tip_length_inches, total_length_inches, "in",
                      tip_name = "tip_length_inches", length_name = "total_length_inches",
                      fn = "courtney_miller_plastic_tip()")
  rust_apply_courtney_miller_plastic_tip_correction(
    uncorrected_sg, caliber_inches, total_length_inches, tip_length_inches
  )
}

#' Predict gyroscopic stability downrange given velocity drop and spin retention
#'
#' Stability goes UP as the bullet slows, because the spin lasts longer than the speed:
#' `Sg * (spin_decay_factor / (current_velocity / initial_velocity))^2`.
#'
#' @param initial_stability Muzzle Sg (no unit).
#' @param initial_velocity_fps Muzzle velocity, in feet per second.
#' @param current_velocity_fps Velocity at range, in feet per second.
#' @param spin_decay_factor Spin retention factor (`0..1`, no unit): the current spin divided by
#'   the muzzle spin, typically 0.95 to 0.98.
#' @return Predicted Sg downrange (no unit).
#' @examples
#' # Sg 2.42 at 2650 ft/s, slowed to 1202 ft/s at 1000 yd (a .308 175 gr, G7 0.262)
#' predict_stability_at_distance(initial_stability = 2.42, initial_velocity_fps = 2650,
#'                               current_velocity_fps = 1202, spin_decay_factor = 0.96)
#' @export
predict_stability_at_distance <- function(initial_stability, initial_velocity_fps,
                                          current_velocity_fps, spin_decay_factor = 0.95) {
  rust_predict_stability_at_distance(
    initial_stability, initial_velocity_fps, current_velocity_fps, spin_decay_factor
  )
}

#' Assess whether a bullet stays gyroscopically stable through terminal range
#'
#' @param muzzle_stability Muzzle Sg (no unit).
#' @param muzzle_velocity_fps Muzzle velocity, in feet per second.
#' @param terminal_velocity_fps Terminal velocity, in feet per second.
#' @param spin_decay_factor Spin retention factor (`0..1`, no unit), typically 0.95 to 0.98.
#' @return A named list with:
#'   * `is_stable`: `TRUE` when the terminal Sg is 1.3 or more.
#'   * `terminal_stability`: the predicted Sg at the terminal velocity (see
#'     [predict_stability_at_distance()]).
#'   * `assessment`: a one-line verdict: "UNSTABLE" (below 1.0), "MARGINAL" (1.0 to 1.3),
#'     "ADEQUATE" (1.3 to 1.5), "GOOD" (1.5 to 2.5) or "OVER-STABILIZED" (2.5 or more), followed by
#'     a short explanation.
#' @examples
#' # Sg 2.42 at 2650 ft/s, slowed to 1202 ft/s at 1000 yd (a .308 175 gr, G7 0.262)
#' s <- check_trajectory_stability(muzzle_stability = 2.42, muzzle_velocity_fps = 2650,
#'                                 terminal_velocity_fps = 1202)
#' s$is_stable
#' s$terminal_stability
#' s$assessment
#' check_trajectory_stability(1.1, 2650, 2500)$assessment   # Sg 1.1 at the muzzle: MARGINAL
#' @export
check_trajectory_stability <- function(muzzle_stability, muzzle_velocity_fps,
                                       terminal_velocity_fps, spin_decay_factor = 0.95) {
  rust_check_trajectory_stability(
    muzzle_stability, muzzle_velocity_fps, terminal_velocity_fps, spin_decay_factor
  )
}
