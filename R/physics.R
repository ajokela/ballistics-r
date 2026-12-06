#' Litz spin drift approximation (vectorized)
#'
#' @param sg Numeric vector of gyroscopic stability factors (Sg).
#' @param t_s Numeric vector of times of flight (seconds).
#' @param is_twist_right Logical; `TRUE` for right-hand twist (only used in metric signed output).
#' @param units `"metric"` (signed meters) or `"imperial"` (unsigned inches).
#' @return Numeric vector of spin drift displacements.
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
#' @param inputs Ballistic inputs list (SI).
#' @param temp_c Ambient temperature (C).
#' @param press_hpa Station pressure (hPa).
#' @return Effective Miller stability factor Sg.
#' @export
effective_sg <- function(inputs = ballistic_inputs(), temp_c = 15, press_hpa = 1013.25) {
  rust_effective_sg_from_inputs(inputs, temp_c, press_hpa)
}

#' Compute bullet spin rate from velocity and barrel twist
#'
#' @param velocity_mps Velocity (m/s).
#' @param twist_rate_inches Twist rate (inches per turn).
#' @return Named list with `rps` (rev/s) and `rad_s` (rad/s).
#' @export
spin_rate <- function(velocity_mps, twist_rate_inches) {
  rust_calculate_spin_rate(velocity_mps, twist_rate_inches)
}

#' Dynamic gyroscopic stability from bullet geometry and spin rate
#'
#' @param bullet_mass_grains Bullet weight (grains).
#' @param velocity_mps Velocity (m/s).
#' @param spin_rate_rad_s Spin rate (rad/s).
#' @param caliber_inches Caliber (inches).
#' @param length_inches Bullet length (inches).
#' @param air_density_kg_m3 Air density (kg/m^3).
#' @return Stability factor.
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
#' @param stability_factor Gyroscopic stability Sg.
#' @param velocity_mps Velocity (m/s).
#' @param spin_rate_rad_s Spin rate (rad/s).
#' @param wind_velocity_mps Crosswind velocity (m/s).
#' @param pitch_rate_rad_s Pitch rate (rad/s).
#' @param air_density_kg_m3 Air density (kg/m^3).
#' @param caliber_inches Caliber (inches).
#' @param length_inches Length (inches).
#' @param mass_grains Mass (grains).
#' @param mach Mach number.
#' @param bullet_type Bullet type: `"match"` (default), `"hunting"`, `"fmj"` or `"vld"`.
#'   Any other name is an error.
#' @param use_pitch_damping Logical.
#' @return Named list with `yaw_rad` and `convergence_rate`.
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
#' @param velocity_mps Velocity (m/s).
#' @param spin_rate_rad_s Spin rate (rad/s).
#' @param yaw_rad Yaw angle (rad).
#' @param air_density_kg_m3 Air density (kg/m^3).
#' @param caliber_inches Caliber (inches).
#' @param time_s Time of flight (s).
#' @param mass_grains Bullet weight (grains).
#' @return Magnus drift component in meters.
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
#' @param stability_factor Gyroscopic stability Sg.
#' @param yaw_rad Yaw angle (rad).
#' @param velocity_mps Velocity (m/s).
#' @param time_s Time of flight (s).
#' @param is_right_twist Logical.
#' @return Gyroscopic drift in meters.
#' @export
gyroscopic_drift <- function(stability_factor, yaw_rad, velocity_mps, time_s, is_right_twist = TRUE) {
  rust_calculate_gyroscopic_drift(stability_factor, yaw_rad, velocity_mps, time_s, isTRUE(is_right_twist))
}

#' Full enhanced spin drift decomposition (`SpinDriftComponents`)
#'
#' @param bullet_mass_grains Bullet mass in grains.
#' @param velocity_mps Velocity (m/s).
#' @param twist_rate_in Barrel twist (inches/turn).
#' @param bullet_diameter_in Bullet diameter in inches.
#' @param bullet_length_in Bullet length in inches.
#' @param is_twist_right Logical.
#' @param time_s Time of flight (s).
#' @param air_density_kg_m3 Air density (kg/m^3).
#' @param crosswind_mps Crosswind (m/s).
#' @param pitch_rate_rad_s Pitch rate (rad/s).
#' @param use_pitch_damping Logical.
#' @return Named list with all 11 `SpinDriftComponents` fields.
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
#' @param time_s Time of flight (s).
#' @param stability Stability Sg.
#' @param velocity_mps Velocity (m/s).
#' @param twist_rate Twist rate (inches/turn).
#' @param is_twist_right Logical.
#' @param caliber Ignored: the engine's simple model does not use the caliber. Kept for
#'   compatibility.
#' @return Spin drift in meters.
#' @export
enhanced_spin_drift_simple <- function(time_s, stability, velocity_mps, twist_rate,
                                       is_twist_right = TRUE, caliber = 0.00782) {
  rust_compute_enhanced_spin_drift_simple(
    time_s, stability, velocity_mps, twist_rate, isTRUE(is_twist_right), caliber
  )
}

#' Bullet-type advanced spin drift (meters)
#'
#' @param stability_factor Sg.
#' @param time_of_flight_s Time of flight (s).
#' @param velocity_mps Current velocity (m/s).
#' @param muzzle_velocity_mps Muzzle velocity (m/s).
#' @param spin_rate_rad_s Spin rate (rad/s).
#' @param caliber_m Caliber (m).
#' @param mass_kg Mass (kg).
#' @param air_density_kg_m3 Air density (kg/m^3).
#' @param is_right_twist Logical.
#' @param bullet_type Bullet type: `"match"` (or `"bthp"`, `"boat_tail"`), `"vld"`,
#'   `"hybrid"` or `"flat_base"`. Any other name is an error.
#' @return Spin drift in meters.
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
#' @param stability_factor Sg.
#' @param velocity_mps Velocity (m/s).
#' @param crosswind_mps Crosswind (m/s).
#' @param spin_rate_rad_s Spin rate (rad/s).
#' @param air_density_kg_m3 Air density (kg/m^3).
#' @param caliber_m Caliber (m).
#' @return Yaw angle (rad).
#' @export
advanced_yaw_of_repose <- function(stability_factor, velocity_mps, crosswind_mps,
                                   spin_rate_rad_s, air_density_kg_m3 = 1.225, caliber_m = 0.00782) {
  rust_calculate_advanced_yaw_of_repose(
    stability_factor, velocity_mps, crosswind_mps, spin_rate_rad_s, air_density_kg_m3, caliber_m
  )
}

#' Apply empirical ML correction to spin drift
#'
#' @param base_drift Base drift (m).
#' @param stability Sg.
#' @param mach Mach number.
#' @param time_s Time of flight (s).
#' @param caliber_inches Caliber (inches).
#' @param mass_grains Bullet weight (grains).
#' @return Corrected spin drift (m).
#' @export
spin_drift_ml_correction <- function(base_drift, stability, mach, time_s,
                                     caliber_inches, mass_grains) {
  rust_spin_drift_apply_ml_correction(base_drift, stability, mach, time_s, caliber_inches, mass_grains)
}

#' Aerodynamic spin-damping moment (N*m)
#'
#' @param spin_rate_rad_s Spin rate (rad/s).
#' @param velocity_mps Velocity (m/s).
#' @param air_density_kg_m3 Air density (kg/m^3).
#' @param caliber_m Caliber (m).
#' @param length_m Length (m).
#' @param bullet_type Spin-decay bullet type: `"match"`, `"hunting"`, `"fmj"` or `"cast"`.
#' @return Spin-damping moment (N*m).
#' @export
spin_damping_moment <- function(spin_rate_rad_s, velocity_mps, air_density_kg_m3,
                                caliber_m, length_m, bullet_type = "match") {
  rust_calculate_spin_damping_moment(
    spin_rate_rad_s, velocity_mps, air_density_kg_m3, caliber_m, length_m, bullet_type
  )
}

#' Axial moment of inertia Ix (kg*m^2)
#'
#' @param mass_kg Mass (kg).
#' @param caliber_m Caliber (m).
#' @param length_m Length (m).
#' @param shape Shape for the moment of inertia: `"cylinder"`, `"ogive"` or `"boat_tail"`.
#'   Any other name is an error.
#' @return Axial moment of inertia (kg*m^2).
#' @export
moment_of_inertia <- function(mass_kg, caliber_m, length_m, shape = "boat_tail") {
  rust_calculate_moment_of_inertia(mass_kg, caliber_m, length_m, shape)
}

#' Spin decay angular deceleration rate (rad/s^2)
#'
#' @param spin_rate_rad_s Spin rate (rad/s).
#' @param velocity_mps Velocity (m/s).
#' @param air_density_kg_m3 Air density (kg/m^3).
#' @param mass_grains Mass (grains).
#' @param caliber_inches Caliber (inches).
#' @param length_inches Length (inches).
#' @param bullet_type Spin-decay bullet type: `"match"`, `"hunting"`, `"fmj"` or `"cast"`.
#' @param bullet_shape Shape for the moment of inertia: `"cylinder"`, `"ogive"` or
#'   `"boat_tail"`.
#' @return Spin decay rate (rad/s^2).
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
#' @param initial_spin_rad_s Initial spin rate (rad/s).
#' @param time_elapsed_s Elapsed time (s).
#' @param velocity_mps Velocity (m/s).
#' @param air_density_kg_m3 Air density (kg/m^3).
#' @param mass_grains Mass (grains).
#' @param caliber_inches Caliber (inches).
#' @param length_inches Length (inches).
#' @param bullet_type Optional spin-decay bullet type: `"match"`, `"hunting"`, `"fmj"` or
#'   `"cast"`.
#' @return Updated spin rate (rad/s).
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
#' @param time_elapsed_s Elapsed time (s).
#' @param velocity_mps Velocity (m/s).
#' @param air_density_kg_m3 Air density (kg/m^3).
#' @param mass_grains Mass (grains).
#' @param caliber_inches Caliber (inches).
#' @param length_inches Length (inches).
#' @param bullet_type Optional spin-decay bullet type: `"match"`, `"hunting"`, `"fmj"` or
#'   `"cast"`.
#' @return Spin retention factor in `[0, 1]`.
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
#' @param mach Numeric vector of Mach numbers.
#' @param bullet_type Pitch-damping bullet type: `"match"` (the match boat-tail set),
#'   `"match_boat_tail"`, `"match_flat_base"`, `"vld"`, `"hunting"` or `"fmj"`. Any other
#'   name is an error.
#' @return Numeric vector of pitch damping coefficients.
#' @export
pitch_damping_coefficient <- function(mach, bullet_type = "match") {
  rust_calculate_pitch_damping_coefficient(as.double(mach), bullet_type)
}

#' Pitch damping aerodynamic moment (N*m)
#'
#' @param pitch_rate_rad_s Pitch rate (rad/s).
#' @param velocity_mps Velocity (m/s).
#' @param air_density_kg_m3 Air density (kg/m^3).
#' @param caliber_m Caliber (m).
#' @param length_m Length (m).
#' @param mach Mach number.
#' @param bullet_type Pitch-damping bullet type: `"match"` (the match boat-tail set),
#'   `"match_boat_tail"`, `"match_flat_base"`, `"vld"`, `"hunting"` or `"fmj"`. Any other
#'   name is an error.
#' @return Pitch damping moment (N*m).
#' @export
pitch_damping_moment <- function(pitch_rate_rad_s, velocity_mps, air_density_kg_m3,
                                 caliber_m, length_m, mach, bullet_type = "match") {
  rust_calculate_pitch_damping_moment(
    pitch_rate_rad_s, velocity_mps, air_density_kg_m3, caliber_m, length_m, mach, bullet_type
  )
}

#' Transverse moment of inertia Iy (kg*m^2)
#'
#' @param mass_kg Mass (kg).
#' @param caliber_m Caliber (m).
#' @param length_m Length (m).
#' @param shape Bullet shape string.
#' @return Transverse moment of inertia (kg*m^2).
#' @export
transverse_moment_of_inertia <- function(mass_kg, caliber_m, length_m, shape = "boat_tail") {
  rust_calculate_transverse_moment_of_inertia(mass_kg, caliber_m, length_m, shape)
}

#' Angular acceleration `moment / moment_of_inertia` (rad/s^2)
#'
#' @param moment Moment (N*m).
#' @param moment_of_inertia Moment of inertia (kg*m^2).
#' @return Angular acceleration (rad/s^2).
#' @export
angular_acceleration <- function(moment, moment_of_inertia) {
  rust_calculate_angular_acceleration(moment, moment_of_inertia)
}

#' Damped yaw of repose and convergence rate
#'
#' @param stability_factor Sg.
#' @param velocity_mps Velocity (m/s).
#' @param spin_rate_rad_s Spin rate (rad/s).
#' @param wind_velocity_mps Crosswind (m/s).
#' @param pitch_rate_rad_s Pitch rate (rad/s).
#' @param air_density_kg_m3 Air density (kg/m^3).
#' @param caliber_inches Caliber (inches).
#' @param length_inches Length (inches).
#' @param mass_grains Mass (grains).
#' @param mach Mach number.
#' @param bullet_type Pitch-damping bullet type: `"match"` (the match boat-tail set),
#'   `"match_boat_tail"`, `"match_flat_base"`, `"vld"`, `"hunting"` or `"fmj"`. Any other
#'   name is an error.
#' @return Named list with `yaw_rad` and `convergence_rate`.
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
#' @param spin_rate_rad_s Spin rate (rad/s).
#' @param spin_inertia Axial inertia Ix (kg*m^2).
#' @param transverse_inertia Transverse inertia Iy (kg*m^2).
#' @param stability_factor Sg.
#' @return Precession frequency (rad/s).
#' @export
precession_with_damping <- function(spin_rate_rad_s, spin_inertia, transverse_inertia, stability_factor) {
  rust_calculate_precession_with_damping(
    spin_rate_rad_s, spin_inertia, transverse_inertia, stability_factor
  )
}

#' Epicyclic precession and nutation frequencies (rad/s)
#'
#' @param spin_inertia Axial inertia Ix (kg*m^2).
#' @param transverse_inertia Transverse inertia Iy (kg*m^2).
#' @param spin_rate_rad_s Spin rate (rad/s).
#' @param stability_factor Sg.
#' @return Named list with `precession_rad_s` and `nutation_rad_s`.
#' @export
epicyclic_frequencies <- function(spin_inertia, transverse_inertia, spin_rate_rad_s, stability_factor) {
  rust_epicyclic_frequencies(spin_inertia, transverse_inertia, spin_rate_rad_s, stability_factor)
}

#' Damped nutation amplitude at time `t`
#'
#' @param initial_disturbance_rad Initial disturbance (rad).
#' @param time_s Time (s).
#' @param nutation_frequency Nutation frequency (rad/s).
#' @param damping_factor Damping fraction.
#' @param spin_rate_rad_s Spin rate (rad/s).
#' @return Nutation amplitude (rad).
#' @export
nutation_amplitude <- function(initial_disturbance_rad, time_s, nutation_frequency,
                               damping_factor, spin_rate_rad_s) {
  rust_calculate_nutation_amplitude(
    initial_disturbance_rad, time_s, nutation_frequency, damping_factor, spin_rate_rad_s
  )
}

#' Advance combined precession/nutation `AngularState` by one step `dt`
#'
#' @param params Named list of `PrecessionNutationParams` fields.
#' @param angular_state Named list of `AngularState` fields (`pitch_angle`,
#'   `yaw_angle`, `pitch_rate`, `yaw_rate`, `precession_angle`, `nutation_phase`).
#' @param time_s Current flight time (s).
#' @param dt Time step (s).
#' @param initial_disturbance Initial tip-off disturbance (rad).
#' @return Updated `AngularState` list.
#' @export
combined_angular_motion <- function(params, angular_state, time_s, dt, initial_disturbance = 0.01) {
  rust_calculate_combined_angular_motion(params, angular_state, time_s, dt, initial_disturbance)
}

#' Compute instantaneous epicyclic `(pitch_rad, yaw_rad)` at time `t`
#'
#' @param spin_inertia Ix (kg*m^2).
#' @param transverse_inertia Iy (kg*m^2).
#' @param spin_rate_rad_s Spin rate (rad/s).
#' @param stability_factor Sg.
#' @param time_s Time (s).
#' @param initial_yaw_rad Initial yaw (rad).
#' @return Named list with `pitch_rad` and `yaw_rad`.
#' @export
epicyclic_motion <- function(spin_inertia, transverse_inertia, spin_rate_rad_s,
                             stability_factor, time_s, initial_yaw_rad) {
  rust_calculate_epicyclic_motion(
    spin_inertia, transverse_inertia, spin_rate_rad_s, stability_factor, time_s, initial_yaw_rad
  )
}

#' Limit-cycle yaw angle (radians)
#'
#' @param velocity_mps Velocity (m/s).
#' @param spin_rate_rad_s Spin rate (rad/s).
#' @param stability_factor Sg.
#' @param spin_inertia Optional Ix (kg*m^2).
#' @param transverse_inertia Optional Iy (kg*m^2).
#' @return Limit-cycle yaw angle (rad).
#' @export
limit_cycle_yaw <- function(velocity_mps, spin_rate_rad_s, stability_factor,
                            spin_inertia = NULL, transverse_inertia = NULL) {
  rust_calculate_limit_cycle_yaw(
    velocity_mps, spin_rate_rad_s, stability_factor, spin_inertia, transverse_inertia
  )
}

#' Litz crosswind aerodynamic-jump estimator (MOA)
#'
#' @param sg Gyroscopic stability factor Sg.
#' @param length_calibers Bullet length in calibers.
#' @param crosswind_from_right_mph Signed crosswind from right (mph).
#' @param is_right_twist Logical.
#' @return Signed vertical aerodynamic jump in MOA.
#' @export
litz_crosswind_jump <- function(sg, length_calibers, crosswind_from_right_mph, is_right_twist = TRUE) {
  rust_litz_crosswind_jump_moa(sg, length_calibers, crosswind_from_right_mph, isTRUE(is_right_twist))
}

#' Detailed aerodynamic jump components
#'
#' @param muzzle_velocity_mps Muzzle velocity (m/s).
#' @param spin_rate_rad_s Spin rate (rad/s).
#' @param crosswind_mps Crosswind (m/s).
#' @param caliber_m Caliber (m).
#' @param mass_kg Mass (kg).
#' @param barrel_length_m Barrel length (m).
#' @param twist_rate_calibers Twist rate in calibers/turn.
#' @param is_right_twist Logical.
#' @param initial_yaw_rad Initial yaw (rad).
#' @param air_density_kg_m3 Air density (kg/m^3).
#' @return Named list with all 6 `AerodynamicJumpComponents` fields.
#' @export
aerodynamic_jump <- function(muzzle_velocity_mps, spin_rate_rad_s, crosswind_mps,
                             caliber_m, mass_kg, barrel_length_m = 0.6096,
                             twist_rate_calibers = 32.5, is_right_twist = TRUE,
                             initial_yaw_rad = 0, air_density_kg_m3 = 1.225) {
  rust_calculate_aerodynamic_jump(
    muzzle_velocity_mps, spin_rate_rad_s, crosswind_mps, caliber_m, mass_kg,
    barrel_length_m, twist_rate_calibers, isTRUE(is_right_twist),
    initial_yaw_rad, air_density_kg_m3
  )
}

#' Sight correction (elevation_rad, windage_rad) for aerodynamic jump
#'
#' @param jump_components Result list from [aerodynamic_jump()].
#' @param zero_range_m Zero range (m).
#' @param sight_height_m Sight height (m).
#' @return Named list with `elevation_rad` and `windage_rad`, the correction in radians (the
#'   engine works in MOA; 1 MOA = pi / 10800 rad).
#' @export
sight_correction_for_jump <- function(jump_components, zero_range_m = 100, sight_height_m = 0.05) {
  rust_calculate_sight_correction_for_jump(jump_components, zero_range_m, sight_height_m)
}

#' Crosswind aerodynamic-jump sensitivity (MOA per m/s)
#'
#' @param muzzle_velocity_mps Muzzle velocity (m/s).
#' @param spin_rate_rad_s Spin rate (rad/s).
#' @param caliber_m Caliber (m).
#' @param mass_kg Mass (kg).
#' @param twist_rate_calibers Twist rate in calibers/turn.
#' @param is_right_twist Logical.
#' @return Vertical jump in MOA per m/s of crosswind (the engine evaluates 1 mph and the
#'   jump is linear in the crosswind).
#' @export
crosswind_jump_sensitivity <- function(muzzle_velocity_mps, spin_rate_rad_s, caliber_m,
                                       mass_kg, twist_rate_calibers, is_right_twist = TRUE) {
  rust_calculate_crosswind_jump_sensitivity(
    muzzle_velocity_mps, spin_rate_rad_s, caliber_m, mass_kg,
    twist_rate_calibers, isTRUE(is_right_twist)
  )
}

#' Brent's method 1D root finder backed by Rust (`angle_calculations::brent_root_find`)
#'
#' @param f An R function taking a single numeric argument and returning a numeric scalar.
#' @param a Lower bracket bound.
#' @param b Upper bracket bound.
#' @param x_tolerance Convergence tolerance.
#' @param max_iterations Maximum iterations.
#' @return Named list with `angle_rad` (the root), `iterations_used`, `final_error`, `success`.
#' @export
brent_root_find <- function(f, a, b, x_tolerance = 1e-8, max_iterations = 100) {
  rust_brent_root_find(f, a, b, x_tolerance, max_iterations)
}

#' Powder-temperature-adjusted muzzle velocity from `BallisticInputs`
#'
#' @param inputs Ballistic inputs list (SI).
#' @return Adjusted muzzle velocity (m/s).
#' @export
adjusted_muzzle_velocity <- function(inputs = ballistic_inputs()) {
  rust_adjusted_muzzle_velocity(inputs)
}

#' Fast ballistic drop approximation (inches)
#'
#' @param muzzle_velocity_fps Muzzle velocity (fps).
#' @param distance_yards Range (yards).
#' @param bullet_mass_grains Bullet mass (grains).
#' @param bc Ballistic coefficient.
#' @return Estimated drop in inches.
#' @export
quick_drop_estimate <- function(muzzle_velocity_fps, distance_yards, bullet_mass_grains, bc) {
  # The engine returns meters.
  rust_quick_drop_estimate(muzzle_velocity_fps, distance_yards, bullet_mass_grains, bc) / 0.0254
}

#' Miller gyroscopic stability coefficient Sg
#'
#' @param inputs Ballistic inputs list (SI).
#' @param altitude_m Altitude (m).
#' @param temperature_c Temperature (C).
#' @param pressure_hpa Station pressure (hPa).
#' @param density_ratio Ignored: the engine's Miller correction reads only the temperature and
#'   pressure. Kept for compatibility.
#' @return Gyroscopic stability factor Sg.
#' @export
stability_coefficient <- function(inputs = ballistic_inputs(),
                                  altitude_m = 0,
                                  temperature_c = 15,
                                  pressure_hpa = 1013.25,
                                  density_ratio = 1.0) {
  rust_compute_stability_coefficient(inputs, altitude_m, temperature_c, pressure_hpa, density_ratio)
}

#' Estimate bullet length (meters) from diameter and mass
#'
#' @param diameter_m Bullet diameter (m).
#' @param mass_kg Bullet mass (kg).
#' @return Estimated bullet length in meters.
#' @export
estimate_bullet_length <- function(diameter_m, mass_kg) {
  rust_estimate_bullet_length_m(diameter_m, mass_kg)
}

#' Estimate default barrel twist rate (inches/turn) targeting Sg = 2.0
#'
#' @param diameter_m Bullet diameter (m).
#' @param mass_kg Bullet mass (kg).
#' @param muzzle_velocity_mps Muzzle velocity (m/s).
#' @return Twist rate in inches per turn.
#' @export
default_twist_inches <- function(diameter_m, mass_kg, muzzle_velocity_mps) {
  rust_default_twist_inches(diameter_m, mass_kg, muzzle_velocity_mps)
}

#' Spin drift with optional spin-decay factor (meters)
#'
#' @param time_s Time of flight (s).
#' @param stability_sg Gyroscopic stability factor Sg.
#' @param twist_rate_in Twist rate (inches/turn).
#' @param is_twist_right Logical.
#' @param decay_factor Optional spin retention factor (`0..1`).
#' @return Spin drift in meters.
#' @export
spin_drift <- function(time_s, stability_sg, twist_rate_in,
                       is_twist_right = TRUE, decay_factor = NULL) {
  rust_compute_spin_drift(time_s, stability_sg, twist_rate_in, isTRUE(is_twist_right), decay_factor)
}

#' Advanced gyroscopic stability accounting for bullet type and boat tail
#'
#' @param mass_grains Bullet weight (grains).
#' @param velocity_fps Muzzle velocity (fps).
#' @param twist_rate_inches Barrel twist (inches/turn).
#' @param caliber_inches Caliber (inches).
#' @param length_inches Total bullet length (inches).
#' @param air_density_kg_m3 Air density (kg/m^3).
#' @param temperature_k Ignored by the engine's model; kept for compatibility.
#' @param bullet_type Bullet type: `"match"` (or `"bthp"`), `"vld"`, `"hybrid"` or
#'   `"hunting"`. Any other name is an error.
#' @param has_boat_tail Logical.
#' @param has_plastic_tip Ignored by the engine's model; kept for compatibility. See
#'   [courtney_miller_plastic_tip()] for a plastic-tip correction.
#' @return Stability factor Sg.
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
#' @param uncorrected_sg Uncorrected Miller Sg.
#' @param caliber_inches Caliber (inches).
#' @param total_length_inches Total length including tip (inches).
#' @param tip_length_inches Plastic tip length (inches).
#' @return Corrected Sg.
#' @export
courtney_miller_plastic_tip <- function(uncorrected_sg, caliber_inches,
                                        total_length_inches, tip_length_inches) {
  rust_apply_courtney_miller_plastic_tip_correction(
    uncorrected_sg, caliber_inches, total_length_inches, tip_length_inches
  )
}

#' Predict gyroscopic stability downrange given velocity drop and spin retention
#'
#' @param initial_stability Muzzle Sg.
#' @param initial_velocity_fps Muzzle velocity (fps).
#' @param current_velocity_fps Velocity at range (fps).
#' @param spin_decay_factor Spin retention factor (`0..1`).
#' @return Predicted Sg downrange.
#' @export
predict_stability_at_distance <- function(initial_stability, initial_velocity_fps,
                                          current_velocity_fps, spin_decay_factor = 0.95) {
  rust_predict_stability_at_distance(
    initial_stability, initial_velocity_fps, current_velocity_fps, spin_decay_factor
  )
}

#' Assess whether a bullet stays gyroscopically stable through terminal range
#'
#' @param muzzle_stability Muzzle Sg.
#' @param muzzle_velocity_fps Muzzle velocity (fps).
#' @param terminal_velocity_fps Terminal velocity (fps).
#' @param spin_decay_factor Spin retention factor (`0..1`).
#' @return Named list with `is_stable`, `terminal_stability`, `assessment`.
#' @export
check_trajectory_stability <- function(muzzle_stability, muzzle_velocity_fps,
                                       terminal_velocity_fps, spin_decay_factor = 0.95) {
  rust_check_trajectory_stability(
    muzzle_stability, muzzle_velocity_fps, terminal_velocity_fps, spin_decay_factor
  )
}
