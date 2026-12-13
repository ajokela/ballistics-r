use crate::convert::*;
use crate::mappers::*;
use ballistics_engine::aerodynamic_jump;
use ballistics_engine::angle_calculations;
use ballistics_engine::pitch_damping::{self, PitchDampingCoefficients};
use ballistics_engine::precession_nutation::{self, PrecessionNutationParams};
use ballistics_engine::spin_decay::{self, SpinDecayParameters};
use ballistics_engine::spin_drift;
use ballistics_engine::spin_drift_advanced;
use ballistics_engine::stability;
use ballistics_engine::stability_advanced;
use extendr_api::prelude::*;
use extendr_api::Result;

fn spin_drift_components_to_robj(c: &spin_drift::SpinDriftComponents) -> Robj {
    list!(
        spin_rate_rps = c.spin_rate_rps,
        spin_rate_rad_s = c.spin_rate_rad_s,
        stability_factor = c.stability_factor,
        yaw_of_repose_rad = c.yaw_of_repose_rad,
        drift_rate_mps = c.drift_rate_mps,
        total_drift_m = c.total_drift_m,
        magnus_component_m = c.magnus_component_m,
        gyroscopic_component_m = c.gyroscopic_component_m,
        pitch_damping_moment = c.pitch_damping_moment,
        yaw_convergence_rate = c.yaw_convergence_rate,
        pitch_rate_rad_s = c.pitch_rate_rad_s
    )
    .into()
}

fn parse_precession_params(robj: &Robj) -> Result<PrecessionNutationParams> {
    let mut p = PrecessionNutationParams::default();
    if robj.is_null() {
        return Ok(p);
    }
    let m = robj_to_named_map(robj)?;
    if let Some(v) = get_f64(&m, "mass_kg")? { p.mass_kg = v; }
    if let Some(v) = get_f64(&m, "caliber_m")? { p.caliber_m = v; }
    if let Some(v) = get_f64(&m, "length_m")? { p.length_m = v; }
    if let Some(v) = get_f64(&m, "spin_rate_rad_s")? { p.spin_rate_rad_s = v; }
    if let Some(v) = get_f64(&m, "spin_inertia")? { p.spin_inertia = v; }
    if let Some(v) = get_f64(&m, "transverse_inertia")? { p.transverse_inertia = v; }
    if let Some(v) = get_f64(&m, "velocity_mps")? { p.velocity_mps = v; }
    if let Some(v) = get_f64(&m, "air_density_kg_m3")? { p.air_density_kg_m3 = v; }
    if let Some(v) = get_f64(&m, "mach")? { p.mach = v; }
    if let Some(v) = get_f64(&m, "pitch_damping_coeff")? { p.pitch_damping_coeff = v; }
    if let Some(v) = get_f64(&m, "nutation_damping_factor")? { p.nutation_damping_factor = v; }
    Ok(p)
}

// --- Spin drift ---


/// A name from one of the engine's fixed vocabularies, canonicalized. The engine falls back to
/// generic coefficients for ANY unrecognized name, silently; refuse it here instead.
fn known_name(what: &str, given: &str, table: &[(&[&str], &'static str)]) -> Result<&'static str> {
    let key = given.trim().to_ascii_lowercase();
    for (aliases, canonical) in table {
        if aliases.contains(&key.as_str()) {
            return Ok(canonical);
        }
    }
    let valid: Vec<&str> = table.iter().flat_map(|(a, _)| a.iter().copied()).collect();
    Err(err_msg(format!("Unknown {what} '{given}'. Valid values: {}", valid.join(", "))))
}

/// Pitch-damping coefficient sets (`pitch_damping::PitchDampingCoefficients`). `match` is the
/// match boat-tail set, as `spin_drift` maps it, so the same name means the same coefficients
/// in every function.
fn pitch_damping_type(s: &str) -> Result<&'static str> {
    known_name("pitch-damping bullet type", s, &[
        (&["match", "match_boat_tail"], "match_boat_tail"),
        (&["match_flat_base"], "match_flat_base"),
        (&["vld"], "vld"),
        (&["hunting"], "hunting"),
        (&["fmj"], "fmj"),
    ])
}

/// Spin-decay parameter sets (`spin_decay::SpinDecayParameters`).
fn spin_decay_type(s: &str) -> Result<&'static str> {
    known_name("spin-decay bullet type", s, &[
        (&["match"], "match"),
        (&["hunting"], "hunting"),
        (&["fmj"], "fmj"),
        (&["cast"], "cast"),
    ])
}

/// Yaw-of-repose bullet types (`spin_drift::calculate_yaw_of_repose`).
fn yaw_bullet_type(s: &str) -> Result<&'static str> {
    known_name("bullet type", s, &[
        (&["match"], "match"),
        (&["hunting"], "hunting"),
        (&["fmj"], "fmj"),
        (&["vld"], "vld"),
    ])
}

/// Advanced spin-drift bullet types (`spin_drift_advanced`).
fn advanced_spin_type(s: &str) -> Result<&'static str> {
    known_name("bullet type", s, &[
        (&["match", "bthp", "boat_tail"], "match"),
        (&["vld", "very_low_drag"], "vld"),
        (&["hybrid", "hybrid_ogive"], "hybrid"),
        (&["flat_base", "fb"], "flat_base"),
    ])
}

/// Advanced-stability bullet types (`stability_advanced`).
fn advanced_stability_type(s: &str) -> Result<&'static str> {
    known_name("bullet type", s, &[
        (&["match", "bthp"], "match"),
        (&["vld", "very_low_drag"], "vld"),
        (&["hybrid"], "hybrid"),
        (&["hunting"], "hunting"),
    ])
}

/// Moment-of-inertia shapes (`spin_decay` / `pitch_damping`).
fn inertia_shape(s: &str) -> Result<&'static str> {
    known_name("projectile shape", s, &[
        (&["cylinder"], "cylinder"),
        (&["ogive"], "ogive"),
        (&["boat_tail"], "boat_tail"),
    ])
}

#[extendr]
fn rust_litz_drift_inches(sg: Doubles, t_s: Doubles) -> Result<Doubles> {
    let n = sg.len().max(t_s.len());
    if (sg.len() != 1 && sg.len() != n) || (t_s.len() != 1 && t_s.len() != n) {
        return Err(err_msg("'sg' and 't_s' must be length 1 or equal"));
    }
    let mut out = Vec::with_capacity(n);
    for i in 0..n {
        let s = sg[i % sg.len()];
        let t = t_s[i % t_s.len()];
        if s.is_na() || t.is_na() {
            out.push(Rfloat::na());
        } else {
            out.push(Rfloat::from(spin_drift::litz_drift_inches(s.0, t.0)));
        }
    }
    Ok(Doubles::from_values(out))
}

#[extendr]
fn rust_litz_drift_meters(sg: Doubles, t_s: Doubles, is_twist_right: bool) -> Result<Doubles> {
    let n = sg.len().max(t_s.len());
    if (sg.len() != 1 && sg.len() != n) || (t_s.len() != 1 && t_s.len() != n) {
        return Err(err_msg("'sg' and 't_s' must be length 1 or equal"));
    }
    let mut out = Vec::with_capacity(n);
    for i in 0..n {
        let s = sg[i % sg.len()];
        let t = t_s[i % t_s.len()];
        if s.is_na() || t.is_na() {
            out.push(Rfloat::na());
        } else {
            out.push(Rfloat::from(spin_drift::litz_drift_meters(
                s.0,
                t.0,
                is_twist_right,
            )));
        }
    }
    Ok(Doubles::from_values(out))
}

/// The air a stability call reads: a temperature (°C) or pressure (hPa) argument that is given
/// wins; one left out (`NULL`) is the air the inputs list names, resolved as every solve
/// resolves it (a named reading as given, an omitted one the ICAO value at its `altitude`);
/// without either, 15 °C and 1013.25 hPa. The list's air used to be dropped here.
fn stability_air(inputs: &Robj, temp_c: Nullable<f64>, press_hpa: Nullable<f64>) -> Result<(f64, f64)> {
    let (t_in, p_in) = match inputs_air(inputs)? {
        Some((a, presence)) => a.resolved_station(presence),
        None => (15.0, 1013.25),
    };
    Ok((opt_f64(temp_c).unwrap_or(t_in), opt_f64(press_hpa).unwrap_or(p_in)))
}

#[extendr]
fn rust_effective_sg_from_inputs(
    inputs: Robj,
    temp_c: Nullable<f64>,
    press_hpa: Nullable<f64>,
) -> Result<f64> {
    let inp = robj_to_ballistic_inputs(&inputs)?;
    let (t, p) = stability_air(&inputs, temp_c, press_hpa)?;
    Ok(spin_drift::effective_sg_from_inputs(&inp, t, p))
}

#[extendr]
fn rust_calculate_spin_rate(velocity_mps: f64, twist_rate_inches: f64) -> Robj {
    let (rps, rad_s) = spin_drift::calculate_spin_rate(velocity_mps, twist_rate_inches);
    list!(rps = rps, rad_s = rad_s).into()
}

#[extendr]
fn rust_calculate_dynamic_stability_spin(
    bullet_mass_grains: f64,
    velocity_mps: f64,
    spin_rate_rad_s: f64,
    caliber_inches: f64,
    length_inches: f64,
    air_density_kg_m3: f64,
) -> f64 {
    spin_drift::calculate_dynamic_stability(
        bullet_mass_grains,
        velocity_mps,
        spin_rate_rad_s,
        caliber_inches,
        length_inches,
        air_density_kg_m3,
    )
}

#[extendr]
fn rust_calculate_yaw_of_repose(
    stability_factor: f64,
    velocity_mps: f64,
    spin_rate_rad_s: f64,
    wind_velocity_mps: f64,
    pitch_rate_rad_s: f64,
    air_density_kg_m3: f64,
    caliber_inches: f64,
    length_inches: f64,
    mass_grains: f64,
    mach: f64,
    bullet_type: &str,
    use_pitch_damping: bool,
) -> Result<Robj> {
    let bullet_type = yaw_bullet_type(bullet_type)?;
    Ok({
        let (yaw, conv) = spin_drift::calculate_yaw_of_repose(
            stability_factor,
            velocity_mps,
            spin_rate_rad_s,
            wind_velocity_mps,
            pitch_rate_rad_s,
            air_density_kg_m3,
            caliber_inches,
            length_inches,
            mass_grains,
            mach,
            bullet_type,
            use_pitch_damping,
        );
        list!(yaw_rad = yaw, convergence_rate = conv).into()
    })
}

#[extendr]
fn rust_calculate_magnus_drift_component(
    velocity_mps: f64,
    spin_rate_rad_s: f64,
    yaw_rad: f64,
    air_density_kg_m3: f64,
    caliber_inches: f64,
    time_s: f64,
    mass_grains: f64,
) -> f64 {
    spin_drift::calculate_magnus_drift_component(
        velocity_mps,
        spin_rate_rad_s,
        yaw_rad,
        air_density_kg_m3,
        caliber_inches,
        time_s,
        mass_grains,
    )
}

#[extendr]
fn rust_calculate_gyroscopic_drift(
    stability_factor: f64,
    yaw_rad: f64,
    velocity_mps: f64,
    time_s: f64,
    is_right_twist: bool,
) -> f64 {
    spin_drift::calculate_gyroscopic_drift(
        stability_factor,
        yaw_rad,
        velocity_mps,
        time_s,
        is_right_twist,
    )
}

#[extendr]
fn rust_calculate_enhanced_spin_drift(
    bullet_mass_grains: f64,
    velocity_mps: f64,
    twist_rate_in: f64,
    bullet_diameter_in: f64,
    bullet_length_in: f64,
    is_twist_right: bool,
    time_s: f64,
    air_density_kg_m3: f64,
    crosswind_mps: f64,
    pitch_rate_rad_s: f64,
    use_pitch_damping: bool,
) -> Robj {
    let c = spin_drift::calculate_enhanced_spin_drift(
        bullet_mass_grains,
        velocity_mps,
        twist_rate_in,
        bullet_diameter_in,
        bullet_length_in,
        is_twist_right,
        time_s,
        air_density_kg_m3,
        crosswind_mps,
        pitch_rate_rad_s,
        use_pitch_damping,
    );
    spin_drift_components_to_robj(&c)
}

#[extendr]
fn rust_compute_enhanced_spin_drift_simple(
    time_s: f64,
    stability: f64,
    velocity_mps: f64,
    twist_rate: f64,
    is_twist_right: bool,
    caliber: f64,
) -> f64 {
    spin_drift::compute_enhanced_spin_drift_simple(
        time_s,
        stability,
        velocity_mps,
        twist_rate,
        is_twist_right,
        caliber,
    )
}

// --- Advanced spin drift ---

#[extendr]
fn rust_calculate_advanced_spin_drift(
    stability_factor: f64,
    time_of_flight_s: f64,
    velocity_mps: f64,
    muzzle_velocity_mps: f64,
    spin_rate_rad_s: f64,
    caliber_m: f64,
    mass_kg: f64,
    air_density_kg_m3: f64,
    is_right_twist: bool,
    bullet_type: &str,
) -> Result<f64> {
    let bullet_type = advanced_spin_type(bullet_type)?;
    Ok({
        spin_drift_advanced::calculate_advanced_spin_drift(
            stability_factor,
            time_of_flight_s,
            velocity_mps,
            muzzle_velocity_mps,
            spin_rate_rad_s,
            caliber_m,
            mass_kg,
            air_density_kg_m3,
            is_right_twist,
            bullet_type,
        )
    })
}

#[extendr]
fn rust_calculate_advanced_yaw_of_repose(
    stability_factor: f64,
    velocity_mps: f64,
    crosswind_mps: f64,
    spin_rate_rad_s: f64,
    air_density_kg_m3: f64,
    caliber_m: f64,
) -> f64 {
    spin_drift_advanced::calculate_advanced_yaw_of_repose(
        stability_factor,
        velocity_mps,
        crosswind_mps,
        spin_rate_rad_s,
        air_density_kg_m3,
        caliber_m,
    )
}

#[extendr]
fn rust_spin_drift_apply_ml_correction(
    base_drift: f64,
    stability: f64,
    mach: f64,
    time_s: f64,
    caliber_inches: f64,
    mass_grains: f64,
) -> f64 {
    spin_drift_advanced::apply_ml_correction(
        base_drift,
        stability,
        mach,
        time_s,
        caliber_inches,
        mass_grains,
    )
}

// --- Spin decay ---

#[extendr]
fn rust_calculate_spin_damping_moment(
    spin_rate_rad_s: f64,
    velocity_mps: f64,
    air_density_kg_m3: f64,
    caliber_m: f64,
    length_m: f64,
    bullet_type: &str,
) -> Result<f64> {
    let bullet_type = spin_decay_type(bullet_type)?;
    Ok({
        let params = SpinDecayParameters::from_bullet_type(bullet_type);
        spin_decay::calculate_spin_damping_moment(
            spin_rate_rad_s,
            velocity_mps,
            air_density_kg_m3,
            caliber_m,
            length_m,
            &params,
        )
    })
}

#[extendr]
fn rust_calculate_moment_of_inertia(
    mass_kg: f64,
    caliber_m: f64,
    length_m: f64,
    shape: &str,
) -> Result<f64> {
    let shape = inertia_shape(shape)?;
    Ok({
        spin_decay::calculate_moment_of_inertia(mass_kg, caliber_m, length_m, shape)
    })
}

#[extendr]
fn rust_calculate_spin_decay_rate(
    spin_rate_rad_s: f64,
    velocity_mps: f64,
    air_density_kg_m3: f64,
    mass_grains: f64,
    caliber_inches: f64,
    length_inches: f64,
    bullet_type: &str,
    bullet_shape: &str,
) -> Result<f64> {
    let bullet_type = spin_decay_type(bullet_type)?;
    let bullet_shape = inertia_shape(bullet_shape)?;
    Ok({
        let params = SpinDecayParameters::from_bullet_type(bullet_type);
        spin_decay::calculate_spin_decay_rate(
            spin_rate_rad_s,
            velocity_mps,
            air_density_kg_m3,
            mass_grains,
            caliber_inches,
            length_inches,
            &params,
            bullet_shape,
        )
    })
}

#[extendr]
fn rust_update_spin_rate(
    initial_spin_rad_s: f64,
    time_elapsed_s: f64,
    velocity_mps: f64,
    air_density_kg_m3: f64,
    mass_grains: f64,
    caliber_inches: f64,
    length_inches: f64,
    bullet_type: Nullable<String>,
) -> Result<f64> {
    let params = match opt_string(bullet_type) {
        Some(t) => Some(SpinDecayParameters::from_bullet_type(spin_decay_type(&t)?)),
        None => None,
    };
    Ok({
        spin_decay::update_spin_rate(
            initial_spin_rad_s,
            time_elapsed_s,
            velocity_mps,
            air_density_kg_m3,
            mass_grains,
            caliber_inches,
            length_inches,
            params.as_ref(),
        )
    })
}

#[extendr]
fn rust_calculate_spin_decay_correction_factor(
    time_elapsed_s: f64,
    velocity_mps: f64,
    air_density_kg_m3: f64,
    mass_grains: f64,
    caliber_inches: f64,
    length_inches: f64,
    bullet_type: Nullable<String>,
) -> Result<f64> {
    let params = match opt_string(bullet_type) {
        Some(t) => Some(SpinDecayParameters::from_bullet_type(spin_decay_type(&t)?)),
        None => None,
    };
    Ok({
        spin_decay::calculate_spin_decay_correction_factor(
            time_elapsed_s,
            velocity_mps,
            air_density_kg_m3,
            mass_grains,
            caliber_inches,
            length_inches,
            params.as_ref(),
        )
    })
}

// --- Pitch damping ---

#[extendr]
fn rust_calculate_pitch_damping_coefficient(mach: Doubles, bullet_type: &str) -> Result<Doubles> {
    let bullet_type = pitch_damping_type(bullet_type)?;
    Ok({
        let coeffs = PitchDampingCoefficients::from_bullet_type(bullet_type);
        Doubles::from_values(mach.iter().map(|m| {
            if m.is_na() {
                Rfloat::na()
            } else {
                Rfloat::from(pitch_damping::calculate_pitch_damping_coefficient(
                    m.0,
                    &coeffs,
                ))
            }
        }).collect::<Vec<Rfloat>>())
    })
}

#[extendr]
fn rust_calculate_pitch_damping_moment(
    pitch_rate_rad_s: f64,
    velocity_mps: f64,
    air_density_kg_m3: f64,
    caliber_m: f64,
    length_m: f64,
    mach: f64,
    bullet_type: &str,
) -> Result<f64> {
    let bullet_type = pitch_damping_type(bullet_type)?;
    Ok({
        let coeffs = PitchDampingCoefficients::from_bullet_type(bullet_type);
        pitch_damping::calculate_pitch_damping_moment(
            pitch_rate_rad_s,
            velocity_mps,
            air_density_kg_m3,
            caliber_m,
            length_m,
            mach,
            &coeffs,
        )
    })
}

#[extendr]
fn rust_calculate_transverse_moment_of_inertia(
    mass_kg: f64,
    caliber_m: f64,
    length_m: f64,
    shape: &str,
) -> Result<f64> {
    let shape = inertia_shape(shape)?;
    Ok({
        pitch_damping::calculate_transverse_moment_of_inertia(mass_kg, caliber_m, length_m, shape)
    })
}

#[extendr]
fn rust_calculate_angular_acceleration(moment: f64, moment_of_inertia: f64) -> f64 {
    pitch_damping::calculate_angular_acceleration(moment, moment_of_inertia)
}

#[extendr]
fn rust_calculate_damped_yaw_of_repose(
    stability_factor: f64,
    velocity_mps: f64,
    spin_rate_rad_s: f64,
    wind_velocity_mps: f64,
    pitch_rate_rad_s: f64,
    air_density_kg_m3: f64,
    caliber_inches: f64,
    length_inches: f64,
    mass_grains: f64,
    mach: f64,
    bullet_type: &str,
) -> Result<Robj> {
    let bullet_type = pitch_damping_type(bullet_type)?;
    Ok({
        let (yaw, conv) = pitch_damping::calculate_damped_yaw_of_repose(
            stability_factor,
            velocity_mps,
            spin_rate_rad_s,
            wind_velocity_mps,
            pitch_rate_rad_s,
            air_density_kg_m3,
            caliber_inches,
            length_inches,
            mass_grains,
            mach,
            bullet_type,
        );
        list!(yaw_rad = yaw, convergence_rate = conv).into()
    })
}

#[extendr]
fn rust_calculate_precession_with_damping(
    spin_rate_rad_s: f64,
    spin_inertia: f64,
    transverse_inertia: f64,
    stability_factor: f64,
) -> f64 {
    pitch_damping::calculate_precession_with_damping(
        spin_rate_rad_s,
        spin_inertia,
        transverse_inertia,
        stability_factor,
    )
}

// --- Precession & nutation ---

#[extendr]
fn rust_epicyclic_frequencies(
    spin_inertia: f64,
    transverse_inertia: f64,
    spin_rate_rad_s: f64,
    stability_factor: f64,
) -> Robj {
    let (nut, prec) = precession_nutation::epicyclic_frequencies(
        spin_inertia,
        transverse_inertia,
        spin_rate_rad_s,
        stability_factor,
    );
    list!(precession_rad_s = prec, nutation_rad_s = nut).into()
}

#[extendr]
fn rust_calculate_nutation_amplitude(
    initial_disturbance_rad: f64,
    time_s: f64,
    nutation_frequency: f64,
    damping_factor: f64,
    spin_rate_rad_s: f64,
) -> f64 {
    precession_nutation::calculate_nutation_amplitude(
        initial_disturbance_rad,
        time_s,
        nutation_frequency,
        damping_factor,
        spin_rate_rad_s,
    )
}

#[extendr]
fn rust_calculate_combined_angular_motion(
    params: Robj,
    angular_state: Robj,
    time_s: f64,
    dt: f64,
    initial_disturbance: f64,
) -> Result<Robj> {
    let p = parse_precession_params(&params)?;
    let s = robj_to_angular_state(&angular_state)?;
    let next = precession_nutation::calculate_combined_angular_motion(
        &p,
        &s,
        time_s,
        dt,
        initial_disturbance,
    );
    Ok(angular_state_to_robj(&next))
}

#[extendr]
fn rust_calculate_epicyclic_motion(
    spin_inertia: f64,
    transverse_inertia: f64,
    spin_rate_rad_s: f64,
    stability_factor: f64,
    time_s: f64,
    initial_yaw_rad: f64,
) -> Robj {
    let (pitch, yaw) = precession_nutation::calculate_epicyclic_motion(
        spin_inertia,
        transverse_inertia,
        spin_rate_rad_s,
        stability_factor,
        time_s,
        initial_yaw_rad,
    );
    list!(pitch_rad = pitch, yaw_rad = yaw).into()
}

#[extendr]
fn rust_calculate_limit_cycle_yaw(
    velocity_mps: f64,
    spin_rate_rad_s: f64,
    stability_factor: f64,
    spin_inertia: Nullable<f64>,
    transverse_inertia: Nullable<f64>,
) -> f64 {
    match (opt_f64(spin_inertia), opt_f64(transverse_inertia)) {
        (Some(ix), Some(iy)) => precession_nutation::calculate_limit_cycle_yaw_with_inertias(
            velocity_mps,
            spin_rate_rad_s,
            stability_factor,
            ix,
            iy,
        ),
        _ => precession_nutation::calculate_limit_cycle_yaw(
            velocity_mps,
            spin_rate_rad_s,
            stability_factor,
            0.0,
        ),
    }
}

// --- Aerodynamic jump ---

#[extendr]
fn rust_litz_crosswind_jump_moa(
    sg: f64,
    length_calibers: f64,
    crosswind_from_right_mph: f64,
    is_right_twist: bool,
) -> f64 {
    aerodynamic_jump::litz_crosswind_jump_moa(
        sg,
        length_calibers,
        crosswind_from_right_mph,
        is_right_twist,
    )
}

#[extendr]
fn rust_calculate_aerodynamic_jump(
    muzzle_velocity_mps: f64,
    crosswind_mps: f64,
    caliber_m: f64,
    mass_kg: f64,
    bullet_length_m: f64,
    plastic_tip_length_m: f64,
    twist_rate_calibers: f64,
    is_right_twist: bool,
    air_density_kg_m3: f64,
) -> Robj {
    // The solvers' jump (engine 0.54.0): Litz's estimator on the bullet's Miller Sg. A length
    // of 0 is the engine's estimate from mass and caliber; the R wrapper refuses a tip first.
    let c = aerodynamic_jump::calculate_aerodynamic_jump_for_bullet(
        muzzle_velocity_mps,
        crosswind_mps,
        caliber_m,
        mass_kg,
        bullet_length_m,
        plastic_tip_length_m,
        twist_rate_calibers,
        is_right_twist,
        air_density_kg_m3,
    );
    aero_jump_to_robj(&c)
}

#[extendr]
fn rust_calculate_sight_correction_for_jump(
    jump_components: Robj,
    zero_range_m: f64,
    sight_height_m: f64,
) -> Result<Robj> {
    let jc = robj_to_aero_jump(&jump_components)?;
    let (elev, wind) =
        aerodynamic_jump::calculate_sight_correction_for_jump(&jc, zero_range_m, sight_height_m);
    // The engine returns the correction in MOA (`-vertical_jump_moa`, `-horizontal_jump_moa`);
    // the fields are named and documented in radians.
    let moa_to_rad = std::f64::consts::PI / (180.0 * 60.0);
    Ok(list!(elevation_rad = elev * moa_to_rad, windage_rad = wind * moa_to_rad).into())
}

#[extendr]
fn rust_calculate_crosswind_jump_sensitivity(
    muzzle_velocity_mps: f64,
    caliber_m: f64,
    mass_kg: f64,
    bullet_length_m: f64,
    plastic_tip_length_m: f64,
    twist_rate_calibers: f64,
    is_right_twist: bool,
    air_density_kg_m3: f64,
) -> f64 {
    // The engine's sensitivity is MOA per MPH of crosswind (it evaluates a 1 mph crosswind);
    // R documents MOA per m/s. 1 m/s = 1 / 0.44704 mph, and the jump is linear in crosswind.
    (1.0 / 0.44704)
        * aerodynamic_jump::calculate_crosswind_jump_sensitivity_for_bullet(
            muzzle_velocity_mps,
            caliber_m,
            mass_kg,
            bullet_length_m,
            plastic_tip_length_m,
            twist_rate_calibers,
            is_right_twist,
            air_density_kg_m3,
        )
}

// --- Angle calculations ---

#[extendr]
fn rust_brent_root_find(
    f: Function,
    a: f64,
    b: f64,
    x_tolerance: f64,
    max_iterations: f64,
) -> Result<Robj> {
    let max_iter = f64_to_usize(max_iterations, "max_iterations")?;
    // An error raised by `f` (or a non-numeric result) used to become NaN, which the bracket
    // test does not catch, so the search reported success. Keep the first failure, stop
    // evaluating `f`, and raise it.
    let failure: std::cell::RefCell<Option<String>> = std::cell::RefCell::new(None);
    let res = angle_calculations::brent_root_find(
        |x| {
            if failure.borrow().is_some() {
                return f64::NAN;
            }
            match f.call(pairlist!(x)) {
                Ok(v) => match v.as_real().or_else(|| v.as_integer().map(|i| i as f64)) {
                    Some(y) => y,
                    None => {
                        *failure.borrow_mut() =
                            Some(format!("f({x}) did not return a single number"));
                        f64::NAN
                    }
                },
                Err(e) => {
                    *failure.borrow_mut() = Some(format!("f({x}) raised an error: {e}"));
                    f64::NAN
                }
            }
        },
        a,
        b,
        x_tolerance,
        max_iter,
    );
    if let Some(msg) = failure.into_inner() {
        return Err(err_msg(msg));
    }
    let res = res.map_err(err_msg)?;
    Ok(list!(
        angle_rad = res.angle_rad,
        iterations_used = res.iterations_used as i32,
        final_error = res.final_error,
        success = res.success && res.final_error.is_finite()
    )
    .into())
}

#[extendr]
fn rust_adjusted_muzzle_velocity(inputs: Robj) -> Result<f64> {
    let inp = robj_to_ballistic_inputs(&inputs)?;
    Ok(angle_calculations::adjusted_muzzle_velocity(&inp))
}

#[extendr]
fn rust_quick_drop_estimate(
    muzzle_velocity_fps: f64,
    distance_yards: f64,
    bullet_mass_grains: f64,
    bc: f64,
) -> f64 {
    angle_calculations::quick_drop_estimate(
        muzzle_velocity_fps,
        distance_yards,
        bullet_mass_grains,
        bc,
    )
}

// --- Stability & Advanced stability ---

#[extendr]
fn rust_compute_stability_coefficient(
    inputs: Robj,
    altitude_m: f64,
    temperature_c: Nullable<f64>,
    pressure_hpa: Nullable<f64>,
    density_ratio: f64,
) -> Result<f64> {
    let inp = robj_to_ballistic_inputs(&inputs)?;
    let (t, p) = stability_air(&inputs, temperature_c, pressure_hpa)?;
    Ok(stability::compute_stability_coefficient(
        &inp,
        (altitude_m, t, p, density_ratio),
    ))
}

/// Why a plastic tip of `tip` on a bullet `bullet_length` long (one length unit) cannot be
/// flown, in the engine's words (`stability::plastic_tip_length_refusal`), or NULL when it can.
#[extendr]
fn rust_plastic_tip_length_refusal(tip: f64, bullet_length: f64) -> Robj {
    match stability::plastic_tip_length_refusal(tip, bullet_length) {
        Some(reason) => r!(reason),
        None => nil_value(),
    }
}

/// Why a typed bullet length cannot be flown (`stability::bullet_length_refusal`): not finite,
/// negative or 0. NULL when it can.
#[extendr]
fn rust_bullet_length_refusal(bullet_length: f64) -> Robj {
    match stability::bullet_length_refusal(bullet_length) {
        Some(reason) => r!(reason),
        None => nil_value(),
    }
}

#[extendr]
fn rust_estimate_bullet_length_m(diameter_m: f64, mass_kg: f64) -> f64 {
    stability::estimate_bullet_length_m(diameter_m, mass_kg)
}

#[extendr]
fn rust_default_twist_inches(diameter_m: f64, mass_kg: f64, muzzle_velocity_mps: f64) -> f64 {
    stability::default_twist_inches(diameter_m, mass_kg, muzzle_velocity_mps)
}

#[extendr]
fn rust_compute_spin_drift(
    time_s: f64,
    stability_sg: f64,
    twist_rate_in: f64,
    is_twist_right: bool,
    decay_factor: Nullable<f64>,
) -> f64 {
    match opt_f64(decay_factor) {
        Some(df) => stability::compute_spin_drift_with_decay(
            time_s,
            stability_sg,
            twist_rate_in,
            is_twist_right,
            Some(df),
        ),
        None => stability::compute_spin_drift(time_s, stability_sg, twist_rate_in, is_twist_right),
    }
}

#[extendr]
fn rust_calculate_advanced_stability(
    mass_grains: f64,
    velocity_fps: f64,
    twist_rate_inches: f64,
    caliber_inches: f64,
    length_inches: f64,
    air_density_kg_m3: f64,
    temperature_k: f64,
    bullet_type: &str,
    has_boat_tail: bool,
    has_plastic_tip: bool,
) -> Result<f64> {
    let bullet_type = advanced_stability_type(bullet_type)?;
    Ok({
        stability_advanced::calculate_advanced_stability(
            mass_grains,
            velocity_fps,
            twist_rate_inches,
            caliber_inches,
            length_inches,
            air_density_kg_m3,
            temperature_k,
            bullet_type,
            has_boat_tail,
            has_plastic_tip,
        )
    })
}

#[extendr]
fn rust_apply_courtney_miller_plastic_tip_correction(
    uncorrected_sg: f64,
    caliber_inches: f64,
    total_length_inches: f64,
    tip_length_inches: f64,
) -> f64 {
    stability_advanced::apply_courtney_miller_plastic_tip_correction(
        uncorrected_sg,
        caliber_inches,
        total_length_inches,
        tip_length_inches,
    )
}

#[extendr]
fn rust_predict_stability_at_distance(
    initial_stability: f64,
    initial_velocity_fps: f64,
    current_velocity_fps: f64,
    spin_decay_factor: f64,
) -> f64 {
    stability_advanced::predict_stability_at_distance(
        initial_stability,
        initial_velocity_fps,
        current_velocity_fps,
        spin_decay_factor,
    )
}

#[extendr]
fn rust_check_trajectory_stability(
    muzzle_stability: f64,
    muzzle_velocity_fps: f64,
    terminal_velocity_fps: f64,
    spin_decay_factor: f64,
) -> Robj {
    let (is_stable, terminal_sg, assessment) = stability_advanced::check_trajectory_stability(
        muzzle_stability,
        muzzle_velocity_fps,
        terminal_velocity_fps,
        spin_decay_factor,
    );
    list!(
        is_stable = is_stable,
        terminal_stability = terminal_sg,
        assessment = assessment
    )
    .into()
}

extendr_module! {
    mod mod_physics;
    fn rust_litz_drift_inches;
    fn rust_litz_drift_meters;
    fn rust_effective_sg_from_inputs;
    fn rust_calculate_spin_rate;
    fn rust_calculate_dynamic_stability_spin;
    fn rust_calculate_yaw_of_repose;
    fn rust_calculate_magnus_drift_component;
    fn rust_calculate_gyroscopic_drift;
    fn rust_calculate_enhanced_spin_drift;
    fn rust_compute_enhanced_spin_drift_simple;
    fn rust_calculate_advanced_spin_drift;
    fn rust_calculate_advanced_yaw_of_repose;
    fn rust_spin_drift_apply_ml_correction;
    fn rust_calculate_spin_damping_moment;
    fn rust_calculate_moment_of_inertia;
    fn rust_calculate_spin_decay_rate;
    fn rust_update_spin_rate;
    fn rust_calculate_spin_decay_correction_factor;
    fn rust_calculate_pitch_damping_coefficient;
    fn rust_calculate_pitch_damping_moment;
    fn rust_calculate_transverse_moment_of_inertia;
    fn rust_calculate_angular_acceleration;
    fn rust_calculate_damped_yaw_of_repose;
    fn rust_calculate_precession_with_damping;
    fn rust_epicyclic_frequencies;
    fn rust_calculate_nutation_amplitude;
    fn rust_calculate_combined_angular_motion;
    fn rust_calculate_epicyclic_motion;
    fn rust_calculate_limit_cycle_yaw;
    fn rust_litz_crosswind_jump_moa;
    fn rust_calculate_aerodynamic_jump;
    fn rust_calculate_sight_correction_for_jump;
    fn rust_calculate_crosswind_jump_sensitivity;
    fn rust_brent_root_find;
    fn rust_adjusted_muzzle_velocity;
    fn rust_quick_drop_estimate;
    fn rust_compute_stability_coefficient;
    fn rust_plastic_tip_length_refusal;
    fn rust_bullet_length_refusal;
    fn rust_estimate_bullet_length_m;
    fn rust_default_twist_inches;
    fn rust_compute_spin_drift;
    fn rust_calculate_advanced_stability;
    fn rust_apply_courtney_miller_plastic_tip_correction;
    fn rust_predict_stability_at_distance;
    fn rust_check_trajectory_stability;
}
