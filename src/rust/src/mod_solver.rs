use crate::convert::*;
use crate::mappers::*;
use ballistics_engine::atmosphere::{
    AtmoSock, KernelAtmosphere, PressureReferenceMode, RelativeHumidity, StationAir,
    StationAtmospherePresence,
};
use ballistics_engine::cli_api::{
    self, BallisticInputs, TrajectoryResult, TrajectorySolver,
};
use ballistics_engine::constants;
use ballistics_engine::derivatives;
use ballistics_engine::fast_trajectory::{self, FastIntegrationParams};
use ballistics_engine::solve_json::{self, SolveRequestV1};
use ballistics_engine::solve_v1;
use ballistics_engine::trajectory_integration::{self, TrajectoryParams};
use ballistics_engine::trajectory_sampling::{self, TrajectoryData, TrajectoryOutputs};
use ballistics_engine::wind::{self, WindSegment, WindSock};
use ballistics_engine::DragModel;
use extendr_api::prelude::*;
use extendr_api::Result;
use nalgebra::Vector3;

/// Opaque handle around `ballistics_engine::TrajectorySolver`.
#[extendr]
pub struct BallisticsSolver {
    inner: TrajectorySolver,
    last_result: Option<TrajectoryResult>,
}

#[extendr]
impl BallisticsSolver {
    /// Construct a `TrajectorySolver` from R named lists (`inputs`, `wind`, `atmosphere`).
    pub fn new(inputs: Robj, wind: Robj, atmosphere: Robj) -> Result<Self> {
        let mut inp = robj_to_ballistic_inputs(&inputs)?;
        let w = resolve_wind(&wind, &inputs)?;
        let (a, presence, air_given) = resolve_atmosphere(&atmosphere, &inputs)?;
        sync_powder_air_temperature(&mut inp, air_given, &a, presence);
        let solver = TrajectorySolver::new_with_station_presence(inp, w, a, presence);
        Ok(Self {
            inner: solver,
            last_result: None,
        })
    }

    pub fn set_max_range(&mut self, range_m: f64) {
        self.inner.set_max_range(range_m);
    }

    pub fn set_time_step(&mut self, step_s: f64) {
        self.inner.set_time_step(step_s);
    }

    pub fn set_wind_segments(&mut self, segments: Robj) -> Result<()> {
        let segs = parse_wind_segments(&segments)?;
        self.inner.set_wind_segments(segs);
        Ok(())
    }

    pub fn set_atmo_segments(&mut self, segments: Robj) -> Result<()> {
        let segs = parse_atmo_segments(&segments)?;
        self.inner.set_atmo_segments(segs);
        Ok(())
    }

    pub fn solve(&mut self) -> Result<Robj> {
        let res = self.inner.solve().map_err(|e| err_msg(e.to_string()))?;
        let robj = trajectory_result_to_robj(&res)?;
        self.last_result = Some(res);
        Ok(robj)
    }

    pub fn equivalent_horizontal_range(
        &self,
        target_range_m: f64,
        zero_distance_m: f64,
    ) -> Robj {
        opt_f64_to_robj(
            self.inner
                .equivalent_horizontal_range(target_range_m, zero_distance_m),
        )
    }

    /// The engine's `effective_drag_coefficient(velocity, speed_of_sound)`, from R's
    /// `(mach, velocity_mps)`: the speed of sound is `velocity_mps / mach`.
    pub fn effective_drag_coefficient(&self, mach: f64, velocity_mps: f64) -> Robj {
        if !(mach.is_finite() && mach > 0.0 && velocity_mps.is_finite()) {
            return nil_value();
        }
        opt_f64_to_robj(
            self.inner
                .effective_drag_coefficient(velocity_mps, velocity_mps / mach),
        )
    }

    pub fn position_at_range(&self, target_range_m: f64) -> Result<Robj> {
        let res = self
            .last_result
            .as_ref()
            .ok_or_else(|| err_msg("Call $solve() before querying position_at_range()"))?;
        match res.position_at_range(target_range_m) {
            Some(v) => Ok(r!([v.x, v.y, v.z])),
            None => Ok(nil_value()),
        }
    }

    pub fn observation_at_range(&self, distance_m: f64) -> Result<Robj> {
        let res = self
            .last_result
            .as_ref()
            .ok_or_else(|| err_msg("Call $solve() before querying observation_at_range()"))?;
        let obs = res
            .observation_at_range_checked(distance_m)
            .map_err(|e| err_msg(e.to_string()))?;
        Ok(trajectory_observation_to_robj(&obs))
    }

    pub fn sample_observations(&self, interval_m: f64, max_samples: f64) -> Result<Robj> {
        let res = self
            .last_result
            .as_ref()
            .ok_or_else(|| err_msg("Call $solve() before querying sample_observations()"))?;
        let max_s = f64_to_usize(max_samples, "max_samples")?;
        let obs = res
            .sample_observations(interval_m, max_s)
            .map_err(|e| err_msg(e.to_string()))?;
        trajectory_observations_to_df(&obs)
    }
}

/// One-shot trajectory solve via `TrajectorySolver`.
#[extendr]
fn rust_solve_trajectory(
    inputs: Robj,
    wind: Robj,
    atmosphere: Robj,
    max_range_m: Nullable<f64>,
    time_step_s: Nullable<f64>,
    wind_segments: Robj,
    atmo_segments: Robj,
) -> Result<Robj> {
    let mut inp = robj_to_ballistic_inputs(&inputs)?;
    let w = resolve_wind(&wind, &inputs)?;
    let (a, presence, air_given) = resolve_atmosphere(&atmosphere, &inputs)?;
    sync_powder_air_temperature(&mut inp, air_given, &a, presence);
    let mut solver = TrajectorySolver::new_with_station_presence(inp, w, a, presence);
    if let Some(r) = opt_f64(max_range_m) {
        solver.set_max_range(r);
    }
    if let Some(dt) = opt_f64(time_step_s) {
        solver.set_time_step(dt);
    }
    if !wind_segments.is_null() {
        solver.set_wind_segments(parse_wind_segments(&wind_segments)?);
    }
    if !atmo_segments.is_null() {
        solver.set_atmo_segments(parse_atmo_segments(&atmo_segments)?);
    }
    let res = solver.solve().map_err(|e| err_msg(e.to_string()))?;
    trajectory_result_to_robj(&res)
}

/// Decode and validate a `solve-json` v1 request from a JSON string or R list.
#[extendr]
fn rust_decode_solve_request_v1(request: Robj) -> Result<Robj> {
    let json_str = if request.is_string() && request.len() == 1 {
        request.as_str().unwrap().to_string()
    } else {
        let v = robj_to_json(&request)?;
        serde_json::to_string(&v).map_err(|e| err_msg(e.to_string()))?
    };
    match solve_json::decode_solve_request_v1(&json_str) {
        Ok(req) => to_robj_json(&req),
        Err(env) => to_robj_json(&env),
    }
}

/// Run the versioned, explicit-SI `solve_v1` contract.
/// Returns the `SolveSuccessV1` structure on success, or errors with the envelope message
/// unless `return_envelope = TRUE` (which returns the error envelope list instead of throwing).
#[extendr]
fn rust_solve_v1(request: Robj, return_envelope: bool) -> Result<Robj> {
    let req: SolveRequestV1 = if request.is_string() && request.len() == 1 {
        let s = request.as_str().unwrap();
        match solve_json::decode_solve_request_v1(s) {
            Ok(r) => r,
            Err(env) => {
                if return_envelope {
                    return to_robj_json(&env);
                }
                return Err(err_msg(format!(
                    "{:?}: {}",
                    env.error.code, env.error.message
                )));
            }
        }
    } else {
        let v = robj_to_json(&request)?;
        let s = serde_json::to_string(&v).map_err(|e| err_msg(e.to_string()))?;
        match solve_json::decode_solve_request_v1(&s) {
            Ok(r) => r,
            Err(env) => {
                if return_envelope {
                    return to_robj_json(&env);
                }
                return Err(err_msg(format!(
                    "{:?}: {}",
                    env.error.code, env.error.message
                )));
            }
        }
    };
    match solve_v1::solve_v1(req) {
        Ok(ok) => to_robj_json(&ok),
        Err(env) => {
            if return_envelope {
                to_robj_json(&env)
            } else {
                Err(err_msg(format!(
                    "{:?}: {}",
                    env.error.code, env.error.message
                )))
            }
        }
    }
}

/// The height the engine's sight-line zero solvers aim at, from the caller's `target_height`
/// OFFSET: the line of sight, `muzzle_height + sight_height`, plus the offset (positive above
/// the line of sight, NULL = 0). This is the CLI `zero` command's `--target-height`, which it
/// passes as `sight_height + target_height`; the engine measures drop as
/// `line_of_sight_height_m - y`. An offset of 0 is the line of sight, never the bore line.
fn zero_target_height_m(inp: &BallisticInputs, target_height_offset_m: Nullable<f64>) -> f64 {
    inp.muzzle_height + inp.sight_height + opt_f64(target_height_offset_m).unwrap_or(0.0)
}

/// Calculate zero launch angle (radians) with full atmospheric/wind conditions & presence.
/// `target_height_m` is an offset from the line of sight; NULL or 0 zeroes on it.
#[extendr]
fn rust_calculate_zero_angle(
    inputs: Robj,
    target_distance_m: f64,
    target_height_m: Nullable<f64>,
    wind: Robj,
    atmosphere: Robj,
    resolved: bool,
) -> Result<f64> {
    let mut inp = robj_to_ballistic_inputs(&inputs)?;
    let target_height_m = zero_target_height_m(&inp, target_height_m);
    let w = resolve_wind(&wind, &inputs)?;
    let (a, presence, air_given) = resolve_atmosphere(&atmosphere, &inputs)?;
    sync_powder_air_temperature(&mut inp, air_given, &a, presence);
    let res = if resolved {
        cli_api::calculate_zero_angle_with_resolved_conditions(
            inp,
            target_distance_m,
            target_height_m,
            w,
            a,
        )
    } else {
        cli_api::calculate_zero_angle_with_station_presence(
            inp,
            target_distance_m,
            target_height_m,
            w,
            a,
            presence,
        )
    };
    res.map_err(|e| err_msg(e.to_string()))
}

/// Calculate near & far zero crossing distances (meters) from an explicit launch angle (radians).
/// `target_height_m` is an offset from the line of sight; NULL or 0 finds its crossings.
#[extendr]
fn rust_calculate_zero_range_from_angle(
    inputs: Robj,
    zero_angle_rad: f64,
    target_height_m: Nullable<f64>,
    wind: Robj,
    atmosphere: Robj,
    resolved: bool,
) -> Result<Robj> {
    let mut inp = robj_to_ballistic_inputs(&inputs)?;
    let target_height_m = zero_target_height_m(&inp, target_height_m);
    let w = resolve_wind(&wind, &inputs)?;
    let (a, presence, air_given) = resolve_atmosphere(&atmosphere, &inputs)?;
    sync_powder_air_temperature(&mut inp, air_given, &a, presence);
    let res = if resolved {
        cli_api::calculate_zero_range_from_angle_with_resolved_conditions(
            inp,
            zero_angle_rad,
            target_height_m,
            w,
            a,
        )
    } else {
        cli_api::calculate_zero_range_from_angle_with_station_presence(
            inp,
            zero_angle_rad,
            target_height_m,
            w,
            a,
            presence,
        )
    };
    let z = res.map_err(|e| err_msg(e.to_string()))?;
    Ok(zero_crossings_to_robj(&z))
}

/// Estimate BC from observed `(distance_m, drop_m)` or `(distance_m, velocity_mps)` points.
#[extendr]
fn rust_estimate_bc_fit(
    velocity_mps: f64,
    mass_kg: f64,
    diameter_m: f64,
    points: Robj,
    drag_model: &str,
    mode: &str,
    atmosphere: Robj,
    zero_range_m: Nullable<f64>,
    sight_height_m: f64,
) -> Result<Robj> {
    let pts = robj_to_f64_pairs(&points, "points")?;
    let dm = parse_drag_model(drag_model)?;
    let fit_mode = parse_bc_fit_mode(mode)?;
    let (atmo, presence) = robj_to_atmosphere_with_presence(&atmosphere)?;
    let est = cli_api::estimate_bc_fit_with_station_presence(
        velocity_mps,
        mass_kg,
        diameter_m,
        &pts,
        dm,
        fit_mode,
        atmo,
        opt_f64(zero_range_m),
        sight_height_m,
        presence,
    )
    .map_err(|e| err_msg(e.to_string()))?;
    Ok(bc_estimate_to_robj(&est))
}

/// Interpolate a measured `(temperature_c, velocity_mps)` powder curve.
#[extendr]
fn rust_interpolate_powder_temp_curve(curve: Robj, temps_c: Doubles) -> Result<Doubles> {
    let pts = robj_to_f64_pairs(&curve, "curve")?;
    let out: Vec<Rfloat> = temps_c
        .iter()
        .map(|t| {
            if t.is_na() {
                Rfloat::na()
            } else {
                Rfloat::from(cli_api::interpolate_powder_temp_curve(&pts, t.0))
            }
        })
        .collect();
    Ok(Doubles::from_values(out))
}

/// Parse a powder temperature sweep spec string (e.g. "0:100:10" or "20,50,80").
#[extendr]
fn rust_parse_powder_sweep(spec: &str) -> Result<Vec<f64>> {
    cli_api::parse_powder_sweep(spec).map_err(err_msg)
}

/// Resolve powder-temperature-adjusted muzzle velocity (m/s).
#[extendr]
fn rust_resolve_powder_adjusted_velocity(
    base_velocity_mps: f64,
    ambient_temp_c: f64,
    use_powder_sensitivity: bool,
    powder_temp_sensitivity: f64,
    powder_ref_temp_c: f64,
    powder_temp_curve: Robj,
    powder_curve_temp_c: Nullable<f64>,
) -> Result<f64> {
    let curve_vec = if powder_temp_curve.is_null() {
        None
    } else {
        Some(robj_to_f64_pairs(&powder_temp_curve, "powder_temp_curve")?)
    };
    Ok(cli_api::resolve_powder_adjusted_velocity(
        base_velocity_mps,
        ambient_temp_c,
        use_powder_sensitivity,
        powder_temp_sensitivity,
        powder_ref_temp_c,
        curve_vec.as_deref(),
        opt_f64(powder_curve_temp_c),
    ))
}

/// Helper: build a `KernelAtmosphere` from an R list or defaults.
pub fn robj_to_kernel_atmosphere(robj: &Robj) -> Result<KernelAtmosphere> {
    if robj.is_null() {
        let sa = StationAir::new(0.0, 15.0, 1013.25, RelativeHumidity::DEFAULT)
            .map_err(|e| err_msg(e.to_string()))?;
        return Ok(KernelAtmosphere::Station(sa));
    }
    let m = robj_to_named_map(robj)?;
    if let (Some(rho), Some(sos)) = (
        get_f64(&m, "density_kg_m3")?,
        get_f64(&m, "speed_of_sound_mps")?,
    ) {
        return KernelAtmosphere::uniform(rho, sos).map_err(|e| err_msg(e.to_string()));
    }
    let alt = get_f64(&m, "altitude_m")?
        .or(get_f64(&m, "altitude")?)
        .unwrap_or(0.0);
    let typed_temp = get_f64(&m, "temperature_c")?.or(get_f64(&m, "temperature")?);
    let typed_press = get_f64(&m, "pressure_hpa")?.or(get_f64(&m, "pressure")?);
    // The same presence rule as every solve (`atmospheric_conditions()`): a typed reading
    // flies as typed, an omitted one is the ICAO standard value at the altitude.
    let presence = StationAtmospherePresence::new(
        get_bool(&m, "temperature_supplied")?.unwrap_or(typed_temp.is_some()),
        get_bool(&m, "pressure_supplied")?.unwrap_or(typed_press.is_some()),
    );
    let (temp, press) = ballistics_engine::atmosphere::resolve_station_conditions_with_presence(
        typed_temp.unwrap_or(15.0),
        typed_press.unwrap_or(1013.25),
        alt,
        PressureReferenceMode::Absolute,
        presence,
    );
    let hum_pct = get_f64(&m, "humidity_percent")?
        .or(get_f64(&m, "humidity")?)
        .unwrap_or(50.0);
    let rh = RelativeHumidity::try_percent(hum_pct).map_err(|e| err_msg(e.to_string()))?;
    let sa = if let Some(ratio) = get_f64(&m, "density_ratio")? {
        StationAir::with_density_ratio(alt, temp, press, ratio, rh)
    } else {
        StationAir::new(alt, temp, press, rh)
    }
    .map_err(|e| err_msg(e.to_string()))?;
    Ok(KernelAtmosphere::Station(sa))
}

/// The kernels' air by the rule every solve follows: the `atmosphere` argument when it is
/// given; otherwise the air the inputs list names (`altitude`, `temperature`, `pressure`,
/// `humidity_percent`), resolved and built as `TrajectorySolver` builds it (they used to be
/// dropped for sea-level standard air); otherwise sea-level standard air.
pub fn resolve_kernel_atmosphere(atmosphere: &Robj, inputs: &Robj) -> Result<KernelAtmosphere> {
    if atmosphere.is_null() {
        if let Some((a, presence)) = inputs_air(inputs)? {
            let sa = a.station_air(presence).map_err(|e| err_msg(e.to_string()))?;
            return Ok(KernelAtmosphere::Station(sa));
        }
    }
    robj_to_kernel_atmosphere(atmosphere)
}

/// Fast fixed-step trajectory integration (`fast_trajectory::fast_integrate_with_segments`).
#[extendr]
fn rust_fast_integrate(
    inputs: Robj,
    initial_state: Robj,
    t_start: f64,
    t_end: f64,
    horiz_m: f64,
    vert_m: f64,
    atmosphere: Robj,
    wind_segments: Robj,
    atmo_segments: Robj,
    query_times: Robj,
) -> Result<Robj> {
    let inp = robj_to_ballistic_inputs(&inputs)?;
    // The fast kernel has no error path: shear it cannot fly (ekman_spiral without a usable
    // latitude, custom_layers without valid layers, layers with another model, layers beside an
    // entered wind) comes back as the launch point alone. Refuse it here, in the engine's words.
    ballistics_engine::wind_shear::validate_wind_shear_inputs(&inp)
        .map_err(|e| err_msg(e.to_string()))?;
    // Without wind segments, the inputs list's own wind_speed / wind_angle blow over the whole
    // flight, as in every solve (they used to be dropped).
    let segments = if wind_segments.is_null() {
        match inputs_wind(&inputs)? {
            Some(w) if w.speed != 0.0 => Some(vec![WindSegment {
                speed_kmh: w.speed * 3.6,
                angle_deg: w.direction.to_degrees(),
                until_m: f64::MAX,
                vertical_mps: 0.0,
            }]),
            _ => None,
        }
    } else {
        Some(parse_wind_segments(&wind_segments)?)
    };
    // Valid layers are flown only by custom_layers, whose layers are the wind: a segment that
    // blows beside them is refused, as the kernel itself refuses it.
    if !inp.wind_layers.is_empty()
        && segments
            .as_ref()
            .is_some_and(|segs| segs.iter().any(|s| s.speed_kmh != 0.0))
    {
        return Err(err_msg(
            ballistics_engine::wind_shear::WindShearError::LayersWithEnteredWind.to_string(),
        ));
    }
    let state = get_vec6(&initial_state, "initial_state")?;
    let ka = resolve_kernel_atmosphere(&atmosphere, &inputs)?;
    let atmo_sock = if atmo_segments.is_null() {
        None
    } else {
        let sock = AtmoSock::new(parse_atmo_segments(&atmo_segments)?);
        sock.validate().map_err(|e| err_msg(e.to_string()))?;
        Some(sock)
    };
    let params = FastIntegrationParams {
        horiz: horiz_m,
        vert: vert_m,
        initial_state: state,
        t_span: (t_start, t_end),
        atmosphere: ka,
        atmo_sock,
    };
    let sol = match segments {
        None => {
            let ws = WindSock::new(vec![]);
            fast_trajectory::fast_integrate(&inp, &ws, params)
        }
        Some(segs) => fast_trajectory::fast_integrate_with_segments(&inp, segs, params),
    };
    let n = sol.t.len();
    let y_df = make_data_frame(
        vec![
            ("t", r!(sol.t.clone())),
            ("x", r!(sol.y.first().cloned().unwrap_or_default())),
            ("y", r!(sol.y.get(1).cloned().unwrap_or_default())),
            ("z", r!(sol.y.get(2).cloned().unwrap_or_default())),
            ("vx", r!(sol.y.get(3).cloned().unwrap_or_default())),
            ("vy", r!(sol.y.get(4).cloned().unwrap_or_default())),
            ("vz", r!(sol.y.get(5).cloned().unwrap_or_default())),
        ],
        n,
    )?;
    let interpolated = if query_times.is_null() {
        nil_value()
    } else {
        let qt = get_vec_f64(&query_times, "query_times")?;
        let interp = sol.sol(&qt);
        make_data_frame(
            vec![
                ("t", r!(qt.clone())),
                ("x", r!(interp.first().cloned().unwrap_or_default())),
                ("y", r!(interp.get(1).cloned().unwrap_or_default())),
                ("z", r!(interp.get(2).cloned().unwrap_or_default())),
                ("vx", r!(interp.get(3).cloned().unwrap_or_default())),
                ("vy", r!(interp.get(4).cloned().unwrap_or_default())),
                ("vz", r!(interp.get(5).cloned().unwrap_or_default())),
            ],
            qt.len(),
        )?
    };
    Ok(list!(
        success = sol.success,
        trajectory = y_df,
        t_events = list!(
            // The engine's event order is [target_hit, max_ord, ground_hit].
            target = sol.t_events[0].clone(),
            apex = sol.t_events[1].clone(),
            ground = sol.t_events[2].clone()
        ),
        interpolated = interpolated
    )
    .into())
}

/// Launch-angle perturbation (rad) due to aerodynamic jump.
#[extendr]
fn rust_aerodynamic_jump_launch_offset_rad(inputs: Robj, atmosphere: Robj) -> Result<f64> {
    let inp = robj_to_ballistic_inputs(&inputs)?;
    let ka = resolve_kernel_atmosphere(&atmosphere, &inputs)?;
    Ok(fast_trajectory::aerodynamic_jump_launch_offset_rad(&inp, &ka))
}

/// Low-level ODE integration (`trajectory_integration::try_integrate_trajectory`).
/// Methods: `"RK4"` and `"RK45"`. The kernel runs RK4 for `"RK4"` and RK45 for any other name,
/// so another name (0.52.0 passed `"Euler"`) is refused here rather than flown as RK45.
#[extendr]
fn rust_integrate_trajectory(
    initial_state: Robj,
    t_start: f64,
    t_end: f64,
    params: Robj,
    method: &str,
    tolerance: f64,
    max_step: f64,
) -> Result<Robj> {
    if method != "RK4" && method != "RK45" {
        return Err(err_msg(format!(
            "method must be \"RK45\" or \"RK4\", not \"{method}\": the engine's integration \
             kernel has no other method"
        )));
    }
    let state = get_vec6(&initial_state, "initial_state")?;
    let m = robj_to_named_map(&params)?;
    let drag_model = match get_string(&m, "drag_model")? {
        Some(s) => parse_drag_model(&s)?,
        None => DragModel::G1,
    };
    let wind_segments = match m.get("wind_segments") {
        Some(v) => parse_wind_segments(v)?,
        None => vec![],
    };
    let atmosphere = match m.get("atmosphere") {
        Some(v) => robj_to_kernel_atmosphere(v)?,
        None => robj_to_kernel_atmosphere(&nil_value())?,
    };
    let omega_vector = match m.get("omega_vector") {
        Some(v) if !v.is_null() => Some(get_vec3(v, "omega_vector")?),
        _ => None,
    };
    let custom_drag_table = match m.get("custom_drag_table") {
        Some(v) if !v.is_null() => Some(parse_drag_table(v)?),
        _ => None,
    };
    let bc_segments = match m.get("bc_segments") {
        Some(v) if !v.is_null() => Some(robj_to_f64_pairs(v, "bc_segments")?),
        _ => None,
    };
    let bc_segments_data = match m.get("bc_segments_data") {
        Some(v) if !v.is_null() => Some(parse_bc_segments_data(v)?),
        _ => None,
    };
    let atmo_sock = match m.get("atmo_segments") {
        Some(v) if !v.is_null() => Some(AtmoSock::new(parse_atmo_segments(v)?)),
        _ => None,
    };
    let enable_wind_shear = get_bool(&m, "enable_wind_shear")?.unwrap_or(false);
    // Shear switched on without a model is the power law, as `ballistic_inputs()` and the
    // CLI's `--enable-wind-shear`; "none" would leave the switch doing nothing.
    let wind_shear_model = match get_string(&m, "wind_shear_model")? {
        Some(s) => canonical_wind_shear_model(&s)?,
        None if enable_wind_shear => "power_law".into(),
        None => "none".into(),
    };
    // The custom_layers model's winds by height, SI as every `params` field: `altitude_m` above
    // the ground, `speed_mps` and `direction_deg` FROM (0 = headwind, 90 = from the right).
    let wind_layers = match m.get("wind_layers") {
        Some(v) => parse_wind_layer_columns(
            v,
            "params$wind_layers",
            ["altitude_m", "speed_mps", "direction_deg"],
            false,
        )?,
        None => Vec::new(),
    };
    let tp = TrajectoryParams {
        mass_kg: get_f64(&m, "mass_kg")?.unwrap_or(0.01),
        bc: get_f64(&m, "bc")?.unwrap_or(0.5),
        drag_model,
        wind_segments,
        atmosphere,
        omega_vector,
        enable_spin_drift: get_bool(&m, "enable_spin_drift")?.unwrap_or(false),
        enable_magnus: get_bool(&m, "enable_magnus")?.unwrap_or(false),
        enable_coriolis: get_bool(&m, "enable_coriolis")?.unwrap_or(false),
        target_distance_m: get_f64(&m, "target_distance_m")?.unwrap_or(1000.0),
        enable_wind_shear,
        wind_shear_model,
        latitude_deg: get_f64(&m, "latitude_deg")?,
        wind_layers,
        shooter_altitude_m: get_f64(&m, "shooter_altitude_m")?.unwrap_or(0.0),
        is_twist_right: get_bool(&m, "is_twist_right")?.unwrap_or(true),
        shooting_angle: get_f64(&m, "shooting_angle")?.unwrap_or(0.0),
        bullet_diameter: get_f64(&m, "bullet_diameter")?.unwrap_or(0.00782),
        bullet_length: get_f64(&m, "bullet_length")?.unwrap_or(0.0),
        // Part of `bullet_length` (engine 0.54.0): the Sg of the Litz spin drift and of the
        // Magnus yaw of repose take the metal length. The kernel refuses a tip it cannot fly.
        plastic_tip_length: get_f64(&m, "plastic_tip_length")?.unwrap_or(0.0),
        twist_rate: get_f64(&m, "twist_rate")?.unwrap_or(10.0),
        custom_drag_table,
        cd_scale: get_f64(&m, "cd_scale")?.unwrap_or(1.0),
        custom_drag_reference: get_bool(&m, "custom_drag_reference")?.unwrap_or(false),
        bc_segments,
        use_bc_segments: use_bc_segments_flag(
            get_bool(&m, "use_bc_segments")?,
            bc_segments_data.as_deref(),
        ),
        bc_segments_data,
        ground_threshold: get_f64(&m, "ground_threshold")?.unwrap_or(-1000.0),
        atmo_sock,
    };
    let rows = trajectory_integration::try_integrate_trajectory(
        state,
        (t_start, t_end),
        tp,
        method,
        tolerance,
        max_step,
    )
    .map_err(|e| err_msg(e.to_string()))?;
    let n = rows.len();
    let mut t = Vec::with_capacity(n);
    let mut x = Vec::with_capacity(n);
    let mut y = Vec::with_capacity(n);
    let mut z = Vec::with_capacity(n);
    let mut vx = Vec::with_capacity(n);
    let mut vy = Vec::with_capacity(n);
    let mut vz = Vec::with_capacity(n);
    for (ti, st) in rows {
        t.push(ti);
        x.push(st[0]);
        y.push(st[1]);
        z.push(st[2]);
        vx.push(st[3]);
        vy.push(st[4]);
        vz.push(st[5]);
    }
    make_data_frame(
        vec![
            ("t", r!(t)),
            ("x", r!(x)),
            ("y", r!(y)),
            ("z", r!(z)),
            ("vx", r!(vx)),
            ("vy", r!(vy)),
            ("vz", r!(vz)),
        ],
        n,
    )
}

/// Evaluate equations-of-motion derivatives `[vx, vy, vz, ax, ay, az]` at one state.
#[extendr]
fn rust_compute_derivatives(
    pos: Robj,
    vel: Robj,
    inputs: Robj,
    wind_vector: Robj,
    atmosphere: Robj,
    bc_used: f64,
    omega_vector: Robj,
    time_s: f64,
    atmo_segments: Robj,
) -> Result<Vec<f64>> {
    let p = get_vec3(&pos, "pos")?;
    let v = get_vec3(&vel, "vel")?;
    let inp = robj_to_ballistic_inputs(&inputs)?;
    // Without a wind vector, the inputs list's own wind_speed / wind_angle, as in every solve.
    let w = if wind_vector.is_null() {
        match inputs_wind(&inputs)? {
            Some(iw) => wind::wind_vector(iw.speed, iw.direction, 0.0),
            None => Vector3::zeros(),
        }
    } else {
        get_vec3(&wind_vector, "wind_vector")?
    };
    let ka = resolve_kernel_atmosphere(&atmosphere, &inputs)?;
    let omega = if omega_vector.is_null() {
        None
    } else {
        Some(get_vec3(&omega_vector, "omega_vector")?)
    };
    let sock = if atmo_segments.is_null() {
        None
    } else {
        let s = AtmoSock::new(parse_atmo_segments(&atmo_segments)?);
        s.validate().map_err(|e| err_msg(e.to_string()))?;
        Some(s)
    };
    let d = derivatives::compute_derivatives(
        p,
        v,
        &inp,
        w,
        &ka,
        bc_used,
        omega,
        time_s,
        sock.as_ref(),
    );
    Ok(d.to_vec())
}

/// Interpolate Mach-keyed BC segments (`derivatives::interpolated_bc`).
#[extendr]
fn rust_derivatives_interpolated_bc(
    mach: Doubles,
    segments: Robj,
    inputs: Robj,
) -> Result<Doubles> {
    let segs = robj_to_f64_pairs(&segments, "segments")?;
    let inp = if inputs.is_null() {
        None
    } else {
        Some(robj_to_ballistic_inputs(&inputs)?)
    };
    let out: Vec<Rfloat> = mach
        .iter()
        .map(|m| {
            if m.is_na() {
                Rfloat::na()
            } else {
                Rfloat::from(derivatives::interpolated_bc(m.0, &segs, inp.as_ref()))
            }
        })
        .collect();
    Ok(Doubles::from_values(out))
}

/// Sample an explicit trajectory `(times, x, y, z, vx, vy, vz)` at uniform distance intervals.
#[extendr]
fn rust_sample_trajectory(
    trajectory: Robj,
    outputs: Robj,
    step_m: f64,
    mass_kg: f64,
) -> Result<Robj> {
    let tm = robj_to_named_map(&trajectory)?;
    let times = get_vec_f64(
        tm.get("t")
            .or_else(|| tm.get("time"))
            .or_else(|| tm.get("times"))
            .ok_or_else(|| err_msg("trajectory requires 't' or 'times'"))?,
        "times",
    )?;
    let xs = get_vec_f64(tm.get("x").ok_or_else(|| err_msg("trajectory requires 'x'"))?, "x")?;
    let ys = get_vec_f64(tm.get("y").ok_or_else(|| err_msg("trajectory requires 'y'"))?, "y")?;
    let zs = get_vec_f64(tm.get("z").ok_or_else(|| err_msg("trajectory requires 'z'"))?, "z")?;
    let vxs = get_vec_f64(tm.get("vx").ok_or_else(|| err_msg("trajectory requires 'vx'"))?, "vx")?;
    let vys = get_vec_f64(tm.get("vy").ok_or_else(|| err_msg("trajectory requires 'vy'"))?, "vy")?;
    let vzs = get_vec_f64(tm.get("vz").ok_or_else(|| err_msg("trajectory requires 'vz'"))?, "vz")?;
    let n = times.len();
    if xs.len() != n || ys.len() != n || zs.len() != n || vxs.len() != n || vys.len() != n || vzs.len() != n {
        return Err(err_msg("All trajectory columns must have equal length"));
    }
    let positions: Vec<Vector3<f64>> = (0..n).map(|i| Vector3::new(xs[i], ys[i], zs[i])).collect();
    let velocities: Vec<Vector3<f64>> = (0..n).map(|i| Vector3::new(vxs[i], vys[i], vzs[i])).collect();
    let transonic_distances = match tm.get("transonic_distances") {
        Some(v) if !v.is_null() => get_vec_f64(v, "transonic_distances")?,
        _ => vec![],
    };
    let td = TrajectoryData {
        times,
        positions,
        velocities,
        transonic_distances,
        mach_1_2_distance_m: get_f64(&tm, "mach_1_2_distance_m")?,
        mach_1_0_distance_m: get_f64(&tm, "mach_1_0_distance_m")?,
        mach_0_9_distance_m: get_f64(&tm, "mach_0_9_distance_m")?,
    };
    let om = robj_to_named_map(&outputs)?;
    // The line of sight runs from `sight_height_m` at the muzzle to `target_vertical_height_m`
    // at the target; the solver passes the same value for both (a level line of sight), so an
    // omitted target height is the sight height, not 0 (which would slope the line down).
    let sight_height_m = get_f64(&om, "sight_height_m")?.unwrap_or(0.05);
    let to = TrajectoryOutputs {
        target_distance_horiz_m: get_f64(&om, "target_distance_horiz_m")?
            .unwrap_or_else(|| xs.last().copied().unwrap_or(0.0)),
        target_vertical_height_m: get_f64(&om, "target_vertical_height_m")?
            .unwrap_or(sight_height_m),
        time_of_flight_s: get_f64(&om, "time_of_flight_s")?
            .unwrap_or_else(|| td.times.last().copied().unwrap_or(0.0)),
        max_ord_dist_horiz_m: get_f64(&om, "max_ord_dist_horiz_m")?.unwrap_or(0.0),
        sight_height_m,
    };
    // The samples and the exact line-of-sight crossings found on the dense trajectory (engine
    // 0.54.0), the crossings as the data frame's `line_of_sight_crossings_m` attribute.
    let (samples, crossings) =
        trajectory_sampling::sample_trajectory_with_crossings(&td, &to, step_m, mass_kg)
            .map_err(|e| err_msg(e.to_string()))?;
    let mut df = trajectory_samples_to_df(&samples)?;
    df.set_attrib("line_of_sight_crossings_m", r!(crossings))?;
    Ok(df)
}

/// Return all physical and numerical constants from `ballistics_engine::constants`.
#[extendr]
fn rust_ballistics_constants() -> Robj {
    list!(
        G_ACCEL_MPS2 = constants::G_ACCEL_MPS2,
        MPS_TO_FPS = constants::MPS_TO_FPS,
        FPS_TO_MPS = constants::FPS_TO_MPS,
        DEFAULT_POWDER_REFERENCE_TEMP_F = constants::DEFAULT_POWDER_REFERENCE_TEMP_F,
        DEFAULT_POWDER_REFERENCE_TEMP_C = constants::DEFAULT_POWDER_REFERENCE_TEMP_C,
        STANDARD_AIR_DENSITY = constants::STANDARD_AIR_DENSITY,
        ICAO_DENSITY_LB_FT3 = constants::ICAO_DENSITY_LB_FT3,
        ASM_DENSITY_LB_FT3 = constants::ASM_DENSITY_LB_FT3,
        ASM_TO_ICAO_BC = constants::ASM_TO_ICAO_BC,
        CD_TO_RETARD = constants::CD_TO_RETARD,
        GRAINS_TO_KG = constants::GRAINS_TO_KG,
        GRAMS_PER_GRAIN = constants::GRAMS_PER_GRAIN,
        GRAINS_PER_GRAM = constants::GRAINS_PER_GRAM,
        AIR_DENSITY_SEA_LEVEL = constants::AIR_DENSITY_SEA_LEVEL,
        SPEED_OF_SOUND_MPS = constants::SPEED_OF_SOUND_MPS,
        NUMERICAL_TOLERANCE = constants::NUMERICAL_TOLERANCE,
        MIN_VELOCITY_THRESHOLD = constants::MIN_VELOCITY_THRESHOLD,
        MIN_DIVISION_THRESHOLD = constants::MIN_DIVISION_THRESHOLD,
        ROOT_FINDING_TOLERANCE = constants::ROOT_FINDING_TOLERANCE,
        MIN_MACH_THRESHOLD = constants::MIN_MACH_THRESHOLD,
        BC_FALLBACK_CONSERVATIVE = constants::BC_FALLBACK_CONSERVATIVE,
        BC_FALLBACK_ULTRA_LIGHT = constants::BC_FALLBACK_ULTRA_LIGHT,
        BC_FALLBACK_LIGHT = constants::BC_FALLBACK_LIGHT,
        BC_FALLBACK_MEDIUM = constants::BC_FALLBACK_MEDIUM,
        BC_FALLBACK_HEAVY = constants::BC_FALLBACK_HEAVY,
        BC_FALLBACK_VERY_HEAVY = constants::BC_FALLBACK_VERY_HEAVY,
        BC_FALLBACK_SMALL_CALIBER = constants::BC_FALLBACK_SMALL_CALIBER,
        BC_FALLBACK_MEDIUM_CALIBER = constants::BC_FALLBACK_MEDIUM_CALIBER,
        BC_FALLBACK_LARGE_CALIBER = constants::BC_FALLBACK_LARGE_CALIBER,
        BC_FALLBACK_XLARGE_CALIBER = constants::BC_FALLBACK_XLARGE_CALIBER,
        MAX_TRAJECTORY_POINTS = cli_api::MAX_TRAJECTORY_POINTS as f64,
        MAX_TRAJECTORY_SAMPLES = trajectory_sampling::MAX_TRAJECTORY_SAMPLES as f64,
        DEFAULT_HIT_RADIUS_M = cli_api::DEFAULT_HIT_RADIUS_M,
        TARGET_NOT_REACHED_SENTINEL_M = cli_api::TARGET_NOT_REACHED_SENTINEL_M,
        ZERO_RANGE_FROM_ANGLE_MAX_RANGE_M = cli_api::ZERO_RANGE_FROM_ANGLE_MAX_RANGE_M
    )
    .into()
}

extendr_module! {
    mod mod_solver;
    impl BallisticsSolver;
    fn rust_solve_trajectory;
    fn rust_decode_solve_request_v1;
    fn rust_solve_v1;
    fn rust_calculate_zero_angle;
    fn rust_calculate_zero_range_from_angle;
    fn rust_estimate_bc_fit;
    fn rust_interpolate_powder_temp_curve;
    fn rust_parse_powder_sweep;
    fn rust_resolve_powder_adjusted_velocity;
    fn rust_fast_integrate;
    fn rust_aerodynamic_jump_launch_offset_rad;
    fn rust_integrate_trajectory;
    fn rust_compute_derivatives;
    fn rust_derivatives_interpolated_bc;
    fn rust_sample_trajectory;
    fn rust_ballistics_constants;
}
