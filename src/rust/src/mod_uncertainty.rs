use crate::convert::*;
use crate::mappers::*;
use ballistics_engine::atmosphere::RelativeHumidity;
use ballistics_engine::cli_api::{
    self, AtmosphericConditions, BallisticInputs, MonteCarloParams, UnitSystem, WindConditions,
};
use ballistics_engine::error_budget::{self, TargetGeometryV1};
use ballistics_engine::explain;
use ballistics_engine::mc_stats::{self, BernoulliConfidenceSequence, Welford};
use ballistics_engine::monte_carlo;
use ballistics_engine::perturbation::{
    self, AxisKind, AxisValue, InputAxis, InputGroup, Observation,
};
use ballistics_engine::solve_json::{self, ResolvedSolveRequestV1, SolveRequestV1};
use ballistics_engine::solve_v1;
use ballistics_engine::special;
use ballistics_engine::tolerance;
use ballistics_engine::wez::{self, TargetSizeMetric};
use extendr_api::prelude::*;
use extendr_api::Result;

/// The R class that marks a list as an already-RESOLVED request (`solve_v1()$resolved_request`,
/// `perturbation_with_axis()`, `as_resolved_request()`).
const RESOLVED_CLASS: &str = "ballistics_resolved_request";

fn is_tagged_resolved(robj: &Robj) -> bool {
    robj.class()
        .map(|mut c| c.any(|x| x == RESOLVED_CLASS))
        .unwrap_or(false)
}

/// A `ResolvedSolveRequestV1` from R: a list tagged as resolved is read as one; anything else
/// is a `SolveRequestV1`, resolved once through `solve_v1`. The two share field names and a
/// fully specified raw request parses as a resolved one, but they differ in meaning (a
/// resolved pressure is already QNH-reduced, a resolved wind direction already
/// shooter-relative), so the shape cannot decide which it is: the tag does.
fn resolve_request_from_robj(robj: &Robj) -> Result<ResolvedSolveRequestV1> {
    if is_tagged_resolved(robj) {
        return from_robj_json::<ResolvedSolveRequestV1>(robj);
    }
    let req: SolveRequestV1 = if robj.is_string() && robj.len() == 1 {
        solve_json::decode_solve_request_v1(robj.as_str().unwrap())
            .map_err(|e| err_msg(format!("{:?}: {}", e.error.code, e.error.message)))?
    } else {
        let v = robj_to_json(robj)?;
        let s = serde_json::to_string(&v).map_err(|e| err_msg(e.to_string()))?;
        solve_json::decode_solve_request_v1(&s)
            .map_err(|e| err_msg(format!("{:?}: {}", e.error.code, e.error.message)))?
    };
    let ok = solve_v1::solve_v1(req)
        .map_err(|e| err_msg(format!("{:?}: {}", e.error.code, e.error.message)))?;
    Ok(ok.resolved_request)
}

fn parse_input_axis(s: &str) -> Result<InputAxis> {
    let val = serde_json::Value::String(s.to_string());
    serde_json::from_value(val).map_err(|e| err_msg(format!("Unknown InputAxis '{s}': {e}")))
}

fn parse_input_group(s: &str) -> Result<InputGroup> {
    let val = serde_json::Value::String(s.to_string());
    serde_json::from_value(val).map_err(|e| err_msg(format!("Unknown InputGroup '{s}': {e}")))
}

fn axis_value_to_robj(v: &AxisValue) -> Result<Robj> {
    match v {
        AxisValue::Scalar(x) => Ok(r!(*x)),
        AxisValue::Flag(b) => Ok(r!(*b)),
        AxisValue::DragModel(dm) => to_robj_json(dm),
        AxisValue::TwistDirection(td) => to_robj_json(td),
    }
}

fn robj_to_axis_value(axis: InputAxis, val: &Robj) -> Result<AxisValue> {
    let meta = perturbation::axis_meta(axis);
    match meta.kind {
        AxisKind::Continuous { .. } => {
            let x = val
                .as_real()
                .or_else(|| val.as_integer().map(|i| i as f64))
                .ok_or_else(|| err_msg("Continuous axis requires a numeric scalar"))?;
            Ok(AxisValue::Scalar(x))
        }
        AxisKind::Categorical => {
            if let Some(b) = val.as_bool() {
                return Ok(AxisValue::Flag(b));
            }
            // Read the string for THIS axis, in any case, as `solve_request_v1()` takes
            // `drag_model = "g7"`: the wire spells drag models upper case ("G7") and twist
            // hands lower case ("left").
            if let Some(s) = val.as_str() {
                match axis {
                    InputAxis::DragModel => {
                        let wire = serde_json::Value::String(s.to_ascii_uppercase());
                        if let Ok(dm) = serde_json::from_value(wire) {
                            return Ok(AxisValue::DragModel(dm));
                        }
                    }
                    InputAxis::TwistDirection => {
                        let wire = serde_json::Value::String(s.to_ascii_lowercase());
                        if let Ok(td) = serde_json::from_value(wire) {
                            return Ok(AxisValue::TwistDirection(td));
                        }
                    }
                    _ => {}
                }
            }
            Err(err_msg(format!(
                "Invalid categorical value for axis {axis:?}"
            )))
        }
    }
}

fn observation_to_robj(o: &Observation) -> Robj {
    list!(
        range_m = o.range_m,
        drop_m = o.drop_m,
        windage_m = o.windage_m,
        time_s = o.time_s,
        velocity_mps = o.velocity_mps
    )
    .into()
}

/// Opaque handle around `ballistics_engine::mc_stats::Welford`.
#[extendr]
#[derive(Debug, Clone)]
pub struct WelfordHandle {
    inner: Welford,
}

#[extendr]
impl WelfordHandle {
    pub fn new() -> Self {
        Self {
            inner: Welford::new(),
        }
    }

    pub fn push(&mut self, values: Doubles) {
        for v in values.iter() {
            if !v.is_na() {
                self.inner.push(v.0);
            }
        }
    }

    pub fn count(&self) -> f64 {
        self.inner.count() as f64
    }
    pub fn mean(&self) -> f64 {
        self.inner.mean()
    }
    pub fn sample_variance(&self) -> f64 {
        self.inner.sample_variance()
    }
    pub fn population_variance(&self) -> f64 {
        self.inner.population_variance()
    }
    pub fn sample_std(&self) -> f64 {
        self.inner.sample_std()
    }
    pub fn summary(&self) -> Robj {
        list!(
            count = self.inner.count() as f64,
            mean = self.inner.mean(),
            sample_variance = self.inner.sample_variance(),
            population_variance = self.inner.population_variance(),
            sample_std = self.inner.sample_std()
        )
        .into()
    }
}

/// Opaque handle around `ballistics_engine::mc_stats::BernoulliConfidenceSequence`.
#[extendr]
#[derive(Debug, Clone)]
pub struct ConfidenceSeqHandle {
    inner: BernoulliConfidenceSequence,
}

#[extendr]
impl ConfidenceSeqHandle {
    pub fn new(level: &str) -> Result<Self> {
        let lvl = parse_confidence_level(level)?;
        Ok(Self {
            inner: BernoulliConfidenceSequence::new(lvl),
        })
    }

    pub fn update(&mut self, hits: Logicals) {
        for h in hits.iter() {
            if !h.is_na() {
                self.inner.update(h.is_true());
            }
        }
    }

    pub fn update_batch(&mut self, hits: f64, trials: f64) -> Result<()> {
        let h = f64_to_u64(hits, "hits")?;
        let t = f64_to_u64(trials, "trials")?;
        if h > t {
            return Err(err_msg(format!(
                "hits ({h}) cannot exceed trials ({t})"
            )));
        }
        self.inner.update_batch(h, t);
        Ok(())
    }

    pub fn successes(&self) -> f64 {
        self.inner.successes() as f64
    }
    pub fn trials(&self) -> f64 {
        self.inner.trials() as f64
    }
    pub fn bounds(&self) -> Vec<f64> {
        let (lo, hi) = self.inner.bounds();
        vec![lo, hi]
    }
    pub fn half_width(&self) -> f64 {
        self.inner.half_width()
    }
    pub fn summary(&self) -> Robj {
        let (lo, hi) = self.inner.bounds();
        list!(
            successes = self.inner.successes() as f64,
            trials = self.inner.trials() as f64,
            lower = lo,
            upper = hi,
            half_width = self.inner.half_width()
        )
        .into()
    }
}

/// The Monte Carlo launch geometry every other surface flies (the CLI's `monte-carlo`, the FFI
/// and the WEZ; MBA-967): the bore 1.5 m above the ground, the ground at 0. The engine default
/// (bore at ground level, ground 100 m below) lets a shot with no target plane fly to the
/// range cap and report that as its range. A caller's own `muzzle_height` /
/// `ground_threshold` wins.
fn apply_mc_launch_geometry(inp: &mut BallisticInputs, inputs: &Robj) -> Result<()> {
    let m = robj_to_named_map(inputs)?;
    if !m.contains_key("muzzle_height") {
        inp.muzzle_height = 1.5;
    }
    if !m.contains_key("ground_threshold") {
        inp.ground_threshold = 0.0;
    }
    Ok(())
}

/// The Monte Carlo base wind: the `wind` argument, or `params$base_wind_speed` /
/// `params$base_wind_direction` built the way the FFI builds it, or the inputs list's own
/// `wind_speed` / `wind_angle`. The engine's sampler reads only the wind it is handed, so
/// params-only and inputs-only base wind used to fly as no wind.
fn mc_base_wind(
    wind: &Robj,
    params: &Robj,
    p: &MonteCarloParams,
    inputs: &Robj,
) -> Result<WindConditions> {
    let pm = robj_to_named_map(params)?;
    let in_params = pm.contains_key("base_wind_speed") || pm.contains_key("base_wind_direction");
    if !wind.is_null() {
        if in_params {
            return Err(err_msg(
                "give the base wind once: either `wind` or params$base_wind_speed / \
                 params$base_wind_direction, not both",
            ));
        }
        return robj_to_wind_conditions(wind);
    }
    // Without `wind`, the inputs list's own wind_speed / wind_angle are the base wind, as in
    // every other solve (they used to be dropped). Beside params' base wind it is given twice.
    let from_inputs = inputs_wind(inputs)?;
    if in_params {
        if from_inputs.is_some() {
            return Err(err_msg(
                "give the base wind once: either params$base_wind_speed / \
                 params$base_wind_direction or the inputs' wind_speed / wind_angle, not both",
            ));
        }
        return Ok(WindConditions {
            speed: p.base_wind_speed,
            direction: p.base_wind_direction,
            vertical_speed: 0.0,
        });
    }
    Ok(from_inputs.unwrap_or(WindConditions {
        speed: p.base_wind_speed,
        direction: p.base_wind_direction,
        vertical_speed: 0.0,
    }))
}

// --- Monte Carlo ---

#[extendr]
fn rust_run_monte_carlo(
    inputs: Robj,
    wind: Robj,
    atmosphere: Robj,
    params: Robj,
    wind_direction_std_dev: f64,
    seed: Nullable<f64>,
    hit_radius_m: f64,
) -> Result<Robj> {
    let mut inp = robj_to_ballistic_inputs(&inputs)?;
    apply_mc_launch_geometry(&mut inp, &inputs)?;
    let (a, presence) = robj_to_atmosphere_with_presence(&atmosphere)?;
    if !atmosphere.is_null() {
        inp.temperature = a.temperature;
        inp.pressure = a.pressure;
        inp.humidity_percent = a.humidity;
        inp.altitude = a.altitude;
    }
    let p = robj_to_mc_params(&params)?;
    let w = mc_base_wind(&wind, &params, &p, &inputs)?;
    let seed_u64 = match opt_f64(seed) {
        Some(s) => Some(f64_to_u64(s, "seed")?),
        None => None,
    };
    let res = cli_api::run_monte_carlo_with_station_presence(
        inp,
        w,
        p,
        wind_direction_std_dev,
        seed_u64,
        presence,
    )
    .map_err(|e| err_msg(e.to_string()))?;
    mc_results_to_robj(&res, hit_radius_m)
}

#[extendr]
fn rust_run_monte_carlo_adaptive(
    inputs: Robj,
    wind: Robj,
    atmosphere: Robj,
    params: Robj,
    convergence: Robj,
    hit_radius_m: f64,
    seed: f64,
) -> Result<Robj> {
    let mut inp = robj_to_ballistic_inputs(&inputs)?;
    apply_mc_launch_geometry(&mut inp, &inputs)?;
    let (a, presence) = robj_to_atmosphere_with_presence(&atmosphere)?;
    if !atmosphere.is_null() {
        inp.temperature = a.temperature;
        inp.pressure = a.pressure;
        inp.humidity_percent = a.humidity;
        inp.altitude = a.altitude;
    }
    let p = robj_to_mc_params(&params)?;
    let w = mc_base_wind(&wind, &params, &p, &inputs)?;
    let conv = robj_to_mc_convergence(&convergence)?;
    let seed_u64 = f64_to_u64(seed, "seed")?;
    let report = cli_api::run_monte_carlo_adaptive_seeded_with_station_presence(
        &inp,
        &w,
        &p,
        &conv,
        hit_radius_m,
        seed_u64,
        presence,
    )
    .map_err(err_msg)?;
    to_robj_json(&report)
}

#[extendr]
fn rust_solve_trajectory_for_monte_carlo(inputs: Robj, atmosphere: Robj) -> Result<Robj> {
    let mut inp = robj_to_ballistic_inputs(&inputs)?;
    let (a, presence) = robj_to_atmosphere_with_presence(&atmosphere)?;
    if !atmosphere.is_null() {
        inp.temperature = a.temperature;
        inp.pressure = a.pressure;
        inp.humidity_percent = a.humidity;
        inp.altitude = a.altitude;
    }
    let out = monte_carlo::solve_trajectory_for_monte_carlo_with_station_presence(&inp, presence)
        .map_err(err_msg)?;
    Ok(list!(
        drop = out.drop,
        wind_drift = out.wind_drift,
        time = out.time,
        velocity = out.velocity,
        energy = out.energy,
        mach = out.mach,
        spin_drift = out.spin_drift,
        distance = out.distance
    )
    .into())
}

#[extendr]
fn rust_calculate_cep(wind_drift_values: Doubles, drop_values: Doubles) -> f64 {
    let w: Vec<f64> = wind_drift_values.iter().map(|x| x.0).collect();
    let d: Vec<f64> = drop_values.iter().map(|x| x.0).collect();
    monte_carlo::calculate_cep(&w, &d)
}

#[extendr]
fn rust_calculate_confidence_ellipse(wind_drift_values: Doubles, drop_values: Doubles) -> Robj {
    let w: Vec<f64> = wind_drift_values.iter().map(|x| x.0).collect();
    let d: Vec<f64> = drop_values.iter().map(|x| x.0).collect();
    let (cx, cy, a, b, angle) = monte_carlo::calculate_confidence_ellipse(&w, &d);
    list!(
        center_x = cx,
        center_y = cy,
        semi_major = a,
        semi_minor = b,
        // The engine reports the rotation in DEGREES (`rotation_rad.to_degrees()`).
        angle_rad = angle.to_radians()
    )
    .into()
}

/// The engine's miss radii of one group about its own center (`monte_carlo::radial_dispersion`),
/// in the fields and order the CLI's `monte-carlo -o json` `dispersion` object uses. The R
/// wrapper refuses NA, non-finite, mismatched and too-short input first, with its own messages;
/// what reaches here and still has no answer (a statistic that overflows) is an error too.
#[extendr]
fn rust_radial_dispersion(wind_drift_values: Doubles, drop_values: Doubles) -> Result<Robj> {
    let w: Vec<f64> = wind_drift_values.iter().map(|x| x.0).collect();
    let d: Vec<f64> = drop_values.iter().map(|x| x.0).collect();
    let rd = monte_carlo::radial_dispersion(&w, &d).ok_or_else(|| {
        err_msg(
            "radial_dispersion() has no answer for these impacts: it needs at least 2 finite \
             points of equal length, small enough that their squared radii stay finite",
        )
    })?;
    let mut supported: Robj = r!([
        rd.measured_is_supported(0.50),
        rd.measured_is_supported(0.90),
        rd.measured_is_supported(0.95),
        rd.measured_is_supported(0.99),
    ]);
    supported.set_names(["r50", "r90", "r95", "r99"])?;
    let n = i32::try_from(rd.n).map_err(|_| err_msg("too many impacts for an R integer"))?;
    Ok(list!(
        n = n,
        center_x = rd.center_x,
        center_y = rd.center_y,
        mean_radius = rd.mean_radius,
        r50 = rd.r50,
        r90 = rd.r90,
        r95 = rd.r95,
        r99 = rd.r99,
        rayleigh_sigma = rd.rayleigh_sigma,
        rayleigh_mean_radius = rd.rayleigh_mean_radius,
        rayleigh_r50 = rd.rayleigh_r50,
        rayleigh_r90 = rd.rayleigh_r90,
        rayleigh_r95 = rd.rayleigh_r95,
        rayleigh_r99 = rd.rayleigh_r99,
        measured_supported = supported,
        min_shots_beyond = monte_carlo::MEASURED_PERCENTILE_MIN_SHOTS_BEYOND as i32
    )
    .into())
}

#[extendr]
fn rust_sample_points_for_visualization(
    wind_drift_values: Doubles,
    drop_values: Doubles,
    max_points: f64,
) -> Result<Robj> {
    let w: Vec<f64> = wind_drift_values.iter().map(|x| x.0).collect();
    let d: Vec<f64> = drop_values.iter().map(|x| x.0).collect();
    let max_p = f64_to_usize(max_points, "max_points")?;
    let pts = monte_carlo::sample_points_for_visualization(&w, &d, max_p);
    let xs: Vec<f64> = pts.iter().map(|p| p.0).collect();
    let ys: Vec<f64> = pts.iter().map(|p| p.1).collect();
    make_data_frame(vec![("wind_drift", r!(xs)), ("drop", r!(ys))], pts.len())
}

#[extendr]
fn rust_mc_percentile(sorted_values: Doubles, p: f64) -> f64 {
    let v: Vec<f64> = sorted_values.iter().map(|x| x.0).collect();
    monte_carlo::percentile(&v, p)
}

#[extendr]
fn rust_wilson_interval(successes: f64, trials: f64, level: &str) -> Result<Vec<f64>> {
    let s = f64_to_u64(successes, "successes")?;
    let t = f64_to_u64(trials, "trials")?;
    if s > t {
        return Err(err_msg(format!(
            "successes ({s}) cannot exceed trials ({t})"
        )));
    }
    let lvl = parse_confidence_level(level)?;
    let (lo, hi) = mc_stats::wilson_interval(s, t, lvl);
    Ok(vec![lo, hi])
}

// --- WEZ ---

#[extendr]
fn rust_parse_target_size(spec: &str, units: &str) -> Result<Robj> {
    let u = parse_unit_system(units)?;
    let ts = wez::parse_target_size(spec).map_err(err_msg)?;
    let metric = ts.to_metric(u);
    Ok(match metric {
        TargetSizeMetric::Radius { radius_m } => {
            list!(shape = "circle", radius_m = radius_m, diameter_m = radius_m * 2.0).into()
        }
        TargetSizeMetric::Rect { width_m, height_m } => {
            list!(shape = "rect", width_m = width_m, height_m = height_m).into()
        }
    })
}

#[extendr]
fn rust_compute_wez(
    velocity_mps: f64,
    angle_rad: Nullable<f64>,
    bc: f64,
    mass_kg: f64,
    diameter_m: f64,
    num_sims: f64,
    velocity_std_mps: f64,
    angle_std_rad: f64,
    bc_std: f64,
    wind_std_mps: f64,
    wind_direction_std_rad: f64,
    wind_speed_mps: f64,
    wind_direction_rad: f64,
    wind_vertical_mps: f64,
    wind_call_error_mps: f64,
    target_size: Robj,
    wez_start_m: f64,
    wez_end_m: f64,
    wez_step_m: f64,
    drag_model: &str,
    custom_drag_table: Robj,
    cd_scale: f64,
    cant_rad: f64,
    sight_offset_lateral_m: f64,
    humidity_percent: f64,
    units: &str,
) -> Result<Robj> {
    let ns = f64_to_usize(num_sims, "num_sims")?;
    let dm = parse_drag_model(drag_model)?;
    let cdt = if custom_drag_table.is_null() {
        None
    } else {
        Some(parse_drag_table(&custom_drag_table)?)
    };
    let rh =
        RelativeHumidity::try_percent(humidity_percent).map_err(|e| err_msg(e.to_string()))?;
    let u = parse_unit_system(units)?;
    let tsm = if target_size.is_string() && target_size.len() == 1 {
        wez::parse_target_size(target_size.as_str().unwrap())
            .map_err(err_msg)?
            .to_metric(u)
    } else {
        let tm = robj_to_named_map(&target_size)?;
        if let Some(rad) = get_f64(&tm, "radius_m")? {
            TargetSizeMetric::Radius { radius_m: rad }
        } else if let Some(diam) = get_f64(&tm, "diameter_m")? {
            TargetSizeMetric::Radius {
                radius_m: diam * 0.5,
            }
        } else if let (Some(w), Some(h)) = (get_f64(&tm, "width_m")?, get_f64(&tm, "height_m")?) {
            TargetSizeMetric::Rect {
                width_m: w,
                height_m: h,
            }
        } else {
            return Err(err_msg(
                "target_size must be a spec string (e.g. '12x18' for a 12 x 18 rectangle, or '5' for a circle of RADIUS 5; inches in imperial, cm in metric) or list(radius_m=...) / list(width_m=..., height_m=...)",
            ));
        }
    };
    // No angle given: zero the rifle the way this WEZ will fly it, level and in still air at
    // 100 m (100 yd in imperial), on its line of sight. The inputs mirror
    // `wez::compute_wez_with_humidity`'s own baseline: the Monte Carlo bore height of 1.5 m
    // (MBA-967), the default sight height and air, and the line of sight the WEZ target box is
    // centered on, `muzzle_height + sight_height`.
    let angle_rad = match opt_f64(angle_rad) {
        Some(a) => a,
        None => {
            let zero_inputs = BallisticInputs {
                muzzle_velocity: velocity_mps,
                bc_value: bc,
                bc_type: dm,
                bullet_mass: mass_kg,
                bullet_diameter: diameter_m,
                muzzle_height: 1.5,
                ground_threshold: 0.0,
                custom_drag_table: cdt.clone(),
                cd_scale,
                humidity_percent: rh.percent(),
                ..Default::default()
            };
            let zero_air = AtmosphericConditions {
                temperature: zero_inputs.temperature,
                pressure: zero_inputs.pressure,
                humidity: zero_inputs.humidity_percent,
                altitude: zero_inputs.altitude,
            };
            let line_of_sight_m = zero_inputs.muzzle_height + zero_inputs.sight_height;
            let zero_range_m = match u {
                UnitSystem::Imperial => 91.44,
                _ => 100.0,
            };
            cli_api::calculate_zero_angle_with_conditions(
                zero_inputs,
                zero_range_m,
                line_of_sight_m,
                WindConditions::default(),
                zero_air,
            )
            .map_err(|e| err_msg(e.to_string()))?
        }
    };
    // `compute_wez_with_humidity` takes every angle in DEGREES (it calls `.to_radians()` on the
    // aim angle, its SD, the wind direction, its SD and the cant); R passes radians.
    let res = wez::compute_wez_with_humidity(
        velocity_mps,
        angle_rad.to_degrees(),
        bc,
        mass_kg,
        diameter_m,
        ns,
        velocity_std_mps,
        angle_std_rad.to_degrees(),
        bc_std,
        wind_std_mps,
        wind_direction_std_rad.to_degrees(),
        wind_speed_mps,
        wind_direction_rad.to_degrees(),
        wind_vertical_mps,
        wind_call_error_mps,
        tsm,
        wez_start_m,
        wez_end_m,
        wez_step_m,
        dm,
        cdt,
        cd_scale,
        cant_rad.to_degrees(),
        sight_offset_lateral_m,
        rh,
    )
    .map_err(|e| err_msg(e.to_string()))?;
    to_robj_json(&res)
}

// --- Special math ---

#[extendr]
fn rust_special_erf(x: Doubles) -> Doubles {
    Doubles::from_values(x.iter().map(|v| {
        if v.is_na() { Rfloat::na() } else { Rfloat::from(special::erf(v.0)) }
    }).collect::<Vec<Rfloat>>())
}

#[extendr]
fn rust_special_erfc(x: Doubles) -> Doubles {
    Doubles::from_values(x.iter().map(|v| {
        if v.is_na() { Rfloat::na() } else { Rfloat::from(special::erfc(v.0)) }
    }).collect::<Vec<Rfloat>>())
}

#[extendr]
fn rust_special_normal_cdf(z: Doubles) -> Doubles {
    Doubles::from_values(z.iter().map(|v| {
        if v.is_na() { Rfloat::na() } else { Rfloat::from(special::normal_cdf(v.0)) }
    }).collect::<Vec<Rfloat>>())
}

#[extendr]
fn rust_special_ln_gamma(x: Doubles) -> Doubles {
    Doubles::from_values(x.iter().map(|v| {
        if v.is_na() { Rfloat::na() } else { Rfloat::from(special::ln_gamma(v.0)) }
    }).collect::<Vec<Rfloat>>())
}

#[extendr]
fn rust_special_ln_beta(a: Doubles, b: Doubles) -> Result<Doubles> {
    let n = a.len().max(b.len());
    if (a.len() != 1 && a.len() != n) || (b.len() != 1 && b.len() != n) {
        return Err(err_msg("'a' and 'b' must be length 1 or equal"));
    }
    let mut out = Vec::with_capacity(n);
    for i in 0..n {
        let av = a[i % a.len()];
        let bv = b[i % b.len()];
        if av.is_na() || bv.is_na() {
            out.push(Rfloat::na());
        } else {
            out.push(Rfloat::from(special::ln_beta(av.0, bv.0)));
        }
    }
    Ok(Doubles::from_values(out))
}

// --- Perturbation, Explain, Error Budget & Tolerance ---

#[extendr]
fn rust_perturbation_axes() -> Result<Robj> {
    let n = InputAxis::ALL.len();
    let mut names = Vec::with_capacity(n);
    let mut groups = Vec::with_capacity(n);
    let mut kinds = Vec::with_capacity(n);
    let mut units = Vec::with_capacity(n);
    let mut requires_rezero = Vec::with_capacity(n);
    let mut domain_lower = Vec::with_capacity(n);
    let mut domain_upper = Vec::with_capacity(n);
    for &axis in InputAxis::ALL {
        let name = serde_json::to_value(axis)
            .ok()
            .and_then(|v| v.as_str().map(String::from))
            .unwrap_or_else(|| format!("{axis:?}"));
        let meta = perturbation::axis_meta(axis);
        let group = serde_json::to_value(meta.group)
            .ok()
            .and_then(|v| v.as_str().map(String::from))
            .unwrap_or_else(|| format!("{:?}", meta.group));
        names.push(name);
        groups.push(group);
        requires_rezero.push(meta.requires_rezero);
        match meta.kind {
            AxisKind::Continuous { unit, .. } => {
                kinds.push("continuous");
                units.push(unit);
            }
            AxisKind::Categorical => {
                kinds.push("categorical");
                units.push("");
            }
        }
        match perturbation::physical_domain(axis) {
            Some(d) => {
                domain_lower.push(Rfloat::from(d.lower));
                domain_upper.push(Rfloat::from(d.upper));
            }
            None => {
                domain_lower.push(Rfloat::na());
                domain_upper.push(Rfloat::na());
            }
        }
    }
    make_data_frame(
        vec![
            ("axis", r!(names)),
            ("group", r!(groups)),
            ("kind", r!(kinds)),
            ("unit", r!(units)),
            ("requires_rezero", r!(requires_rezero)),
            ("domain_lower", Doubles::from_values(domain_lower).into()),
            ("domain_upper", Doubles::from_values(domain_upper).into()),
        ],
        n,
    )
}

#[extendr]
fn rust_perturbation_axes_in_group(group: &str) -> Result<Vec<String>> {
    let g = parse_input_group(group)?;
    Ok(perturbation::axes_in_group(g)
        .iter()
        .map(|a| {
            serde_json::to_value(a)
                .ok()
                .and_then(|v| v.as_str().map(String::from))
                .unwrap_or_else(|| format!("{a:?}"))
        })
        .collect())
}

#[extendr]
fn rust_perturbation_evaluate(request: Robj, ranges_m: Doubles) -> Result<Robj> {
    // A resolved request goes back through the engine's reverse conversion, which states
    // pressure as absolute and wind as shooter-relative (its values already are).
    let req: SolveRequestV1 = if is_tagged_resolved(&request) {
        SolveRequestV1::from(&from_robj_json::<ResolvedSolveRequestV1>(&request)?)
    } else if request.is_string() && request.len() == 1 {
        solve_json::decode_solve_request_v1(request.as_str().unwrap())
            .map_err(|e| err_msg(format!("{:?}: {}", e.error.code, e.error.message)))?
    } else {
        from_robj_json(&request)?
    };
    let ranges: Vec<f64> = ranges_m.iter().map(|x| x.0).collect();
    let obs = perturbation::evaluate(&req, &ranges).map_err(|e| err_msg(e.to_string()))?;
    let n = obs.len();
    make_data_frame(
        vec![
            ("range_m", r!(obs.iter().map(|o| o.range_m).collect::<Vec<_>>())),
            ("drop_m", r!(obs.iter().map(|o| o.drop_m).collect::<Vec<_>>())),
            ("windage_m", r!(obs.iter().map(|o| o.windage_m).collect::<Vec<_>>())),
            ("time_s", r!(obs.iter().map(|o| o.time_s).collect::<Vec<_>>())),
            ("velocity_mps", r!(obs.iter().map(|o| o.velocity_mps).collect::<Vec<_>>())),
        ],
        n,
    )
}

#[extendr]
fn rust_perturbation_read_axis(request: Robj, axis: &str) -> Result<Robj> {
    let resolved = resolve_request_from_robj(&request)?;
    let ax = parse_input_axis(axis)?;
    match perturbation::read_axis(&resolved, ax) {
        Some(v) => axis_value_to_robj(&v),
        None => Ok(nil_value()),
    }
}

#[extendr]
fn rust_perturbation_with_axis(request: Robj, axis: &str, value: Robj) -> Result<Robj> {
    let resolved = resolve_request_from_robj(&request)?;
    let ax = parse_input_axis(axis)?;
    let av = robj_to_axis_value(ax, &value)?;
    let updated =
        perturbation::with_axis(&resolved, ax, av).map_err(|e| err_msg(e.to_string()))?;
    to_robj_json(&updated)
}

#[extendr]
fn rust_perturbation_central_difference(
    request: Robj,
    axis: &str,
    ranges_m: Doubles,
    step: Nullable<f64>,
) -> Result<Robj> {
    let resolved = resolve_request_from_robj(&request)?;
    let ax = parse_input_axis(axis)?;
    let ranges: Vec<f64> = ranges_m.iter().map(|x| x.0).collect();
    let derivs = perturbation::central_difference(&resolved, ax, &ranges, opt_f64(step))
        .map_err(|e| err_msg(e.to_string()))?;
    let n = derivs.len();
    let schemes: Vec<String> = derivs
        .iter()
        .map(|d| {
            serde_json::to_value(d.scheme)
                .ok()
                .and_then(|v| v.as_str().map(String::from))
                .unwrap_or_else(|| format!("{:?}", d.scheme))
        })
        .collect();
    make_data_frame(
        vec![
            ("range_m", r!(derivs.iter().map(|d| d.range_m).collect::<Vec<_>>())),
            ("d_drop_d_x", r!(derivs.iter().map(|d| d.d_drop_d_x).collect::<Vec<_>>())),
            ("d_windage_d_x", r!(derivs.iter().map(|d| d.d_windage_d_x).collect::<Vec<_>>())),
            ("step_used", r!(derivs.iter().map(|d| d.step_used).collect::<Vec<_>>())),
            ("scheme", r!(schemes)),
        ],
        n,
    )
}

#[extendr]
fn rust_perturbation_bisect_axis(
    request: Robj,
    axis: &str,
    range_m: f64,
    lower: f64,
    upper: f64,
    predicate: Function,
    tolerance: f64,
) -> Result<Robj> {
    let resolved = resolve_request_from_robj(&request)?;
    let ax = parse_input_axis(axis)?;
    // An error raised by `predicate` (or a non-logical result) used to read as FALSE and the
    // bisection returned NULL. Keep the first failure and raise it.
    let failure: std::cell::RefCell<Option<String>> = std::cell::RefCell::new(None);
    let pred = |obs: &Observation| -> bool {
        if failure.borrow().is_some() {
            return false;
        }
        let obs_robj = observation_to_robj(obs);
        match predicate.call(pairlist!(obs_robj)) {
            Ok(v) => match v.as_bool() {
                Some(b) => b,
                None => {
                    *failure.borrow_mut() =
                        Some("predicate did not return a single TRUE or FALSE".to_string());
                    false
                }
            },
            Err(e) => {
                *failure.borrow_mut() = Some(format!("predicate raised an error: {e}"));
                false
            }
        }
    };
    let res = perturbation::bisect_axis(&resolved, ax, range_m, (lower, upper), &pred, tolerance);
    if let Some(msg) = failure.into_inner() {
        return Err(err_msg(msg));
    }
    let res = res.map_err(|e| err_msg(e.to_string()))?;
    Ok(opt_f64_to_robj(res))
}

#[extendr]
fn rust_explain_difference(request_a: Robj, request_b: Robj, ranges_m: Doubles) -> Result<Robj> {
    let a = resolve_request_from_robj(&request_a)?;
    let b = resolve_request_from_robj(&request_b)?;
    let ranges: Vec<f64> = ranges_m.iter().map(|x| x.0).collect();
    let report = explain::explain_difference(&a, &b, &ranges).map_err(|e| err_msg(e.to_string()))?;
    to_robj_json(&report)
}

#[extendr]
fn rust_p_hit_bivariate(var_drop: f64, var_wind: f64, cov: f64, target: Robj) -> Result<f64> {
    let tgt: TargetGeometryV1 = from_robj_json(&target)?;
    Ok(error_budget::p_hit_bivariate(var_drop, var_wind, cov, tgt))
}

#[extendr]
fn rust_error_budget(
    request: Robj,
    sources: Robj,
    ranges_m: Doubles,
    target: Robj,
) -> Result<Robj> {
    let resolved = resolve_request_from_robj(&request)?;
    let sm = robj_to_named_map(&sources)?;
    let mut pairs: Vec<(InputAxis, f64)> = Vec::with_capacity(sm.len());
    for (k, v) in sm {
        let ax = parse_input_axis(&k)?;
        let sigma = v
            .as_real()
            .or_else(|| v.as_integer().map(|i| i as f64))
            .ok_or_else(|| err_msg(format!("Uncertainty sigma for '{k}' must be numeric")))?;
        pairs.push((ax, sigma));
    }
    let ranges: Vec<f64> = ranges_m.iter().map(|x| x.0).collect();
    let tgt: Option<TargetGeometryV1> = if target.is_null() {
        None
    } else {
        Some(from_robj_json(&target)?)
    };
    let report = error_budget::error_budget_with_target(&resolved, &pairs, &ranges, tgt)
        .map_err(|e| err_msg(e.to_string()))?;
    to_robj_json(&report)
}

#[extendr]
fn rust_tolerance_envelope(
    request: Robj,
    axes: Strings,
    range_m: f64,
    target: Robj,
    domains: Robj,
) -> Result<Robj> {
    let resolved = resolve_request_from_robj(&request)?;
    let mut ax_vec = Vec::with_capacity(axes.len());
    for s in axes.iter() {
        ax_vec.push(parse_input_axis(s.as_ref())?);
    }
    let tgt: TargetGeometryV1 = from_robj_json(&target)?;
    let mut dom_vec: Vec<(InputAxis, (f64, f64))> = Vec::new();
    if !domains.is_null() {
        let dm = robj_to_named_map(&domains)?;
        for (k, v) in dm {
            let ax = parse_input_axis(&k)?;
            let bounds = get_vec_f64(&v, &k)?;
            if bounds.len() != 2 {
                return Err(err_msg(format!(
                    "Domain for '{k}' must be a numeric vector of length 2: c(lower, upper)"
                )));
            }
            dom_vec.push((ax, (bounds[0], bounds[1])));
        }
    }
    let report = tolerance::tolerance_envelope(&resolved, &ax_vec, range_m, tgt, &dom_vec)
        .map_err(|e| err_msg(e.to_string()))?;
    to_robj_json(&report)
}

extendr_module! {
    mod mod_uncertainty;
    impl WelfordHandle;
    impl ConfidenceSeqHandle;
    fn rust_run_monte_carlo;
    fn rust_run_monte_carlo_adaptive;
    fn rust_solve_trajectory_for_monte_carlo;
    fn rust_calculate_cep;
    fn rust_calculate_confidence_ellipse;
    fn rust_radial_dispersion;
    fn rust_sample_points_for_visualization;
    fn rust_mc_percentile;
    fn rust_wilson_interval;
    fn rust_parse_target_size;
    fn rust_compute_wez;
    fn rust_special_erf;
    fn rust_special_erfc;
    fn rust_special_normal_cdf;
    fn rust_special_ln_gamma;
    fn rust_special_ln_beta;
    fn rust_perturbation_axes;
    fn rust_perturbation_axes_in_group;
    fn rust_perturbation_evaluate;
    fn rust_perturbation_read_axis;
    fn rust_perturbation_with_axis;
    fn rust_perturbation_central_difference;
    fn rust_perturbation_bisect_axis;
    fn rust_explain_difference;
    fn rust_p_hit_bivariate;
    fn rust_error_budget;
    fn rust_tolerance_envelope;
}
