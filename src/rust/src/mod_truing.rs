use crate::convert::*;
use crate::mappers::*;
use ballistics_engine::atmosphere::StationAtmospherePresence;
// An omitted pressure is the standard 1013.25 hPa in inHg, as the CLI's `true-velocity` flies
// it (0.53.0); 29.92 inHg (1013.2079 hPa) was a different air from the metric default.
use ballistics_engine::constants::STANDARD_PRESSURE_INHG;
use ballistics_engine::truing::{
    self, DragModelArg, DropUnit, MultiTruingReport, TruingObservation,
};
use ballistics_engine::truing_dsf::{self, DsfPoint, DsfTable, UpsertOutcome};
use ballistics_engine::truing_plan::{self, TruingExperimentPlanRequestV1};
use ballistics_engine::truing_service::{
    self, DialPlanRequestV1, DsfDeriveRequestV1, TallTargetRequestV1,
};
use ballistics_engine::truing_uncertainty::{self, UncertaintyTruingRequestV1};
use ballistics_engine::truing_wind::{self, WindTruingOutput, WindTruingRequest};
use extendr_api::prelude::*;
use extendr_api::Result;

fn parse_drag_model_arg(s: &str) -> Result<DragModelArg> {
    match s.trim().to_ascii_lowercase().as_str() {
        "g1" => Ok(DragModelArg::G1),
        "g7" => Ok(DragModelArg::G7),
        other => Err(err_msg(format!(
            "Truing drag model '{other}' not supported here; use 'g1' or 'g7'"
        ))),
    }
}

fn parse_drop_unit(s: &str) -> Result<DropUnit> {
    DropUnit::parse(s).map_err(err_msg)
}

fn parse_truing_observations(robj: &Robj, units: &str) -> Result<Vec<TruingObservation>> {
    let u = parse_unit_system(units)?;
    if robj.is_string() {
        let strings: Strings = robj.clone().try_into()?;
        let mut out = Vec::with_capacity(strings.len());
        for s in strings.iter() {
            out.push(truing::parse_truing_observation(s.as_ref(), u).map_err(err_msg)?);
        }
        return Ok(out);
    }
    if robj.inherits("data.frame") && robj.is_list() {
        let m = robj_to_named_map(robj)?;
        let ranges = get_vec_f64(
            m.get("range_yd")
                .or_else(|| m.get("range"))
                .ok_or_else(|| err_msg("observations data.frame requires 'range_yd'"))?,
            "range_yd",
        )?;
        let drops = get_vec_f64(
            m.get("drop")
                .ok_or_else(|| err_msg("observations data.frame requires 'drop'"))?,
            "drop",
        )?;
        if ranges.len() != drops.len() {
            return Err(err_msg("observations columns must have equal length"));
        }
        return Ok((0..ranges.len())
            .map(|i| TruingObservation {
                range_yd: ranges[i],
                drop: drops[i],
            })
            .collect());
    }
    if robj.is_list() {
        let list: List = robj.clone().try_into()?;
        let mut out = Vec::with_capacity(list.len());
        for item in list.values() {
            let m = robj_to_named_map(&item)?;
            let range_yd = get_f64(&m, "range_yd")?
                .or(get_f64(&m, "range")?)
                .ok_or_else(|| err_msg("observation requires 'range_yd'"))?;
            let drop = get_f64(&m, "drop")?
                .ok_or_else(|| err_msg("observation requires 'drop'"))?;
            out.push(TruingObservation { range_yd, drop });
        }
        return Ok(out);
    }
    Err(err_msg(
        "observations must be a data.frame(range_yd, drop), list of observations, or character vector of specs",
    ))
}

fn multi_truing_report_to_robj(r: &MultiTruingReport) -> Result<Robj> {
    let n = r.observations.len();
    let obs_df = make_data_frame(
        vec![
            ("range_yd", r!(r.observations.iter().map(|o| o.range_yd).collect::<Vec<_>>())),
            ("observed_drop", r!(r.observations.iter().map(|o| o.drop).collect::<Vec<_>>())),
            ("predicted_drop", r!(r.predicted.clone())),
            ("residual", r!(r.residuals.clone())),
        ],
        n,
    )?;
    Ok(list!(
        fitted_mv_fps = r.fitted_mv_fps,
        fitted_bc = r.fitted_bc,
        bc_input = r.bc_input,
        bc_fitted = r.bc_fitted,
        observations = obs_df,
        rms = r.rms,
        iterations = r.iterations as i32,
        converged = r.converged,
        sensitivity_ratio = r.sensitivity_ratio,
        condition_number = r.condition_number,
        quality = r.quality.clone(),
        reason = r.reason.clone(),
        mach_1_2_distance_m = opt_f64_to_robj(r.mach_1_2_distance_m),
        window_solved_range_m = r.window_solved_range_m,
        muzzle_mach = r.muzzle_mach
    )
    .into())
}

/// Opaque handle around Mach-keyed Drop Scale Factor table (`DsfTable`).
#[extendr]
#[derive(Debug, Clone)]
pub struct DsfTableHandle {
    inner: DsfTable,
}

#[extendr]
impl DsfTableHandle {
    pub fn from_points(points: Robj) -> Result<Self> {
        let pts: Vec<DsfPoint> = if points.is_null() {
            vec![]
        } else {
            from_robj_json(&points)?
        };
        let inner = DsfTable::from_points(pts).map_err(err_msg)?;
        Ok(Self { inner })
    }

    pub fn upsert(&mut self, mach: f64, dsf: f64) -> Result<String> {
        let outcome = self
            .inner
            .upsert(DsfPoint { mach, dsf })
            .map_err(err_msg)?;
        Ok(match outcome {
            UpsertOutcome::Appended => "appended".to_string(),
            UpsertOutcome::Replaced { old } => {
                format!("replaced(mach={:.3},dsf={:.4})", old.mach, old.dsf)
            }
        })
    }

    pub fn factor_at(&self, mach: Doubles) -> Doubles {
        let vals: Vec<Rfloat> = mach
            .iter()
            .map(|m| {
                if m.is_na() {
                    Rfloat::na()
                } else {
                    Rfloat::from(self.inner.factor_at(m.0))
                }
            })
            .collect();
        Doubles::from_values(vals)
    }

    pub fn points(&self) -> Result<Robj> {
        let pts = self.inner.points();
        make_data_frame(
            vec![
                ("mach", r!(pts.iter().map(|p| p.mach).collect::<Vec<_>>())),
                ("dsf", r!(pts.iter().map(|p| p.dsf).collect::<Vec<_>>())),
            ],
            pts.len(),
        )
    }
}

#[extendr]
fn rust_correct_chrono_velocity_fps(
    measured_velocity_fps: f64,
    screen_distance_m: f64,
    bc: f64,
    drag_model: &str,
    mass_gr: f64,
    diameter_in: f64,
    temperature_f: Nullable<f64>,
    pressure_inhg: Nullable<f64>,
    humidity_pct: f64,
    altitude_ft: f64,
    bc_segments: Robj,
) -> Result<Robj> {
    let dm = parse_drag_model_arg(drag_model)?;
    let t_sup = opt_f64(temperature_f);
    let p_sup = opt_f64(pressure_inhg);
    let presence = StationAtmospherePresence::new(t_sup.is_some(), p_sup.is_some());
    let segs = if bc_segments.is_null() {
        None
    } else {
        Some(parse_bc_segments_data(&bc_segments)?)
    };
    let res = truing::correct_chrono_velocity_fps_with_station_presence(
        measured_velocity_fps,
        screen_distance_m,
        bc,
        dm,
        mass_gr,
        diameter_in,
        t_sup.unwrap_or(59.0),
        p_sup.unwrap_or(STANDARD_PRESSURE_INHG),
        humidity_pct,
        altitude_ft,
        &segs,
        presence,
    )
    .map_err(|e| err_msg(e.to_string()))?;
    Ok(list!(
        muzzle_velocity_fps = res.muzzle_velocity_fps,
        iterations = res.iterations as i32
    )
    .into())
}

#[extendr]
fn rust_calculate_true_velocity_local(
    measured_drop_mil: f64,
    range_yd: f64,
    bc: f64,
    drag_model: &str,
    mass_gr: f64,
    diameter_in: f64,
    zero_distance_yd: f64,
    sight_height_in: f64,
    temperature_f: Nullable<f64>,
    pressure_inhg: Nullable<f64>,
    humidity_pct: f64,
    altitude_ft: f64,
    bc_segments: Robj,
) -> Result<Robj> {
    let dm = parse_drag_model_arg(drag_model)?;
    let t_sup = opt_f64(temperature_f);
    let p_sup = opt_f64(pressure_inhg);
    let presence = StationAtmospherePresence::new(t_sup.is_some(), p_sup.is_some());
    let segs = if bc_segments.is_null() {
        None
    } else {
        Some(parse_bc_segments_data(&bc_segments)?)
    };
    let res = truing::calculate_true_velocity_local_with_station_presence(
        measured_drop_mil,
        range_yd,
        bc,
        dm,
        mass_gr,
        diameter_in,
        zero_distance_yd,
        sight_height_in,
        t_sup.unwrap_or(59.0),
        p_sup.unwrap_or(STANDARD_PRESSURE_INHG),
        humidity_pct,
        altitude_ft,
        &segs,
        presence,
    )
    .map_err(|e| err_msg(e.to_string()))?;
    Ok(list!(
        effective_velocity_fps = res.effective_velocity_fps,
        iterations = res.iterations,
        final_error_mil = res.final_error_mil,
        calculated_drop_mil = res.calculated_drop_mil,
        confidence = res.confidence
    )
    .into())
}

#[extendr]
fn rust_run_multi_observation_truing(
    observations: Robj,
    drop_unit: &str,
    bc_input: f64,
    drag_model: &str,
    mass_gr: f64,
    diameter_in: f64,
    zero_yd: f64,
    sight_in: f64,
    temperature_f: Nullable<f64>,
    pressure_inhg: Nullable<f64>,
    humidity_pct: f64,
    altitude_ft: f64,
    bc_segments: Robj,
    dial_cf: f64,
    units: &str,
) -> Result<Robj> {
    let mut obs = parse_truing_observations(&observations, units)?;
    let du = parse_drop_unit(drop_unit)?;
    let dm = parse_drag_model_arg(drag_model)?;
    // MBA-1358, as the CLI: a dialed (angular) observation is multiplied by the scope's
    // tracking CF BEFORE the fit, so tracking error is not baked into the trued MV/BC; a tape
    // measurement (inches) never scales. Report values go back to scope units (÷CF) after.
    if !ballistics_engine::adjustment::tracking_cf_in_range(dial_cf) {
        return Err(err_msg(format!(
            "dial_cf must be a tracking correction factor strictly between 0.5 and 1.5 (got \
             {dial_cf}); derive it from a tall-target test (tall_target())"
        )));
    }
    let observation_cf = if du == DropUnit::In { 1.0 } else { dial_cf };
    for o in obs.iter_mut() {
        o.drop *= observation_cf;
    }
    let t_sup = opt_f64(temperature_f);
    let p_sup = opt_f64(pressure_inhg);
    let presence = StationAtmospherePresence::new(t_sup.is_some(), p_sup.is_some());
    let segs = if bc_segments.is_null() {
        None
    } else {
        Some(parse_bc_segments_data(&bc_segments)?)
    };
    let mut report = truing::run_multi_observation_truing_core_with_station_presence(
        &obs,
        du,
        bc_input,
        dm,
        mass_gr,
        diameter_in,
        zero_yd,
        sight_in,
        t_sup.unwrap_or(59.0),
        p_sup.unwrap_or(STANDARD_PRESSURE_INHG),
        humidity_pct,
        altitude_ft,
        &segs,
        presence,
    )
    .map_err(|e| err_msg(e.to_string()))?;
    report = truing::scale_report_dial_values(&report, observation_cf);
    multi_truing_report_to_robj(&report)
}

#[extendr]
fn rust_mv_calibration_window(mach_1_2_distance_m: Nullable<f64>) -> Robj {
    match truing::mv_calibration_window(opt_f64(mach_1_2_distance_m)) {
        Some((lo, hi)) => list!(near_m = lo, far_m = hi).into(),
        None => nil_value(),
    }
}

#[extendr]
fn rust_dsf_window_start(mach_0_9_distance_m: Nullable<f64>) -> Robj {
    opt_f64_to_robj(truing::dsf_window_start(opt_f64(mach_0_9_distance_m)))
}

#[extendr]
fn rust_discretize_truing_range_interval(start_yd: f64, end_yd: f64, step_yd: f64) -> Result<Vec<f64>> {
    truing_plan::discretize_truing_range_interval_v1(start_yd, end_yd, step_yd)
        .map_err(|e| err_msg(e.to_string()))
}

#[extendr]
fn rust_plan_truing_experiment(request: Robj) -> Result<Robj> {
    let req: TruingExperimentPlanRequestV1 = from_robj_json(&request)?;
    let plan = truing_plan::plan_truing_experiment_v1(&req).map_err(|e| err_msg(e.to_string()))?;
    to_robj_json(&plan)
}

#[extendr]
fn rust_run_uncertainty_truing(request: Robj) -> Result<Robj> {
    let req: UncertaintyTruingRequestV1 = from_robj_json(&request)?;
    let report =
        truing_uncertainty::run_uncertainty_truing_v1(&req).map_err(|e| err_msg(e.to_string()))?;
    to_robj_json(&report)
}

#[extendr]
fn rust_solve_wind_truing(request: Robj, format: Nullable<String>, units: &str) -> Result<Robj> {
    let req: WindTruingRequest = from_robj_json(&request)?;
    let report = truing_wind::solve_wind_truing(&req).map_err(|e| err_msg(e.to_string()))?;
    let u = parse_unit_system(units)?;
    if let Some(fmt_str) = opt_string(format) {
        let out = match fmt_str.trim().to_ascii_lowercase().as_str() {
            "table" => WindTruingOutput::Table,
            "json" => WindTruingOutput::Json,
            "csv" => WindTruingOutput::Csv,
            other => return Err(err_msg(format!("Unknown wind truing format '{other}'"))),
        };
        return Ok(r!(truing_wind::format_wind_truing_report(&report, u, out)));
    }
    to_robj_json(&report)
}

#[extendr]
fn rust_parse_wind_observation(spec: &str, units: &str) -> Result<Robj> {
    let u = parse_unit_system(units)?;
    let obs = truing_wind::parse_wind_observation(spec, u).map_err(err_msg)?;
    to_robj_json(&obs)
}

#[extendr]
fn rust_tall_target(request: Robj) -> Result<Robj> {
    let req: TallTargetRequestV1 = from_robj_json(&request)?;
    let res = truing_service::tall_target_v1(&req).map_err(|e| err_msg(e.to_string()))?;
    to_robj_json(&res)
}

#[extendr]
fn rust_derive_dsf_point(request: Robj) -> Result<Robj> {
    let req: DsfDeriveRequestV1 = from_robj_json(&request)?;
    let res = truing_service::derive_dsf_point_v1(&req).map_err(|e| match e {
        // The engine's text sends the caller to the bridge command `true.fit`; an R user calls
        // a function: true_velocity(), as the CLI's `dsf` names `true-velocity`, or
        // uncertainty_truing(), the bridge's `true.fit`.
        truing_service::DsfServiceErrorV1::Supersonic { mach, ceiling } => err_msg(format!(
            "observation at Mach {mach:.2} is supersonic (ceiling {ceiling:.2}); calibrate the \
             muzzle velocity first with true_velocity() or uncertainty_truing(), then derive \
             DSF points at Mach {ceiling:.2} or below"
        )),
        other => err_msg(other.to_string()),
    })?;
    to_robj_json(&res)
}

#[extendr]
fn rust_dial_plan(request: Robj) -> Result<Robj> {
    let req: DialPlanRequestV1 = from_robj_json(&request)?;
    let res = truing_service::dial_plan_v1(&req).map_err(|e| err_msg(e.to_string()))?;
    to_robj_json(&res)
}

#[extendr]
fn rust_dsf_apply_to_trajectory(
    inputs: Robj,
    wind: Robj,
    atmosphere: Robj,
    max_range_m: f64,
    dsf_points: Robj,
) -> Result<Robj> {
    let mut inp = robj_to_ballistic_inputs(&inputs)?;
    let w = resolve_wind(&wind, &inputs)?;
    let (a, presence, air_given) = resolve_atmosphere(&atmosphere, &inputs)?;
    sync_powder_air_temperature(&mut inp, air_given, &a, presence);
    let mut solver =
        ballistics_engine::TrajectorySolver::new_with_station_presence(inp, w, a, presence);
    solver.set_max_range(max_range_m);
    let mut res = solver.solve().map_err(|e| err_msg(e.to_string()))?;
    let pts: Vec<DsfPoint> = from_robj_json(&dsf_points)?;
    let table = DsfTable::from_points(pts).map_err(err_msg)?;
    truing_dsf::apply_dsf(&mut res, &table);
    trajectory_result_to_robj(&res)
}

extendr_module! {
    mod mod_truing;
    impl DsfTableHandle;
    fn rust_correct_chrono_velocity_fps;
    fn rust_calculate_true_velocity_local;
    fn rust_run_multi_observation_truing;
    fn rust_mv_calibration_window;
    fn rust_dsf_window_start;
    fn rust_discretize_truing_range_interval;
    fn rust_plan_truing_experiment;
    fn rust_run_uncertainty_truing;
    fn rust_solve_wind_truing;
    fn rust_parse_wind_observation;
    fn rust_tall_target;
    fn rust_derive_dsf_point;
    fn rust_dial_plan;
    fn rust_dsf_apply_to_trajectory;
}
