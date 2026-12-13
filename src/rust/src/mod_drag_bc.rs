use crate::convert::*;
use crate::mappers::*;
use ballistics_engine::bc_conversion::{self, BcConversionFormat, BcConversionReportV1};
use ballistics_engine::bc_estimation::BCSegmentEstimator;
use ballistics_engine::bc_table::BcCorrectionTable;
use ballistics_engine::bc_table_5d::{self, Bc5dTable, Bc5dTableManager};
use ballistics_engine::cluster_bc::ClusterBCDegradation;
use ballistics_engine::drag::{self, DragTable, ReferenceDragCurveFormat};
use ballistics_engine::drag_file;
use ballistics_engine::form_factor;
use ballistics_engine::reynolds;
use ballistics_engine::transonic_drag::{self, ProjectileShape};
use ballistics_engine::DragModel;
use extendr_api::prelude::*;
use extendr_api::Result;
use std::path::Path;
use std::sync::Arc;

fn shape_to_str(s: ProjectileShape) -> &'static str {
    match s {
        ProjectileShape::Spitzer => "spitzer",
        ProjectileShape::RoundNose => "round_nose",
        ProjectileShape::FlatBase => "flat_base",
        ProjectileShape::BoatTail => "boat_tail",
    }
}

/// Opaque handle around `ballistics_engine::drag::DragTable`.
#[extendr]
#[derive(Debug, Clone)]
pub struct DragTableHandle {
    inner: DragTable,
}

#[extendr]
impl DragTableHandle {
    pub fn new(mach_values: Doubles, cd_values: Doubles) -> Result<Self> {
        let mach: Vec<f64> = mach_values.iter().map(|x| x.0).collect();
        let cd: Vec<f64> = cd_values.iter().map(|x| x.0).collect();
        let inner = DragTable::try_new(mach, cd).map_err(err_msg)?;
        Ok(Self { inner })
    }

    pub fn from_csv_str(csv: &str) -> Result<Self> {
        let inner = DragTable::from_csv_str(csv).map_err(err_msg)?;
        Ok(Self { inner })
    }

    pub fn from_file(path: &str) -> Result<Self> {
        let inner = DragTable::from_file(path).map_err(err_msg)?;
        Ok(Self { inner })
    }

    pub fn from_reference(drag_model: &str) -> Result<Self> {
        let dm = parse_drag_model(drag_model)?;
        Ok(Self {
            inner: drag::reference_drag_table(&dm).clone(),
        })
    }

    pub fn interpolate(&self, mach: Doubles) -> Doubles {
        Doubles::from_values(mach.iter().map(|m| {
            if m.is_na() {
                Rfloat::na()
            } else {
                Rfloat::from(self.inner.interpolate(m.0))
            }
        }).collect::<Vec<Rfloat>>())
    }

    pub fn as_data_frame(&self) -> Result<Robj> {
        drag_table_to_df(&self.inner)
    }
}

impl DragTableHandle {
    /// The table this handle holds, for the functions that take a `custom_drag_table`.
    pub(crate) fn table(&self) -> &DragTable {
        &self.inner
    }
}

/// Opaque handle around legacy offline `BcCorrectionTable`.
#[extendr]
#[derive(Debug)]
pub struct BcTableHandle {
    inner: BcCorrectionTable,
}

#[extendr]
impl BcTableHandle {
    pub fn load(path: &str) -> Result<Self> {
        let inner = BcCorrectionTable::load(path).map_err(|e| err_msg(e.to_string()))?;
        Ok(Self { inner })
    }

    pub fn lookup(&self, bc: f64, bc_type: &str, mass: f64, length: f64, velocity: f64) -> f64 {
        self.inner.lookup(bc, bc_type, mass, length, velocity)
    }

    pub fn lookup_with_caliber(
        &self,
        bc: f64,
        bc_type: &str,
        mass_grains: f64,
        caliber_inches: f64,
        velocity_fps: f64,
    ) -> f64 {
        self.inner
            .lookup_with_caliber(bc, bc_type, mass_grains, caliber_inches, velocity_fps)
    }

    pub fn info(&self) -> Robj {
        list!(
            version = self.inner.version() as i32,
            total_cells = self.inner.total_cells() as f64,
            dimensions = self.inner.dimensions_str()
        )
        .into()
    }
}

/// A table file loaded and verified (header, dimensions, CRC32) and, given a caliber in inches,
/// checked to be that caliber's table, through the engine's process-wide path cache.
#[cfg(not(target_arch = "wasm32"))]
fn load_verified_table(
    p: &Path,
    caliber_in: Option<f64>,
) -> std::result::Result<Arc<Bc5dTable>, bc_table_5d::Bc5dError> {
    match caliber_in {
        Some(c) => bc_table_5d::path_cache::load_verified_for_caliber(p, c),
        None => bc_table_5d::path_cache::load_verified(p),
    }
}

/// The engine compiles its path cache out on WebAssembly (webR), so there the file is read and
/// verified by `Bc5dTable::load`, the same checks without the cache, and the caliber guard is
/// applied as `load_verified_for_caliber` applies it. The R-universe WebAssembly build failed
/// on the missing cache until 0.54.0.
#[cfg(target_arch = "wasm32")]
fn load_verified_table(
    p: &Path,
    caliber_in: Option<f64>,
) -> std::result::Result<Arc<Bc5dTable>, bc_table_5d::Bc5dError> {
    let table = Bc5dTable::load(p)?;
    if let Some(c) = caliber_in {
        table.ensure_caliber_matches(c)?;
    }
    Ok(Arc::new(table))
}

/// Opaque handle around caliber-specific 5D ML BC table (`Arc<Bc5dTable>`).
#[extendr]
#[derive(Debug, Clone)]
pub struct Bc5dTableHandle {
    inner: Arc<Bc5dTable>,
}

#[extendr]
impl Bc5dTableHandle {
    pub fn load(path: &str) -> Result<Self> {
        let inner = Bc5dTable::load(path).map_err(|e| err_msg(e.to_string()))?;
        Ok(Self {
            inner: Arc::new(inner),
        })
    }

    pub fn load_verified(path: &str, caliber_in: Nullable<f64>) -> Result<Self> {
        let inner = load_verified_table(Path::new(path), opt_f64(caliber_in))
            .map_err(|e| err_msg(e.to_string()))?;
        Ok(Self { inner })
    }

    pub fn from_bytes(bytes: Robj) -> Result<Self> {
        let raw = robj_to_bytes(&bytes)?;
        let inner = Bc5dTable::from_bytes(&raw).map_err(|e| err_msg(e.to_string()))?;
        Ok(Self {
            inner: Arc::new(inner),
        })
    }

    pub fn lookup(
        &self,
        weight_grains: f64,
        base_bc: f64,
        muzzle_velocity_fps: f64,
        current_velocity_fps: f64,
        drag_type: &str,
    ) -> f64 {
        self.inner.lookup(
            weight_grains,
            base_bc,
            muzzle_velocity_fps,
            current_velocity_fps,
            drag_type,
        )
    }

    pub fn get_effective_bc(
        &self,
        weight_grains: f64,
        base_bc: f64,
        muzzle_velocity_fps: f64,
        current_velocity_fps: f64,
        drag_type: &str,
    ) -> f64 {
        self.inner.get_effective_bc(
            weight_grains,
            base_bc,
            muzzle_velocity_fps,
            current_velocity_fps,
            drag_type,
        )
    }

    pub fn generate_segments(
        &self,
        base_bc: f64,
        drag_type: &str,
        weight_grains: f64,
        muzzle_velocity_fps: Nullable<f64>,
    ) -> Result<Robj> {
        match self.inner.generate_segments(
            base_bc,
            drag_type,
            weight_grains,
            opt_f64(muzzle_velocity_fps),
        ) {
            Some(segs) => bc_segments_data_to_df(&segs),
            None => Ok(nil_value()),
        }
    }

    pub fn ensure_caliber_matches(&self, shot_caliber_in: f64) -> Result<bool> {
        self.inner
            .ensure_caliber_matches(shot_caliber_in)
            .map_err(|e| err_msg(e.to_string()))?;
        Ok(true)
    }

    pub fn info(&self) -> Robj {
        let (b0, b1, b2, b3, b4) = self.inner.bin_counts();
        let (w_min, w_max) = self.inner.weight_range();
        let (v_min, v_max) = self.inner.velocity_range();
        list!(
            caliber = self.inner.caliber() as f64,
            caliber_key = self.inner.caliber_key(),
            version = self.inner.version() as i32,
            api_version = self.inner.api_version(),
            timestamp = self.inner.timestamp() as f64,
            total_cells = self.inner.total_cells() as f64,
            bin_counts = vec![b0 as i32, b1 as i32, b2 as i32, b3 as i32, b4 as i32],
            dimensions = self.inner.dimensions_str(),
            weight_range = vec![w_min as f64, w_max as f64],
            velocity_range = vec![v_min as f64, v_max as f64]
        )
        .into()
    }
}

/// Opaque handle around `Bc5dTableManager`.
#[extendr]
#[derive(Debug)]
pub struct Bc5dManagerHandle {
    inner: Bc5dTableManager,
}

#[extendr]
impl Bc5dManagerHandle {
    pub fn new(table_dir: &str) -> Self {
        Self {
            inner: Bc5dTableManager::new(table_dir),
        }
    }

    pub fn empty() -> Self {
        Self {
            inner: Bc5dTableManager::empty(),
        }
    }

    pub fn has_table(&self, caliber: f64) -> bool {
        self.inner.has_table(caliber)
    }

    pub fn available_calibers(&self) -> Vec<f64> {
        self.inner.available_calibers()
    }

    pub fn lookup(
        &mut self,
        caliber: f64,
        weight_grains: f64,
        base_bc: f64,
        muzzle_velocity_fps: f64,
        current_velocity_fps: f64,
        drag_type: &str,
    ) -> Result<f64> {
        self.inner
            .lookup(
                caliber,
                weight_grains,
                base_bc,
                muzzle_velocity_fps,
                current_velocity_fps,
                drag_type,
            )
            .map_err(|e| err_msg(e.to_string()))
    }

    pub fn get_effective_bc(
        &mut self,
        caliber: f64,
        weight_grains: f64,
        base_bc: f64,
        muzzle_velocity_fps: f64,
        current_velocity_fps: f64,
        drag_type: &str,
    ) -> Result<f64> {
        self.inner
            .get_effective_bc(
                caliber,
                weight_grains,
                base_bc,
                muzzle_velocity_fps,
                current_velocity_fps,
                drag_type,
            )
            .map_err(|e| err_msg(e.to_string()))
    }
}

#[extendr]
fn rust_drag_coefficient(mach: Doubles, drag_model: &str) -> Result<Doubles> {
    let dm = parse_drag_model(drag_model)?;
    Ok(Doubles::from_values(mach.iter().map(|m| {
        if m.is_na() {
            Rfloat::na()
        } else {
            Rfloat::from(drag::get_drag_coefficient(m.0, &dm))
        }
    }).collect::<Vec<Rfloat>>()))
}

#[extendr]
fn rust_drag_coefficient_full(
    mach: Doubles,
    drag_model: &str,
    apply_transonic_correction: bool,
    apply_reynolds_correction: bool,
    projectile_shape: Nullable<String>,
    caliber_in: Nullable<f64>,
    weight_grains: Nullable<f64>,
    velocity_mps: Nullable<f64>,
    air_density_kg_m3: Nullable<f64>,
    temperature_c: Nullable<f64>,
) -> Result<Doubles> {
    let dm = parse_drag_model(drag_model)?;
    let shape = opt_string(projectile_shape).map(|s| ProjectileShape::from_str(&s));
    let cal = opt_f64(caliber_in);
    let wt = opt_f64(weight_grains);
    let vel = opt_f64(velocity_mps);
    let rho = opt_f64(air_density_kg_m3);
    let temp = opt_f64(temperature_c);
    Ok(Doubles::from_values(mach.iter().map(|m| {
        if m.is_na() {
            Rfloat::na()
        } else {
            Rfloat::from(drag::get_drag_coefficient_full(
                m.0,
                &dm,
                apply_transonic_correction,
                apply_reynolds_correction,
                shape,
                cal,
                wt,
                vel,
                rho,
                temp,
            ))
        }
    }).collect::<Vec<Rfloat>>()))
}

#[extendr]
fn rust_reference_drag_table(drag_model: &str) -> Result<Robj> {
    let dm = parse_drag_model(drag_model)?;
    drag_table_to_df(drag::reference_drag_table(&dm))
}

#[extendr]
fn rust_format_reference_drag_curve(drag_model: &str, format: &str) -> Result<String> {
    let dm = parse_drag_model(drag_model)?;
    let fmt = match format.trim().to_ascii_lowercase().as_str() {
        "table" => ReferenceDragCurveFormat::Table,
        "csv" => ReferenceDragCurveFormat::Csv,
        "json" => ReferenceDragCurveFormat::Json,
        other => {
            return Err(err_msg(format!(
                "Unknown drag curve format '{other}'. Valid: 'table', 'csv', 'json'"
            )))
        }
    };
    Ok(drag::format_reference_drag_curve(&dm, fmt))
}

#[extendr]
fn rust_parse_drg(text: &str) -> Result<Robj> {
    let parsed = drag_file::parse_drg(text).map_err(err_msg)?;
    let mach: Vec<f64> = parsed.points.iter().map(|p| p.0).collect();
    let cd: Vec<f64> = parsed.points.iter().map(|p| p.1).collect();
    let pts = make_data_frame(vec![("mach", r!(mach)), ("cd", r!(cd))], parsed.points.len())?;
    Ok(list!(name = opt_string_to_robj(parsed.name), points = pts).into())
}

#[extendr]
fn rust_looks_like_drg(text: &str) -> bool {
    drag_file::looks_like_drg(text)
}

#[extendr]
fn rust_transonic_drag_rise(mach: Doubles, shape: &str) -> Doubles {
    let sh = ProjectileShape::from_str(shape);
    Doubles::from_values(mach.iter().map(|m| {
        if m.is_na() {
            Rfloat::na()
        } else {
            Rfloat::from(transonic_drag::transonic_drag_rise(m.0, sh))
        }
    }).collect::<Vec<Rfloat>>())
}

#[extendr]
fn rust_transonic_correction(
    mach: Doubles,
    base_cd: Doubles,
    shape: &str,
    include_wave_drag: bool,
) -> Result<Doubles> {
    let sh = ProjectileShape::from_str(shape);
    let n = mach.len().max(base_cd.len());
    if (mach.len() != 1 && mach.len() != n) || (base_cd.len() != 1 && base_cd.len() != n) {
        return Err(err_msg("'mach' and 'base_cd' must be length 1 or equal"));
    }
    let mut out = Vec::with_capacity(n);
    for i in 0..n {
        let m = mach[i % mach.len()];
        let c = base_cd[i % base_cd.len()];
        if m.is_na() || c.is_na() {
            out.push(Rfloat::na());
        } else {
            out.push(Rfloat::from(transonic_drag::transonic_correction(
                m.0,
                c.0,
                sh,
                include_wave_drag,
            )));
        }
    }
    Ok(Doubles::from_values(out))
}

#[extendr]
fn rust_resolve_projectile_shape(
    bullet_model: Nullable<String>,
    caliber_in: f64,
    weight_grains: f64,
    drag_model: &str,
) -> Result<String> {
    let bm = opt_string(bullet_model);
    // The engine compares the model name exactly (`"G7"`); validate and canonicalize it so
    // `"g7"` resolves the same shape as `"G7"`, as every other drag_model argument does.
    let dm = drag_model_to_str(parse_drag_model(drag_model)?);
    let sh = transonic_drag::resolve_projectile_shape(bm.as_deref(), caliber_in, weight_grains, dm);
    Ok(shape_to_str(sh).to_string())
}

#[extendr]
fn rust_apply_reynolds_correction(
    base_cd: f64,
    velocity_mps: f64,
    diameter_inches: f64,
    air_density_kg_m3: f64,
    temperature_c: f64,
    mach: f64,
) -> f64 {
    reynolds::apply_reynolds_correction(
        base_cd,
        velocity_mps,
        diameter_inches,
        air_density_kg_m3,
        temperature_c,
        mach,
    )
}

#[extendr]
fn rust_get_default_form_factor(bullet_name: &str, drag_model: &str) -> Result<f64> {
    let dm = parse_drag_model(drag_model)?;
    Ok(form_factor::get_default_form_factor(bullet_name, &dm))
}

#[extendr]
fn rust_apply_form_factor_to_drag(
    cd_base: f64,
    bullet_name: Nullable<String>,
    drag_model: &str,
    use_form_factor: bool,
) -> Result<f64> {
    let dm = parse_drag_model(drag_model)?;
    let bn = opt_string(bullet_name);
    Ok(form_factor::apply_form_factor_to_drag(
        cd_base,
        bn.as_deref(),
        &dm,
        use_form_factor,
    ))
}

#[extendr]
fn rust_convert_bc_at_mach(
    source_bc: f64,
    source_model: &str,
    target_model: &str,
    mach: f64,
) -> Result<Robj> {
    let src = parse_drag_model(source_model)?;
    let tgt = parse_drag_model(target_model)?;
    let res = bc_conversion::convert_bc_at_mach(source_bc, src, tgt, mach)
        .map_err(|e| err_msg(e.to_string()))?;
    to_robj_json(&res)
}

#[extendr]
fn rust_convert_bc_at_velocity(
    source_bc: f64,
    source_model: &str,
    target_model: &str,
    velocity_fps: f64,
    speed_of_sound_fps: f64,
) -> Result<Robj> {
    let src = parse_drag_model(source_model)?;
    let tgt = parse_drag_model(target_model)?;
    let res = bc_conversion::convert_bc_at_velocity(
        source_bc,
        src,
        tgt,
        velocity_fps,
        speed_of_sound_fps,
    )
    .map_err(|e| err_msg(e.to_string()))?;
    to_robj_json(&res)
}

#[extendr]
fn rust_convert_bc_segments(
    segments: Robj,
    source_model: &str,
    target_model: &str,
    speed_of_sound_fps: f64,
) -> Result<Robj> {
    let segs = parse_bc_segments_data(&segments)?;
    let src = parse_drag_model(source_model)?;
    let tgt = parse_drag_model(target_model)?;
    let res = bc_conversion::convert_bc_segments(&segs, src, tgt, speed_of_sound_fps)
        .map_err(|e| err_msg(e.to_string()))?;
    to_robj_json(&res)
}

#[extendr]
fn rust_recommend_bc_family(
    segments: Robj,
    source_model: &str,
    candidates: Strings,
    speed_of_sound_fps: f64,
) -> Result<Robj> {
    let segs = parse_bc_segments_data(&segments)?;
    let src = parse_drag_model(source_model)?;
    let mut cands: Vec<DragModel> = Vec::with_capacity(candidates.len());
    for s in candidates.iter() {
        cands.push(parse_drag_model(s.as_ref())?);
    }
    let res = bc_conversion::recommend_bc_family(&segs, src, &cands, speed_of_sound_fps)
        .map_err(|e| err_msg(e.to_string()))?;
    to_robj_json(&res)
}

#[extendr]
fn rust_analyze_bc_segments(
    segments: Robj,
    source_model: &str,
    target_model: &str,
    candidates: Strings,
    speed_of_sound_fps: f64,
    format: Nullable<String>,
) -> Result<Robj> {
    let segs = parse_bc_segments_data(&segments)?;
    let src = parse_drag_model(source_model)?;
    let tgt = parse_drag_model(target_model)?;
    let mut cands: Vec<DragModel> = Vec::with_capacity(candidates.len());
    for s in candidates.iter() {
        cands.push(parse_drag_model(s.as_ref())?);
    }
    let res = bc_conversion::analyze_bc_segments(&segs, src, tgt, &cands, speed_of_sound_fps)
        .map_err(|e| err_msg(e.to_string()))?;
    if let Some(fmt_str) = opt_string(format) {
        let fmt = match fmt_str.trim().to_ascii_lowercase().as_str() {
            "table" => BcConversionFormat::Table,
            "csv" => BcConversionFormat::Csv,
            "json" => BcConversionFormat::Json,
            other => return Err(err_msg(format!("Unknown format '{other}'"))),
        };
        let txt = bc_conversion::format_bc_conversion_report(
            &BcConversionReportV1::Banded { result: res },
            fmt,
        )
        .map_err(|e| err_msg(e.to_string()))?;
        return Ok(r!(txt));
    }
    to_robj_json(&res)
}

#[extendr]
fn rust_estimate_bc_segments(
    base_bc: f64,
    caliber_in: f64,
    weight_grains: f64,
    model: &str,
    drag_model: &str,
) -> Result<Robj> {
    let dm = drag_model_to_str(parse_drag_model(drag_model)?);
    let segs =
        BCSegmentEstimator::estimate_bc_segments(base_bc, caliber_in, weight_grains, model, dm);
    bc_segments_data_to_df(&segs)
}

#[extendr]
fn rust_identify_bullet_type(
    model: &str,
    weight_grains: f64,
    caliber_in: f64,
    bc_value: Nullable<f64>,
    drag_model: &str,
) -> Result<Robj> {
    let dm = drag_model_to_str(parse_drag_model(drag_model)?);
    let bt = BCSegmentEstimator::identify_bullet_type_for_drag_model(
        model,
        weight_grains,
        caliber_in,
        opt_f64(bc_value),
        dm,
    );
    let f = bt.get_factors();
    Ok(list!(
        bullet_type = format!("{bt:?}"),
        sectional_density = BCSegmentEstimator::calculate_sectional_density(weight_grains, caliber_in),
        drop = f.drop,
        transition_curve = f.transition_curve
    )
    .into())
}

#[extendr]
fn rust_cluster_bc_predict(
    caliber_in: f64,
    weight_grains: f64,
    bc: f64,
    drag_model: &str,
    velocity_fps: Nullable<f64>,
) -> Result<Robj> {
    let dm = parse_drag_model(drag_model)?;
    let c = ClusterBCDegradation::new();
    let cluster_id = c.predict_cluster_for_drag_model(caliber_in, weight_grains, bc, dm);
    let cluster_name = c.get_cluster_name(cluster_id);
    let vel = opt_f64(velocity_fps);
    let corrected = vel.map(|v| {
        c.apply_correction_for_drag_model(bc, caliber_in, weight_grains, v, dm)
    });
    // The velocity ladders are G7-derived; the engine leaves any other BC unchanged (MBA-1179),
    // so the multiplier actually applied to it is 1.
    let mult = vel.map(|v| {
        if dm == ballistics_engine::DragModel::G7 {
            c.get_bc_multiplier(v, cluster_id)
        } else {
            1.0
        }
    });
    Ok(list!(
        cluster_id = cluster_id as i32,
        cluster_name = cluster_name,
        multiplier = opt_f64_to_robj(mult),
        corrected_bc = opt_f64_to_robj(corrected)
    )
    .into())
}

#[extendr]
fn rust_bc5d_caliber_to_key(caliber_in: f64) -> i32 {
    bc_table_5d::caliber_to_key(caliber_in)
}

extendr_module! {
    mod mod_drag_bc;
    impl DragTableHandle;
    impl BcTableHandle;
    impl Bc5dTableHandle;
    impl Bc5dManagerHandle;
    fn rust_drag_coefficient;
    fn rust_drag_coefficient_full;
    fn rust_reference_drag_table;
    fn rust_format_reference_drag_curve;
    fn rust_parse_drg;
    fn rust_looks_like_drg;
    fn rust_transonic_drag_rise;
    fn rust_transonic_correction;
    fn rust_resolve_projectile_shape;
    fn rust_apply_reynolds_correction;
    fn rust_get_default_form_factor;
    fn rust_apply_form_factor_to_drag;
    fn rust_convert_bc_at_mach;
    fn rust_convert_bc_at_velocity;
    fn rust_convert_bc_segments;
    fn rust_recommend_bc_family;
    fn rust_analyze_bc_segments;
    fn rust_estimate_bc_segments;
    fn rust_identify_bullet_type;
    fn rust_cluster_bc_predict;
    fn rust_bc5d_caliber_to_key;
}
