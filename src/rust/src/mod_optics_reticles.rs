use crate::convert::*;
use ballistics_engine::adjustment::{self, AdjustmentUnit, ClickBase, ClickValue};
use ballistics_engine::optic::{self, AngularCorrection, OpticProfile, Preferences};
use ballistics_engine::reticle::{self, ReticleDescription, ReticleFormat};
use ballistics_engine::reticle_catalog;
use ballistics_engine::reticle_document_import;
use ballistics_engine::reticle_import;
use extendr_api::prelude::*;
use extendr_api::Result;

pub fn parse_adjustment_unit(s: &str) -> Result<AdjustmentUnit> {
    match s.trim().to_ascii_lowercase().as_str() {
        "mil" | "mrad" => Ok(AdjustmentUnit::Mil),
        "moa" => Ok(AdjustmentUnit::Moa),
        "smoa" => Ok(AdjustmentUnit::Smoa),
        "iphy" => Ok(AdjustmentUnit::Iphy),
        "clicks" | "click" => Ok(AdjustmentUnit::Clicks),
        other => Err(err_msg(format!(
            "Unknown adjustment unit '{other}'. Valid values: 'mil', 'moa', 'smoa', 'iphy', 'clicks'"
        ))),
    }
}

fn parse_click_base(s: &str) -> Result<ClickBase> {
    match s.trim().to_ascii_lowercase().as_str() {
        "mil" | "mrad" => Ok(ClickBase::Mil),
        "moa" => Ok(ClickBase::Moa),
        "smoa" => Ok(ClickBase::Smoa),
        other => Err(err_msg(format!(
            "Unknown click base '{other}'. Valid values: 'mil', 'moa', 'smoa'"
        ))),
    }
}

fn parse_reticle_format(s: &str) -> Result<ReticleFormat> {
    match s.trim().to_ascii_lowercase().as_str() {
        "table" => Ok(ReticleFormat::Table),
        "json" => Ok(ReticleFormat::Json),
        other => Err(err_msg(format!(
            "Unknown reticle format '{other}'. Valid values: 'table', 'json'"
        ))),
    }
}

// --- Adjustments ---

#[extendr]
fn rust_adjustment_factor(base: &str) -> Result<f64> {
    Ok(adjustment::adjustment_factor(parse_click_base(base)?))
}

#[extendr]
fn rust_parse_click_value(spec: &str) -> Result<Robj> {
    let cv = adjustment::parse_click_value(spec).map_err(err_msg)?;
    Ok(list!(
        size = cv.size,
        base = match cv.base {
            ClickBase::Mil => "mil",
            ClickBase::Moa => "moa",
            ClickBase::Smoa => "smoa",
        },
        size_mil = adjustment::click_size_mil(&cv)
    )
    .into())
}

#[extendr]
fn rust_quantize_angle(angle: f64, click_spec: &str) -> Result<Robj> {
    let cv = adjustment::parse_click_value(click_spec).map_err(err_msg)?;
    let q = adjustment::quantize_angle(angle, &cv);
    Ok(list!(clicks = q.clicks as f64, residual = q.residual).into())
}

#[extendr]
fn rust_clicks_for(drop_yd: f64, range_yd: f64, click_spec: &str) -> Result<f64> {
    let cv = adjustment::parse_click_value(click_spec).map_err(err_msg)?;
    Ok(adjustment::clicks_for(drop_yd, range_yd, &cv) as f64)
}

#[extendr]
fn rust_drop_to_adjustment(drop_yd: Doubles, range_yd: Doubles, unit: &str) -> Result<Doubles> {
    let u = parse_adjustment_unit(unit)?;
    let n = drop_yd.len().max(range_yd.len());
    if (drop_yd.len() != 1 && drop_yd.len() != n) || (range_yd.len() != 1 && range_yd.len() != n) {
        return Err(err_msg("'drop_yd' and 'range_yd' must be length 1 or equal"));
    }
    let mut out = Vec::with_capacity(n);
    for i in 0..n {
        let d = drop_yd[i % drop_yd.len()];
        let r_val = range_yd[i % range_yd.len()];
        if d.is_na() || r_val.is_na() {
            out.push(Rfloat::na());
        } else {
            out.push(Rfloat::from(adjustment::drop_to_adjustment(
                d.0,
                r_val.0,
                u,
            )));
        }
    }
    Ok(Doubles::from_values(out))
}

#[extendr]
fn rust_adjustment_display(
    drop_yd: f64,
    range_yd: f64,
    unit: &str,
    click_spec: Nullable<String>,
    bias_mil: f64,
    cf: f64,
) -> Result<Robj> {
    let u = parse_adjustment_unit(unit)?;
    // As the CLI: a click size goes with the clicks unit only, and the clicks unit needs one.
    // The engine quantizes into whole clicks whenever a click size is present (whatever the
    // unit), and returns MIL for clicks without one, so either mismatch mislabels the value.
    let click: Option<ClickValue> = match (u, opt_string(click_spec)) {
        (AdjustmentUnit::Clicks, Some(s)) => {
            Some(adjustment::parse_click_value(&s).map_err(err_msg)?)
        }
        (AdjustmentUnit::Clicks, None) => {
            return Err(err_msg(
                "unit = \"clicks\" needs click_spec, the turret graduation (e.g. \"0.1mil\")",
            ))
        }
        // MIL / MOA output: the CLI passes no click size, so the value is never quantized.
        (_, _) => None,
    };
    let disp = adjustment::adjustment_display(drop_yd, range_yd, u, click, bias_mil, cf);
    let q_robj = match disp.quantized {
        Some(q) => list!(clicks = q.clicks as f64, residual = q.residual).into(),
        None => nil_value(),
    };
    Ok(list!(
        value = disp.value,
        unit_label = adjustment::adjustment_unit_label(u),
        quantized = q_robj
    )
    .into())
}

#[extendr]
fn rust_tracking_cf_in_range(value: f64) -> bool {
    adjustment::tracking_cf_in_range(value)
}

#[extendr]
fn rust_zero_banner_dial_values(angle_deg: f64, angle_rad: f64, elevation_cf: f64) -> Robj {
    let (moa, mil) = adjustment::zero_banner_dial_values(angle_deg, angle_rad, elevation_cf);
    list!(moa = moa, mil = mil).into()
}

// --- Optics & Engagement Planning ---

#[extendr]
fn rust_optic_validate(optic: Robj) -> Result<bool> {
    let prof: OpticProfile = from_robj_json(&optic)?;
    prof.validate().map_err(|e| err_msg(e.to_string()))?;
    Ok(true)
}

#[extendr]
fn rust_optic_revolution_annotation(clicks_from_zero: f64, clicks_per_rev: f64) -> Result<Robj> {
    let c = f64_to_i64(clicks_from_zero, "clicks_from_zero")?;
    let cpr = f64_to_u64(clicks_per_rev, "clicks_per_rev")? as u32;
    match optic::revolution_annotation(c, cpr) {
        Some((rev, rem)) => Ok(list!(revolution = rev as i32, remainder_clicks = rem as i32).into()),
        None => Ok(nil_value()),
    }
}

#[extendr]
fn rust_plan_corrections(
    correction: Robj,
    optic: Robj,
    range_m: f64,
    elevation_cf: f64,
    windage_cf: f64,
    preferences: Robj,
) -> Result<Robj> {
    let corr: AngularCorrection = from_robj_json(&correction)?;
    let prof: OpticProfile = from_robj_json(&optic)?;
    let prefs: Preferences = if preferences.is_null() {
        Preferences::default()
    } else {
        from_robj_json(&preferences)?
    };
    let report =
        optic::plan_corrections(corr, &prof, range_m, elevation_cf, windage_cf, &prefs)
            .map_err(|e| err_msg(e.to_string()))?;
    to_robj_json(&report)
}

// --- Reticles & Importers ---

#[extendr]
fn rust_reticle_catalog() -> Result<Robj> {
    let entries = reticle_catalog::catalog();
    let n = entries.len();
    make_data_frame(
        vec![
            ("id", r!(entries.iter().map(|e| e.id).collect::<Vec<_>>())),
            ("display_name", r!(entries.iter().map(|e| e.display_name).collect::<Vec<_>>())),
            ("source", r!(entries.iter().map(|e| e.source).collect::<Vec<_>>())),
            ("notes", r!(entries.iter().map(|e| e.notes).collect::<Vec<_>>())),
        ],
        n,
    )
}

#[extendr]
fn rust_reticle_by_id(id: &str) -> Result<Robj> {
    match reticle_catalog::by_id(id) {
        Some(Ok(desc)) => to_robj_json(&desc),
        Some(Err(e)) => Err(err_msg(e.to_string())),
        None => Err(err_msg(format!("Unknown reticle catalog id '{id}'"))),
    }
}

#[extendr]
fn rust_reticle_mil_dot(dots_per_side: f64) -> Result<Robj> {
    let n = f64_to_usize(dots_per_side, "dots_per_side")?;
    let desc = reticle_catalog::mil_dot(n).map_err(|e| err_msg(e.to_string()))?;
    to_robj_json(&desc)
}

#[extendr]
fn rust_reticle_mil_grid(spacing_mil: f64, extent_mil: f64) -> Result<Robj> {
    let desc =
        ReticleDescription::mil_grid(spacing_mil, extent_mil).map_err(|e| err_msg(e.to_string()))?;
    to_robj_json(&desc)
}

#[extendr]
fn rust_reticle_tree(rows: f64, row_spacing_mil: f64, spread_step_mil: f64) -> Result<Robj> {
    let r_cnt = f64_to_usize(rows, "rows")?;
    let desc = ReticleDescription::tree(r_cnt, row_spacing_mil, spread_step_mil)
        .map_err(|e| err_msg(e.to_string()))?;
    to_robj_json(&desc)
}

#[extendr]
fn rust_reticle_bdc_from_drops(drops: Robj) -> Result<Robj> {
    let pairs = robj_to_f64_pairs(&drops, "drops")?;
    let desc = ReticleDescription::bdc_from_drops(&pairs).map_err(|e| err_msg(e.to_string()))?;
    to_robj_json(&desc)
}

#[extendr]
fn rust_reticle_validate(reticle: Robj) -> Result<bool> {
    let desc: ReticleDescription = from_robj_json(&reticle)?;
    desc.validate().map_err(|e| err_msg(e.to_string()))?;
    Ok(true)
}

#[extendr]
fn rust_reticle_scaled_marks(reticle: Robj, magnification: f64) -> Result<Robj> {
    let desc: ReticleDescription = from_robj_json(&reticle)?;
    let marks = desc
        .scaled_marks(magnification)
        .map_err(|e| err_msg(e.to_string()))?;
    let n = marks.len();
    make_data_frame(
        vec![
            ("down_mil", r!(marks.iter().map(|m| m.down_mil).collect::<Vec<_>>())),
            ("right_mil", r!(marks.iter().map(|m| m.right_mil).collect::<Vec<_>>())),
            ("kind", r!(desc.marks.iter().map(|m| m.kind.as_str()).collect::<Vec<_>>())),
            ("label", r!(desc.marks.iter().map(|m| m.label.as_deref().unwrap_or("")).collect::<Vec<_>>())),
        ],
        n,
    )
}

#[extendr]
fn rust_hold_point_in_reticle(
    drop_mil: f64,
    wind_mil: f64,
    magnification: f64,
    reticle: Robj,
    format: Nullable<String>,
) -> Result<Robj> {
    let desc: ReticleDescription = from_robj_json(&reticle)?;
    let hold = reticle::hold_point_in_reticle(drop_mil, wind_mil, magnification, &desc)
        .map_err(|e| err_msg(e.to_string()))?;
    if let Some(fmt_str) = opt_string(format) {
        let fmt = parse_reticle_format(&fmt_str)?;
        return Ok(r!(reticle::format_reticle_hold(
            &hold,
            &desc,
            magnification,
            fmt
        )));
    }
    to_robj_json(&hold)
}

#[extendr]
fn rust_format_reticle_description(reticle: Robj, format: &str) -> Result<String> {
    let desc: ReticleDescription = from_robj_json(&reticle)?;
    let fmt = parse_reticle_format(format)?;
    Ok(reticle::format_reticle_description(&desc, fmt))
}

#[extendr]
fn rust_import_ventum_reticle(json: &str) -> Result<Robj> {
    let (desc, report) =
        reticle_import::import_ventum_reticle_with_report(json).map_err(|e| err_msg(e.to_string()))?;
    let dropped_df = make_data_frame(
        vec![
            ("element_type", r!(report.dropped_element_types.iter().map(|(k, _)| k.as_str()).collect::<Vec<_>>())),
            ("count", r!(report.dropped_element_types.iter().map(|(_, c)| *c as i32).collect::<Vec<_>>())),
        ],
        report.dropped_element_types.len(),
    )?;
    Ok(list!(
        reticle = to_robj_json(&desc)?,
        report = list!(
            is_empty = report.is_empty(),
            tally = report.tally(),
            dropped_element_types = dropped_df
        )
    )
    .into())
}

#[extendr]
fn rust_import_reticle_document(xml: &str) -> Result<Robj> {
    let (desc, report) = reticle_document_import::import_reticle_document_with_report(xml)
        .map_err(|e| err_msg(e.to_string()))?;
    let dropped_df = make_data_frame(
        vec![
            ("tag", r!(report.dropped_element_tags.iter().map(|(k, _)| k.as_str()).collect::<Vec<_>>())),
            ("count", r!(report.dropped_element_tags.iter().map(|(_, c)| *c as i32).collect::<Vec<_>>())),
        ],
        report.dropped_element_tags.len(),
    )?;
    let canvas_robj = match report.canvas_mil {
        Some((w, h)) => list!(width_mil = w, height_mil = h).into(),
        None => nil_value(),
    };
    let zero_robj = match report.zero_in_canvas_mil {
        Some((x, y)) => list!(x_mil = x, y_mil = y).into(),
        None => nil_value(),
    };
    Ok(list!(
        reticle = to_robj_json(&desc)?,
        report = list!(
            drawing_elements_dropped = report.drawing_elements_dropped as i32,
            dropped_element_tags = dropped_df,
            canvas_mil = canvas_robj,
            zero_in_canvas_mil = zero_robj
        )
    )
    .into())
}

extendr_module! {
    mod mod_optics_reticles;
    fn rust_adjustment_factor;
    fn rust_parse_click_value;
    fn rust_quantize_angle;
    fn rust_clicks_for;
    fn rust_drop_to_adjustment;
    fn rust_adjustment_display;
    fn rust_tracking_cf_in_range;
    fn rust_zero_banner_dial_values;
    fn rust_optic_validate;
    fn rust_optic_revolution_annotation;
    fn rust_plan_corrections;
    fn rust_reticle_catalog;
    fn rust_reticle_by_id;
    fn rust_reticle_mil_dot;
    fn rust_reticle_mil_grid;
    fn rust_reticle_tree;
    fn rust_reticle_bdc_from_drops;
    fn rust_reticle_validate;
    fn rust_reticle_scaled_marks;
    fn rust_hold_point_in_reticle;
    fn rust_format_reticle_description;
    fn rust_import_ventum_reticle;
    fn rust_import_reticle_document;
}
