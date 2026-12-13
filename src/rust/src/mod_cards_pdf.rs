use crate::convert::*;
use crate::mappers::*;
use crate::mod_optics_reticles::parse_adjustment_unit;
use ballistics_engine::adjustment::{self, AdjustmentUnit, ClickValue};
use ballistics_engine::atmosphere::StationAtmospherePresence;
use ballistics_engine::cli_api::{AtmosphericConditions, BcReferenceStandard};
use ballistics_engine::card::{
    self, AdaptiveBudget, AdaptiveRequest, CardAdjustmentUnit, CardRow,
};
use ballistics_engine::card_service::{self, CardRequestV1, StoredCardV1};
use ballistics_engine::hold_curve::{
    HoldCurve, HoldCurveLoad, HoldPoint, LoadDrag, MarkToRangeOutcome,
};
use ballistics_engine::pdf_dope_card::{self, DopeCardConfig, FontSizePreset, RangeUnit};
use ballistics_engine::terminal_commands::{
    self, CommandFormat, CompareLoad, CompareRequest, FlownStation, StabilityRequest,
    UnitConverter,
};
use ballistics_engine::truing_dsf::{DsfPoint, DsfTable};
use ballistics_engine::terminal_plot::{self, AsciiCanvas, BrailleCanvas, CanvasStyle};
use extendr_api::prelude::*;
use extendr_api::Result;

fn hold_point_to_robj(p: &HoldPoint) -> Robj {
    list!(
        range_m = p.range_m,
        drop_mil = p.drop_mil,
        wind_mil = p.wind_mil,
        velocity_mps = p.velocity_mps,
        energy_j = p.energy_j,
        time_s = p.time_s
    )
    .into()
}

fn parse_hold_curve_load(robj: &Robj) -> Result<HoldCurveLoad> {
    let m = robj_to_named_map(robj)?;
    // Presence from the keys the values are read from (the documented `temperature_c` /
    // `pressure_hpa` and their aliases): a typed reading flies as typed at altitude.
    let typed_temperature_c = get_f64(&m, "temperature_c")?.or(get_f64(&m, "temperature")?);
    let typed_pressure_hpa = get_f64(&m, "pressure_hpa")?.or(get_f64(&m, "pressure")?);
    let presence = StationAtmospherePresence::new(
        get_bool(&m, "temperature_supplied")?.unwrap_or(typed_temperature_c.is_some()),
        get_bool(&m, "pressure_supplied")?.unwrap_or(typed_pressure_hpa.is_some()),
    );
    Ok(HoldCurveLoad {
        velocity_mps: get_f64(&m, "velocity_mps")?
            .or(get_f64(&m, "muzzle_velocity")?)
            .unwrap_or(800.0),
        bc: get_f64(&m, "bc")?.or(get_f64(&m, "bc_value")?).unwrap_or(0.5),
        mass_kg: get_f64(&m, "mass_kg")?
            .or(get_f64(&m, "bullet_mass")?)
            .unwrap_or(0.010886),
        diameter_m: get_f64(&m, "diameter_m")?
            .or(get_f64(&m, "bullet_diameter")?)
            .unwrap_or(0.00782),
        drag_model: match get_string(&m, "drag_model")?.or(get_string(&m, "bc_type")?) {
            Some(s) => parse_drag_model(&s)?,
            None => ballistics_engine::DragModel::G7,
        },
        // The CLI's metric default sight height, 50 mm (2 in imperial).
        sight_height_m: get_f64(&m, "sight_height_m")?
            .or(get_f64(&m, "sight_height")?)
            .unwrap_or(0.05),
        zero_distance_m: get_f64(&m, "zero_distance_m")?.unwrap_or(100.0),
        temperature_c: typed_temperature_c.unwrap_or(15.0),
        pressure_hpa: typed_pressure_hpa.unwrap_or(1013.25),
        humidity: get_f64(&m, "humidity")?
            .or(get_f64(&m, "humidity_percent")?)
            .unwrap_or(50.0),
        altitude_m: get_f64(&m, "altitude_m")?
            .or(get_f64(&m, "altitude")?)
            .unwrap_or(0.0),
        wind_speed_mps: get_f64(&m, "wind_speed_mps")?.unwrap_or(0.0),
        wind_direction_deg: get_f64(&m, "wind_direction_deg")?.unwrap_or(90.0),
        station_presence: presence,
    })
}

/// Opaque handle around `ballistics_engine::hold_curve::HoldCurve`.
#[extendr]
pub struct HoldCurveHandle {
    inner: HoldCurve,
}

#[extendr]
impl HoldCurveHandle {
    pub fn solve(load: Robj, max_range_m: f64) -> Result<Self> {
        let l = parse_hold_curve_load(&load)?;
        let inner = HoldCurve::solve(&l, max_range_m).map_err(|e| err_msg(e.to_string()))?;
        Ok(Self { inner })
    }

    pub fn max_sampled_range_m(&self) -> f64 {
        self.inner.max_sampled_range_m()
    }

    pub fn reach_m(&self) -> f64 {
        self.inner.reach_m()
    }

    pub fn far_zero_range_m(&self) -> f64 {
        self.inner.far_zero_range_m()
    }

    pub fn sample_ranges_m(&self) -> Vec<f64> {
        self.inner.sample_ranges_m()
    }

    pub fn at_range(&self, range_m: f64) -> Robj {
        match self.inner.at_range(range_m) {
            Some(p) => hold_point_to_robj(&p),
            None => nil_value(),
        }
    }

    pub fn range_for_angular_drop_mil(&self, drop_mil: f64) -> Robj {
        match self.inner.range_for_angular_drop_mil(drop_mil) {
            MarkToRangeOutcome::Reached(pt) => {
                list!(status = "reached", point = hold_point_to_robj(&pt)).into()
            }
            MarkToRangeOutcome::InsideZero { far_zero_range_m } => {
                list!(status = "inside_zero", far_zero_range_m = far_zero_range_m).into()
            }
            MarkToRangeOutcome::BeyondSearch {
                max_range_m,
                max_drop_mil,
            } => list!(
                status = "beyond_search",
                max_range_m = max_range_m,
                max_drop_mil = max_drop_mil
            )
            .into(),
        }
    }

    pub fn adaptive_card(
        &self,
        start_m: f64,
        end_m: f64,
        anchors_m: Doubles,
        elevation_budget: f64,
        windage_budget: f64,
        max_rows: f64,
        unit: &str,
        elevation_click: Nullable<String>,
        windage_click: Nullable<String>,
        elevation_cf: f64,
        windage_cf: f64,
        bias_mil: f64,
    ) -> Result<Robj> {
        let max_r = f64_to_usize(max_rows, "max_rows")?;
        let anchors: Vec<f64> = anchors_m
            .iter()
            .filter(|x| !x.is_na())
            .map(|x| x.0)
            .collect();
        let card_unit = match unit.trim().to_ascii_lowercase().as_str() {
            "mil" | "mrad" => CardAdjustmentUnit::Mil,
            "moa" => CardAdjustmentUnit::Moa,
            other => {
                return Err(err_msg(format!(
                    "Adaptive card unit must be 'mil' or 'moa' (got '{other}')"
                )))
            }
        };
        let click_pair: Option<(ClickValue, ClickValue)> =
            match (opt_string(elevation_click), opt_string(windage_click)) {
                (Some(ec), Some(wc)) => Some((
                    adjustment::parse_click_value(&ec).map_err(err_msg)?,
                    adjustment::parse_click_value(&wc).map_err(err_msg)?,
                )),
                (Some(ec), None) => {
                    let c = adjustment::parse_click_value(&ec).map_err(err_msg)?;
                    Some((c, c))
                }
                (None, Some(wc)) => {
                    let c = adjustment::parse_click_value(&wc).map_err(err_msg)?;
                    Some((c, c))
                }
                (None, None) => None,
            };
        let click_refs = click_pair.as_ref().map(|(e, w)| (e, w));
        let req = AdaptiveRequest {
            domain_m: (start_m, end_m),
            anchors_m: anchors,
            budget: AdaptiveBudget {
                elevation: elevation_budget,
                windage: windage_budget,
            },
            max_rows: max_r,
            click: click_refs,
            elevation_cf,
            windage_cf,
            bias_mil,
        };
        let report =
            card::adaptive_card(&self.inner, &req, card_unit).map_err(|e| err_msg(e.to_string()))?;
        to_robj_json(&report)
    }
}

/// Opaque handle around terminal plot canvas (`BrailleCanvas` or `AsciiCanvas`).
#[extendr]
#[derive(Debug)]
pub struct TerminalCanvasHandle {
    braille: Option<BrailleCanvas>,
    ascii: Option<AsciiCanvas>,
}

#[extendr]
impl TerminalCanvasHandle {
    pub fn new(width_cells: f64, height_cells: f64, style: &str) -> Result<Self> {
        let w = f64_to_usize(width_cells, "width_cells")?;
        let h = f64_to_usize(height_cells, "height_cells")?;
        match style.trim().to_ascii_lowercase().as_str() {
            "braille" => Ok(Self {
                braille: Some(BrailleCanvas::new(w, h)),
                ascii: None,
            }),
            "ascii" => Ok(Self {
                braille: None,
                ascii: Some(AsciiCanvas::new(w, h)),
            }),
            other => Err(err_msg(format!(
                "Unknown canvas style '{other}'. Valid: 'braille', 'ascii'"
            ))),
        }
    }

    pub fn width_dots(&self) -> f64 {
        if let Some(c) = &self.braille {
            c.width_dots() as f64
        } else {
            self.ascii.as_ref().unwrap().width_dots() as f64
        }
    }

    pub fn height_dots(&self) -> f64 {
        if let Some(c) = &self.braille {
            c.height_dots() as f64
        } else {
            self.ascii.as_ref().unwrap().height_dots() as f64
        }
    }

    pub fn set(&mut self, x: f64, y: f64) -> Result<()> {
        let xi = f64_to_usize(x, "x")?;
        let yi = f64_to_usize(y, "y")?;
        if let Some(c) = &mut self.braille {
            c.set(xi, yi);
        } else if let Some(c) = &mut self.ascii {
            c.set(xi, yi);
        }
        Ok(())
    }

    pub fn render(&self) -> String {
        if let Some(c) = &self.braille {
            c.render()
        } else {
            self.ascii.as_ref().unwrap().render()
        }
    }
}

#[extendr]
fn rust_render_chart(
    series: Robj,
    width_cells: f64,
    height_cells: f64,
    style: &str,
) -> Result<String> {
    let w = f64_to_usize(width_cells, "width_cells")?;
    let h = f64_to_usize(height_cells, "height_cells")?;
    let st = match style.trim().to_ascii_lowercase().as_str() {
        "braille" => CanvasStyle::Braille,
        "ascii" => CanvasStyle::Ascii,
        other => return Err(err_msg(format!("Unknown chart style '{other}'"))),
    };
    let list: List = series
        .try_into()
        .map_err(|_| err_msg("series must be a named list of 2-column data.frames/matrices"))?;
    let mut owned: Vec<(String, Vec<(f64, f64)>)> = Vec::with_capacity(list.len());
    for (k, v) in list.iter() {
        let pts = robj_to_f64_pairs(&v, k)?;
        owned.push((k.to_string(), pts));
    }
    let refs: Vec<(&str, &[(f64, f64)])> = owned
        .iter()
        .map(|(k, v)| (k.as_str(), v.as_slice()))
        .collect();
    Ok(terminal_plot::render_chart(&refs, w, h, st))
}

// --- Card Services (v1) ---

#[extendr]
fn rust_come_ups_v1(request: Robj) -> Result<Robj> {
    let req: CardRequestV1 = from_robj_json(&request)?;
    let resp = card_service::come_ups_v1(&req).map_err(|e| err_msg(e.to_string()))?;
    to_robj_json(&resp)
}

#[extendr]
fn rust_range_table_v1(request: Robj) -> Result<Robj> {
    let req: CardRequestV1 = from_robj_json(&request)?;
    let resp = card_service::range_table_v1(&req).map_err(|e| err_msg(e.to_string()))?;
    to_robj_json(&resp)
}

#[extendr]
fn rust_wind_card_v1(request: Robj) -> Result<Robj> {
    let req: CardRequestV1 = from_robj_json(&request)?;
    let resp = card_service::wind_card_v1(&req).map_err(|e| err_msg(e.to_string()))?;
    to_robj_json(&resp)
}

#[extendr]
fn rust_pdf_card_v1(request: Robj, stored_card: Robj) -> Result<Robj> {
    let req: CardRequestV1 = from_robj_json(&request)?;
    let stored: Option<StoredCardV1> = if stored_card.is_null() {
        None
    } else {
        Some(from_robj_json(&stored_card)?)
    };
    let pdf = card_service::pdf_card_v1(&req, stored.as_ref()).map_err(|e| err_msg(e.to_string()))?;
    let trunc = match &pdf.truncation {
        Some(t) => to_robj_json(t)?,
        None => nil_value(),
    };
    Ok(list!(
        pdf_bytes = bytes_to_robj(&pdf.pdf_bytes),
        page_count = pdf.page_count as i32,
        row_count = pdf.row_count as i32,
        source = pdf.source.as_str(),
        unprintable_title_chars = pdf.unprintable_title_chars,
        truncation = trunc
    )
    .into())
}

// --- Direct PDF Dope Card ---

fn parse_card_rows(robj: &Robj) -> Result<Vec<CardRow>> {
    if robj.inherits("data.frame") && robj.is_list() {
        let m = robj_to_named_map(robj)?;
        let ranges = get_vec_f64(
            m.get("range").ok_or_else(|| err_msg("rows data.frame requires 'range'"))?,
            "range",
        )?;
        let n = ranges.len();
        let opt_col = |name: &str| -> Result<Option<Vec<f64>>> {
            match m.get(name) {
                Some(v) if !v.is_null() => Ok(Some(get_vec_f64(v, name)?)),
                _ => Ok(None),
            }
        };
        let drop_linear = opt_col("drop_linear")?;
        let drop_adj = opt_col("drop_adj")?;
        let come_up = opt_col("come_up")?;
        let wind_linear = opt_col("wind_linear")?;
        let wind_adj = opt_col("wind_adj")?;
        let velocity = opt_col("velocity")?;
        let energy = opt_col("energy")?;
        let time = opt_col("time")?;
        let lead_adj = opt_col("lead_adj")?;
        let mut out = Vec::with_capacity(n);
        for i in 0..n {
            let at = |c: &Option<Vec<f64>>| {
                c.as_ref().and_then(|v| {
                    let x = v[i];
                    if x.is_nan() { None } else { Some(x) }
                })
            };
            out.push(CardRow {
                range: ranges[i],
                drop_linear: at(&drop_linear),
                drop_adj: at(&drop_adj),
                come_up: at(&come_up),
                wind_linear: at(&wind_linear),
                wind_adj: at(&wind_adj),
                velocity: at(&velocity),
                energy: at(&energy),
                time: at(&time),
                lead_adj: at(&lead_adj),
                wind_columns: vec![],
            });
        }
        return Ok(out);
    }
    if robj.is_list() {
        let list: List = robj.clone().try_into()?;
        let mut out = Vec::with_capacity(list.len());
        for item in list.values() {
            let m = robj_to_named_map(&item)?;
            let wind_columns = match m.get("wind_columns") {
                Some(v) if !v.is_null() => get_vec_f64(v, "wind_columns")?,
                _ => vec![],
            };
            out.push(CardRow {
                range: get_f64(&m, "range")?.ok_or_else(|| err_msg("row requires 'range'"))?,
                drop_linear: get_f64(&m, "drop_linear")?,
                drop_adj: get_f64(&m, "drop_adj")?,
                come_up: get_f64(&m, "come_up")?,
                wind_linear: get_f64(&m, "wind_linear")?,
                wind_adj: get_f64(&m, "wind_adj")?,
                velocity: get_f64(&m, "velocity")?,
                energy: get_f64(&m, "energy")?,
                time: get_f64(&m, "time")?,
                lead_adj: get_f64(&m, "lead_adj")?,
                wind_columns,
            });
        }
        return Ok(out);
    }
    Err(err_msg("rows must be a data.frame or list of CardRow objects"))
}

#[extendr]
fn rust_generate_dope_card_pdf(config: Robj, rows: Robj, range_unit: &str) -> Result<Robj> {
    let m = robj_to_named_map(&config)?;
    let font_scale = if let Some(preset) = get_string(&m, "font_preset")? {
        FontSizePreset::from_str(&preset)
            .ok_or_else(|| err_msg(format!("Unknown font preset '{preset}'. Valid: 'small', 'medium', 'large'")))?
            .scale()
    } else {
        get_f64(&m, "font_scale")?.unwrap_or(1.0) as f32
    };
    // The header's air must describe one atmosphere: a pressure given in one unit is restated
    // in the other, and an omitted density altitude is derived from that air (the engine's
    // `HeaderAtmosphere::new`), not left at 0 ft beside non-standard readings. The engine's
    // exact inch of mercury, and its standard pressure when neither is given (0.53.0; it was
    // 33.8639 hPa and 29.92 inHg, so standard air read a density altitude of 1 ft).
    use ballistics_engine::constants::{HPA_PER_INHG, STANDARD_PRESSURE_HPA, STANDARD_PRESSURE_INHG};
    let temperature_f = get_f64(&m, "temperature_f")?.unwrap_or(59.0);
    let (pressure_inhg, pressure_hpa) =
        match (get_f64(&m, "pressure_inhg")?, get_f64(&m, "pressure_hpa")?) {
            (Some(i), Some(h)) => (i, h),
            (Some(i), None) => (i, i * HPA_PER_INHG),
            (None, Some(h)) => (h / HPA_PER_INHG, h),
            (None, None) => (STANDARD_PRESSURE_INHG, STANDARD_PRESSURE_HPA),
        };
    let density_altitude_ft = match get_f64(&m, "density_altitude_ft")? {
        Some(da) => da,
        None => {
            pdf_dope_card::HeaderAtmosphere::new(temperature_f, pressure_inhg, pressure_hpa)
                .density_altitude_ft
        }
    };
    let cfg = DopeCardConfig {
        rifle_name: get_string(&m, "rifle_name")?.unwrap_or_else(|| "Rifle".into()),
        location: get_string(&m, "location")?.unwrap_or_default(),
        density_altitude_ft,
        pressure_inhg,
        pressure_hpa,
        temperature_f,
        altitude_ft: get_f64(&m, "altitude_ft")?.unwrap_or(0.0),
        wind_speed_mph: get_f64(&m, "wind_speed_mph")?.unwrap_or(0.0),
        target_speed_mph: get_f64(&m, "target_speed_mph")?.unwrap_or(0.0),
        solver_mode: get_string(&m, "solver_mode")?.unwrap_or_else(|| "RK4".into()),
        powder: get_string(&m, "powder")?.unwrap_or_default(),
        bullet: get_string(&m, "bullet")?.unwrap_or_default(),
        weight_gr: get_f64(&m, "weight_gr")?.unwrap_or(168.0),
        bc: get_f64(&m, "bc")?.unwrap_or(0.5),
        drag_model: get_string(&m, "drag_model")?.unwrap_or_else(|| "G7".into()),
        bc_label: get_string(&m, "bc_label")?.unwrap_or_default(),
        velocity_fps: get_f64(&m, "velocity_fps")?.unwrap_or(2650.0),
        font_scale,
        bold_data: get_bool(&m, "bold_data")?.unwrap_or(false),
        elevation_unit_label: get_string(&m, "elevation_unit_label")?
            .unwrap_or_else(|| "MIL".into()),
        windage_unit_label: get_string(&m, "windage_unit_label")?
            .unwrap_or_else(|| "MIL".into()),
        // The engine's own version (this glue crate's is the R package's).
        engine_version: match get_string(&m, "engine_version")? {
            Some(v) => v,
            None => crate::mod_profiles_utilities::engine_version_string()?,
        },
        table_version: get_string(&m, "table_version")?.unwrap_or_default(),
        truncation_note: get_string(&m, "truncation_note")?.unwrap_or_default(),
    };
    let parsed_rows = parse_card_rows(&rows)?;
    let ru = match range_unit.trim().to_ascii_lowercase().as_str() {
        "yards" | "yd" | "imperial" => RangeUnit::Yards,
        "meters" | "metres" | "m" | "metric" => RangeUnit::Meters,
        other => {
            return Err(err_msg(format!(
                "Unknown range_unit '{other}'. Valid: 'yards', 'meters'"
            )))
        }
    };
    let pdf_bytes = pdf_dope_card::generate_dope_card_pdf(&cfg, &parsed_rows, ru)
        .map_err(|e| err_msg(e.to_string()))?;
    Ok(bytes_to_robj(&pdf_bytes))
}

#[extendr]
fn rust_dope_card_layout_info(row_count: f64, font_scale: f64) -> Result<Robj> {
    let rc = f64_to_usize(row_count, "row_count")?;
    let fs = font_scale as f32;
    Ok(list!(
        rows_per_page = pdf_dope_card::dope_card_rows_per_page(fs) as i32,
        page_count = pdf_dope_card::dope_card_page_count(rc, fs) as i32
    )
    .into())
}

#[extendr]
fn rust_pdf_ladder_bc_label(
    drag_model: &str,
    band_bcs: Doubles,
    fallback_bc: f64,
    interior_gap: bool,
) -> String {
    let bcs: Vec<f64> = band_bcs.iter().filter(|x| !x.is_na()).map(|x| x.0).collect();
    pdf_dope_card::ladder_bc_label(drag_model, &bcs, fallback_bc, interior_gap)
}

// --- Terminal commands: compare, stability, UnitConverter, command catalog ---

/// The CLI's note when `use_bc_segments` asks the solver's BC-schedule estimator, which reads
/// G1 and G7 only, to estimate a schedule for another drag model: it is estimated as G1.
fn estimator_coercion_note(load: &str, model: ballistics_engine::DragModel) -> Option<String> {
    use ballistics_engine::DragModel;
    match model {
        DragModel::G1 | DragModel::G7 => None,
        other => Some(format!(
            "load '{load}': the use_bc_segments estimator supports G1/G7 only; treating drag \
             model '{other}' as G1"
        )),
    }
}

#[extendr]
fn rust_terminal_compare(
    loads: Robj,
    zero_distance: f64,
    start: f64,
    end: f64,
    step: f64,
    wind_speed: f64,
    wind_direction: f64,
    adjustment_unit: &str,
    windage_unit: &str,
    elevation_click: Nullable<String>,
    windage_click: Nullable<String>,
    elevation_cf: f64,
    windage_cf: f64,
    sight_height: f64,
    temperature: Nullable<f64>,
    pressure: Nullable<f64>,
    pressure_type: Nullable<String>,
    humidity: Nullable<f64>,
    altitude: Nullable<f64>,
    units: &str,
    format: &str,
) -> Result<Robj> {
    let u = parse_unit_system(units)?;
    let fmt = CommandFormat::parse(format)
        .ok_or_else(|| err_msg(format!("Unknown command format '{format}'")))?;
    let adj_u = parse_adjustment_unit(adjustment_unit)?;
    // As the CLI's `compare` (MBA-1410/1358): the windage unit resolves against the elevation
    // unit (clicks on windage needs clicks on elevation), the click graduations exist only for
    // the clicks unit (elevation required, windage falling back to it), and each tracking CF
    // is in its band. Without these a click size quantized a MIL column into clicks and the
    // clicks unit without one printed MIL under a CLICKS label.
    let wind_u = terminal_commands::resolve_windage_unit(
        adj_u,
        Some(parse_adjustment_unit(windage_unit)?),
    )
    .map_err(err_msg)?;
    let (elev_c, wind_c) = if matches!(adj_u, AdjustmentUnit::Clicks) {
        let (e, w) = terminal_commands::resolve_click_flags(
            opt_string(elevation_click).as_deref(),
            opt_string(windage_click).as_deref(),
        )
        .map_err(err_msg)?;
        (Some(e), Some(w))
    } else {
        (None, None)
    };
    for (cf, name) in [(elevation_cf, "elevation_cf"), (windage_cf, "windage_cf")] {
        if !adjustment::tracking_cf_in_range(cf) {
            return Err(err_msg(format!(
                "{name} must be a tracking correction factor strictly between 0.5 and 1.5 \
                 (got {cf})"
            )));
        }
    }
    let pmode = match opt_string(pressure_type) {
        Some(s) => Some(parse_pressure_mode(&s)?),
        None => None,
    };
    let shared_air = FlownStation::from_flags(
        opt_f64(temperature),
        opt_f64(pressure),
        pmode,
        opt_f64(humidity),
        opt_f64(altitude),
        u,
    )
    .map_err(err_msg)?;

    let mut parsed_loads: Vec<CompareLoad> = Vec::new();
    let mut estimator_notes: Vec<String> = Vec::new();
    if loads.is_string() {
        let strings: Strings = loads.try_into()?;
        for s in strings.iter() {
            parsed_loads.push(
                terminal_commands::parse_compare_load_spec(s.as_ref(), u)
                    .map_err(|e| err_msg(e.to_string()))?,
            );
        }
    } else if loads.is_list() {
        let list: List = loads.try_into()?;
        for item in list.values() {
            let m = robj_to_named_map(&item)?;
            let name = get_string(&m, "name")?.unwrap_or_else(|| "Load".into());
            let drag_model = match get_string(&m, "drag_model")? {
                Some(s) => parse_drag_model(&s)?,
                None => ballistics_engine::DragModel::G7,
            };
            let bc = get_f64(&m, "bc")?.ok_or_else(|| err_msg("Compare load requires 'bc'"))?;
            let mass = get_f64(&m, "mass")?.ok_or_else(|| err_msg("Compare load requires 'mass'"))?;
            let velocity =
                get_f64(&m, "velocity")?.ok_or_else(|| err_msg("Compare load requires 'velocity'"))?;
            let diameter =
                get_f64(&m, "diameter")?.ok_or_else(|| err_msg("Compare load requires 'diameter'"))?;
            let bc_segments_data = match m.get("bc_segments_data") {
                Some(v) if !v.is_null() => Some(parse_bc_segments_data(v)?),
                _ => None,
            };
            let custom_drag_table = match m.get("custom_drag_table") {
                Some(v) if !v.is_null() => Some(parse_drag_table(v)?),
                _ => None,
            };
            // The rest of a saved profile's drag, as the CLI's `compare --profile` flies it:
            // the schedule the solver estimates from the BC (`use_bc_segments` with no
            // `bc_segments_data`), the atmosphere the BC is referenced to, and a DSF table that
            // scales the load's drop.
            let use_bc_segments = get_bool(&m, "use_bc_segments")?.unwrap_or(false);
            let bc_reference_standard = match get_string(&m, "bc_reference_standard")? {
                Some(s) => parse_bc_reference_standard(&s)?,
                None => BcReferenceStandard::Icao,
            };
            let dsf = match m.get("dsf_points") {
                Some(v) if !v.is_null() => {
                    let points: Vec<DsfPoint> = from_robj_json(v)?;
                    Some(DsfTable::from_points(points).map_err(|e| {
                        err_msg(format!("load '{name}': dsf_points is not a DSF table: {e}"))
                    })?)
                }
                _ => None,
            };
            if use_bc_segments && bc_segments_data.is_none() {
                if let Some(w) = estimator_coercion_note(&name, drag_model) {
                    estimator_notes.push(w);
                }
            }
            // The CLI's note for a profile's DSF table, in the load's words.
            if let Some(table) = &dsf {
                estimator_notes.push(format!(
                    "load '{name}': its DSF table ({}) scales the drop",
                    terminal_commands::dsf_table_summary(table.points())
                ));
            }
            if custom_drag_table.is_some() && (bc_segments_data.is_some() || use_bc_segments) {
                estimator_notes.push(format!(
                    "load '{name}' has both a custom_drag_table and BC segments; the drag \
                     table flies and the BC segments are ignored."
                ));
            }
            parsed_loads.push(CompareLoad {
                name,
                drag_model,
                bc,
                mass,
                velocity,
                diameter,
                drag: LoadDrag {
                    bc_segments: bc_segments_data,
                    use_bc_segments,
                    drag_table: custom_drag_table,
                    bc_reference_standard,
                    dsf,
                },
                air: None,
            });
        }
    } else {
        return Err(err_msg(
            "loads must be a character vector of specs or a list of load lists",
        ));
    }

    // The checks the CLI and the browser terminal make before solving: 2 to 8 loads, a start
    // short of the end, and a step in the CLI's `--step` range (a zero step never ends).
    terminal_commands::check_compare_loads(parsed_loads.len(), start, end, false)
        .map_err(|e| err_msg(e.replace("--start", "`start`").replace("--end", "`end`")
            .replace("(via --load)", "(in `loads`)")))?;
    if !(step.is_finite() && (0.001..=100_000.0).contains(&step)) {
        return Err(err_msg(format!("`step` must be between 0.001 and 100000 (got {step})")));
    }
    let req = CompareRequest {
        loads: parsed_loads,
        zero_distance,
        start,
        end,
        step,
        wind_speed,
        wind_direction,
        adjustment_unit: adj_u,
        windage_unit: wind_u,
        elevation_click: elev_c,
        windage_click: wind_c,
        elevation_cf,
        windage_cf,
        sight_height,
        zero_poi_vertical_m: 0.0,
        zero_poi_horizontal_m: 0.0,
        sight_offset_lateral_m: 0.0,
    };
    let mut notes = estimator_notes;
    let out = terminal_commands::compare(req, &shared_air, u, fmt, &mut notes)
        .map_err(|e| err_msg(e.to_string()))?;
    Ok(list!(
        text = out.stdout,
        warnings = out.warnings,
        notes = notes
    )
    .into())
}

#[extendr]
fn rust_terminal_stability(
    mass: f64,
    diameter: f64,
    length: f64,
    plastic_tip_length: f64,
    twist_rate: f64,
    velocity: f64,
    temperature: Nullable<f64>,
    pressure: Nullable<f64>,
    altitude: Nullable<f64>,
    units: &str,
    format: &str,
) -> Result<String> {
    let u = parse_unit_system(units)?;
    let fmt = CommandFormat::parse(format)
        .ok_or_else(|| err_msg(format!("Unknown command format '{format}'")))?;
    // The station the CLI's `stability` and the browser terminal's resolve from the flags: a
    // temperature or pressure given is a reading and flies as given; one left out is the ICAO
    // standard value at the altitude (0.53.0; through 0.52.0 it was the sea-level default at
    // any altitude). The Miller correction is dry, so the air is checked dry.
    let station = FlownStation::from_flags(
        opt_f64(temperature),
        opt_f64(pressure),
        None,
        None,
        opt_f64(altitude),
        u,
    )
    .map_err(err_msg)?;
    station
        .refuse(
            &AtmosphericConditions {
                humidity: 0.0,
                ..station.metric(u)
            },
            u,
        )
        .map_err(err_msg)?;
    let req = StabilityRequest {
        mass,
        diameter,
        length,
        plastic_tip_length,
        twist_rate,
        velocity,
        temperature: station.temperature,
        pressure: station.pressure,
        altitude: station.altitude,
        presence: station.presence,
    };
    terminal_commands::stability(req, u, fmt).map_err(|e| err_msg(e.to_string()))
}

#[extendr]
fn rust_unit_convert(value: Doubles, quantity: &str, direction: &str, units: &str) -> Result<Doubles> {
    let u = parse_unit_system(units)?;
    let to_metric = match direction.trim().to_ascii_lowercase().as_str() {
        "to_metric" | "to_si" => true,
        "from_metric" | "from_si" => false,
        other => {
            return Err(err_msg(format!(
                "Unknown direction '{other}'. Valid: 'to_metric', 'from_metric'"
            )))
        }
    };
    let q = quantity.trim().to_ascii_lowercase();
    let mut out = Vec::with_capacity(value.len());
    for v in value.iter() {
        if v.is_na() {
            out.push(Rfloat::na());
            continue;
        }
        let x = v.0;
        let y = match (q.as_str(), to_metric) {
            ("velocity", true) => UnitConverter::velocity_to_metric(x, u),
            ("velocity", false) => UnitConverter::velocity_from_metric(x, u),
            ("mass", true) => UnitConverter::mass_to_metric(x, u),
            ("mass", false) => UnitConverter::mass_from_metric(x, u),
            ("distance", true) => UnitConverter::distance_to_metric(x, u),
            ("distance", false) => UnitConverter::distance_from_metric(x, u),
            ("diameter", true) => UnitConverter::diameter_to_metric(x, u),
            ("diameter", false) => UnitConverter::diameter_from_metric(x, u),
            ("sight_height", true) => UnitConverter::sight_height_to_metric(x, u),
            ("sight_height", false) => UnitConverter::sight_height_from_metric(x, u),
            ("wind", true) => UnitConverter::wind_to_metric(x, u),
            ("wind", false) => UnitConverter::wind_from_metric(x, u),
            ("temperature", true) => UnitConverter::temperature_to_metric(x, u),
            ("temperature", false) => UnitConverter::temperature_from_metric(x, u),
            ("temperature_delta", true) => UnitConverter::temperature_delta_to_metric(x, u),
            // The exact inverses of the engine's `*_to_metric` (no engine `from` exists).
            ("temperature_delta", false) => match u {
                ballistics_engine::cli_api::UnitSystem::Metric => x,
                ballistics_engine::cli_api::UnitSystem::Imperial => x * 9.0 / 5.0,
            },
            ("pressure", true) => UnitConverter::pressure_to_metric(x, u),
            ("pressure", false) => match u {
                ballistics_engine::cli_api::UnitSystem::Metric => x,
                ballistics_engine::cli_api::UnitSystem::Imperial => {
                    x / ballistics_engine::constants::HPA_PER_INHG
                }
            },
            ("altitude", true) => UnitConverter::altitude_to_metric(x, u),
            ("altitude", false) => match u {
                ballistics_engine::cli_api::UnitSystem::Metric => x,
                ballistics_engine::cli_api::UnitSystem::Imperial => x / 0.3048,
            },
            _ => {
                return Err(err_msg(format!(
                    "Unknown quantity '{q}'. Valid: velocity, mass, distance, diameter, sight_height, wind, temperature, temperature_delta, pressure, altitude"
                )))
            }
        };
        out.push(Rfloat::from(y));
    }
    Ok(Doubles::from_values(out))
}

#[extendr]
fn rust_cli_commands_table() -> Result<Robj> {
    let cmds = terminal_commands::CLI_COMMANDS;
    make_data_frame(
        vec![
            ("name", r!(cmds.iter().map(|c| c.name).collect::<Vec<_>>())),
            ("availability", r!(cmds.iter().map(|c| format!("{:?}", c.availability)).collect::<Vec<_>>())),
        ],
        cmds.len(),
    )
}

extendr_module! {
    mod mod_cards_pdf;
    impl HoldCurveHandle;
    impl TerminalCanvasHandle;
    fn rust_render_chart;
    fn rust_come_ups_v1;
    fn rust_range_table_v1;
    fn rust_wind_card_v1;
    fn rust_pdf_card_v1;
    fn rust_generate_dope_card_pdf;
    fn rust_dope_card_layout_info;
    fn rust_pdf_ladder_bc_label;
    fn rust_terminal_compare;
    fn rust_terminal_stability;
    fn rust_unit_convert;
    fn rust_cli_commands_table;
}
