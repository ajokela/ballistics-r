use crate::convert::*;
use crate::mappers::*;
use ballistics_engine::adjustment::{self, AdjustmentUnit, ClickBase, ClickValue};
use ballistics_engine::atmosphere::StationAtmospherePresence;
use ballistics_engine::cli_api::UnitSystem;
use ballistics_engine::terminal_commands::UnitConverter;
use ballistics_engine::{AtmosphericConditions, BallisticInputs, WindConditions};
use ballistics_engine::bridge;
use ballistics_engine::moving_target;
use ballistics_engine::power_factor;
use ballistics_engine::profile::ProfileData;
use ballistics_engine::profile_export;
use ballistics_engine::profile_import;
use ballistics_engine::recoil::{self, FirearmType, FreeRecoilInputs, GasVelocityModel};
use extendr_api::prelude::*;
use extendr_api::Result;

// --- Profiles & .a7p Import / Export ---

/// The standard air a profile that leaves out `temperature` or `pressure` reads, in the
/// profile's own units: 59 F and 29.92 inHg in imperial, 15 C and 1013.25 hPa in metric. The
/// engine's `ProfileData` fills both from fixed imperial defaults (59, 29.92) whatever `units`
/// says, so a metric profile without them read 59 C and 29.92 hPa, air that cannot exist.
/// Neither is marked as a reading (`temperature_supplied`, `pressure_supplied`), so at a real
/// altitude both still fly the standard value there.
fn profile_with_unit_defaults(mut v: serde_json::Value) -> serde_json::Value {
    if let serde_json::Value::Object(map) = &mut v {
        let metric = map
            .get("units")
            .and_then(|u| u.as_str())
            .is_some_and(|u| u.trim().eq_ignore_ascii_case("metric"));
        if metric {
            for (key, standard) in [("temperature", 15.0), ("pressure", 1013.25)] {
                if matches!(map.get(key), None | Some(serde_json::Value::Null)) {
                    map.insert(key.to_string(), serde_json::json!(standard));
                }
            }
        }
    }
    v
}

/// A `ProfileData` from an R list or a JSON string, with the standard air of its own units for
/// an omitted temperature or pressure (`profile_with_unit_defaults`).
fn robj_to_profile(profile: &Robj) -> Result<ProfileData> {
    let value = if profile.is_string() && profile.len() == 1 {
        let s = profile.as_str().unwrap_or_default();
        serde_json::from_str(s).map_err(|e| err_msg(format!("JSON parse error: {e}")))?
    } else {
        robj_to_json(profile)?
    };
    serde_json::from_value(profile_with_unit_defaults(value))
        .map_err(|e| err_msg(format!("Deserialization error: {e}")))
}

/// The engine's optic messages name the CLI's `profile save` flags; an R profile has fields,
/// so each flag is named by the field it sets.
fn optic_flags_as_fields(msg: &str) -> String {
    if msg.contains("--elevation-click") {
        return "the optic fields are set but elevation_click is not: a turret model needs a \
                click graduation to be usable at all; give elevation_click, or leave out the \
                other optic fields (clicks_per_revolution, zero_stop and the travel, turret \
                and hold-bound fields)"
            .to_string();
    }
    const FIELDS: [(&str, &str); 10] = [
        ("--windage-travel-left", "windage_travel_left_mil"),
        ("--windage-travel-right", "windage_travel_right_mil"),
        ("--travel-up", "elevation_travel_up_mil"),
        ("--travel-down", "elevation_travel_down_mil"),
        ("--turret-elev", "turret_elevation_dialed_mil"),
        ("--turret-wind", "turret_windage_dialed_mil"),
        ("--hold-up", "hold_bound_up_mil"),
        ("--hold-down", "hold_bound_down_mil"),
        ("--hold-left", "hold_bound_left_mil"),
        ("--hold-right", "hold_bound_right_mil"),
    ];
    FIELDS
        .iter()
        .fold(msg.to_string(), |text, (flag, field)| text.replace(flag, field))
}

#[extendr]
fn rust_profile_validate(profile: Robj) -> Result<Robj> {
    let p = robj_to_profile(&profile)?;
    let warnings = p.validation_warnings();
    let air_refusal = p.air_refusal().map(|r| {
        list!(
            path = r.path(),
            message = r.message(),
            reason = format!("{:?}", r.reason())
        )
    });
    let flown_humidity = p.flown_humidity().ok();
    let flown_humidity_note = p.flown_humidity_note();
    let optic_ok = p.optic_profile().is_ok();
    Ok(list!(
        valid = warnings.is_empty() && air_refusal.is_none() && optic_ok,
        warnings = warnings,
        air_refusal = match air_refusal {
            Some(l) => l.into(),
            None => nil_value(),
        },
        flown_humidity = opt_f64_to_robj(flown_humidity),
        flown_humidity_note = opt_f64_to_robj(flown_humidity_note)
    )
    .into())
}

#[extendr]
fn rust_profile_optic(profile: Robj) -> Result<Robj> {
    let p = robj_to_profile(&profile)?;
    match p.optic_profile().map_err(|e| err_msg(optic_flags_as_fields(&e)))? {
        Some(opt) => to_robj_json(&opt),
        None => Ok(nil_value()),
    }
}

#[extendr]
fn rust_import_a7p(
    bytes: Robj,
    name_override: Nullable<String>,
    zero_click: Nullable<String>,
) -> Result<Robj> {
    let raw = robj_to_bytes(&bytes)?;
    let doc = profile_import::parse_a7p(&raw).map_err(|e| err_msg(e.to_string()))?;
    if let Some(refusal) = profile_import::a7p_air_refusal(&doc) {
        return Err(err_msg(format!(
            "Refused .a7p station air ({}): {}",
            refusal.path(),
            refusal.message()
        )));
    }
    let click = match opt_string(zero_click) {
        Some(s) => Some(adjustment::parse_click_value(&s).map_err(err_msg)?),
        None => None,
    };
    let name_opt = opt_string(name_override);
    let outcome =
        profile_import::map_a7p_to_profile(&doc, name_opt.as_deref(), click).map_err(err_msg)?;
    let mapped_df = make_data_frame(
        vec![
            ("source", r!(outcome.report.mapped.iter().map(|r| r[0].as_str()).collect::<Vec<_>>())),
            ("raw_value", r!(outcome.report.mapped.iter().map(|r| r[1].as_str()).collect::<Vec<_>>())),
            ("converted_value", r!(outcome.report.mapped.iter().map(|r| r[2].as_str()).collect::<Vec<_>>())),
            ("destination", r!(outcome.report.mapped.iter().map(|r| r[3].as_str()).collect::<Vec<_>>())),
        ],
        outcome.report.mapped.len(),
    )?;
    let unmapped_df = make_data_frame(
        vec![
            ("source", r!(outcome.report.unmapped.iter().map(|(s, _)| s.as_str()).collect::<Vec<_>>())),
            ("explanation", r!(outcome.report.unmapped.iter().map(|(_, e)| e.as_str()).collect::<Vec<_>>())),
        ],
        outcome.report.unmapped.len(),
    )?;
    Ok(list!(
        profile = to_robj_json(&outcome.profile)?,
        envelope = format!("{:?}", doc.envelope),
        unknown_field_count = doc.unknown_fields.len() as i32,
        report = list!(
            mapped = mapped_df,
            unmapped = unmapped_df,
            warnings = outcome.report.warnings
        )
    )
    .into())
}

#[extendr]
fn rust_export_a7p(profile: Robj) -> Result<Robj> {
    let p = robj_to_profile(&profile)?;
    let exported = profile_export::export_a7p(&p).map_err(|e| err_msg(e.to_string()))?;
    let dropped: Vec<&str> = exported.dropped_fields();
    // The engine can say one thing twice (the velocity's 0.1 m/s rounding is reported for
    // each record that carries it, word for word); each is listed once, first place kept.
    let mut seen = std::collections::HashSet::new();
    let warnings: Vec<String> = exported
        .warnings
        .iter()
        .filter(|w| seen.insert(w.as_str()))
        .cloned()
        .collect();
    Ok(list!(
        bytes = bytes_to_robj(&exported.bytes),
        dropped_fields = dropped,
        not_carried = to_robj_json(&exported.not_carried)?,
        warnings = warnings
    )
    .into())
}

#[extendr]
fn rust_sanitize_profile_name(raw: &str) -> String {
    profile_import::sanitize_profile_name(raw)
}

#[extendr]
fn rust_a7p_carried_fields() -> Vec<String> {
    profile_export::CARRIED_FIELDS
        .iter()
        .map(|s| s.to_string())
        .collect()
}

// --- Moving target ---

#[extendr]
fn rust_lead_from_tof(speed_mps: f64, angle_deg: f64, tof_s: f64, range_m: f64) -> Robj {
    let c = moving_target::lead_from_tof(speed_mps, angle_deg, tof_s, range_m);
    list!(lead_m = c.lead_m, lead_mil = c.lead_mil, lead_moa = c.lead_moa).into()
}

#[extendr]
fn rust_mover_ring(target_speed_mps: f64, time_s: f64, downrange_m: f64) -> Robj {
    let (r_m, r_mil) = moving_target::mover_ring(target_speed_mps, time_s, downrange_m);
    list!(radius_m = r_m, radius_mil = opt_f64_to_robj(r_mil)).into()
}

/// The CLI `lead`'s output options (`handle_lead`): the unit system the ranges and the target
/// length are in, the windage tracking CF every dial unit is divided by, the turret click
/// graduation for clicks, and the target length for body-length holds, in metres.
struct LeadOptions {
    units: UnitSystem,
    windage_cf: f64,
    click: Option<ClickValue>,
    target_length_m: Option<f64>,
}

fn lead_options(
    units: &str,
    windage_cf: f64,
    windage_click_value: Nullable<String>,
    target_length: Nullable<f64>,
) -> Result<LeadOptions> {
    let units = parse_unit_system(units)?;
    // MBA-1358, as the CLI's --windage-cf: strictly between 0.5 and 1.5.
    if !adjustment::tracking_cf_in_range(windage_cf) {
        return Err(err_msg(format!(
            "windage_cf must be a tracking correction factor strictly between 0.5 and 1.5 (got \
             {windage_cf}); derive it from a tall-target test (tall_target())"
        )));
    }
    // A malformed graduation is refused whatever the unit, as the CLI refuses one.
    let click = match opt_string(windage_click_value) {
        Some(s) => Some(adjustment::parse_click_value(&s).map_err(err_msg)?),
        None => None,
    };
    // The CLI's --target-length range, inches in imperial and mm in metric.
    let target_length_m = match opt_f64(target_length) {
        Some(len) => {
            if !(len.is_finite() && (0.001..=10000.0).contains(&len)) {
                let unit = match units {
                    UnitSystem::Imperial => "inches",
                    UnitSystem::Metric => "mm",
                };
                return Err(err_msg(format!(
                    "target_length must be a number from 0.001 to 10000 ({unit}); got {len}"
                )));
            }
            Some(match units {
                UnitSystem::Imperial => len * 0.0254,
                UnitSystem::Metric => len / 1000.0,
            })
        }
        None => None,
    };
    Ok(LeadOptions {
        units,
        windage_cf,
        click,
        target_length_m,
    })
}

/// One range's lead as the CLI's `lead` gives it (`handle_lead`): every dial unit divided by
/// the windage CF exactly once, the linear lead never; SMOA (= IPHY) from the MIL lead; clicks
/// from the linear lead over the range as typed; bodies the lead over the target length.
struct LeadDials {
    lead_disp: f64,
    mil: f64,
    moa: f64,
    smoa: f64,
    clicks: Option<i64>,
    intercept_disp: f64,
    bodies: Option<f64>,
}

fn lead_dials(sol: &moving_target::LeadSolution, range_disp: f64, o: &LeadOptions) -> LeadDials {
    let lead_disp = UnitConverter::distance_from_metric(sol.lead_m, o.units);
    let smoa_per_mil =
        adjustment::adjustment_factor(ClickBase::Smoa) / adjustment::adjustment_factor(ClickBase::Mil);
    LeadDials {
        lead_disp,
        mil: sol.lead_mil / o.windage_cf,
        moa: sol.lead_moa / o.windage_cf,
        smoa: sol.lead_mil * smoa_per_mil / o.windage_cf,
        clicks: o
            .click
            .map(|c| adjustment::clicks_for(lead_disp / o.windage_cf, range_disp, &c)),
        intercept_disp: UnitConverter::distance_from_metric(sol.corrected_range_m, o.units),
        bodies: o
            .target_length_m
            .filter(|len| *len > 0.0)
            .map(|len| sol.lead_m / len),
    }
}

/// The inputs, wind, air and its presence a lead solve flies, resolved once.
fn lead_flight(
    inputs: &Robj,
    wind: &Robj,
    atmosphere: &Robj,
) -> Result<(
    BallisticInputs,
    WindConditions,
    AtmosphericConditions,
    StationAtmospherePresence,
)> {
    let mut inp = robj_to_ballistic_inputs(inputs)?;
    let w = resolve_wind(wind, inputs)?;
    let (a, presence, air_given) = resolve_atmosphere(atmosphere, inputs)?;
    sync_powder_air_temperature(&mut inp, air_given, &a, presence);
    Ok((inp, w, a, presence))
}

#[extendr]
#[allow(clippy::too_many_arguments)]
fn rust_calculate_lead(
    inputs: Robj,
    wind: Robj,
    atmosphere: Robj,
    speed_mps: f64,
    angle_deg: f64,
    range: f64,
    units: &str,
    windage_cf: f64,
    windage_click_value: Nullable<String>,
    target_length: Nullable<f64>,
) -> Result<Robj> {
    let o = lead_options(units, windage_cf, windage_click_value, target_length)?;
    let (inp, w, a, presence) = lead_flight(&inputs, &wind, &atmosphere)?;
    let range_m = UnitConverter::distance_to_metric(range, o.units);
    let sol = moving_target::calculate_lead_with_station_presence(
        inp, w, a, speed_mps, angle_deg, range_m, presence,
    )
    .map_err(|e| err_msg(e.to_string()))?;
    let d = lead_dials(&sol, range, &o);
    let mut out = List::from_pairs(vec![
        ("time_of_flight_s", Robj::from(sol.time_of_flight_s)),
        ("lead_m", Robj::from(sol.lead_m)),
        ("lead_mil", Robj::from(d.mil)),
        ("lead_moa", Robj::from(d.moa)),
        ("corrected_range_m", Robj::from(sol.corrected_range_m)),
        ("iterations", Robj::from(sol.iterations as i32)),
        ("lead_smoa", Robj::from(d.smoa)),
        ("lead_iphy", Robj::from(d.smoa)),
    ]);
    let mut extra: Vec<(&str, Robj)> = Vec::new();
    if let Some(c) = d.clicks {
        extra.push(("lead_clicks", Robj::from(c as i32)));
    }
    if let Some(b) = d.bodies {
        extra.push(("bodies", Robj::from(b)));
    }
    if !extra.is_empty() {
        let mut pairs: Vec<(String, Robj)> = out
            .iter()
            .map(|(k, v)| (k.to_string(), v))
            .collect();
        pairs.extend(extra.into_iter().map(|(k, v)| (k.to_string(), v)));
        out = List::from_pairs(pairs);
    }
    Ok(out.into())
}

/// The CLI `lead`'s table: one row per range from `start` while it is at most `end + 0.1`,
/// stepping `step`, each as `handle_lead` computes it, the one dial column in
/// `adjustment_unit`. A range that cannot be solved carries its error and no numbers.
#[extendr]
#[allow(clippy::too_many_arguments)]
fn rust_lead_table(
    inputs: Robj,
    wind: Robj,
    atmosphere: Robj,
    speed_mps: f64,
    angle_deg: f64,
    start: f64,
    end: f64,
    step: f64,
    units: &str,
    adjustment_unit: &str,
    windage_cf: f64,
    windage_click_value: Nullable<String>,
    target_length: Nullable<f64>,
) -> Result<Robj> {
    let unit = match adjustment_unit.trim().to_ascii_lowercase().as_str() {
        "mil" => AdjustmentUnit::Mil,
        "moa" => AdjustmentUnit::Moa,
        "smoa" => AdjustmentUnit::Smoa,
        "iphy" => AdjustmentUnit::Iphy,
        "clicks" => AdjustmentUnit::Clicks,
        other => {
            return Err(err_msg(format!(
                "adjustment_unit must be one of mil, moa, smoa, iphy or clicks; got '{other}'"
            )))
        }
    };
    let o = lead_options(units, windage_cf, windage_click_value, target_length)?;
    if unit == AdjustmentUnit::Clicks && o.click.is_none() {
        return Err(err_msg(
            "adjustment_unit = \"clicks\" requires a turret click graduation: pass \
             windage_click_value, e.g. \"0.25moa\" or \"0.1mil\"",
        ));
    }
    // The CLI's --step range.
    if !(step.is_finite() && (0.001..=100000.0).contains(&step)) {
        return Err(err_msg(format!(
            "step must be a number from 0.001 to 100000 (yards in imperial, metres in metric); \
             got {step}"
        )));
    }
    if !start.is_finite() || !end.is_finite() {
        return Err(err_msg(format!(
            "start and end must be finite ranges; got start = {start}, end = {end}"
        )));
    }
    let (inp, w, a, presence) = lead_flight(&inputs, &wind, &atmosphere)?;
    let mut range = Vec::new();
    let mut tof = Vec::new();
    let mut lead = Vec::new();
    let mut lead_adj = Vec::new();
    let mut intercept = Vec::new();
    let mut iterations: Vec<Rint> = Vec::new();
    let mut bodies = Vec::new();
    let mut error: Vec<Option<String>> = Vec::new();
    let mut current = start;
    while current <= end + 0.1 {
        let range_m = UnitConverter::distance_to_metric(current, o.units);
        range.push(Rfloat::from(current));
        match moving_target::calculate_lead_with_station_presence(
            inp.clone(),
            w.clone(),
            a.clone(),
            speed_mps,
            angle_deg,
            range_m,
            presence,
        ) {
            Ok(sol) => {
                let d = lead_dials(&sol, current, &o);
                tof.push(Rfloat::from(sol.time_of_flight_s));
                lead.push(Rfloat::from(d.lead_disp));
                lead_adj.push(Rfloat::from(match unit {
                    AdjustmentUnit::Mil => d.mil,
                    AdjustmentUnit::Moa => d.moa,
                    AdjustmentUnit::Smoa | AdjustmentUnit::Iphy => d.smoa,
                    AdjustmentUnit::Clicks => d.clicks.map(|c| c as f64).unwrap_or(d.mil),
                }));
                intercept.push(Rfloat::from(d.intercept_disp));
                iterations.push(Rint::from(sol.iterations as i32));
                bodies.push(opt_f64_to_rfloat(d.bodies));
                error.push(None);
            }
            Err(e) => {
                tof.push(Rfloat::na());
                lead.push(Rfloat::na());
                lead_adj.push(Rfloat::na());
                intercept.push(Rfloat::na());
                iterations.push(Rint::na());
                bodies.push(Rfloat::na());
                error.push(Some(e.to_string()));
            }
        }
        current += step;
    }
    let error: Strings = error
        .into_iter()
        .map(|e| match e {
            Some(s) => Rstr::from(s),
            None => Rstr::na(),
        })
        .collect();
    Ok(list!(
        range = Doubles::from_values(range),
        tof_s = Doubles::from_values(tof),
        lead = Doubles::from_values(lead),
        lead_adj = Doubles::from_values(lead_adj),
        intercept = Doubles::from_values(intercept),
        iterations = Integers::from_values(iterations),
        bodies = Doubles::from_values(bodies),
        error = error,
        has_bodies = o.target_length_m.is_some(),
        unit_label = adjustment::adjustment_unit_label(unit).to_lowercase()
    )
    .into())
}

// --- Recoil ---

#[extendr]
fn rust_free_recoil(
    bullet_mass_kg: f64,
    charge_mass_kg: f64,
    muzzle_velocity_mps: f64,
    firearm_mass_kg: f64,
    firearm_type: Nullable<String>,
    gas_velocity_factor: Nullable<f64>,
    gas_velocity_fixed_mps: Nullable<f64>,
) -> Result<Robj> {
    let gas_model = if let Some(fixed) = opt_f64(gas_velocity_fixed_mps) {
        GasVelocityModel::Fixed(fixed)
    } else if let Some(factor) = opt_f64(gas_velocity_factor) {
        GasVelocityModel::Factor(factor)
    } else {
        let ft = match opt_string(firearm_type)
            .unwrap_or_else(|| "rifle".into())
            .trim()
            .to_ascii_lowercase()
            .as_str()
        {
            "rifle" => FirearmType::Rifle,
            "pistol" | "handgun" => FirearmType::Pistol,
            "shotgun" | "shotgun_average" => FirearmType::ShotgunAverage,
            "shotgun_long" => FirearmType::ShotgunLong,
            other => {
                return Err(err_msg(format!(
                    "Unknown firearm_type '{other}'. Valid: 'rifle', 'pistol', 'shotgun_average', 'shotgun_long'"
                )))
            }
        };
        GasVelocityModel::Saami(ft)
    };
    let gas_velocity_mps = gas_model.resolve_mps(muzzle_velocity_mps);
    let res = recoil::free_recoil(FreeRecoilInputs {
        bullet_mass_kg,
        charge_mass_kg,
        muzzle_velocity_mps,
        firearm_mass_kg,
        gas_velocity_mps,
    })
    .map_err(err_msg)?;
    Ok(list!(
        recoil_velocity_mps = res.recoil_velocity_mps,
        recoil_energy_j = res.recoil_energy_j,
        impulse_ns = res.impulse_ns,
        gas_velocity_mps = gas_velocity_mps
    )
    .into())
}

// --- Power Factor ---

#[extendr]
fn rust_power_factor(weight_gr: Doubles, velocity_fps: Doubles, scored: bool) -> Result<Doubles> {
    let n = weight_gr.len().max(velocity_fps.len());
    if (weight_gr.len() != 1 && weight_gr.len() != n)
        || (velocity_fps.len() != 1 && velocity_fps.len() != n)
    {
        return Err(err_msg(
            "'weight_gr' and 'velocity_fps' must be length 1 or equal",
        ));
    }
    let mut out = Vec::with_capacity(n);
    for i in 0..n {
        let w = weight_gr[i % weight_gr.len()];
        let v = velocity_fps[i % velocity_fps.len()];
        if w.is_na() || v.is_na() {
            out.push(Rfloat::na());
        } else if scored {
            out.push(Rfloat::from(power_factor::scored_power_factor(
                w.0,
                v.0,
            )));
        } else {
            out.push(Rfloat::from(power_factor::power_factor(
                w.0,
                v.0,
            )));
        }
    }
    Ok(Doubles::from_values(out))
}

#[extendr]
fn rust_power_factor_evaluate(weight_gr: f64, velocity_fps: f64) -> Result<Robj> {
    let evals = power_factor::evaluate_all(weight_gr, velocity_fps);
    let n = evals.len();
    make_data_frame(
        vec![
            ("organization", r!(evals.iter().map(|e| e.organization).collect::<Vec<_>>())),
            ("class", r!(evals.iter().map(|e| e.class).collect::<Vec<_>>())),
            ("min_pf", r!(evals.iter().map(|e| e.min_pf).collect::<Vec<_>>())),
            ("pf_pass", r!(evals.iter().map(|e| e.pf_pass).collect::<Vec<_>>())),
            ("min_velocity_fps", Doubles::from_values(evals.iter().map(|e| opt_f64_to_rfloat(e.min_velocity_fps))).into()),
            ("max_velocity_fps", Doubles::from_values(evals.iter().map(|e| opt_f64_to_rfloat(e.max_velocity_fps))).into()),
            ("velocity_pass", Logicals::from_values(evals.iter().map(|e| match e.velocity_pass {
                Some(b) => Rbool::from(b),
                None => Rbool::na(),
            }).collect::<Vec<Rbool>>()).into()),
            ("pass", r!(evals.iter().map(|e| e.pass).collect::<Vec<_>>())),
        ],
        n,
    )
}

// --- Unified JSON Command Bridge ---

/// Refuse a `card.*` bridge request whose card holds a BC (`ballistic_coefficient` or
/// `bc_segments`) but no `drag_model`. The engine's card service flies such a card as G7, on
/// purpose, so stored card requests reprint; the binding refuses it before the call, as the
/// card functions do, because a BC means nothing without the drag model it was published
/// for. Anything that does not parse is left for the bridge to answer.
fn refuse_card_bc_without_model(req_str: &str) -> Result<()> {
    let Ok(envelope) = serde_json::from_str::<serde_json::Value>(req_str) else {
        return Ok(());
    };
    let is_card = envelope
        .get("command")
        .and_then(|c| c.as_str())
        .is_some_and(|c| c.starts_with("card."));
    let Some(card) = envelope.get("request").and_then(|r| r.as_object()) else {
        return Ok(());
    };
    let given = |key: &str| card.get(key).is_some_and(|v| !v.is_null());
    if !is_card || given("drag_model") {
        return Ok(());
    }
    if let Some(bc) = card.get("ballistic_coefficient").and_then(|v| v.as_f64()) {
        return Err(bc_without_model("ballistic_coefficient", &[bc], "drag_model"));
    }
    if let Some(bands) = card.get("bc_segments").and_then(|v| v.as_array()) {
        let bcs: Vec<f64> = bands
            .iter()
            .filter_map(|b| b.get("bc").and_then(|v| v.as_f64()))
            .collect();
        return Err(bc_without_model("bc_segments", &bcs, "drag_model"));
    }
    Ok(())
}

#[extendr]
fn rust_bridge_call_json(request_json: &str) -> Result<String> {
    refuse_card_bc_without_model(request_json)?;
    Ok(bridge::bridge_call(request_json))
}

#[extendr]
fn rust_bridge_call(request: Robj) -> Result<Robj> {
    let req_str = if request.is_string() && request.len() == 1 {
        request.as_str().unwrap().to_string()
    } else {
        let v = robj_to_json(&request)?;
        serde_json::to_string(&v).map_err(|e| err_msg(e.to_string()))?
    };
    refuse_card_bc_without_model(&req_str)?;
    let resp_str = bridge::bridge_call(&req_str);
    let val: serde_json::Value =
        serde_json::from_str(&resp_str).map_err(|e| err_msg(format!("Bridge JSON decode: {e}")))?;
    json_to_robj(&val)
}

/// The ballistics-engine version this package was built against, as the engine itself reports
/// it (every bridge envelope carries `engine_version`). Not this glue crate's own
/// `CARGO_PKG_VERSION`, which is the R package's and need not match the engine's.
#[extendr]
fn rust_engine_version() -> Result<String> {
    engine_version_string()
}

/// See [`rust_engine_version`].
pub fn engine_version_string() -> Result<String> {
    let out = bridge::bridge_call(r#"{"api_version":1,"command":"meta.version","request":{}}"#);
    let v: serde_json::Value = serde_json::from_str(&out).map_err(|e| err_msg(e.to_string()))?;
    v.get("engine_version")
        .and_then(|x| x.as_str())
        .map(str::to_owned)
        .ok_or_else(|| err_msg("the engine's bridge reported no engine_version"))
}

extendr_module! {
    mod mod_profiles_utilities;
    fn rust_profile_validate;
    fn rust_profile_optic;
    fn rust_import_a7p;
    fn rust_export_a7p;
    fn rust_sanitize_profile_name;
    fn rust_a7p_carried_fields;
    fn rust_lead_from_tof;
    fn rust_mover_ring;
    fn rust_calculate_lead;
    fn rust_lead_table;
    fn rust_free_recoil;
    fn rust_power_factor;
    fn rust_power_factor_evaluate;
    fn rust_bridge_call_json;
    fn rust_bridge_call;
    fn rust_engine_version;
}
