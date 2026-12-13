use crate::convert::*;
use ballistics_engine::aerodynamic_jump::AerodynamicJumpComponents;
use ballistics_engine::atmosphere::{AtmoSegment, PressureReferenceMode, StationAtmospherePresence};
use ballistics_engine::cli_api::{
    AtmosphericConditions, BallisticInputs, BcEstimate, BcFitMode, BcReferenceStandard,
    DropsReference, McConvergence, MonteCarloParams, MonteCarloResults,
    TrajectoryPoint, TrajectoryResult, UnitSystem, WindConditions, ZeroCrossings,
};
use ballistics_engine::drag::DragTable;
use ballistics_engine::mc_stats::ConfidenceLevel;
use ballistics_engine::monte_carlo::{RadialDispersion, MEASURED_PERCENTILE_MIN_SHOTS_BEYOND};
use ballistics_engine::precession_nutation::AngularState;
use ballistics_engine::stability::plastic_tip_length_refusal;
use ballistics_engine::trajectory_observation::{
    TrajectoryObservation, TrajectoryObservationFlag, TrajectoryTermination,
};
use ballistics_engine::trajectory_sampling::TrajectorySample;
use ballistics_engine::wind::WindSegment;
use ballistics_engine::wind_shear::WindLayer;
use ballistics_engine::{BCSegmentData, DragModel};
use extendr_api::prelude::*;
use extendr_api::Result;

/// The refusal of a BC given without the drag model it was published for. A BC means nothing
/// without its model, so the binding never reads one as some default model. `bc_key` and
/// `model_key` are the names the caller uses; `bcs` the BC, or the BCs of a velocity ladder.
/// The R side's `.bc_without_model()` raises the same text.
pub fn bc_without_model(bc_key: &str, bcs: &[f64], model_key: &str) -> Error {
    let text = match bcs {
        [one] => format!("{one}"),
        many => format!(
            "c({})",
            many.iter().map(|b| format!("{b}")).collect::<Vec<_>>().join(", ")
        ),
    };
    err_msg(format!(
        "{bc_key} {text} was given without {model_key}; a BC means nothing without the drag \
         model it was published for, so pass {model_key} \
         (g1, g2, g5, g6, g7, g8, gi, gs or ra4)."
    ))
}

pub fn parse_drag_model(s: &str) -> Result<DragModel> {
    match s.trim().to_ascii_lowercase().as_str() {
        "g1" => Ok(DragModel::G1),
        "g2" => Ok(DragModel::G2),
        "g5" => Ok(DragModel::G5),
        "g6" => Ok(DragModel::G6),
        "g7" => Ok(DragModel::G7),
        "g8" => Ok(DragModel::G8),
        "gi" => Ok(DragModel::GI),
        "gs" => Ok(DragModel::GS),
        "ra4" => Ok(DragModel::RA4),
        other => Err(err_msg(format!(
            "Unknown drag model '{other}'. Valid values: G1, G2, G5, G6, G7, G8, GI, GS, RA4"
        ))),
    }
}

/// A wind-shear model name as the engine spells it. The engine maps names by exact match and
/// flies any other spelling (`"log"`, `"Logarithmic"`, a typo) as NO shear, silently; the R
/// surfaces refuse anything not listed here. The names are a superset of the CLI's
/// `--wind-shear-model` (`power-law`, `powerlaw`, `exponential`, `ekman-spiral`, `ekman`,
/// `custom-layers`, `custom`), in any case.
pub fn canonical_wind_shear_model(s: &str) -> Result<String> {
    let name = match s.trim().to_ascii_lowercase().as_str() {
        "none" => "none",
        "logarithmic" | "log" => "logarithmic",
        "power_law" | "power-law" | "powerlaw" | "power" | "exponential" => "power_law",
        "ekman_spiral" | "ekman-spiral" | "ekmanspiral" | "ekman" => "ekman_spiral",
        "custom_layers" | "custom-layers" | "customlayers" | "custom" => "custom_layers",
        other => {
            return Err(err_msg(format!(
                "Unknown wind shear model '{other}'. Valid values: 'none', 'logarithmic' \
                 (or 'log'), 'power_law' (or 'power-law', 'powerlaw', 'power', \
                 'exponential'), 'ekman_spiral' (or 'ekman-spiral', 'ekmanspiral', 'ekman'), \
                 'custom_layers' (or 'custom-layers', 'customlayers', 'custom')"
            )))
        }
    };
    Ok(name.to_owned())
}

pub fn drag_model_to_str(dm: DragModel) -> &'static str {
    match dm {
        DragModel::G1 => "G1",
        DragModel::G2 => "G2",
        DragModel::G5 => "G5",
        DragModel::G6 => "G6",
        DragModel::G7 => "G7",
        DragModel::G8 => "G8",
        DragModel::GI => "GI",
        DragModel::GS => "GS",
        DragModel::RA4 => "RA4",
    }
}

pub fn parse_bc_reference_standard(s: &str) -> Result<BcReferenceStandard> {
    match s.trim().to_ascii_lowercase().as_str() {
        "icao" => Ok(BcReferenceStandard::Icao),
        "asm" | "army_standard_metro" | "army-standard-metro" | "metro" => {
            Ok(BcReferenceStandard::ArmyStandardMetro)
        }
        other => Err(err_msg(format!(
            "Unknown BC reference standard '{other}'. Valid values: 'icao', 'asm' ('army_standard_metro')"
        ))),
    }
}

pub fn parse_drops_reference(s: &str) -> Result<DropsReference> {
    match s.trim().to_ascii_lowercase().as_str() {
        "los" | "line_of_sight" => Ok(DropsReference::Los),
        "target" | "target_plane" => Ok(DropsReference::Target),
        other => Err(err_msg(format!(
            "Unknown drops_reference '{other}'. Valid values: 'los', 'target'"
        ))),
    }
}

pub fn parse_unit_system(s: &str) -> Result<UnitSystem> {
    match s.trim().to_ascii_lowercase().as_str() {
        "metric" | "si" => Ok(UnitSystem::Metric),
        "imperial" | "us" => Ok(UnitSystem::Imperial),
        other => Err(err_msg(format!(
            "Unknown unit system '{other}'. Valid values: 'metric', 'imperial'"
        ))),
    }
}

pub fn parse_bc_fit_mode(s: &str) -> Result<BcFitMode> {
    match s.trim().to_ascii_lowercase().as_str() {
        "drop" => Ok(BcFitMode::Drop),
        "velocity" | "speed" => Ok(BcFitMode::Velocity),
        other => Err(err_msg(format!(
            "Unknown BC fit mode '{other}'. Valid values: 'drop', 'velocity'"
        ))),
    }
}

pub fn parse_confidence_level(s: &str) -> Result<ConfidenceLevel> {
    match s.trim().to_ascii_lowercase().as_str() {
        "p90" | "90" | "0.9" | "0.90" => Ok(ConfidenceLevel::P90),
        "p95" | "95" | "0.95" => Ok(ConfidenceLevel::P95),
        "p99" | "99" | "0.99" => Ok(ConfidenceLevel::P99),
        other => Err(err_msg(format!(
            "Unknown confidence level '{other}'. Valid values: 'p90' (0.90), 'p95' (0.95), 'p99' (0.99)"
        ))),
    }
}

pub fn parse_pressure_mode(s: &str) -> Result<PressureReferenceMode> {
    match s.trim().to_ascii_lowercase().as_str() {
        "absolute" | "station" | "qfe" => Ok(PressureReferenceMode::Absolute),
        "qnh" | "sea_level" | "altimeter" => Ok(PressureReferenceMode::Qnh),
        other => Err(err_msg(format!(
            "Unknown pressure mode '{other}'. Valid values: 'absolute', 'qnh'"
        ))),
    }
}

pub fn parse_bc_segments_data(robj: &Robj) -> Result<Vec<BCSegmentData>> {
    if robj.inherits("data.frame") && robj.is_list() {
        let list: List = robj.clone().try_into()?;
        let map = robj_to_named_map(robj)?;
        let vmin = get_vec_f64(
            map.get("velocity_min")
                .ok_or_else(|| err_msg("bc_segments_data data.frame requires 'velocity_min'"))?,
            "velocity_min",
        )?;
        let vmax = get_vec_f64(
            map.get("velocity_max")
                .ok_or_else(|| err_msg("bc_segments_data data.frame requires 'velocity_max'"))?,
            "velocity_max",
        )?;
        let bc = get_vec_f64(
            map.get("bc_value")
                .or_else(|| map.get("bc"))
                .ok_or_else(|| err_msg("bc_segments_data data.frame requires 'bc_value'"))?,
            "bc_value",
        )?;
        let n = vmin.len();
        if vmax.len() != n || bc.len() != n {
            return Err(err_msg("bc_segments_data columns must have equal length"));
        }
        let _ = list;
        return Ok((0..n)
            .map(|i| BCSegmentData {
                velocity_min: vmin[i],
                velocity_max: vmax[i],
                bc_value: bc[i],
            })
            .collect());
    }
    if robj.is_list() {
        let list: List = robj.clone().try_into()?;
        let mut out = Vec::with_capacity(list.len());
        for item in list.values() {
            let m = robj_to_named_map(&item)?;
            let velocity_min = get_f64(&m, "velocity_min")?
                .ok_or_else(|| err_msg("BC segment requires 'velocity_min'"))?;
            let velocity_max = get_f64(&m, "velocity_max")?
                .ok_or_else(|| err_msg("BC segment requires 'velocity_max'"))?;
            let bc_value = get_f64(&m, "bc_value")?
                .or(get_f64(&m, "bc")?)
                .ok_or_else(|| err_msg("BC segment requires 'bc_value'"))?;
            out.push(BCSegmentData {
                velocity_min,
                velocity_max,
                bc_value,
            });
        }
        return Ok(out);
    }
    Err(err_msg(
        "bc_segments_data must be a data.frame or list of {velocity_min, velocity_max, bc_value}",
    ))
}

pub fn bc_segments_data_to_df(segs: &[BCSegmentData]) -> Result<Robj> {
    let vmin: Vec<f64> = segs.iter().map(|s| s.velocity_min).collect();
    let vmax: Vec<f64> = segs.iter().map(|s| s.velocity_max).collect();
    let bc: Vec<f64> = segs.iter().map(|s| s.bc_value).collect();
    make_data_frame(
        vec![
            ("velocity_min", r!(vmin)),
            ("velocity_max", r!(vmax)),
            ("bc_value", r!(bc)),
        ],
        segs.len(),
    )
}

/// A drag table from a `drag_table()` handle, a `data.frame` (columns `mach` and `cd`, or the
/// first two) or a named list (`mach_values`/`mach` and `cd_values`/`cd`).
pub fn parse_drag_table(robj: &Robj) -> Result<DragTable> {
    // The handle `drag_table()` returns is read as the table it holds, as its
    // `$as_data_frame()` would be; 0.52.0 refused it ("Expected a named R list").
    if robj.inherits("DragTableHandle") {
        let handle: &crate::mod_drag_bc::DragTableHandle = robj
            .try_into()
            .map_err(|_| err_msg("custom_drag_table is not a valid drag_table() handle"))?;
        return Ok(handle.table().clone());
    }
    if !robj.is_list() {
        return Err(err_msg(
            "custom_drag_table must be a drag_table() handle, a data.frame with the columns mach \
             and cd, or a list of mach_values and cd_values",
        ));
    }
    if robj.inherits("data.frame") && robj.is_list() {
        let map = robj_to_named_map(robj)?;
        let mach = if let Some(m) = map.get("mach").or_else(|| map.get("mach_values")) {
            get_vec_f64(m, "mach")?
        } else {
            let list: List = robj.clone().try_into()?;
            get_vec_f64(&list.elt(0)?, "mach")?
        };
        let cd = if let Some(c) = map.get("cd").or_else(|| map.get("cd_values")) {
            get_vec_f64(c, "cd")?
        } else {
            let list: List = robj.clone().try_into()?;
            get_vec_f64(&list.elt(1)?, "cd")?
        };
        return DragTable::try_new(mach, cd).map_err(|e| err_msg(e.to_string()));
    }
    let map = robj_to_named_map(robj)?;
    let mach = get_vec_f64(
        map.get("mach_values")
            .or_else(|| map.get("mach"))
            .ok_or_else(|| err_msg("drag_table requires 'mach_values' (or 'mach')"))?,
        "mach_values",
    )?;
    let cd = get_vec_f64(
        map.get("cd_values")
            .or_else(|| map.get("cd"))
            .ok_or_else(|| err_msg("drag_table requires 'cd_values' (or 'cd')"))?,
        "cd_values",
    )?;
    DragTable::try_new(mach, cd).map_err(|e| err_msg(e.to_string()))
}

pub fn drag_table_to_df(table: &DragTable) -> Result<Robj> {
    make_data_frame(
        vec![
            ("mach", r!(table.mach_values.clone())),
            ("cd", r!(table.cd_values.clone())),
        ],
        table.mach_values.len(),
    )
}

/// The CLI's `--powder-temp-sensitivity` default, 1 fps per degree F, in m/s per degree C.
pub const CLI_POWDER_SENSITIVITY_MPS_PER_C: f64 = 0.3048 * 9.0 / 5.0;
/// The CLI's `--powder-temp` default for the linear model, 70 F, in degrees C.
pub const CLI_POWDER_REFERENCE_TEMP_C: f64 = (70.0 - 32.0) * 5.0 / 9.0;

/// Convert an R named list into `BallisticInputs`, starting from `BallisticInputs::default()`
/// and applying every supplied named override.
/// Wind layers, for the `custom_layers` wind shear model, from a `data.frame` (or a named list
/// of equal-length numeric columns) whose columns are `cols`: the height above the ground in
/// metres, the speed in m/s and the direction the wind blows FROM, in radians when
/// `direction_radians` (as an inputs list's `wind_angle`) and in degrees otherwise (as a wind
/// segment's `angle_deg`). Any other column is refused, so a unit-named column cannot be read as
/// another unit. The engine validates the values (finite, a height and speed at or above 0, no
/// two layers at one height) when the layers are flown.
pub fn parse_wind_layer_columns(
    robj: &Robj,
    name: &str,
    cols: [&str; 3],
    direction_radians: bool,
) -> Result<Vec<WindLayer>> {
    if robj.is_null() {
        return Ok(Vec::new());
    }
    let shape = || {
        err_msg(format!(
            "{name} must be a data.frame with the columns {}, {} and {}, one row per layer",
            cols[0], cols[1], cols[2]
        ))
    };
    if !robj.is_list() {
        return Err(shape());
    }
    let map = robj_to_named_map(robj).map_err(|_| shape())?;
    if let Some(other) = map.keys().find(|k| !cols.contains(&k.as_str())) {
        return Err(err_msg(format!(
            "{name} has no column '{other}': its columns are {}, {} and {}",
            cols[0], cols[1], cols[2]
        )));
    }
    let column = |k: &str| -> Result<Vec<f64>> {
        let v = map.get(k).ok_or_else(|| {
            err_msg(format!(
                "{name} needs the column '{k}' (its columns are {}, {} and {})",
                cols[0], cols[1], cols[2]
            ))
        })?;
        get_vec_f64(v, &format!("{name}${k}"))
    };
    let heights = column(cols[0])?;
    let speeds = column(cols[1])?;
    let directions = column(cols[2])?;
    if speeds.len() != heights.len() || directions.len() != heights.len() {
        return Err(err_msg(format!("{name} columns must have equal length")));
    }
    Ok((0..heights.len())
        .map(|i| WindLayer {
            altitude_m: heights[i],
            speed_mps: speeds[i],
            direction_deg: if direction_radians {
                directions[i].to_degrees()
            } else {
                directions[i]
            },
        })
        .collect())
}

/// Whether a velocity-banded BC ladder is flown. Given segments are flown, as the CLI's
/// `--bc-segment` turns on `--use-bc-segments`: the engine flies `bc_segments_data` only with
/// `use_bc_segments` on, so 0.52.0 dropped segments given without it. A `use_bc_segments` the
/// caller gives still decides, and with no (or an empty) ladder the flag stays off, since on
/// its own it switches on the engine's automatic BC estimation.
pub fn use_bc_segments_flag(given: Option<bool>, ladder: Option<&[BCSegmentData]>) -> bool {
    given.unwrap_or_else(|| ladder.is_some_and(|segments| !segments.is_empty()))
}

/// Why a plastic tip of `tip` on a bullet whose stated length is `length` (`None`: not stated)
/// cannot be flown, in the engine's words ([`plastic_tip_length_refusal`]), naming the caller's
/// fields and `unit`; `None` when it can. The solver words it `plastic_tip_length = .. m with
/// bullet_length = .. m: <reason>`.
pub fn plastic_tip_refusal(
    tip: f64,
    length: Option<f64>,
    unit: &str,
    tip_name: &str,
    length_name: &str,
) -> Option<String> {
    let reason = plastic_tip_length_refusal(tip, length.unwrap_or(0.0))?;
    Some(match length {
        Some(l) => format!("{tip_name} = {tip} {unit} with {length_name} = {l} {unit}: {reason}"),
        None => format!("{tip_name} = {tip} {unit} without {length_name}: {reason}"),
    })
}

pub fn robj_to_ballistic_inputs(robj: &Robj) -> Result<BallisticInputs> {
    let mut inp = BallisticInputs::default();
    if robj.is_null() {
        return Ok(inp);
    }
    let map = robj_to_named_map(robj)?;

    let bc_value = get_f64(&map, "bc_value")?;
    let bc_type = get_string(&map, "bc_type")?;
    if let Some(v) = bc_value { inp.bc_value = v; }
    if let Some(v) = &bc_type { inp.bc_type = parse_drag_model(v)?; }
    if let Some(v) = get_string(&map, "bc_reference_standard")? {
        inp.bc_reference_standard = parse_bc_reference_standard(&v)?;
    }
    if let Some(v) = get_f64(&map, "bullet_mass")? { inp.bullet_mass = v; }
    if let Some(v) = get_f64(&map, "muzzle_velocity")? { inp.muzzle_velocity = v; }
    if let Some(v) = get_f64(&map, "bullet_diameter")? { inp.bullet_diameter = v; }
    let stated_length = get_f64(&map, "bullet_length")?;
    if let Some(v) = stated_length {
        inp.bullet_length = v;
    } else if map.contains_key("bullet_mass") || map.contains_key("bullet_diameter") {
        // Keep bullet_length physically consistent if mass/diameter changed and length omitted
        inp.bullet_length = ballistics_engine::stability::estimate_bullet_length_m(
            inp.bullet_diameter,
            inp.bullet_mass,
        );
    }
    // A plastic tip is part of the bullet's stated length (engine 0.54.0): refused, in the
    // solver's words, when it is negative, not finite, not shorter than the bullet, or given
    // without a stated `bullet_length` (an estimated length is not the bullet's).
    if let Some(tip) = get_f64(&map, "plastic_tip_length")? {
        if let Some(reason) =
            plastic_tip_refusal(tip, stated_length, "m", "plastic_tip_length", "bullet_length")
        {
            return Err(err_msg(reason));
        }
        inp.plastic_tip_length = tip;
    }

    if let Some(v) = get_f64(&map, "muzzle_angle")? { inp.muzzle_angle = v; }
    if let Some(v) = get_f64(&map, "target_distance")? { inp.target_distance = v; }
    if let Some(v) = get_f64(&map, "azimuth_angle")? { inp.azimuth_angle = v; }
    if let Some(v) = get_f64(&map, "shot_azimuth")? { inp.shot_azimuth = v; }
    if let Some(v) = get_f64(&map, "shooting_angle")? { inp.shooting_angle = v; }
    if let Some(v) = get_f64(&map, "cant_angle")? { inp.cant_angle = v; }
    if let Some(v) = get_f64(&map, "sight_height")? { inp.sight_height = v; }
    if let Some(v) = get_f64(&map, "sight_offset_lateral_m")? { inp.sight_offset_lateral_m = v; }
    if let Some(v) = get_f64(&map, "muzzle_height")? { inp.muzzle_height = v; }
    if let Some(v) = get_f64(&map, "target_height")? { inp.target_height = v; }
    if let Some(v) = get_f64(&map, "zero_poi_vertical_m")? { inp.zero_poi_vertical_m = v; }
    if let Some(v) = get_f64(&map, "zero_poi_horizontal_m")? { inp.zero_poi_horizontal_m = v; }
    if let Some(v) = get_f64(&map, "ground_threshold")? { inp.ground_threshold = v; }

    if let Some(v) = get_f64(&map, "altitude")? { inp.altitude = v; }
    if let Some(v) = get_f64(&map, "temperature")? { inp.temperature = v; }
    if let Some(v) = get_f64(&map, "pressure")? { inp.pressure = v; }
    if let Some(v) = get_f64(&map, "humidity_percent")? {
        inp.humidity_percent = v;
    } else if let Some(v) = get_f64(&map, "humidity")? {
        inp.humidity_percent = v;
    }
    if let Some(v) = get_f64(&map, "latitude")? { inp.latitude = Some(v); }

    if let Some(v) = get_f64(&map, "wind_speed")? { inp.wind_speed = v; }
    if let Some(v) = get_f64(&map, "wind_angle")? { inp.wind_angle = v; }
    // The `custom_layers` shear model's winds by height, in SI here (the R wrappers convert an
    // imperial list's feet and mph), the direction in radians as `wind_angle`.
    if let Some(v) = map.get("wind_layers") {
        inp.wind_layers =
            parse_wind_layer_columns(v, "wind_layers", ["height", "speed", "direction"], true)?;
    }

    if let Some(v) = get_f64(&map, "twist_rate")? { inp.twist_rate = v; }
    if let Some(v) = get_bool(&map, "is_twist_right")? { inp.is_twist_right = v; }
    if let Some(v) = get_f64(&map, "caliber_inches")? { inp.caliber_inches = v; }
    if let Some(v) = get_f64(&map, "weight_grains")? { inp.weight_grains = v; }
    if let Some(v) = get_string(&map, "manufacturer")? { inp.manufacturer = Some(v); }
    if let Some(v) = get_string(&map, "bullet_model")? { inp.bullet_model = Some(v); }
    if let Some(v) = get_string(&map, "bullet_id")? { inp.bullet_id = Some(v); }
    if let Some(v) = get_usize(&map, "bullet_cluster")? { inp.bullet_cluster = Some(v); }

    if let Some(v) = get_bool(&map, "use_rk4")? { inp.use_rk4 = v; }
    if let Some(v) = get_bool(&map, "use_adaptive_rk45")? { inp.use_adaptive_rk45 = v; }

    if let Some(v) = get_bool(&map, "enable_advanced_effects")? { inp.enable_advanced_effects = v; }
    if let Some(v) = get_bool(&map, "enable_magnus")? { inp.enable_magnus = v; }
    if let Some(v) = get_bool(&map, "enable_coriolis")? { inp.enable_coriolis = v; }
    if let Some(v) = get_bool(&map, "use_powder_sensitivity")? { inp.use_powder_sensitivity = v; }
    let powder_sensitivity = get_f64(&map, "powder_temp_sensitivity")?;
    if let Some(v) = powder_sensitivity { inp.powder_temp_sensitivity = v; }
    let powder_reference = get_f64(&map, "powder_temp")?;
    if let Some(v) = powder_reference { inp.powder_temp = v; }
    // The linear powder model switched on without its numbers flies the CLI's
    // `--use-powder-sensitivity` defaults, 1 fps/F from a 70 F reference, not the engine
    // struct's 0 m/s/C from 15 C (a model that changes nothing). Both are SI here, so the
    // default is the same in either unit system.
    if inp.use_powder_sensitivity {
        if powder_sensitivity.is_none() {
            inp.powder_temp_sensitivity = CLI_POWDER_SENSITIVITY_MPS_PER_C;
        }
        if powder_reference.is_none() {
            inp.powder_temp = CLI_POWDER_REFERENCE_TEMP_C;
        }
    }
    if let Some(v) = map.get("powder_temp_curve") {
        inp.powder_temp_curve = Some(robj_to_f64_pairs(v, "powder_temp_curve")?);
    }
    if let Some(v) = get_f64(&map, "powder_curve_temp_c")? { inp.powder_curve_temp_c = Some(v); }
    if let Some(v) = get_f64(&map, "tipoff_yaw")? { inp.tipoff_yaw = v; }
    if let Some(v) = get_f64(&map, "tipoff_decay_distance")? { inp.tipoff_decay_distance = v; }
    if let Some(v) = get_f64(&map, "cd_delta2")? { inp.cd_delta2 = v; }
    if let Some(v) = map.get("bc_segments") {
        inp.bc_segments = Some(robj_to_f64_pairs(v, "bc_segments")?);
    }
    if let Some(v) = map.get("bc_segments_data") {
        inp.bc_segments_data = Some(parse_bc_segments_data(v)?);
    }
    inp.use_bc_segments = use_bc_segments_flag(
        get_bool(&map, "use_bc_segments")?,
        inp.bc_segments_data.as_deref(),
    );
    // A BC (or a BC ladder) without `bc_type` is refused, not flown as the struct's G1: a BC
    // means nothing without the drag model it was published for. Given neither, the list
    // flies the default pair, 0.5 G1.
    if bc_type.is_none() {
        if let Some(v) = bc_value {
            return Err(bc_without_model("bc_value", &[v], "bc_type"));
        }
        if let Some(segs) = &inp.bc_segments_data {
            let bcs: Vec<f64> = segs.iter().map(|s| s.bc_value).collect();
            return Err(bc_without_model("bc_segments_data", &bcs, "bc_type"));
        }
        if let Some(pairs) = &inp.bc_segments {
            let bcs: Vec<f64> = pairs.iter().map(|p| p.1).collect();
            return Err(bc_without_model("bc_segments", &bcs, "bc_type"));
        }
    }
    if let Some(v) = get_bool(&map, "use_enhanced_spin_drift")? { inp.use_enhanced_spin_drift = v; }
    if let Some(v) = get_bool(&map, "use_form_factor")? { inp.use_form_factor = v; }
    if let Some(v) = get_bool(&map, "enable_wind_shear")? { inp.enable_wind_shear = v; }
    if let Some(v) = get_string(&map, "wind_shear_model")? {
        inp.wind_shear_model = canonical_wind_shear_model(&v)?;
    } else if inp.enable_wind_shear {
        // Shear switched on without a model is the CLI's `--enable-wind-shear`, whose
        // `--wind-shear-model` defaults to the power law. The engine struct's own default,
        // "none", would leave the switch doing nothing.
        inp.wind_shear_model = "power_law".to_owned();
    }
    if let Some(v) = get_bool(&map, "enable_trajectory_sampling")? {
        inp.enable_trajectory_sampling = v;
    }
    if let Some(v) = get_f64(&map, "sample_interval")? { inp.sample_interval = v; }
    if let Some(v) = get_string(&map, "drops_reference")? {
        inp.drops_reference = parse_drops_reference(&v)?;
    }
    if let Some(v) = get_bool(&map, "enable_pitch_damping")? { inp.enable_pitch_damping = v; }
    if let Some(v) = get_bool(&map, "enable_precession_nutation")? {
        inp.enable_precession_nutation = v;
    }
    if let Some(v) = get_bool(&map, "enable_aerodynamic_jump")? { inp.enable_aerodynamic_jump = v; }
    if let Some(v) = get_bool(&map, "use_cluster_bc")? { inp.use_cluster_bc = v; }
    if let Some(v) = map.get("custom_drag_table") {
        inp.custom_drag_table = Some(parse_drag_table(v)?);
    }
    if let Some(v) = get_f64(&map, "cd_scale")? { inp.cd_scale = v; }
    if let Some(v) = get_bool(&map, "custom_drag_reference")? { inp.custom_drag_reference = v; }
    if let Some(v) = get_string(&map, "bc_type_str")? { inp.bc_type_str = Some(v); }

    // The derived imperial mirror fields, from the SI values, exactly as
    // `normalize_for_solve` derives them. Entry points that skip that step (the derivative,
    // jump and fast-integration kernels) otherwise read the DEFAULT bullet's .30 cal / 154 gr.
    inp.caliber_inches = inp.bullet_diameter / 0.0254;
    inp.weight_grains = inp.bullet_mass / ballistics_engine::constants::GRAINS_TO_KG;

    Ok(inp)
}

pub fn robj_to_wind_conditions(robj: &Robj) -> Result<WindConditions> {
    let mut w = WindConditions::default();
    if robj.is_null() {
        return Ok(w);
    }
    let map = robj_to_named_map(robj)?;
    if let Some(v) = get_f64(&map, "speed")? { w.speed = v; }
    if let Some(v) = get_f64(&map, "direction")? { w.direction = v; }
    if let Some(v) = get_f64(&map, "vertical_speed")? { w.vertical_speed = v; }
    Ok(w)
}

/// The powder model reads the AIR temperature from the inputs (`normalize_for_solve`), but
/// here the atmosphere is a separate argument. Copy the temperature the solve flies (the
/// presence rule applied: a typed reading as typed, an omitted one the ICAO value at the
/// altitude) onto the inputs, as the CLI, the FFI and WASM do; otherwise the powder
/// sensitivity and curve always evaluate at the inputs' default 15 °C. With no atmosphere the
/// inputs' own temperature stands.
pub fn sync_powder_air_temperature(
    inp: &mut BallisticInputs,
    air_given: bool,
    a: &AtmosphericConditions,
    presence: StationAtmospherePresence,
) {
    if air_given {
        inp.temperature = a.resolved_station(presence).0;
    }
}

/// The wind an inputs list names itself: `wind_speed` (m/s) and `wind_angle` (radians), which
/// the R wrappers have already converted from imperial. `None` when it names neither.
pub fn inputs_wind(inputs: &Robj) -> Result<Option<WindConditions>> {
    let map = robj_to_named_map(inputs)?;
    let speed = get_f64(&map, "wind_speed")?;
    let angle = get_f64(&map, "wind_angle")?;
    if speed.is_none() && angle.is_none() {
        return Ok(None);
    }
    Ok(Some(WindConditions {
        speed: speed.unwrap_or(0.0),
        direction: angle.unwrap_or(0.0),
        vertical_speed: 0.0,
    }))
}

/// The air an inputs list names itself: `altitude` (m), `temperature` (°C), `pressure` (station
/// hPa) and `humidity_percent` (or `humidity`), already converted from imperial. A named
/// temperature or pressure is a reading and flies as given; one left out is the ICAO standard
/// value at the altitude, as in `atmospheric_conditions()`. `None` when it names none of them.
pub fn inputs_air(
    inputs: &Robj,
) -> Result<Option<(AtmosphericConditions, StationAtmospherePresence)>> {
    let map = robj_to_named_map(inputs)?;
    let temperature = get_f64(&map, "temperature")?;
    let pressure = get_f64(&map, "pressure")?;
    let humidity = match get_f64(&map, "humidity_percent")? {
        Some(h) => Some(h),
        None => get_f64(&map, "humidity")?,
    };
    let altitude = get_f64(&map, "altitude")?;
    if temperature.is_none() && pressure.is_none() && humidity.is_none() && altitude.is_none() {
        return Ok(None);
    }
    let d = AtmosphericConditions::default();
    Ok(Some((
        AtmosphericConditions {
            temperature: temperature.unwrap_or(d.temperature),
            pressure: pressure.unwrap_or(d.pressure),
            humidity: humidity.unwrap_or(d.humidity),
            altitude: altitude.unwrap_or(d.altitude),
        },
        StationAtmospherePresence::new(temperature.is_some(), pressure.is_some()),
    )))
}

/// The wind a call flies, by the rule the Python binding follows since 0.52.0: the `wind`
/// argument when it is given; otherwise the inputs list's own `wind_speed` / `wind_angle` when
/// it names either (they used to be dropped); otherwise no wind.
pub fn resolve_wind(wind: &Robj, inputs: &Robj) -> Result<WindConditions> {
    if !wind.is_null() {
        return robj_to_wind_conditions(wind);
    }
    Ok(inputs_wind(inputs)?.unwrap_or_default())
}

/// The air a call flies, by the same rule: the `atmosphere` argument when it is given;
/// otherwise the air the inputs list names (see [`inputs_air`]); otherwise standard sea-level
/// air. The flag is `true` when air was given either way, for
/// [`sync_powder_air_temperature`].
pub fn resolve_atmosphere(
    atmosphere: &Robj,
    inputs: &Robj,
) -> Result<(AtmosphericConditions, StationAtmospherePresence, bool)> {
    if !atmosphere.is_null() {
        let (a, presence) = robj_to_atmosphere_with_presence(atmosphere)?;
        return Ok((a, presence, true));
    }
    match inputs_air(inputs)? {
        Some((a, presence)) => Ok((a, presence, true)),
        None => {
            let (a, presence) = robj_to_atmosphere_with_presence(atmosphere)?;
            Ok((a, presence, false))
        }
    }
}

/// Convert an R named list into `(AtmosphericConditions, StationAtmospherePresence)` so
/// callers that supply temperature and/or pressure preserve exact presence semantics.
pub fn robj_to_atmosphere_with_presence(
    robj: &Robj,
) -> Result<(AtmosphericConditions, StationAtmospherePresence)> {
    let mut a = AtmosphericConditions::default();
    if robj.is_null() {
        return Ok((a, StationAtmospherePresence::NEITHER));
    }
    let map = robj_to_named_map(robj)?;
    let mut temp_supplied = false;
    let mut press_supplied = false;
    if let Some(v) = get_f64(&map, "temperature")? {
        a.temperature = v;
        temp_supplied = true;
    }
    if let Some(v) = get_f64(&map, "pressure")? {
        a.pressure = v;
        press_supplied = true;
    }
    if let Some(v) = get_f64(&map, "humidity")? {
        a.humidity = v;
    } else if let Some(v) = get_f64(&map, "humidity_percent")? {
        a.humidity = v;
    }
    if let Some(v) = get_f64(&map, "altitude")? {
        a.altitude = v;
    }
    if let Some(b) = get_bool(&map, "temperature_supplied")? {
        temp_supplied = b;
    }
    if let Some(b) = get_bool(&map, "pressure_supplied")? {
        press_supplied = b;
    }
    Ok((
        a,
        StationAtmospherePresence::new(temp_supplied, press_supplied),
    ))
}

/// Segment keys that state no unit. `speed`, `angle`, `temperature` and the rest used to be
/// read as km/h, degrees, °C, hPa and percent, while the same names mean m/s (or mph), radians,
/// °C (or °F) and a fraction elsewhere in the same call, so `angle = pi / 2` flew as 1.6
/// degrees. Refuse them, naming the key to use.
fn refuse_unitless_segment_keys(
    map: &std::collections::HashMap<String, Robj>,
    what: &str,
    keys: &[(&str, &str)],
) -> Result<()> {
    for (bare, explicit) in keys {
        if map.contains_key(*bare) {
            return Err(err_msg(format!(
                "{what}: the key `{bare}` states no unit; use `{explicit}`"
            )));
        }
    }
    Ok(())
}

pub fn parse_wind_segments(robj: &Robj) -> Result<Vec<WindSegment>> {
    if robj.is_null() {
        return Ok(Vec::new());
    }
    if robj.inherits("data.frame") && robj.is_list() {
        let map = robj_to_named_map(robj)?;
        refuse_unitless_segment_keys(&map, "wind_segments", &[("speed", "speed_kmh"), ("angle", "angle_deg"), ("until", "until_m"), ("vertical", "vertical_mps")])?;
        let speed = get_vec_f64(
            map.get("speed_kmh")
                .ok_or_else(|| err_msg("wind_segments requires 'speed_kmh'"))?,
            "speed_kmh",
        )?;
        let angle = get_vec_f64(
            map.get("angle_deg")
                .ok_or_else(|| err_msg("wind_segments requires 'angle_deg'"))?,
            "angle_deg",
        )?;
        let until = get_vec_f64(
            map.get("until_m")
                .ok_or_else(|| err_msg("wind_segments requires 'until_m'"))?,
            "until_m",
        )?;
        let vert = match map.get("vertical_mps") {
            Some(v) => get_vec_f64(v, "vertical_mps")?,
            None => vec![0.0; speed.len()],
        };
        let n = speed.len();
        if angle.len() != n || until.len() != n || vert.len() != n {
            return Err(err_msg("wind_segments columns must have equal length"));
        }
        return Ok((0..n)
            .map(|i| WindSegment {
                speed_kmh: speed[i],
                angle_deg: angle[i],
                until_m: until[i],
                vertical_mps: vert[i],
            })
            .collect());
    }
    if robj.is_list() {
        let list: List = robj.clone().try_into()?;
        let mut out = Vec::with_capacity(list.len());
        for item in list.values() {
            let m = robj_to_named_map(&item)?;
            refuse_unitless_segment_keys(&m, "wind segment", &[("speed", "speed_kmh"), ("angle", "angle_deg"), ("until", "until_m"), ("vertical", "vertical_mps")])?;
            let speed_kmh = get_f64(&m, "speed_kmh")?
                .ok_or_else(|| err_msg("wind segment requires 'speed_kmh'"))?;
            let angle_deg = get_f64(&m, "angle_deg")?
                .ok_or_else(|| err_msg("wind segment requires 'angle_deg'"))?;
            let until_m = get_f64(&m, "until_m")?
                .ok_or_else(|| err_msg("wind segment requires 'until_m'"))?;
            let vertical_mps = get_f64(&m, "vertical_mps")?.unwrap_or(0.0);
            out.push(WindSegment {
                speed_kmh,
                angle_deg,
                until_m,
                vertical_mps,
            });
        }
        return Ok(out);
    }
    Err(err_msg(
        "wind_segments must be a data.frame or list of {speed_kmh, angle_deg, until_m, vertical_mps}",
    ))
}

pub fn parse_atmo_segments(robj: &Robj) -> Result<Vec<AtmoSegment>> {
    if robj.is_null() {
        return Ok(Vec::new());
    }
    if robj.inherits("data.frame") && robj.is_list() {
        let map = robj_to_named_map(robj)?;
        refuse_unitless_segment_keys(&map, "atmo_segments", &[("temperature", "temperature_c"), ("pressure", "pressure_hpa"), ("humidity", "humidity_percent"), ("until", "until_m")])?;
        let temp = get_vec_f64(
            map.get("temperature_c")
                .ok_or_else(|| err_msg("atmo_segments requires 'temperature_c'"))?,
            "temperature_c",
        )?;
        let press = get_vec_f64(
            map.get("pressure_hpa")
                .ok_or_else(|| err_msg("atmo_segments requires 'pressure_hpa'"))?,
            "pressure_hpa",
        )?;
        let hum = get_vec_f64(
            map.get("humidity_percent")
                .ok_or_else(|| err_msg("atmo_segments requires 'humidity_percent'"))?,
            "humidity_percent",
        )?;
        let until = get_vec_f64(
            map.get("until_m")
                .ok_or_else(|| err_msg("atmo_segments requires 'until_m'"))?,
            "until_m",
        )?;
        let n = temp.len();
        if press.len() != n || hum.len() != n || until.len() != n {
            return Err(err_msg("atmo_segments columns must have equal length"));
        }
        return Ok((0..n).map(|i| (temp[i], press[i], hum[i], until[i])).collect());
    }
    if robj.is_list() {
        let list: List = robj.clone().try_into()?;
        let mut out = Vec::with_capacity(list.len());
        for item in list.values() {
            let m = robj_to_named_map(&item)?;
            refuse_unitless_segment_keys(&m, "atmo segment", &[("temperature", "temperature_c"), ("pressure", "pressure_hpa"), ("humidity", "humidity_percent"), ("until", "until_m")])?;
            let t = get_f64(&m, "temperature_c")?
                .ok_or_else(|| err_msg("atmo segment requires 'temperature_c'"))?;
            let p = get_f64(&m, "pressure_hpa")?
                .ok_or_else(|| err_msg("atmo segment requires 'pressure_hpa'"))?;
            let h = get_f64(&m, "humidity_percent")?
                .unwrap_or(50.0);
            let u = get_f64(&m, "until_m")?
                .ok_or_else(|| err_msg("atmo segment requires 'until_m'"))?;
            out.push((t, p, h, u));
        }
        return Ok(out);
    }
    Err(err_msg(
        "atmo_segments must be a data.frame or list of {temperature_c, pressure_hpa, humidity_percent, until_m}",
    ))
}

pub fn termination_to_str(t: TrajectoryTermination) -> &'static str {
    match t {
        TrajectoryTermination::MaxRange => "max_range",
        TrajectoryTermination::GroundThreshold => "ground_threshold",
        TrajectoryTermination::TimeLimit => "time_limit",
        TrajectoryTermination::VelocityFloor => "velocity_floor",
    }
}

pub fn angular_state_to_robj(s: &AngularState) -> Robj {
    list!(
        pitch_angle = s.pitch_angle,
        yaw_angle = s.yaw_angle,
        pitch_rate = s.pitch_rate,
        yaw_rate = s.yaw_rate,
        precession_angle = s.precession_angle,
        nutation_phase = s.nutation_phase
    )
    .into()
}

pub fn robj_to_angular_state(robj: &Robj) -> Result<AngularState> {
    let m = robj_to_named_map(robj)?;
    Ok(AngularState {
        pitch_angle: get_f64(&m, "pitch_angle")?.unwrap_or(0.0),
        yaw_angle: get_f64(&m, "yaw_angle")?.unwrap_or(0.0),
        pitch_rate: get_f64(&m, "pitch_rate")?.unwrap_or(0.0),
        yaw_rate: get_f64(&m, "yaw_rate")?.unwrap_or(0.0),
        precession_angle: get_f64(&m, "precession_angle")?.unwrap_or(0.0),
        nutation_phase: get_f64(&m, "nutation_phase")?.unwrap_or(0.0),
    })
}

pub fn aero_jump_to_robj(a: &AerodynamicJumpComponents) -> Robj {
    list!(
        vertical_jump_moa = a.vertical_jump_moa,
        horizontal_jump_moa = a.horizontal_jump_moa,
        jump_angle_rad = a.jump_angle_rad,
        magnus_component_moa = a.magnus_component_moa,
        yaw_component_moa = a.yaw_component_moa,
        stabilization_factor = a.stabilization_factor
    )
    .into()
}

pub fn robj_to_aero_jump(robj: &Robj) -> Result<AerodynamicJumpComponents> {
    let m = robj_to_named_map(robj)?;
    Ok(AerodynamicJumpComponents {
        vertical_jump_moa: get_f64(&m, "vertical_jump_moa")?.unwrap_or(0.0),
        horizontal_jump_moa: get_f64(&m, "horizontal_jump_moa")?.unwrap_or(0.0),
        jump_angle_rad: get_f64(&m, "jump_angle_rad")?.unwrap_or(0.0),
        magnus_component_moa: get_f64(&m, "magnus_component_moa")?.unwrap_or(0.0),
        yaw_component_moa: get_f64(&m, "yaw_component_moa")?.unwrap_or(0.0),
        stabilization_factor: get_f64(&m, "stabilization_factor")?.unwrap_or(0.0),
    })
}

pub fn trajectory_points_to_df(points: &[TrajectoryPoint]) -> Result<Robj> {
    let n = points.len();
    let mut time = Vec::with_capacity(n);
    let mut x = Vec::with_capacity(n);
    let mut y = Vec::with_capacity(n);
    let mut z = Vec::with_capacity(n);
    let mut velocity = Vec::with_capacity(n);
    let mut energy = Vec::with_capacity(n);
    let mut cd = Vec::with_capacity(n);
    for p in points {
        time.push(p.time);
        x.push(p.position.x);
        y.push(p.position.y);
        z.push(p.position.z);
        velocity.push(p.velocity_magnitude);
        energy.push(p.kinetic_energy);
        cd.push(opt_f64_to_rfloat(p.drag_coefficient));
    }
    make_data_frame(
        vec![
            ("time", r!(time)),
            ("x", r!(x)),
            ("y", r!(y)),
            ("z", r!(z)),
            ("velocity_magnitude", r!(velocity)),
            ("kinetic_energy", r!(energy)),
            ("drag_coefficient", Doubles::from_values(cd).into()),
        ],
        n,
    )
}

pub fn trajectory_samples_to_df(samples: &[TrajectorySample]) -> Result<Robj> {
    let n = samples.len();
    let mut distance_m = Vec::with_capacity(n);
    let mut drop_m = Vec::with_capacity(n);
    let mut wind_drift_m = Vec::with_capacity(n);
    let mut velocity_mps = Vec::with_capacity(n);
    let mut energy_j = Vec::with_capacity(n);
    let mut time_s = Vec::with_capacity(n);
    let mut flags = Vec::with_capacity(n);
    for s in samples {
        distance_m.push(s.distance_m);
        drop_m.push(s.drop_m);
        wind_drift_m.push(s.wind_drift_m);
        velocity_mps.push(s.velocity_mps);
        energy_j.push(s.energy_j);
        time_s.push(s.time_s);
        let flag_str = s
            .flags
            .iter()
            .map(|f| f.to_string())
            .collect::<Vec<_>>()
            .join(",");
        flags.push(flag_str);
    }
    make_data_frame(
        vec![
            ("distance_m", r!(distance_m)),
            ("drop_m", r!(drop_m)),
            ("wind_drift_m", r!(wind_drift_m)),
            ("velocity_mps", r!(velocity_mps)),
            ("energy_j", r!(energy_j)),
            ("time_s", r!(time_s)),
            ("flags", r!(flags)),
        ],
        n,
    )
}

pub fn obs_flag_to_str(f: TrajectoryObservationFlag) -> &'static str {
    match f {
        TrajectoryObservationFlag::Transonic => "transonic",
        TrajectoryObservationFlag::Subsonic => "subsonic",
        TrajectoryObservationFlag::Terminal => "terminal",
        TrajectoryObservationFlag::GroundThreshold => "ground_threshold",
    }
}

pub fn trajectory_observation_to_robj(obs: &TrajectoryObservation) -> Robj {
    let flags: Vec<&str> = obs.flags.iter().map(|&f| obs_flag_to_str(f)).collect();
    list!(
        distance_m = obs.distance_m,
        time_s = obs.time_s,
        speed_mps = obs.speed_mps,
        energy_j = obs.energy_j,
        drop_m = obs.drop_m,
        windage_m = obs.windage_m,
        mach = obs.mach,
        flags = flags
    )
    .into()
}

pub fn trajectory_observations_to_df(obs: &[TrajectoryObservation]) -> Result<Robj> {
    let n = obs.len();
    let mut distance_m = Vec::with_capacity(n);
    let mut time_s = Vec::with_capacity(n);
    let mut speed_mps = Vec::with_capacity(n);
    let mut energy_j = Vec::with_capacity(n);
    let mut drop_m = Vec::with_capacity(n);
    let mut windage_m = Vec::with_capacity(n);
    let mut mach = Vec::with_capacity(n);
    let mut flags = Vec::with_capacity(n);
    for o in obs {
        distance_m.push(o.distance_m);
        time_s.push(o.time_s);
        speed_mps.push(o.speed_mps);
        energy_j.push(o.energy_j);
        drop_m.push(o.drop_m);
        windage_m.push(o.windage_m);
        mach.push(o.mach);
        flags.push(
            o.flags
                .iter()
                .map(|&f| obs_flag_to_str(f))
                .collect::<Vec<_>>()
                .join(","),
        );
    }
    make_data_frame(
        vec![
            ("distance_m", r!(distance_m)),
            ("time_s", r!(time_s)),
            ("speed_mps", r!(speed_mps)),
            ("energy_j", r!(energy_j)),
            ("drop_m", r!(drop_m)),
            ("windage_m", r!(windage_m)),
            ("mach", r!(mach)),
            ("flags", r!(flags)),
        ],
        n,
    )
}

pub fn trajectory_result_to_robj(res: &TrajectoryResult) -> Result<Robj> {
    let points_df = trajectory_points_to_df(&res.points)?;
    let sampled_df = match &res.sampled_points {
        Some(s) => trajectory_samples_to_df(s)?,
        None => nil_value(),
    };
    let ang = match &res.angular_state {
        Some(a) => angular_state_to_robj(a),
        None => nil_value(),
    };
    let aj = match &res.aerodynamic_jump {
        Some(a) => aero_jump_to_robj(a),
        None => nil_value(),
    };
    Ok(list!(
        max_range = res.max_range,
        max_height = res.max_height,
        time_of_flight = res.time_of_flight,
        impact_velocity = res.impact_velocity,
        impact_energy = res.impact_energy,
        projectile_mass_kg = res.projectile_mass_kg,
        line_of_sight_height_m = res.line_of_sight_height_m,
        station_speed_of_sound_mps = res.station_speed_of_sound_mps,
        termination = termination_to_str(res.termination),
        points = points_df,
        sampled_points = sampled_df,
        line_of_sight_crossings_m = res.line_of_sight_crossings_m.clone(),
        min_pitch_damping = opt_f64_to_robj(res.min_pitch_damping),
        transonic_mach = opt_f64_to_robj(res.transonic_mach),
        angular_state = ang,
        max_yaw_angle = opt_f64_to_robj(res.max_yaw_angle),
        max_precession_angle = opt_f64_to_robj(res.max_precession_angle),
        aerodynamic_jump = aj,
        mach_1_2_distance_m = opt_f64_to_robj(res.mach_1_2_distance_m),
        mach_1_0_distance_m = opt_f64_to_robj(res.mach_1_0_distance_m),
        mach_0_9_distance_m = opt_f64_to_robj(res.mach_0_9_distance_m)
    )
    .into())
}

pub fn zero_crossings_to_robj(z: &ZeroCrossings) -> Robj {
    list!(
        near_m = opt_f64_to_robj(z.near_m),
        far_m = opt_f64_to_robj(z.far_m)
    )
    .into()
}

pub fn bc_estimate_to_robj(e: &BcEstimate) -> Robj {
    list!(
        bc = e.bc,
        rms_error = e.rms_error,
        drag_model = drag_model_to_str(e.drag_model),
        mode = match e.mode {
            BcFitMode::Drop => "drop",
            BcFitMode::Velocity => "velocity",
        },
        at_bound = e.at_bound
    )
    .into()
}

pub fn robj_to_mc_params(robj: &Robj) -> Result<MonteCarloParams> {
    let map = robj_to_named_map(robj)?;
    Ok(MonteCarloParams {
        num_simulations: get_usize(&map, "num_simulations")?.unwrap_or(1000),
        velocity_std_dev: get_f64(&map, "velocity_std_dev")?.unwrap_or(0.0),
        angle_std_dev: get_f64(&map, "angle_std_dev")?.unwrap_or(0.0),
        bc_std_dev: get_f64(&map, "bc_std_dev")?.unwrap_or(0.0),
        wind_speed_std_dev: get_f64(&map, "wind_speed_std_dev")?.unwrap_or(0.0),
        target_distance: get_f64(&map, "target_distance")?,
        base_wind_speed: get_f64(&map, "base_wind_speed")?.unwrap_or(0.0),
        base_wind_direction: get_f64(&map, "base_wind_direction")?.unwrap_or(0.0),
        azimuth_std_dev: get_f64(&map, "azimuth_std_dev")?.unwrap_or(0.0),
    })
}

pub fn robj_to_mc_convergence(robj: &Robj) -> Result<McConvergence> {
    let map = robj_to_named_map(robj)?;
    // An omitted field takes the engine's own default, the CLI's `--adaptive` defaults.
    let d = McConvergence::default();
    let level = match get_string(&map, "level")? {
        Some(s) => parse_confidence_level(&s)?,
        None => d.level,
    };
    let target_half_width = get_f64(&map, "target_half_width")?.unwrap_or(d.target_half_width);
    let min_samples = match get_f64(&map, "min_samples")? {
        Some(v) => f64_to_u64(v, "min_samples")?,
        None => d.min_samples,
    };
    let max_samples = match get_f64(&map, "max_samples")? {
        Some(v) => f64_to_u64(v, "max_samples")?,
        None => d.max_samples,
    };
    let batch_size = match get_f64(&map, "batch_size")? {
        Some(v) => f64_to_u64(v, "batch_size")?,
        None => d.batch_size,
    };
    let conv = McConvergence {
        level,
        target_half_width,
        min_samples,
        max_samples,
        batch_size,
    };
    conv.validate().map_err(err_msg)?;
    Ok(conv)
}

/// A group's miss radii as R gets them from `radial_dispersion()` and `run_monte_carlo()`'s
/// `dispersion`: the fields of the CLI's `monte-carlo -o json` `dispersion` object, in the
/// units of the impacts, plus `min_shots_beyond`.
pub fn radial_dispersion_to_robj(rd: &RadialDispersion, sigma_confidence: f64) -> Result<Robj> {
    // The engine carries the 90 % interval; another level is computed from the same group.
    let (sigma_lower, sigma_upper) = if sigma_confidence == rd.sigma_confidence {
        (rd.rayleigh_sigma_lower, rd.rayleigh_sigma_upper)
    } else {
        rd.sigma_interval(sigma_confidence).ok_or_else(|| {
            err_msg(format!(
                "sigma_confidence must be between 0 and 1 (exclusive), not {sigma_confidence}"
            ))
        })?
    };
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
        sigma_confidence = sigma_confidence,
        rayleigh_sigma_lower = sigma_lower,
        rayleigh_sigma_upper = sigma_upper,
        rayleigh_mean_radius = rd.rayleigh_mean_radius,
        rayleigh_r50 = rd.rayleigh_r50,
        rayleigh_r90 = rd.rayleigh_r90,
        rayleigh_r95 = rd.rayleigh_r95,
        rayleigh_r99 = rd.rayleigh_r99,
        measured_supported = supported,
        min_shots_beyond = MEASURED_PERCENTILE_MIN_SHOTS_BEYOND as i32
    )
    .into())
}

pub fn mc_results_to_robj(res: &MonteCarloResults, hit_radius_m: f64) -> Result<Robj> {
    let n = res.impact_positions.len();
    let mut x = Vec::with_capacity(n);
    let mut y = Vec::with_capacity(n);
    let mut z = Vec::with_capacity(n);
    let mut reached = Vec::with_capacity(n);
    for p in &res.impact_positions {
        x.push(p.x);
        y.push(p.y);
        z.push(p.z);
        reached.push(MonteCarloResults::position_reached_target(p));
    }
    let impacts_df = make_data_frame(
        vec![
            ("x", r!(x)),
            ("y", r!(y)),
            ("z", r!(z)),
            ("reached_target", r!(reached)),
        ],
        n,
    )?;
    let (p_hat, (ci_lo, ci_hi), n_trials) =
        res.hit_probability_wilson(hit_radius_m, ConfidenceLevel::P95);
    Ok(list!(
        ranges = res.ranges.clone(),
        impact_velocities = res.impact_velocities.clone(),
        impacts = impacts_df,
        target_arrival_count = res.target_arrival_count() as f64,
        target_shortfall_fraction = res.target_shortfall_fraction(),
        target_plane_cep = opt_f64_to_robj(res.target_plane_cep()),
        // The arrivals' miss radii about their own centre, as the CLI's JSON `dispersion`
        // (MonteCarloResults::target_plane_dispersion: x lateral, y vertical, metres); NULL
        // when fewer than 2 trials reached the target plane.
        dispersion = match res.target_plane_dispersion() {
            Some(rd) => radial_dispersion_to_robj(&rd, rd.sigma_confidence)?,
            None => nil_value(),
        },
        hit_probability = res.hit_probability(hit_radius_m),
        hit_probability_wilson_95 = list!(
            p_hat = p_hat,
            lower = ci_lo,
            upper = ci_hi,
            trials = n_trials as f64
        )
    )
    .into())
}
