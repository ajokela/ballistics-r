use crate::convert::*;
use crate::mappers::*;
use ballistics_engine::atmosphere::StationAtmospherePresence;
use ballistics_engine::terminal_commands::{self, UnitConverter};
use ballistics_engine::wind::{
    self, ConstantField, EkmanProfile, HeightOffset, LogProfile, ProfileField, ProfileLevel,
    WindField, WindSock,
};
use ballistics_engine::wind_scenarios::{
    self, CorridorLoad, NamedWindScenario, RobustHoldFormat, RobustHoldRequest, TargetSpec,
    WindScenarioSetV1,
};
use ballistics_engine::wind_shear::{
    self, WindLayer, WindShearModel, WindShearProfile, WindShearWindSock,
};
use extendr_api::prelude::*;
use extendr_api::Result;
use nalgebra::Vector3;

/// A wind-shear model name, read with every alias [`canonical_wind_shear_model`] takes, so a
/// profile and a ratio accept the same names as the inputs lists.
fn parse_wind_shear_model(s: &str) -> Result<WindShearModel> {
    Ok(match canonical_wind_shear_model(s)?.as_str() {
        "logarithmic" => WindShearModel::Logarithmic,
        "power_law" => WindShearModel::PowerLaw,
        "ekman_spiral" => WindShearModel::EkmanSpiral,
        "custom_layers" => WindShearModel::CustomLayers,
        _ => WindShearModel::None,
    })
}

fn parse_wind_layer(robj: &Robj) -> Result<WindLayer> {
    let m = robj_to_named_map(robj)?;
    Ok(WindLayer {
        altitude_m: get_f64(&m, "altitude_m")?.unwrap_or(0.0),
        speed_mps: get_f64(&m, "speed_mps")?.unwrap_or(0.0),
        direction_deg: get_f64(&m, "direction_deg")?.unwrap_or(0.0),
    })
}

fn parse_wind_shear_profile(robj: &Robj) -> Result<WindShearProfile> {
    let mut prof = WindShearProfile::default();
    if robj.is_null() {
        return Ok(prof);
    }
    let m = robj_to_named_map(robj)?;
    if let Some(s) = get_string(&m, "model")? {
        prof.model = parse_wind_shear_model(&s)?;
    }
    if let Some(sw) = m.get("surface_wind") {
        prof.surface_wind = parse_wind_layer(sw)?;
    }
    if let Some(v) = get_f64(&m, "reference_height")? {
        prof.reference_height = v;
    }
    if let Some(v) = get_f64(&m, "roughness_length")? {
        prof.roughness_length = v;
    }
    if let Some(v) = get_f64(&m, "power_exponent")? {
        prof.power_exponent = v;
    }
    if let Some(gw) = m.get("geostrophic_wind") {
        if !gw.is_null() {
            prof.geostrophic_wind = Some(parse_wind_layer(gw)?);
        }
    }
    if let Some(v) = get_f64(&m, "latitude_deg")? {
        prof.latitude_deg = Some(v);
    }
    if let Some(cl) = m.get("custom_layers") {
        if !cl.is_null() {
            if cl.inherits("data.frame") && cl.is_list() {
                let cm = robj_to_named_map(cl)?;
                let alts = get_vec_f64(cm.get("altitude_m").ok_or_else(|| err_msg("custom_layers requires altitude_m"))?, "altitude_m")?;
                let spds = get_vec_f64(cm.get("speed_mps").ok_or_else(|| err_msg("custom_layers requires speed_mps"))?, "speed_mps")?;
                let dirs = get_vec_f64(cm.get("direction_deg").ok_or_else(|| err_msg("custom_layers requires direction_deg"))?, "direction_deg")?;
                let n = alts.len();
                if spds.len() != n || dirs.len() != n {
                    return Err(err_msg("custom_layers columns must have equal length"));
                }
                prof.custom_layers = (0..n)
                    .map(|i| WindLayer {
                        altitude_m: alts[i],
                        speed_mps: spds[i],
                        direction_deg: dirs[i],
                    })
                    .collect();
            } else if cl.is_list() {
                let list: List = cl.clone().try_into()?;
                let mut layers = Vec::with_capacity(list.len());
                for item in list.values() {
                    layers.push(parse_wind_layer(&item)?);
                }
                prof.custom_layers = layers;
            }
        }
    }
    Ok(prof)
}

/// A profile that can give its wind, or the engine's reason it cannot: an `ekman_spiral`
/// profile without a latitude at least 5 degrees from the equator (or a geostrophic wind), or a
/// `custom_layers` profile without valid layers. The engine's unchecked profile would carry the
/// logarithmic surface layer to every height, or the surface wind, instead.
fn checked_wind_shear_profile(robj: &Robj) -> Result<WindShearProfile> {
    let prof = parse_wind_shear_profile(robj)?;
    if matches!(
        prof.model,
        WindShearModel::EkmanSpiral | WindShearModel::CustomLayers
    ) {
        prof.try_wind_at_altitude(prof.reference_height)
            .map_err(|e| err_msg(e.to_string()))?;
    }
    Ok(prof)
}

/// Opaque handle around `ballistics_engine::wind::WindSock`.
#[extendr]
#[derive(Debug, Clone)]
pub struct WindSockHandle {
    inner: WindSock,
}

#[extendr]
impl WindSockHandle {
    pub fn new(segments: Robj) -> Result<Self> {
        let segs = parse_wind_segments(&segments)?;
        let inner = WindSock::try_new(segs).map_err(|e| err_msg(e.to_string()))?;
        Ok(Self { inner })
    }

    pub fn max_speed_mps(&self) -> f64 {
        self.inner.max_speed_mps()
    }

    pub fn vector_for_range(&self, range_m: f64) -> Vec<f64> {
        let v = self.inner.vector_for_range_stateless(range_m);
        vec![v.x, v.y, v.z]
    }
}

#[derive(Debug, Clone)]
enum AnyWindField {
    Constant(ConstantField),
    Profile(ProfileField),
    Log(LogProfile),
    Ekman(EkmanProfile),
    OffsetConstant(HeightOffset<ConstantField>),
    OffsetProfile(HeightOffset<ProfileField>),
    OffsetLog(HeightOffset<LogProfile>),
    OffsetEkman(HeightOffset<EkmanProfile>),
}

impl WindField for AnyWindField {
    fn wind(&self, time_s: f64, position_m: Vector3<f64>) -> Vector3<f64> {
        match self {
            Self::Constant(f) => f.wind(time_s, position_m),
            Self::Profile(f) => f.wind(time_s, position_m),
            Self::Log(f) => f.wind(time_s, position_m),
            Self::Ekman(f) => f.wind(time_s, position_m),
            Self::OffsetConstant(f) => f.wind(time_s, position_m),
            Self::OffsetProfile(f) => f.wind(time_s, position_m),
            Self::OffsetLog(f) => f.wind(time_s, position_m),
            Self::OffsetEkman(f) => f.wind(time_s, position_m),
        }
    }
}

/// Opaque handle around any 3D `WindField` implementation
/// (`ConstantField`, `ProfileField`, `LogProfile`, `EkmanProfile`, `HeightOffset`).
#[extendr]
#[derive(Debug, Clone)]
pub struct WindFieldHandle {
    inner: AnyWindField,
}

#[extendr]
impl WindFieldHandle {
    pub fn constant(wx: f64, wy: f64, wz: f64) -> Self {
        Self {
            inner: AnyWindField::Constant(ConstantField(Vector3::new(wx, wy, wz))),
        }
    }

    pub fn profile(levels: Robj) -> Result<Self> {
        let parsed = if levels.inherits("data.frame") && levels.is_list() {
            let m = robj_to_named_map(&levels)?;
            let alt = get_vec_f64(m.get("altitude_m").ok_or_else(|| err_msg("levels requires altitude_m"))?, "altitude_m")?;
            let spd = get_vec_f64(m.get("speed_mps").ok_or_else(|| err_msg("levels requires speed_mps"))?, "speed_mps")?;
            let dir = get_vec_f64(m.get("direction_from_deg").ok_or_else(|| err_msg("levels requires direction_from_deg"))?, "direction_from_deg")?;
            let n = alt.len();
            if spd.len() != n || dir.len() != n {
                return Err(err_msg("levels columns must have equal length"));
            }
            (0..n)
                .map(|i| ProfileLevel {
                    altitude_m: alt[i],
                    speed_mps: spd[i],
                    direction_from_deg: dir[i],
                })
                .collect()
        } else if levels.is_list() {
            let list: List = levels.try_into()?;
            let mut out = Vec::with_capacity(list.len());
            for item in list.values() {
                let m = robj_to_named_map(&item)?;
                out.push(ProfileLevel {
                    altitude_m: get_f64(&m, "altitude_m")?.ok_or_else(|| err_msg("level requires altitude_m"))?,
                    speed_mps: get_f64(&m, "speed_mps")?.ok_or_else(|| err_msg("level requires speed_mps"))?,
                    direction_from_deg: get_f64(&m, "direction_from_deg")?.ok_or_else(|| err_msg("level requires direction_from_deg"))?,
                });
            }
            out
        } else {
            return Err(err_msg("levels must be a data.frame or list"));
        };
        let pf = ProfileField::new(parsed).map_err(|e| err_msg(e.to_string()))?;
        Ok(Self {
            inner: AnyWindField::Profile(pf),
        })
    }

    pub fn log_profile(
        reference_speed_mps: f64,
        reference_height_m: f64,
        roughness_m: f64,
        direction_from_deg: f64,
    ) -> Result<Self> {
        let lp = LogProfile::new(
            reference_speed_mps,
            reference_height_m,
            roughness_m,
            direction_from_deg,
        )
        .map_err(|e| err_msg(e.to_string()))?;
        Ok(Self {
            inner: AnyWindField::Log(lp),
        })
    }

    pub fn ekman_profile(
        geostrophic_mps: f64,
        latitude_deg: f64,
        eddy_viscosity_m2s: f64,
        direction_from_deg: f64,
    ) -> Result<Self> {
        let ep = EkmanProfile::new(
            geostrophic_mps,
            latitude_deg,
            eddy_viscosity_m2s,
            direction_from_deg,
        )
        .map_err(|e| err_msg(e.to_string()))?;
        Ok(Self {
            inner: AnyWindField::Ekman(ep),
        })
    }

    pub fn with_height_offset(&self, offset_m: f64) -> Result<Self> {
        let inner = match &self.inner {
            AnyWindField::Constant(f) => {
                AnyWindField::OffsetConstant(HeightOffset::new(f.clone(), offset_m).map_err(|e| err_msg(e.to_string()))?)
            }
            AnyWindField::Profile(f) => {
                AnyWindField::OffsetProfile(HeightOffset::new(f.clone(), offset_m).map_err(|e| err_msg(e.to_string()))?)
            }
            AnyWindField::Log(f) => {
                AnyWindField::OffsetLog(HeightOffset::new(f.clone(), offset_m).map_err(|e| err_msg(e.to_string()))?)
            }
            AnyWindField::Ekman(f) => {
                AnyWindField::OffsetEkman(HeightOffset::new(f.clone(), offset_m).map_err(|e| err_msg(e.to_string()))?)
            }
            _ => return Err(err_msg("WindField already has a HeightOffset applied")),
        };
        Ok(Self { inner })
    }

    pub fn wind(&self, time_s: f64, pos: Robj) -> Result<Vec<f64>> {
        let p = get_vec3(&pos, "pos")?;
        let w = self.inner.wind(time_s, p);
        Ok(vec![w.x, w.y, w.z])
    }

    pub fn wind_at_altitudes(&self, altitudes_m: Doubles) -> Result<Robj> {
        let n = altitudes_m.len();
        let mut wx = Vec::with_capacity(n);
        let mut wy = Vec::with_capacity(n);
        let mut wz = Vec::with_capacity(n);
        for a in altitudes_m.iter() {
            if a.is_na() {
                wx.push(Rfloat::na());
                wy.push(Rfloat::na());
                wz.push(Rfloat::na());
            } else {
                let w = self.inner.wind(0.0, Vector3::new(0.0, a.0, 0.0));
                wx.push(Rfloat::from(w.x));
                wy.push(Rfloat::from(w.y));
                wz.push(Rfloat::from(w.z));
            }
        }
        make_data_frame(
            vec![
                ("altitude_m", altitudes_m.into()),
                ("wx", Doubles::from_values(wx).into()),
                ("wy", Doubles::from_values(wy).into()),
                ("wz", Doubles::from_values(wz).into()),
            ],
            n,
        )
    }
}

#[extendr]
fn rust_wind_vector(speed_mps: f64, direction_rad: f64, vertical_mps: f64) -> Vec<f64> {
    let v = wind::wind_vector(speed_mps, direction_rad, vertical_mps);
    vec![v.x, v.y, v.z]
}

#[extendr]
fn rust_validate_wind_segments(segments: Robj) -> Result<bool> {
    let segs = parse_wind_segments(&segments)?;
    wind::validate_wind_segments(&segs).map_err(|e| err_msg(e.to_string()))?;
    Ok(true)
}

#[extendr]
fn rust_parse_wind_segment(spec: &str, imperial: bool) -> Result<Robj> {
    // The engine's flag says whether the ANGLE was written as a clock position (`3oc`,
    // `10h30`), not whether a vertical component was given; a vertical is the optional 4th
    // field of `SPEED:ANGLE:UNTIL[:VERTICAL]`.
    let (seg, angle_was_clock) =
        wind::parse_wind_segment_str_detailed(spec, imperial).map_err(err_msg)?;
    let has_explicit_vertical = spec.trim().split(':').count() == 4;
    Ok(list!(
        speed_kmh = seg.speed_kmh,
        angle_deg = seg.angle_deg,
        until_m = seg.until_m,
        vertical_mps = seg.vertical_mps,
        has_explicit_vertical = has_explicit_vertical,
        angle_was_clock = angle_was_clock
    )
    .into())
}

#[extendr]
fn rust_parse_wind_direction(token: &str, standalone: bool) -> Result<Robj> {
    let parsed = if standalone {
        wind::parse_wind_direction_standalone(token)
    } else {
        wind::parse_wind_direction(token)
    }
    .map_err(|e| err_msg(e.to_string()))?;
    Ok(list!(
        degrees = parsed.degrees,
        was_clock = parsed.was_clock
    )
    .into())
}

#[extendr]
fn rust_compass_bearing_to_shooter_relative(
    bearing: f64,
    shot_azimuth: f64,
    radians: bool,
) -> f64 {
    if radians {
        wind::compass_bearing_to_shooter_relative_rad(bearing, shot_azimuth)
    } else {
        wind::compass_bearing_to_shooter_relative_deg(bearing, shot_azimuth)
    }
}

#[extendr]
fn rust_boundary_layer_speed_ratio(height_rel_launch_m: Doubles, model: &str) -> Result<Doubles> {
    let m = parse_wind_shear_model(model)?;
    Ok(Doubles::from_values(height_rel_launch_m.iter().map(|h| {
        if h.is_na() {
            Rfloat::na()
        } else {
            Rfloat::from(wind_shear::boundary_layer_speed_ratio(h.0, m))
        }
    }).collect::<Vec<Rfloat>>()))
}

#[extendr]
fn rust_wind_shear_at_altitude(profile: Robj, altitudes_m: Doubles) -> Result<Robj> {
    let prof = checked_wind_shear_profile(&profile)?;
    let n = altitudes_m.len();
    let mut wx = Vec::with_capacity(n);
    let mut wy = Vec::with_capacity(n);
    let mut wz = Vec::with_capacity(n);
    for a in altitudes_m.iter() {
        if a.is_na() {
            wx.push(Rfloat::na());
            wy.push(Rfloat::na());
            wz.push(Rfloat::na());
        } else {
            let v = prof
                .try_wind_at_altitude(a.0)
                .map_err(|e| err_msg(e.to_string()))?;
            wx.push(Rfloat::from(v.x));
            wy.push(Rfloat::from(v.y));
            wz.push(Rfloat::from(v.z));
        }
    }
    make_data_frame(
        vec![
            ("altitude_m", altitudes_m.into()),
            ("wx", Doubles::from_values(wx).into()),
            ("wy", Doubles::from_values(wy).into()),
            ("wz", Doubles::from_values(wz).into()),
        ],
        n,
    )
}

/// The wind a trajectory solver flies at `position` (engine 0.53.0's checked
/// `try_get_wind_at_position`): `ekman_spiral` turns and strengthens it at `latitude_deg`,
/// `custom_layers` flies `wind_layers`. A name this package spells (`"log"`, `"power"`, ...)
/// is read as its model; any other is refused in the engine's words, with shear on or off,
/// as this function always refused it. `shooter_altitude_m` is not read, as before.
#[extendr]
fn rust_wind_at_position(
    position: Robj,
    wind_segments: Robj,
    enable_wind_shear: bool,
    wind_shear_model: &str,
    shooter_altitude_m: f64,
    latitude_deg: Nullable<f64>,
    wind_layers: Robj,
) -> Result<Vec<f64>> {
    let _ = shooter_altitude_m;
    let p = get_vec3(&position, "position")?;
    let segs = parse_wind_segments(&wind_segments)?;
    let model = match canonical_wind_shear_model(wind_shear_model) {
        Ok(model) => model,
        Err(_) => {
            return Err(err_msg(
                wind_shear::WindShearError::UnknownModel(wind_shear_model.to_string()).to_string(),
            ))
        }
    };
    let layers = parse_wind_layer_columns(
        &wind_layers,
        "wind_layers",
        ["altitude_m", "speed_mps", "direction_deg"],
        false,
    )?;
    let v = wind_shear::try_get_wind_at_position(
        &p,
        &segs,
        enable_wind_shear,
        &model,
        opt_f64(latitude_deg),
        &layers,
    )
    .map_err(|e| err_msg(e.to_string()))?;
    Ok(vec![v.x, v.y, v.z])
}

#[extendr]
fn rust_wind_shear_sock_vector(
    segments_mps: Robj,
    shear_profile: Robj,
    shooter_altitude_m: f64,
    position: Robj,
) -> Result<Vec<f64>> {
    let p = get_vec3(&position, "position")?;
    let segs: Vec<(f64, f64, f64)> = if segments_mps.is_null() {
        vec![]
    } else if segments_mps.inherits("data.frame") && segments_mps.is_list() {
        let m = robj_to_named_map(&segments_mps)?;
        let sp = get_vec_f64(m.get("speed_mps").ok_or_else(|| err_msg("requires speed_mps"))?, "speed_mps")?;
        let ang = get_vec_f64(m.get("angle_deg").ok_or_else(|| err_msg("requires angle_deg"))?, "angle_deg")?;
        let until = get_vec_f64(m.get("until_m").ok_or_else(|| err_msg("requires until_m"))?, "until_m")?;
        if sp.len() != ang.len() || sp.len() != until.len() {
            return Err(err_msg("segments_mps columns must have equal length"));
        }
        (0..sp.len()).map(|i| (sp[i], ang[i], until[i])).collect()
    } else {
        return Err(err_msg("segments_mps must be a data.frame(speed_mps, angle_deg, until_m)"));
    };
    let prof = if shear_profile.is_null() {
        None
    } else {
        Some(checked_wind_shear_profile(&shear_profile)?)
    };
    let sock = WindShearWindSock::with_shooter_altitude(segs, prof, shooter_altitude_m);
    let v = sock.vector_for_position(p);
    Ok(vec![v.x, v.y, v.z])
}

#[extendr]
fn rust_parse_wind_scenario_set(text: &str, units: &str) -> Result<Robj> {
    let u = parse_unit_system(units)?;
    let set = wind_scenarios::parse_wind_scenario_set(text, u).map_err(|e| err_msg(e.to_string()))?;
    let mut sc_list = Vec::with_capacity(set.scenarios.len());
    for sc in set.scenarios {
        let segs_df = make_data_frame(
            vec![
                ("speed_kmh", r!(sc.segments.iter().map(|s| s.speed_kmh).collect::<Vec<_>>())),
                ("angle_deg", r!(sc.segments.iter().map(|s| s.angle_deg).collect::<Vec<_>>())),
                ("until_m", r!(sc.segments.iter().map(|s| s.until_m).collect::<Vec<_>>())),
                ("vertical_mps", r!(sc.segments.iter().map(|s| s.vertical_mps).collect::<Vec<_>>())),
            ],
            sc.segments.len(),
        )?;
        sc_list.push(Robj::from(list!(name = sc.name, segments = segs_df)));
    }
    Ok(list!(
        version = set.version as i32,
        nominal = opt_string_to_robj(set.nominal),
        scenarios = List::from_values(sc_list)
    )
    .into())
}

#[extendr]
fn rust_parse_target_spec(spec: &str, units: &str) -> Result<Robj> {
    let u = parse_unit_system(units)?;
    let ts = wind_scenarios::parse_target_spec(spec, u).map_err(|e| err_msg(e.to_string()))?;
    to_robj_json(&ts)
}

#[extendr]
fn rust_solve_robust_hold(
    scenarios: Robj,
    ranges_m: Doubles,
    target: Robj,
    load: Robj,
    format: Nullable<String>,
    units: &str,
) -> Result<Robj> {
    let u = parse_unit_system(units)?;
    let sc_set: WindScenarioSetV1 = if scenarios.is_string() && scenarios.len() == 1 {
        wind_scenarios::parse_wind_scenario_set(scenarios.as_str().unwrap(), u)
            .map_err(|e| err_msg(e.to_string()))?
    } else {
        let sm = robj_to_named_map(&scenarios)?;
        let version = get_f64(&sm, "version")?.unwrap_or(1.0) as u32;
        let nominal = get_string(&sm, "nominal")?;
        let sc_robj = sm
            .get("scenarios")
            .ok_or_else(|| err_msg("scenarios list requires 'scenarios' field"))?;
        let sc_list: List = sc_robj.clone().try_into()?;
        let mut named_sc = Vec::with_capacity(sc_list.len());
        for item in sc_list.values() {
            let im = robj_to_named_map(&item)?;
            let name = get_string(&im, "name")?
                .ok_or_else(|| err_msg("Each scenario requires a 'name'"))?;
            let segs = match im.get("segments") {
                Some(s) => parse_wind_segments(s)?,
                None => vec![],
            };
            named_sc.push(NamedWindScenario {
                name,
                segments: segs,
            });
        }
        WindScenarioSetV1 {
            version,
            scenarios: named_sc,
            nominal,
        }
    };

    let target_spec: Option<TargetSpec> = if target.is_null() {
        None
    } else if target.is_string() && target.len() == 1 {
        Some(
            wind_scenarios::parse_target_spec(target.as_str().unwrap(), u)
                .map_err(|e| err_msg(e.to_string()))?,
        )
    } else {
        Some(from_robj_json(&target)?)
    };

    let lm = robj_to_named_map(&load)?;
    // Station presence from the same keys the values are read from (the documented
    // `temperature_c` / `pressure_hpa` and their aliases), so a typed value flies as typed at
    // altitude, as `hold-corridor --temperature/--pressure` does. An explicit
    // `temperature_supplied` / `pressure_supplied` still wins.
    let typed_temperature_c = get_f64(&lm, "temperature_c")?.or(get_f64(&lm, "temperature")?);
    let typed_pressure_hpa = get_f64(&lm, "pressure_hpa")?.or(get_f64(&lm, "pressure")?);
    let presence = StationAtmospherePresence::new(
        get_bool(&lm, "temperature_supplied")?.unwrap_or(typed_temperature_c.is_some()),
        get_bool(&lm, "pressure_supplied")?.unwrap_or(typed_pressure_hpa.is_some()),
    );
    let mass_kg = get_f64(&lm, "mass_kg")?
        .or(get_f64(&lm, "bullet_mass")?)
        .unwrap_or(0.010886);
    let diameter_m = get_f64(&lm, "diameter_m")?
        .or(get_f64(&lm, "bullet_diameter")?)
        .unwrap_or(0.00782);
    let bullet_length_m = get_f64(&lm, "bullet_length_m")?
        .or(get_f64(&lm, "bullet_length")?)
        .unwrap_or_else(|| {
            ballistics_engine::stability::estimate_bullet_length_m(diameter_m, mass_kg)
        });
    let cl = CorridorLoad {
        muzzle_velocity_mps: get_f64(&lm, "muzzle_velocity_mps")?
            .or(get_f64(&lm, "muzzle_velocity")?)
            .unwrap_or(800.0),
        bc: get_f64(&lm, "bc")?.or(get_f64(&lm, "bc_value")?).unwrap_or(0.5),
        drag_model: match get_string(&lm, "drag_model")?.or(get_string(&lm, "bc_type")?) {
            Some(s) => parse_drag_model(&s)?,
            // `hold-corridor`'s default, as for every CLI command.
            None => ballistics_engine::DragModel::G1,
        },
        mass_kg,
        diameter_m,
        bullet_length_m,
        zero_distance_m: get_f64(&lm, "zero_distance_m")?.unwrap_or(100.0),
        // The sight height every CLI command flies when none is given: 2 in / 50 mm.
        sight_height_m: get_f64(&lm, "sight_height_m")?
            .or(get_f64(&lm, "sight_height")?)
            .unwrap_or_else(|| {
                UnitConverter::sight_height_to_metric(
                    terminal_commands::default_sight_height(u),
                    u,
                )
            }),
        temperature_c: typed_temperature_c.unwrap_or(15.0),
        pressure_hpa: typed_pressure_hpa.unwrap_or(1013.25),
        humidity_pct: get_f64(&lm, "humidity_pct")?
            .or(get_f64(&lm, "humidity_percent")?)
            .or(get_f64(&lm, "humidity")?)
            .unwrap_or(50.0),
        altitude_m: get_f64(&lm, "altitude_m")?
            .or(get_f64(&lm, "altitude")?)
            .unwrap_or(0.0),
        station_presence: presence,
    };

    let req = RobustHoldRequest {
        scenarios: sc_set,
        ranges_m: ranges_m.iter().map(|x| x.0).collect(),
        target: target_spec,
        load: cl,
    };
    let report = wind_scenarios::solve_robust_hold(&req).map_err(|e| err_msg(e.to_string()))?;
    if let Some(fmt_str) = opt_string(format) {
        let fmt = match fmt_str.trim().to_ascii_lowercase().as_str() {
            "table" => RobustHoldFormat::Table,
            "json" => RobustHoldFormat::Json,
            other => {
                return Err(err_msg(format!(
                    "Unknown robust hold format '{other}'. Valid: 'table', 'json'"
                )))
            }
        };
        return Ok(r!(wind_scenarios::format_robust_hold_report(&report, fmt, u)));
    }
    to_robj_json(&report)
}

extendr_module! {
    mod mod_wind;
    impl WindSockHandle;
    impl WindFieldHandle;
    fn rust_wind_vector;
    fn rust_validate_wind_segments;
    fn rust_parse_wind_segment;
    fn rust_parse_wind_direction;
    fn rust_compass_bearing_to_shooter_relative;
    fn rust_boundary_layer_speed_ratio;
    fn rust_wind_shear_at_altitude;
    fn rust_wind_at_position;
    fn rust_wind_shear_sock_vector;
    fn rust_parse_wind_scenario_set;
    fn rust_parse_target_spec;
    fn rust_solve_robust_hold;
}
