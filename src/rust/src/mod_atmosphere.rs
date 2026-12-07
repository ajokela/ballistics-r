use crate::convert::*;
use crate::mappers::*;
use crate::mod_solver::robj_to_kernel_atmosphere;
use ballistics_engine::atmosphere::{
    self, AtmoSock, KernelAtmosphere, RelativeHumidity, StationAir, StationAtmospherePresence,
};
use ballistics_engine::atmosphere_service;
use extendr_api::prelude::*;
use extendr_api::Result;

/// Opaque handle around `ballistics_engine::atmosphere::StationAir`.
#[extendr]
#[derive(Debug, Clone)]
pub struct StationAirHandle {
    inner: StationAir,
}

#[extendr]
impl StationAirHandle {
    pub fn new(
        altitude_m: f64,
        temperature_c: f64,
        pressure_hpa: f64,
        humidity_percent: f64,
    ) -> Result<Self> {
        let rh =
            RelativeHumidity::try_percent(humidity_percent).map_err(|e| err_msg(e.to_string()))?;
        let inner = StationAir::new(altitude_m, temperature_c, pressure_hpa, rh)
            .map_err(|e| err_msg(e.to_string()))?;
        Ok(Self { inner })
    }

    pub fn with_density_ratio(
        altitude_m: f64,
        temperature_c: f64,
        pressure_hpa: f64,
        density_ratio: f64,
        humidity_percent: f64,
    ) -> Result<Self> {
        let rh =
            RelativeHumidity::try_percent(humidity_percent).map_err(|e| err_msg(e.to_string()))?;
        let inner = StationAir::with_density_ratio(
            altitude_m,
            temperature_c,
            pressure_hpa,
            density_ratio,
            rh,
        )
        .map_err(|e| err_msg(e.to_string()))?;
        Ok(Self { inner })
    }

    pub fn altitude_m(&self) -> f64 {
        self.inner.altitude_m()
    }
    pub fn temperature_c(&self) -> f64 {
        self.inner.temperature_c()
    }
    pub fn pressure_hpa(&self) -> f64 {
        self.inner.pressure_hpa()
    }
    pub fn humidity_percent(&self) -> f64 {
        self.inner.humidity().percent()
    }
    pub fn humidity_fraction(&self) -> f64 {
        self.inner.humidity().fraction()
    }
    pub fn density_ratio(&self) -> f64 {
        self.inner.density_ratio()
    }
    pub fn density_kg_m3(&self) -> f64 {
        self.inner.density_kg_m3()
    }
    pub fn speed_of_sound_mps(&self) -> f64 {
        self.inner.speed_of_sound_mps()
    }
    pub fn as_list(&self) -> Robj {
        list!(
            altitude_m = self.inner.altitude_m(),
            temperature_c = self.inner.temperature_c(),
            pressure_hpa = self.inner.pressure_hpa(),
            humidity_percent = self.inner.humidity().percent(),
            density_ratio = self.inner.density_ratio(),
            density_kg_m3 = self.inner.density_kg_m3(),
            speed_of_sound_mps = self.inner.speed_of_sound_mps()
        )
        .into()
    }
    pub fn air_at(&self, downrange_m: f64, altitude_m: f64) -> Robj {
        let ka = KernelAtmosphere::Station(self.inner);
        let local = atmosphere::air_at(&ka, None, downrange_m, altitude_m);
        list!(
            density_kg_m3 = local.density_kg_m3,
            speed_of_sound_mps = local.speed_of_sound_mps,
            temperature_k = local.temperature_k,
            pressure_pa = local.pressure_pa
        )
        .into()
    }
}

/// Opaque handle around `ballistics_engine::atmosphere::AtmoSock`.
#[extendr]
#[derive(Debug, Clone)]
pub struct AtmoSockHandle {
    inner: AtmoSock,
}

#[extendr]
impl AtmoSockHandle {
    pub fn new(segments: Robj) -> Result<Self> {
        let segs = parse_atmo_segments(&segments)?;
        let sock = AtmoSock::new(segs);
        sock.validate().map_err(|e| err_msg(e.to_string()))?;
        Ok(Self { inner: sock })
    }

    pub fn is_empty(&self) -> bool {
        self.inner.is_empty()
    }

    pub fn atmo_for_range(&self, downrange_m: f64) -> Robj {
        let (t, p, h) = self.inner.atmo_for_range(downrange_m);
        list!(temperature_c = t, pressure_hpa = p, humidity_percent = h).into()
    }
}

#[extendr]
fn rust_atmosphere_calculate(
    altitude_m: Doubles,
    temp_override_c: Nullable<f64>,
    press_override_hpa: Nullable<f64>,
    humidity_percent: f64,
) -> Result<Robj> {
    let t_ov = opt_f64(temp_override_c);
    let p_ov = opt_f64(press_override_hpa);
    let n = altitude_m.len();
    let mut density = Vec::with_capacity(n);
    let mut sos = Vec::with_capacity(n);
    for a in altitude_m.iter() {
        if a.is_na() {
            density.push(Rfloat::na());
            sos.push(Rfloat::na());
        } else {
            let (d, s) = atmosphere::calculate_atmosphere(a.0, t_ov, p_ov, humidity_percent);
            density.push(Rfloat::from(d));
            sos.push(Rfloat::from(s));
        }
    }
    make_data_frame(
        vec![
            ("altitude_m", altitude_m.into()),
            ("density_kg_m3", Doubles::from_values(density).into()),
            ("speed_of_sound_mps", Doubles::from_values(sos).into()),
        ],
        n,
    )
}

#[extendr]
fn rust_air_density_cipm(
    temp_c: Doubles,
    pressure_hpa: Doubles,
    humidity_percent: Doubles,
) -> Result<Doubles> {
    let n = temp_c.len().max(pressure_hpa.len()).max(humidity_percent.len());
    if n == 0 {
        return Ok(Doubles::new(0));
    }
    for (name, len) in [
        ("temp_c", temp_c.len()),
        ("pressure_hpa", pressure_hpa.len()),
        ("humidity_percent", humidity_percent.len()),
    ] {
        if len != 1 && len != n {
            return Err(err_msg(format!("'{name}' must have length 1 or {n}")));
        }
    }
    let mut out = Vec::with_capacity(n);
    for i in 0..n {
        let t = temp_c[i % temp_c.len()];
        let p = pressure_hpa[i % pressure_hpa.len()];
        let h = humidity_percent[i % humidity_percent.len()];
        if t.is_na() || p.is_na() || h.is_na() {
            out.push(Rfloat::na());
        } else {
            out.push(Rfloat::from(atmosphere::calculate_air_density_cipm(
                t.0,
                p.0,
                h.0,
            )));
        }
    }
    Ok(Doubles::from_values(out))
}

#[extendr]
fn rust_moist_speed_of_sound(
    temp_k: Doubles,
    pressure_pa: Doubles,
    humidity_percent: Doubles,
) -> Result<Doubles> {
    let n = temp_k.len().max(pressure_pa.len()).max(humidity_percent.len());
    if n == 0 {
        return Ok(Doubles::new(0));
    }
    for (name, len) in [
        ("temp_k", temp_k.len()),
        ("pressure_pa", pressure_pa.len()),
        ("humidity_percent", humidity_percent.len()),
    ] {
        if len != 1 && len != n {
            return Err(err_msg(format!("'{name}' must have length 1 or {n}")));
        }
    }
    let mut out = Vec::with_capacity(n);
    for i in 0..n {
        let t = temp_k[i % temp_k.len()];
        let p = pressure_pa[i % pressure_pa.len()];
        let h = humidity_percent[i % humidity_percent.len()];
        if t.is_na() || p.is_na() || h.is_na() {
            out.push(Rfloat::na());
        } else {
            out.push(Rfloat::from(atmosphere::moist_speed_of_sound(
                t.0,
                p.0,
                h.0,
            )));
        }
    }
    Ok(Doubles::from_values(out))
}

#[extendr]
fn rust_get_local_atmosphere(
    altitude_m: f64,
    base_alt_m: f64,
    base_temp_c: f64,
    base_press_hpa: f64,
    base_ratio: f64,
    humidity_percent: Nullable<f64>,
) -> Robj {
    let (rho, sos) = match opt_f64(humidity_percent) {
        Some(h) => atmosphere::get_local_atmosphere_humid(
            altitude_m,
            base_alt_m,
            base_temp_c,
            base_press_hpa,
            base_ratio,
            h,
        ),
        None => atmosphere::get_local_atmosphere(
            altitude_m,
            base_alt_m,
            base_temp_c,
            base_press_hpa,
            base_ratio,
        ),
    };
    list!(density_kg_m3 = rho, speed_of_sound_mps = sos).into()
}

#[extendr]
fn rust_air_at(
    atmosphere: Robj,
    atmo_segments: Robj,
    downrange_m: Doubles,
    altitude_m: Doubles,
) -> Result<Robj> {
    let ka = robj_to_kernel_atmosphere(&atmosphere)?;
    let sock = if atmo_segments.is_null() {
        None
    } else {
        let s = AtmoSock::new(parse_atmo_segments(&atmo_segments)?);
        s.validate().map_err(|e| err_msg(e.to_string()))?;
        Some(s)
    };
    let uniform = matches!(ka, KernelAtmosphere::Uniform { .. });
    let n = downrange_m.len().max(altitude_m.len());
    if (downrange_m.len() != 1 && downrange_m.len() != n)
        || (altitude_m.len() != 1 && altitude_m.len() != n)
    {
        return Err(err_msg("'downrange_m' and 'altitude_m' must be length 1 or equal"));
    }
    let mut rho = Vec::with_capacity(n);
    let mut sos = Vec::with_capacity(n);
    let mut tk = Vec::with_capacity(n);
    let mut ppa = Vec::with_capacity(n);
    for i in 0..n {
        let d = downrange_m[i % downrange_m.len()];
        let a = altitude_m[i % altitude_m.len()];
        if d.is_na() || a.is_na() {
            rho.push(Rfloat::na());
            sos.push(Rfloat::na());
            tk.push(Rfloat::na());
            ppa.push(Rfloat::na());
        } else {
            let loc = atmosphere::air_at(&ka, sock.as_ref(), d.0, a.0);
            rho.push(Rfloat::from(loc.density_kg_m3));
            sos.push(Rfloat::from(loc.speed_of_sound_mps));
            tk.push(Rfloat::from(loc.temperature_k));
            // Uniform air does not model pressure, and the engine reports 0.0 for it: give NA,
            // so a stand-in cannot pass for a reading.
            ppa.push(if uniform { Rfloat::na() } else { Rfloat::from(loc.pressure_pa) });
        }
    }
    make_data_frame(
        vec![
            ("density_kg_m3", Doubles::from_values(rho).into()),
            ("speed_of_sound_mps", Doubles::from_values(sos).into()),
            ("temperature_k", Doubles::from_values(tk).into()),
            ("pressure_pa", Doubles::from_values(ppa).into()),
        ],
        n,
    )
}

#[extendr]
fn rust_reduce_qnh_to_station_pressure(qnh_hpa: Doubles, altitude_m: Doubles) -> Result<Doubles> {
    let n = qnh_hpa.len().max(altitude_m.len());
    if (qnh_hpa.len() != 1 && qnh_hpa.len() != n) || (altitude_m.len() != 1 && altitude_m.len() != n)
    {
        return Err(err_msg("'qnh_hpa' and 'altitude_m' must be length 1 or equal"));
    }
    let mut out = Vec::with_capacity(n);
    for i in 0..n {
        let q = qnh_hpa[i % qnh_hpa.len()];
        let a = altitude_m[i % altitude_m.len()];
        if q.is_na() || a.is_na() {
            out.push(Rfloat::na());
        } else {
            out.push(Rfloat::from(atmosphere::reduce_qnh_to_station_pressure(
                q.0,
                a.0,
            )));
        }
    }
    Ok(Doubles::from_values(out))
}

#[extendr]
fn rust_resolve_station_conditions(
    temperature_c: f64,
    pressure_hpa: f64,
    altitude_m: f64,
    pressure_mode: &str,
    temperature_supplied: bool,
    pressure_supplied: bool,
) -> Result<Robj> {
    let pm = parse_pressure_mode(pressure_mode)?;
    let presence = StationAtmospherePresence::new(temperature_supplied, pressure_supplied);
    let (t, p) = atmosphere::resolve_station_conditions_with_presence(
        temperature_c,
        pressure_hpa,
        altitude_m,
        pm,
        presence,
    );
    Ok(list!(temperature_c = t, pressure_hpa = p).into())
}

#[extendr]
fn rust_station_pressure_plausibility(station_pressure_pa: f64, altitude_m: f64) -> Robj {
    let res = atmosphere::station_pressure_plausibility(station_pressure_pa, altitude_m);
    list!(
        icao_standard_pa = res.icao_standard_pa,
        ratio = res.ratio,
        implausible = res.implausible
    )
    .into()
}

#[extendr]
fn rust_pressure_altitude_m(station_pressure_hpa: Doubles) -> Doubles {
    Doubles::from_values(station_pressure_hpa.iter().map(|p| {
        if p.is_na() {
            Rfloat::na()
        } else {
            Rfloat::from(atmosphere::pressure_altitude_m(p.0))
        }
    }).collect::<Vec<Rfloat>>())
}

#[extendr]
fn rust_nws_pressure_altitude_ft(station_pressure_hpa: Doubles) -> Doubles {
    Doubles::from_values(station_pressure_hpa.iter().map(|p| {
        if p.is_na() {
            Rfloat::na()
        } else {
            Rfloat::from(atmosphere::nws_pressure_altitude_ft(p.0))
        }
    }).collect::<Vec<Rfloat>>())
}

#[extendr]
fn rust_faa_rule_density_altitude_ft(
    station_pressure_hpa: f64,
    temperature_f: f64,
) -> f64 {
    atmosphere::faa_rule_density_altitude_ft(station_pressure_hpa, temperature_f)
}

#[extendr]
fn rust_density_matched_altitude_m(
    temperature_c: f64,
    station_pressure_hpa: f64,
    humidity_percent: f64,
) -> f64 {
    atmosphere::density_matched_altitude_m(temperature_c, station_pressure_hpa, humidity_percent)
}

#[extendr]
fn rust_station_for_density_altitude(
    density_altitude_m: f64,
    explicit_temperature_c: Nullable<f64>,
) -> Result<Robj> {
    let (alt_m, temp_c, press_hpa) = atmosphere::station_for_density_altitude(
        density_altitude_m,
        opt_f64(explicit_temperature_c),
    )
    .map_err(|e| err_msg(e.to_string()))?;
    Ok(list!(
        altitude_m = alt_m,
        temperature_c = temp_c,
        pressure_hpa = press_hpa
    )
    .into())
}

#[extendr]
fn rust_validate_relative_humidity(value: f64, is_fraction: bool) -> Result<Robj> {
    let rh = if is_fraction {
        RelativeHumidity::try_fraction(value)
    } else {
        RelativeHumidity::try_percent(value)
    }
    .map_err(|e| err_msg(e.to_string()))?;
    Ok(list!(percent = rh.percent(), fraction = rh.fraction()).into())
}

#[extendr]
fn rust_check_station_air(
    temperature_c: f64,
    pressure_hpa: f64,
    humidity_percent: f64,
    altitude_m: f64,
) -> Result<Robj> {
    atmosphere::check_station_temperature_c(temperature_c).map_err(|e| err_msg(e.to_string()))?;
    atmosphere::check_station_pressure_hpa(pressure_hpa).map_err(|e| err_msg(e.to_string()))?;
    let rh =
        RelativeHumidity::try_percent(humidity_percent).map_err(|e| err_msg(e.to_string()))?;
    let sa = StationAir::new(altitude_m, temperature_c, pressure_hpa, rh)
        .map_err(|e| err_msg(e.to_string()))?;
    Ok(list!(
        valid = true,
        density_kg_m3 = sa.density_kg_m3(),
        speed_of_sound_mps = sa.speed_of_sound_mps(),
        density_ratio = sa.density_ratio(),
        flown_humidity_percent = sa.humidity().percent()
    )
    .into())
}

/// Transport-free `atmosphere.density_altitude` v1 service.
#[extendr]
fn rust_density_altitude_v1(request: Robj) -> Result<Robj> {
    let val = robj_to_json(&request)?;
    let req = atmosphere_service::decode_density_altitude_request_v1(&val)
        .map_err(|e| err_msg(format!("{:?}: {}", e.error.code, e.error.message)))?;
    let resp = atmosphere_service::density_altitude_v1(&req)
        .map_err(|e| err_msg(format!("{:?}: {}", e.error.code, e.error.message)))?;
    to_robj_json(&resp)
}

extendr_module! {
    mod mod_atmosphere;
    impl StationAirHandle;
    impl AtmoSockHandle;
    fn rust_atmosphere_calculate;
    fn rust_air_density_cipm;
    fn rust_moist_speed_of_sound;
    fn rust_get_local_atmosphere;
    fn rust_air_at;
    fn rust_reduce_qnh_to_station_pressure;
    fn rust_resolve_station_conditions;
    fn rust_station_pressure_plausibility;
    fn rust_pressure_altitude_m;
    fn rust_nws_pressure_altitude_ft;
    fn rust_faa_rule_density_altitude_ft;
    fn rust_density_matched_altitude_m;
    fn rust_station_for_density_altitude;
    fn rust_validate_relative_humidity;
    fn rust_check_station_air;
    fn rust_density_altitude_v1;
}
