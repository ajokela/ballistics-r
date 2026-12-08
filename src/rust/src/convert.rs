use extendr_api::prelude::*;
use extendr_api::Result;
use serde::de::DeserializeOwned;
use serde::Serialize;
use serde_json::{Map, Number, Value};
use std::collections::HashMap;

/// The error every function of this package raises. extendr hands its message to R's
/// `Rf_error()` as the printf FORMAT (`throw_r_error`), so a '%' in it (an engine message such
/// as "(0.5 = 50 %; a sensor reading ...") was read as a conversion and printed as garbage.
/// Each '%' is doubled here, which that format prints as one '%'. This is the binding's only
/// constructor of `Error::Other`, so every message reaches R as written.
pub fn err_msg(msg: impl Into<String>) -> Error {
    Error::Other(msg.into().replace('%', "%%"))
}

/// Build an R `data.frame` from column `(name, Robj)` pairs and exact row count.
/// Uses R's compact `c(NA_integer_, -n)` `row.names` attribute.
pub fn make_data_frame(cols: Vec<(&str, Robj)>, n_rows: usize) -> Result<Robj> {
    let mut df: Robj = List::from_pairs(cols).into();
    df.set_class(&["data.frame"])?;
    let row_names: Robj = if n_rows == 0 {
        Integers::new(0).into()
    } else if n_rows <= i32::MAX as usize {
        Integers::from_values([Rint::na(), Rint::from(-(n_rows as i32))]).into()
    } else {
        return Err(err_msg("data.frame row count exceeds R integer limit"));
    };
    df.set_attrib(row_names_symbol(), row_names)?;
    Ok(df)
}

/// Convert an `f64` to a finite `serde_json::Number`.
fn f64_to_json_number(x: f64) -> Result<Number> {
    if !x.is_finite() {
        return Err(err_msg(format!(
            "Non-finite numeric value ({x}) cannot be serialized to JSON"
        )));
    }
    // R has no integer literal by default (`1`, `3` are doubles), and the engine's integer
    // fields (`schema_version`, counts) refuse `1.0`. A whole number that a double holds
    // exactly goes over as a JSON integer; every float field still reads it.
    const EXACT: f64 = 9_007_199_254_740_992.0; // 2^53
    if x.fract() == 0.0 && x.abs() <= EXACT {
        return Ok(Number::from(x as i64));
    }
    Number::from_f64(x).ok_or_else(|| err_msg(format!("Invalid JSON float: {x}")))
}

/// Extract a single cell from an R column at 0-based row `idx` as a JSON `Value`.
fn df_cell_to_json(col: &Robj, idx: usize) -> Result<Value> {
    if col.is_logical() {
        let slice = col.as_logical_slice().ok_or_else(|| err_msg("Invalid logical column"))?;
        let v = slice[idx];
        return Ok(if v.is_na() { Value::Null } else { Value::Bool(v.is_true()) });
    }
    if col.is_integer() {
        let slice = col.as_integer_slice().ok_or_else(|| err_msg("Invalid integer column"))?;
        let v = slice[idx];
        return Ok(if v.is_na() { Value::Null } else { Value::Number(Number::from(v)) });
    }
    if col.is_real() {
        let slice = col.as_real_slice().ok_or_else(|| err_msg("Invalid numeric column"))?;
        let v = slice[idx];
        return Ok(if v.is_nan() {
            Value::Null
        } else {
            Value::Number(f64_to_json_number(v)?)
        });
    }
    if col.is_string() {
        let strings: Strings = col.clone().try_into()?;
        let s = strings.elt(idx);
        return Ok(if s.is_na() { Value::Null } else { Value::String(s.as_ref().to_string()) });
    }
    if col.is_list() {
        let list: List = col.clone().try_into()?;
        let elem = list.elt(idx)?;
        return robj_to_json(&elem);
    }
    Err(err_msg(format!(
        "Unsupported data.frame column type: {:?}",
        col.rtype()
    )))
}

/// Recursively convert any R object (`Robj`) into a `serde_json::Value`.
///
/// Conventions:
/// - `NULL` -> `Value::Null`
/// - `data.frame` -> JSON array of row objects (omitting `NA`/`NULL` cells)
/// - Named `list` -> JSON object (omitting `NULL` fields so `#[serde(default)]` and
///   `StationReading` work naturally)
/// - Unnamed `list` -> JSON array (unless class `"ballistics_object"` -> `{}`)
/// - Length-1 atomic vectors -> JSON scalar unless wrapped in `I(...)` or class
///   `"ballistics_array"`, which forces a 1-element JSON array.
pub fn robj_to_json(robj: &Robj) -> Result<Value> {
    if robj.is_null() {
        return Ok(Value::Null);
    }

    if robj.inherits("data.frame") && robj.is_list() {
        let list: List = robj.clone().try_into()?;
        let names: Vec<String> = match list.names() {
            Some(ns) => ns.map(|s| s.to_string()).collect(),
            None => return Err(err_msg("data.frame must have column names")),
        };
        let cols: Vec<Robj> = list.values().collect();
        let n_rows = cols.first().map(|c| c.len()).unwrap_or(0);
        let mut rows = Vec::with_capacity(n_rows);
        for row_idx in 0..n_rows {
            let mut map = Map::with_capacity(names.len());
            for (name, col) in names.iter().zip(cols.iter()) {
                let v = df_cell_to_json(col, row_idx)?;
                if !v.is_null() {
                    map.insert(name.clone(), v);
                }
            }
            rows.push(Value::Object(map));
        }
        return Ok(Value::Array(rows));
    }

    let force_array = robj.inherits("ballistics_array") || robj.inherits("AsIs");
    let force_object = robj.inherits("ballistics_object");

    if robj.is_list() {
        let list: List = robj.clone().try_into()?;
        let has_names = list.names().is_some();
        if (has_names && !force_array) || (list.is_empty() && force_object) {
            let mut map = Map::with_capacity(list.len());
            for (k, v) in list.iter() {
                if v.is_null() {
                    continue;
                }
                if k.is_empty() {
                    return Err(err_msg("Named list contains an empty key"));
                }
                map.insert(k.to_string(), robj_to_json(&v)?);
            }
            return Ok(Value::Object(map));
        } else {
            let mut arr = Vec::with_capacity(list.len());
            for v in list.values() {
                arr.push(robj_to_json(&v)?);
            }
            return Ok(Value::Array(arr));
        }
    }

    if robj.is_logical() {
        let slice = robj.as_logical_slice().ok_or_else(|| err_msg("Invalid logical vector"))?;
        if slice.len() == 1 && !force_array {
            let v = slice[0];
            return Ok(if v.is_na() { Value::Null } else { Value::Bool(v.is_true()) });
        }
        let arr: Vec<Value> = slice
            .iter()
            .map(|v| if v.is_na() { Value::Null } else { Value::Bool(v.is_true()) })
            .collect();
        return Ok(Value::Array(arr));
    }

    if robj.is_integer() {
        // R factors have integer storage with a "levels" attribute
        if robj.inherits("factor") {
            let strings: Strings = robj
                .as_str_vector()
                .map(Strings::from_values)
                .ok_or_else(|| err_msg("Cannot convert factor to strings"))?;
            return robj_to_json(&strings.into());
        }
        let slice = robj.as_integer_slice().ok_or_else(|| err_msg("Invalid integer vector"))?;
        if slice.len() == 1 && !force_array {
            let v = slice[0];
            return Ok(if v.is_na() { Value::Null } else { Value::Number(Number::from(v)) });
        }
        let arr: Vec<Value> = slice
            .iter()
            .map(|&v| if v.is_na() { Value::Null } else { Value::Number(Number::from(v)) })
            .collect();
        return Ok(Value::Array(arr));
    }

    if robj.is_real() {
        let slice = robj.as_real_slice().ok_or_else(|| err_msg("Invalid numeric vector"))?;
        if slice.len() == 1 && !force_array {
            let v = slice[0];
            return Ok(if v.is_nan() {
                Value::Null
            } else {
                Value::Number(f64_to_json_number(v)?)
            });
        }
        let mut arr = Vec::with_capacity(slice.len());
        for &v in slice {
            if v.is_nan() {
                arr.push(Value::Null);
            } else {
                arr.push(Value::Number(f64_to_json_number(v)?));
            }
        }
        return Ok(Value::Array(arr));
    }

    if robj.is_string() {
        let strings: Strings = robj.clone().try_into()?;
        if strings.len() == 1 && !force_array {
            let s = strings.elt(0);
            return Ok(if s.is_na() { Value::Null } else { Value::String(s.as_ref().to_string()) });
        }
        let arr: Vec<Value> = strings
            .iter()
            .map(|s| if s.is_na() { Value::Null } else { Value::String(s.as_ref().to_string()) })
            .collect();
        return Ok(Value::Array(arr));
    }

    if let Some(raw) = robj.as_raw() {
        let arr: Vec<Value> = raw.as_slice().iter().map(|&b| Value::Number(Number::from(b))).collect();
        return Ok(Value::Array(arr));
    }

    Err(err_msg(format!(
        "Cannot convert R object of type {:?} to JSON value",
        robj.rtype()
    )))
}

/// Recursively convert a `serde_json::Value` into an idiomatic `Robj`.
pub fn json_to_robj(val: &Value) -> Result<Robj> {
    match val {
        Value::Null => Ok(nil_value()),
        Value::Bool(b) => Ok(r!(*b)),
        Value::Number(n) => {
            if let Some(i) = n.as_i64() {
                if i > i32::MIN as i64 && i <= i32::MAX as i64 {
                    return Ok(r!(i as i32));
                }
                return Ok(r!(i as f64));
            }
            if let Some(u) = n.as_u64() {
                if u <= i32::MAX as u64 {
                    return Ok(r!(u as i32));
                }
                return Ok(r!(u as f64));
            }
            Ok(r!(n.as_f64().unwrap_or(f64::NAN)))
        }
        Value::String(s) => Ok(r!(s.as_str())),
        Value::Array(arr) => {
            if arr.is_empty() {
                return Ok(List::new(0).into());
            }
            // Check homogeneous atomic arrays to emit native R vectors
            if arr.iter().all(|v| v.is_boolean() || v.is_null())
                && arr.iter().any(|v| v.is_boolean())
            {
                let vec: Vec<Rbool> = arr
                    .iter()
                    .map(|v| match v.as_bool() {
                        Some(b) => Rbool::from(b),
                        None => Rbool::na(),
                    })
                    .collect();
                return Ok(Logicals::from_values(vec).into());
            }
            if arr.iter().all(|v| v.is_number() || v.is_null())
                && arr.iter().any(|v| v.is_number())
            {
                let all_i32 = arr.iter().all(|v| match v {
                    Value::Null => true,
                    Value::Number(n) => n
                        .as_i64()
                        .map(|i| i > i32::MIN as i64 && i <= i32::MAX as i64)
                        .unwrap_or(false),
                    _ => false,
                });
                if all_i32 {
                    let vec: Vec<Rint> = arr
                        .iter()
                        .map(|v| match v.as_i64() {
                            Some(i) => Rint::from(i as i32),
                            None => Rint::na(),
                        })
                        .collect();
                    return Ok(Integers::from_values(vec).into());
                }
                let vec: Vec<Rfloat> = arr
                    .iter()
                    .map(|v| match v.as_f64() {
                        Some(f) => Rfloat::from(f),
                        None => Rfloat::na(),
                    })
                    .collect();
                return Ok(Doubles::from_values(vec).into());
            }
            if arr.iter().all(|v| v.is_string() || v.is_null())
                && arr.iter().any(|v| v.is_string())
            {
                let vec: Vec<Rstr> = arr
                    .iter()
                    .map(|v| match v.as_str() {
                        Some(s) => Rstr::from(s),
                        None => Rstr::na(),
                    })
                    .collect();
                return Ok(Strings::from_values(vec).into());
            }
            let mut vals = Vec::with_capacity(arr.len());
            for item in arr {
                vals.push(json_to_robj(item)?);
            }
            Ok(List::from_values(vals).into())
        }
        Value::Object(map) => {
            let mut pairs: Vec<(&str, Robj)> = Vec::with_capacity(map.len());
            for (k, v) in map {
                pairs.push((k.as_str(), json_to_robj(v)?));
            }
            Ok(List::from_pairs(pairs).into())
        }
    }
}

/// Deserialize a `serde::Deserialize` Rust type from an R object (or raw JSON string).
pub fn from_robj_json<T: DeserializeOwned>(robj: &Robj) -> Result<T> {
    if robj.is_string() && robj.len() == 1 {
        if let Some(s) = robj.as_str() {
            let trimmed = s.trim_start();
            if trimmed.starts_with('{') || trimmed.starts_with('[') {
                return serde_json::from_str(s).map_err(|e| err_msg(format!("JSON parse error: {e}")));
            }
        }
    }
    let val = robj_to_json(robj)?;
    serde_json::from_value(val).map_err(|e| err_msg(format!("Deserialization error: {e}")))
}

/// Serialize a `serde::Serialize` Rust type into an R object via `serde_json` (`float_roundtrip`).
pub fn to_robj_json<T: Serialize>(value: &T) -> Result<Robj> {
    let val = serde_json::to_value(value).map_err(|e| err_msg(format!("Serialization error: {e}")))?;
    json_to_robj(&val)
}

/// Extract bytes from an R `raw` vector (or fail with a clear error).
pub fn robj_to_bytes(robj: &Robj) -> Result<Vec<u8>> {
    if let Some(raw) = robj.as_raw() {
        return Ok(raw.as_slice().to_vec());
    }
    Err(err_msg("Expected an R raw vector"))
}

/// Convert a Rust byte slice to an R `raw` vector.
pub fn bytes_to_robj(bytes: &[u8]) -> Robj {
    Raw::from_bytes(bytes).into()
}

/// Safe conversion from R `f64` to `usize`.
pub fn f64_to_usize(x: f64, name: &str) -> Result<usize> {
    if !x.is_finite() || x < 0.0 || x.fract() != 0.0 || x > (1u64 << 53) as f64 {
        return Err(err_msg(format!(
            "'{name}' must be a finite non-negative integer (got {x})"
        )));
    }
    Ok(x as usize)
}

/// Safe conversion from R `f64` to `u64`.
pub fn f64_to_u64(x: f64, name: &str) -> Result<u64> {
    if !x.is_finite() || x < 0.0 || x.fract() != 0.0 || x > (1u64 << 53) as f64 {
        return Err(err_msg(format!(
            "'{name}' must be a finite non-negative integer <= 2^53 (got {x})"
        )));
    }
    Ok(x as u64)
}

/// Safe conversion from R `f64` to `i64`.
pub fn f64_to_i64(x: f64, name: &str) -> Result<i64> {
    if !x.is_finite() || x.fract() != 0.0 || x.abs() > (1u64 << 53) as f64 {
        return Err(err_msg(format!(
            "'{name}' must be a finite integer within +/-2^53 (got {x})"
        )));
    }
    Ok(x as i64)
}

/// Build a lookup map from an R named `List`.
pub fn robj_to_named_map(robj: &Robj) -> Result<HashMap<String, Robj>> {
    if robj.is_null() {
        return Ok(HashMap::new());
    }
    let list: List = robj
        .clone()
        .try_into()
        .map_err(|_| err_msg("Expected a named R list"))?;
    let mut map = HashMap::with_capacity(list.len());
    for (k, v) in list.iter() {
        if !k.is_empty() && !v.is_null() {
            map.insert(k.to_string(), v);
        }
    }
    Ok(map)
}

pub fn get_f64(map: &HashMap<String, Robj>, key: &str) -> Result<Option<f64>> {
    match map.get(key) {
        None => Ok(None),
        Some(v) => {
            if v.is_null() {
                return Ok(None);
            }
            if let Some(x) = v.as_real() {
                return Ok(Some(x));
            }
            if let Some(i) = v.as_integer() {
                return Ok(Some(i as f64));
            }
            Err(err_msg(format!("Field '{key}' must be numeric")))
        }
    }
}

pub fn get_bool(map: &HashMap<String, Robj>, key: &str) -> Result<Option<bool>> {
    match map.get(key) {
        None => Ok(None),
        Some(v) => {
            if v.is_null() {
                return Ok(None);
            }
            if let Some(b) = v.as_bool() {
                return Ok(Some(b));
            }
            Err(err_msg(format!("Field '{key}' must be logical (TRUE/FALSE)")))
        }
    }
}

pub fn get_string(map: &HashMap<String, Robj>, key: &str) -> Result<Option<String>> {
    match map.get(key) {
        None => Ok(None),
        Some(v) => {
            if v.is_null() {
                return Ok(None);
            }
            if let Some(s) = v.as_str() {
                return Ok(Some(s.to_string()));
            }
            Err(err_msg(format!("Field '{key}' must be a character string")))
        }
    }
}

pub fn get_usize(map: &HashMap<String, Robj>, key: &str) -> Result<Option<usize>> {
    match get_f64(map, key)? {
        None => Ok(None),
        Some(x) => Ok(Some(f64_to_usize(x, key)?)),
    }
}

pub fn get_vec_f64(robj: &Robj, name: &str) -> Result<Vec<f64>> {
    if robj.is_real() {
        return Ok(robj
            .as_real_slice()
            .ok_or_else(|| err_msg(format!("'{name}' must be numeric")))?
            .to_vec());
    }
    if robj.is_integer() {
        return Ok(robj
            .as_integer_slice()
            .ok_or_else(|| err_msg(format!("'{name}' must be numeric")))?
            .iter()
            .map(|&i| if i.is_na() { f64::NAN } else { i as f64 })
            .collect());
    }
    Err(err_msg(format!("'{name}' must be a numeric vector")))
}

pub fn get_vec3(robj: &Robj, name: &str) -> Result<nalgebra::Vector3<f64>> {
    let v = get_vec_f64(robj, name)?;
    if v.len() != 3 {
        return Err(err_msg(format!("'{name}' must have length 3 (got {})", v.len())));
    }
    Ok(nalgebra::Vector3::new(v[0], v[1], v[2]))
}

pub fn get_vec6(robj: &Robj, name: &str) -> Result<[f64; 6]> {
    let v = get_vec_f64(robj, name)?;
    if v.len() != 6 {
        return Err(err_msg(format!("'{name}' must have length 6 (got {})", v.len())));
    }
    Ok([v[0], v[1], v[2], v[3], v[4], v[5]])
}

/// Parse a 2-column `data.frame`, 2-column numeric matrix, or list of 2-element vectors
/// into `Vec<(f64, f64)>`.
pub fn robj_to_f64_pairs(robj: &Robj, name: &str) -> Result<Vec<(f64, f64)>> {
    if robj.inherits("data.frame") && robj.is_list() {
        let list: List = robj.clone().try_into()?;
        if list.len() < 2 {
            return Err(err_msg(format!("'{name}' data.frame must have at least 2 columns")));
        }
        let c1 = get_vec_f64(&list.elt(0)?, name)?;
        let c2 = get_vec_f64(&list.elt(1)?, name)?;
        if c1.len() != c2.len() {
            return Err(err_msg(format!("'{name}' columns must have equal length")));
        }
        return Ok(c1.into_iter().zip(c2).collect());
    }
    if robj.is_matrix() {
        // A whole-number matrix (`matrix(1:10, ncol = 2)`) is an integer matrix in R; read it
        // as doubles, as an integer data.frame column already is.
        if let Ok(m) = RMatrix::<i32>::try_from(robj.clone()) {
            if m.ncols() != 2 {
                return Err(err_msg(format!("'{name}' matrix must have 2 columns")));
            }
            let mut out = Vec::with_capacity(m.nrows());
            for i in 0..m.nrows() {
                // R's integer NA is i32::MIN; it becomes NaN, as a double NA would.
                let f = |v: i32| if v == i32::MIN { f64::NAN } else { f64::from(v) };
                out.push((f(m[[i, 0]]), f(m[[i, 1]])));
            }
            return Ok(out);
        }
        let m: RMatrix<f64> = robj
            .clone()
            .try_into()
            .map_err(|_| err_msg(format!("'{name}' matrix must be numeric")))?;
        if m.ncols() != 2 {
            return Err(err_msg(format!("'{name}' matrix must have 2 columns")));
        }
        let mut out = Vec::with_capacity(m.nrows());
        for i in 0..m.nrows() {
            out.push((m[[i, 0]], m[[i, 1]]));
        }
        return Ok(out);
    }
    if robj.is_list() {
        let list: List = robj.clone().try_into()?;
        let mut out = Vec::with_capacity(list.len());
        for item in list.values() {
            let pair = get_vec_f64(&item, name)?;
            if pair.len() != 2 {
                return Err(err_msg(format!("Each element of '{name}' must have length 2")));
            }
            out.push((pair[0], pair[1]));
        }
        return Ok(out);
    }
    Err(err_msg(format!(
        "'{name}' must be a 2-column data.frame, 2-column numeric matrix, or list of numeric pairs"
    )))
}

/// Optional `f64` from R `Nullable<f64>` (treating NA as None too).
pub fn opt_f64(val: Nullable<f64>) -> Option<f64> {
    match val {
        Nullable::Null => None,
        Nullable::NotNull(x) if x.is_nan() => None,
        Nullable::NotNull(x) => Some(x),
    }
}

/// Optional `String` from R `Nullable<String>`.
pub fn opt_string(val: Nullable<String>) -> Option<String> {
    match val {
        Nullable::Null => None,
        Nullable::NotNull(s) => Some(s),
    }
}

/// Convert `Option<f64>` to R scalar (double or `NA_real_`).
pub fn opt_f64_to_rfloat(v: Option<f64>) -> Rfloat {
    match v {
        Some(x) => Rfloat::from(x),
        None => Rfloat::na(),
    }
}

/// Convert `Option<f64>` to `Robj` (double or `NULL`).
pub fn opt_f64_to_robj(v: Option<f64>) -> Robj {
    match v {
        Some(x) => r!(x),
        None => nil_value(),
    }
}

/// Convert `Option<String>` to `Robj` (string or `NULL`).
pub fn opt_string_to_robj(v: Option<String>) -> Robj {
    match v {
        Some(s) => r!(s),
        None => nil_value(),
    }
}
