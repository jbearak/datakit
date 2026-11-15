//! The `dta` profile: what Parquet has no place for (value and variable
//! labels, display formats, `.a` to `.z` in columns of other types,
//! factor levels, time zones, notes), as JSON under the key `dta` in the
//! file's key-value metadata. dta-parser's `docs/parquet.md` is the spec.
//!
//! Reading is forgiving: damaged metadata is never an error, since the
//! values are intact. An entry that breaks a rule is dropped with one
//! warning naming it, and the rest is used. A key given twice is read as
//! serde_json reads it: the last one wins.

use std::collections::{HashMap, HashSet};

use serde_json::{Map, Value};

pub const KEY: &str = "dta";
const VERSION: f64 = 1.0;
/// Larger profiles are ignored, with a warning.
const MAX_BYTES: usize = 64 << 20;
/// Integer label codes must be within ±2^53.
const MAX_EXACT: f64 = 9_007_199_254_740_992.0;

/// What a DOUBLE column holding `.a` to `.z` was written from.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Storage {
    Byte,
    Int,
    Long,
    Float,
}

impl Storage {
    pub fn name(self) -> &'static str {
        ["byte", "int", "long", "float"][self as usize]
    }
}

/// What a DOUBLE column holding `.a` to `.z` was: days since 1970, seconds
/// since 1970, or a categorical's level numbers from 1.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Logical {
    Date,
    Timestamp,
    Categorical,
}

impl Logical {
    pub fn name(self) -> &'static str {
        ["date", "timestamp", "categorical"][self as usize]
    }
}

#[derive(Clone, Debug, Default)]
pub struct Categorical {
    pub levels: Vec<String>,
    pub ordered: bool,
}

#[derive(Clone, Debug, Default)]
pub struct ColumnProfile {
    pub label: Option<String>,
    pub format: Option<String>,
    pub value_labels: Option<String>,
    pub storage: Option<Storage>,
    pub logical: Option<Logical>,
    pub categorical: Option<Categorical>,
    /// A timestamp's zone; `""` for an instant without one.
    pub tz: Option<String>,
}

/// One value label: a number (`missing` 0), `.` (1) or `.a` to `.z` (2 to 27).
#[derive(Clone, Debug)]
pub struct Label {
    pub value: f64,
    pub missing: u8,
    pub text: String,
}

impl Label {
    /// The code as R holds it: the number, NA, or a tagged NA.
    pub fn r_double(&self) -> f64 {
        match self.missing {
            0 => self.value,
            1 => crate::tagged::na(),
            m => crate::tagged::tagged(b'a' + m - 2),
        }
    }
}

#[derive(Default)]
pub struct Profile {
    pub label: Option<String>,
    pub notes: Vec<String>,
    pub columns: HashMap<String, ColumnProfile>,
    /// The value label sets read without fault, by name.
    pub sets: HashMap<String, Vec<Label>>,
    /// Every name in `value_labels`, also of sets dropped.
    pub set_names: HashSet<String>,
}

fn dropped(what: &str, why: &str) -> String {
    format!("dropped \"{what}\" from the dta profile: it {why}")
}

fn kind(v: &Value) -> &'static str {
    match v {
        Value::Null => "null",
        Value::Bool(_) => "a boolean",
        Value::Number(_) => "a number",
        Value::String(_) => "text",
        Value::Array(_) => "an array",
        Value::Object(_) => "an object",
    }
}

fn strings(v: &Value) -> Option<Vec<String>> {
    v.as_array()?.iter().map(|s| s.as_str().map(String::from)).collect()
}

impl Profile {
    /// Read a profile: `None`, with one warning, when the text is too
    /// large, not JSON or not an object; else the profile and a warning
    /// for each entry dropped.
    pub fn parse(text: &[u8]) -> (Option<Profile>, Vec<String>) {
        let mut w = Vec::new();
        if text.len() > MAX_BYTES {
            w.push(format!(
                "the dta profile is {} bytes, more than the {MAX_BYTES} read; the file is read as plain Parquet",
                text.len()
            ));
            return (None, w);
        }
        let top = match serde_json::from_slice::<Value>(text) {
            Ok(Value::Object(m)) => m,
            Ok(other) => {
                w.push(format!(
                    "the dta profile is {}, not an object; the file is read as plain Parquet",
                    kind(&other)
                ));
                return (None, w);
            }
            Err(e) => {
                w.push(format!("the dta profile is not JSON ({e}); the file is read as plain Parquet"));
                return (None, w);
            }
        };
        let mut p = Profile::default();
        let mut seen_version = false;
        for (key, value) in &top {
            match key.as_str() {
                "version" => {
                    seen_version = true;
                    match value.as_f64() {
                        Some(v) if v.fract() == 0.0 && v >= 1.0 && v <= f64::from(u32::MAX) => {
                            if v > VERSION {
                                w.push(format!("the dta profile is version {v}, newer than this reader's 1; what this reader knows is used"));
                            }
                        }
                        _ => w.push(format!(
                            "dropped the dta profile's \"version\": it is {}, not a positive integer",
                            kind(value)
                        )),
                    }
                }
                "label" => match value.as_str() {
                    Some(s) => p.label = Some(s.into()),
                    None => w.push(dropped("label", "is not text")),
                },
                "notes" => match strings(value) {
                    Some(v) => p.notes = v,
                    None => w.push(dropped("notes", "is not an array of text")),
                },
                "sort" if strings(value).is_none() => w.push(dropped("sort", "is not an array of text")),
                "timestamp" if !value.is_string() => w.push(dropped("timestamp", "is not text")),
                "characteristics" => match value.as_object() {
                    Some(vars) => {
                        for (var, entry) in vars {
                            if let Err(why) = text_object(entry) {
                                w.push(dropped(&format!("characteristics.{var}"), &why));
                            }
                        }
                    }
                    None => w.push(dropped("characteristics", "is not an object")),
                },
                "columns" => match value.as_object() {
                    Some(cols) => {
                        for (name, entry) in cols {
                            if let Some(c) = column(name, entry, &mut w) {
                                p.columns.insert(name.clone(), c);
                            }
                        }
                    }
                    None => w.push(dropped("columns", "is not an object")),
                },
                _ => {}
            }
        }
        // After the columns, as a writer puts them.
        if let Some(value) = top.get("value_labels") {
            match value.as_object() {
                Some(sets) => {
                    for (name, entry) in sets {
                        p.set_names.insert(name.clone());
                        match label_set(entry) {
                            Ok(set) => {
                                p.sets.insert(name.clone(), set);
                            }
                            Err(why) => w.push(dropped(&format!("value_labels.{name}"), &why)),
                        }
                    }
                }
                None => w.push(dropped("value_labels", "is not an object")),
            }
        }
        if !seen_version {
            w.push("the dta profile has no \"version\"; it is read as version 1".into());
        }
        // A column may only name a set the profile has.
        let mut named: Vec<(&String, &mut ColumnProfile)> = p.columns.iter_mut().collect();
        named.sort_by(|a, b| a.0.cmp(b.0));
        for (name, c) in named {
            if let Some(set) = &c.value_labels {
                if !p.sets.contains_key(set) {
                    w.push(dropped(
                        &format!("columns.{name}.value_labels"),
                        &format!("names the set \"{set}\", which the profile does not have"),
                    ));
                    c.value_labels = None;
                }
            }
        }
        (Some(p), w)
    }

    /// Check the entries against the file's columns: keep `storage` and
    /// `logical` only on DOUBLE columns, a categorical holding `.a` to `.z`
    /// only with its levels and without a storage, and levels only on
    /// text. `physical(name)` is the first data column called `name`: its
    /// type is DOUBLE, text, or other.
    pub fn check_columns(&mut self, physical: impl Fn(&str) -> Option<Physical>, w: &mut Vec<String>) {
        let mut names: Vec<&String> = self.columns.keys().collect();
        names.sort();
        let names: Vec<String> = names.into_iter().cloned().collect();
        for name in names {
            let Some(kind) = physical(&name) else { continue };
            let e = self.columns.get_mut(&name).expect("a key");
            if kind == Physical::Double {
                if e.logical == Some(Logical::Categorical) {
                    let why = if e.storage.is_some() {
                        Some("it is given with a storage type")
                    } else if e.categorical.is_none() {
                        Some("the column has no valid \"categorical\" entry")
                    } else {
                        None
                    };
                    if let Some(why) = why {
                        e.logical = None;
                        e.categorical = None;
                        w.push(format!("dropped \"columns.{name}.logical\" from the dta profile: it makes the column a categorical, but {why}; the column is read as numbers"));
                    }
                }
            } else {
                if e.storage.take().is_some() {
                    w.push(format!("dropped \"columns.{name}.storage\" from the dta profile: it gives a storage type to a column that is not DOUBLE"));
                }
                if let Some(l) = e.logical.take() {
                    if l == Logical::Categorical && kind != Physical::Text {
                        e.categorical = None;
                    }
                    w.push(format!("dropped \"columns.{name}.logical\" from the dta profile: it gives a date, timestamp or categorical type to a column that is not DOUBLE"));
                }
            }
            if e.categorical.is_some() && kind != Physical::Text && e.logical != Some(Logical::Categorical) {
                w.push(format!(
                    "the dta profile gives levels for column \"{name}\", which is not text; they are ignored"
                ));
            }
        }
    }

    /// For a categorical holding `.a` to `.z` (DOUBLE level numbers), its
    /// value label set and the set's name: the one its entry names when
    /// that set fits the levels; else the first of `column`, `column_2`,
    /// ... that names a set that fits or names nothing (no set, and no
    /// other column of `columns`), made from the levels. The warning is
    /// for a named set that is missing or does not fit.
    pub fn categorical_labels(
        &self,
        column: &str,
        columns: &HashSet<&str>,
    ) -> Option<(Vec<Label>, String, Option<String>)> {
        let e = self.columns.get(column)?;
        if e.logical != Some(Logical::Categorical) {
            return None;
        }
        let levels = &e.categorical.as_ref()?.levels;
        let fits = |name: &str| self.sets.get(name).filter(|s| fits_levels(s, levels));
        let mut warning = None;
        if let Some(name) = &e.value_labels {
            if let Some(set) = fits(name) {
                return Some((set.clone(), name.clone(), None));
            }
            warning = Some(format!(
                "column \"{column}\" is a categorical whose value label set \"{name}\" does not label 1 to {} with its levels; a set made from the levels is used",
                levels.len()
            ));
        }
        let mut name = column.to_string();
        for k in 2u64.. {
            if let Some(set) = fits(&name) {
                return Some((set.clone(), name, warning));
            }
            let free = !self.set_names.contains(&name) && (name == column || !columns.contains(name.as_str()));
            if free {
                break;
            }
            name = format!("{column}_{k}");
        }
        let set = levels
            .iter()
            .enumerate()
            .map(|(i, l)| Label { value: (i + 1) as f64, missing: 0, text: l.clone() })
            .collect();
        Some((set, name, warning))
    }
}

/// A column's physical type, as the profile's rules see it.
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum Physical {
    Double,
    Text,
    Other,
}

/// Whether a set fits a categorical of `levels`: its labels other than
/// `.a` to `.z` are exactly 1 to the number of levels, each labelled
/// with its level.
fn fits_levels(set: &[Label], levels: &[String]) -> bool {
    let mut seen = vec![false; levels.len()];
    for l in set {
        if l.missing == 0 {
            let v = l.value;
            if v.fract() != 0.0 || v < 1.0 || v > levels.len() as f64 {
                return false;
            }
            let i = v as usize - 1;
            if seen[i] || l.text != levels[i] {
                return false;
            }
            seen[i] = true;
        } else if l.missing == 1 {
            return false;
        }
    }
    seen.iter().all(|&s| s)
}

fn text_object(v: &Value) -> Result<(), String> {
    let members = v.as_object().ok_or("is not an object")?;
    match members.iter().find(|(_, v)| !v.is_string()) {
        Some((k, _)) => Err(format!("has \"{k}\", which is not text")),
        None => Ok(()),
    }
}

fn column(name: &str, v: &Value, w: &mut Vec<String>) -> Option<ColumnProfile> {
    let Some(members) = v.as_object() else {
        w.push(dropped(&format!("columns.{name}"), "is not an object"));
        return None;
    };
    let mut c = ColumnProfile::default();
    let mut bad_categorical = false;
    for (key, value) in members {
        let path = format!("columns.{name}.{key}");
        let text = value.as_str().map(String::from);
        match key.as_str() {
            "label" | "format" | "value_labels" | "tz" | "unit" => {
                if text.is_none() {
                    w.push(dropped(&path, "is not text"));
                    continue;
                }
                match key.as_str() {
                    "label" => c.label = text,
                    "format" => c.format = text,
                    "value_labels" => c.value_labels = text,
                    "tz" => c.tz = text,
                    _ => {}
                }
            }
            "storage" => {
                c.storage = match value.as_str() {
                    Some("byte") => Some(Storage::Byte),
                    Some("int") => Some(Storage::Int),
                    Some("long") => Some(Storage::Long),
                    Some("float") => Some(Storage::Float),
                    _ => {
                        w.push(dropped(&path, "is not one of \"byte\", \"int\", \"long\" and \"float\""));
                        continue;
                    }
                }
            }
            "logical" => {
                c.logical = match value.as_str() {
                    Some("date") => Some(Logical::Date),
                    Some("timestamp") => Some(Logical::Timestamp),
                    Some("categorical") => Some(Logical::Categorical),
                    _ => {
                        w.push(dropped(&path, "is not one of \"date\", \"timestamp\" and \"categorical\""));
                        continue;
                    }
                }
            }
            "categorical" => match categorical(value) {
                Ok(cat) => c.categorical = Some(cat),
                Err(why) => {
                    bad_categorical = true;
                    w.push(dropped(&path, &why));
                }
            },
            _ => {}
        }
    }
    // A categorical holding .a to .z without its levels reads as numbers;
    // the warning about the levels says so.
    if bad_categorical && c.logical == Some(Logical::Categorical) {
        c.logical = None;
    }
    let empty = c.label.is_none()
        && c.format.is_none()
        && c.value_labels.is_none()
        && c.storage.is_none()
        && c.logical.is_none()
        && c.categorical.is_none()
        && c.tz.is_none();
    (!empty).then_some(c)
}

fn categorical(v: &Value) -> Result<Categorical, String> {
    let members: &Map<String, Value> = v.as_object().ok_or("is not an object")?;
    let levels = members.get("levels").ok_or("has no levels")?;
    let levels = strings(levels).ok_or("has levels that are not an array of text")?;
    let mut seen = HashSet::with_capacity(levels.len());
    if let Some(l) = levels.iter().find(|l| !seen.insert(l.as_str())) {
        return Err(format!("has the level \"{l}\" more than once"));
    }
    let ordered = match members.get("ordered") {
        None => false,
        Some(Value::Bool(b)) => *b,
        Some(_) => return Err("has an \"ordered\" that is not true or false".into()),
    };
    Ok(Categorical { levels, ordered })
}

/// A code's identity within its set: a number's bits (-0 as 0), or a
/// missing code.
fn code_key(l: &Label) -> (u8, u64) {
    (l.missing, if l.missing != 0 || l.value == 0.0 { 0 } else { l.value.to_bits() })
}

fn code_text(l: &Label) -> String {
    match l.missing {
        0 => serde_json::Number::from_f64(l.value).map_or_else(|| l.value.to_string(), |n| n.to_string()),
        1 => ".".into(),
        m => format!(".{}", (b'a' + m - 2) as char),
    }
}

fn label_set(v: &Value) -> Result<Vec<Label>, String> {
    let pairs = v.as_array().ok_or("is not an array of [code, text] pairs")?;
    let mut labels = Vec::with_capacity(pairs.len());
    let mut seen = HashSet::with_capacity(pairs.len());
    for pair in pairs {
        let (code, text) = match pair.as_array() {
            Some(p) if p.len() == 2 => (&p[0], &p[1]),
            _ => return Err("has an entry that is not a [code, text] pair".into()),
        };
        let text = text.as_str().ok_or("has a label that is not text")?.to_string();
        let label = match code {
            Value::Number(n) => {
                let value = n.as_f64().unwrap_or(f64::NAN);
                if !value.is_finite() {
                    return Err(format!("has the code {value} is not a finite number"));
                }
                if value.fract() == 0.0 && value.abs() > MAX_EXACT {
                    return Err(format!(
                        "has the code {n} is an integer beyond ±2^53, which JavaScript cannot hold exactly"
                    ));
                }
                Label { value, missing: 0, text }
            }
            Value::String(s) => match s.as_bytes() {
                b"." => Label { value: f64::NAN, missing: 1, text },
                [b'.', c @ b'a'..=b'z'] => Label { value: f64::NAN, missing: c - b'a' + 2, text },
                _ => return Err(format!("has the code \"{s}\", which is not . or .a to .z")),
            },
            other => return Err(format!("has a code that is {}", kind(other))),
        };
        if !seen.insert(code_key(&label)) {
            return Err(format!("labels {} more than once", code_text(&label)));
        }
        labels.push(label);
    }
    Ok(labels)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_profile_reads() {
        let text = br#"{"version": 1, "label": "Survey", "notes": ["a", "b"],
            "columns": {"age": {"label": "Age", "format": "%9.0g", "value_labels": "agelbl", "storage": "byte"},
                        "region": {"categorical": {"levels": ["N", "S"], "ordered": true}}},
            "value_labels": {"agelbl": [[97, "Refused"], [".d", "Don't know"], [-1.5, "half"]]}}"#;
        let (p, w) = Profile::parse(text);
        assert!(w.is_empty(), "{w:?}");
        let p = p.unwrap();
        assert_eq!(p.label.as_deref(), Some("Survey"));
        assert_eq!(p.notes, ["a", "b"]);
        assert_eq!(p.columns["age"].storage, Some(Storage::Byte));
        assert!(p.columns["region"].categorical.as_ref().unwrap().ordered);
        let set = &p.sets["agelbl"];
        assert_eq!(set[1].missing, 5);
        assert_eq!(crate::tagged::letter(set[1].r_double()), Some(b'd'));
    }

    #[test]
    fn damage_is_a_warning() {
        for bad in [&b"{"[..], b"[1, 2]", b"\"text\"", b"\xff"] {
            let (p, w) = Profile::parse(bad);
            assert!(p.is_none() && w.len() == 1 && w[0].contains("plain Parquet"), "{w:?}");
        }
        let text = br#"{"version": 1, "label": 3, "notes": ["a", 1],
            "columns": {"a": {"label": "ok", "format": 9, "value_labels": "nosuch"}, "b": [],
                        "c": {"categorical": {"levels": ["x", "x"]}}, "g": {"storage": "double"}},
            "value_labels": {"dup": [[1, "a"], [1.0, "b"]], "zero": [[0, "no"], [-0.0, "again"]],
                             "big": [[9007199254740994, "a"]], "bad": [[".A", "a"]]}}"#;
        let (p, w) = Profile::parse(text);
        let p = p.unwrap();
        assert_eq!(w.len(), 11, "{w:#?}");
        assert!(p.sets.is_empty());
        assert_eq!(p.set_names.len(), 4);
        assert_eq!(p.columns["a"].label.as_deref(), Some("ok"));
        assert!(p.columns["a"].value_labels.is_none());
        assert!(!p.columns.contains_key("c") && !p.columns.contains_key("g"));
        let (_, w) = Profile::parse(br#"{"version": 7}"#);
        assert!(w[0].contains("version 7"));
        let (_, w) = Profile::parse(br#"{"label": "x"}"#);
        assert!(w[0].contains("no \"version\""));
    }

    #[test]
    fn a_categorical_holding_letters_finds_or_makes_its_set() {
        let text = br#"{"version": 1, "columns": {"grade": {"logical": "categorical", "value_labels": "other",
            "categorical": {"levels": ["low", "high"]}}, "other": {"value_labels": "grade"}},
            "value_labels": {"grade": [[1, "yes"]], "other": [[1, "low"], [2, "high"], [".r", "Refused"]]}}"#;
        let (p, w) = Profile::parse(text);
        assert!(w.is_empty(), "{w:?}");
        let p = p.unwrap();
        let cols: HashSet<&str> = ["grade", "other"].into();
        let (set, name, warn) = p.categorical_labels("grade", &cols).unwrap();
        assert_eq!((set.len(), name.as_str(), warn), (3, "other", None));
        let text = String::from_utf8_lossy(text).replace("\"value_labels\": \"other\",", "");
        let p = Profile::parse(text.as_bytes()).0.unwrap();
        let (set, name, _) = p.categorical_labels("grade", &cols).unwrap();
        assert_eq!((set.len(), name.as_str()), (2, "grade_2"));
    }
}
