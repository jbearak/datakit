//! Arrow arrays to R vectors, with the types, attributes and errors of
//! old datakit's `read_parquet()` (dta-parser's `parquet_r.rs`), but
//! labelled columns of datakit's own class and text as R strings.
//!
//! R vectors are allocated on R's thread before the read; the decoding
//! threads write numbers into them through pointers and call no R
//! function. Text, binary data and 64-bit integers as text are made on
//! R's thread while the others decode, factors whose levels are the
//! rows' values after. Every R call that can fail goes through a shim in
//! init.c (see lib.rs).

use std::collections::HashMap;
use std::ffi::{c_char, c_int, CStr};
use std::sync::Mutex;

use arrow_array::cast::AsArray;
use arrow_array::types::*;
use arrow_array::{Array, ArrayRef, ArrowPrimitiveType};
use arrow_schema::{DataType, TimeUnit};

use crate::profile::{ColumnProfile, Label, Logical, Profile, Storage};
use crate::read::{Column, ColumnType, File, Unit};
use crate::tagged;
use crate::{Fail, Res};

pub type Sexp = *mut std::ffi::c_void;
pub const LGLSXP: c_int = 10;
pub const INTSXP: c_int = 13;
pub const REALSXP: c_int = 14;
pub const STRSXP: c_int = 16;
pub const VECSXP: c_int = 19;
const NA_INTEGER: i32 = i32::MIN;

extern "C" {
    fn INTEGER(x: Sexp) -> *mut i32;
    fn REAL(x: Sexp) -> *mut f64;
    // The shims in init.c: 0, or 1 when R raised an error.
    fn dk_alloc_elt(parent: Sexp, i: isize, kind: c_int, n: isize, out: *mut Sexp) -> c_int;
    fn dk_alloc_attr(x: Sexp, name: *const c_char, kind: c_int, n: isize, out: *mut Sexp) -> c_int;
    fn dk_set_attr(x: Sexp, name: *const c_char, value: Sexp) -> c_int;
    fn dk_set_strings(
        x: Sexp,
        first: isize,
        bytes: *const u8,
        offsets: *const i32,
        valid: *const u8,
        n: isize,
    ) -> c_int;
    #[allow(clippy::too_many_arguments)]
    fn dk_set_dict_strings(
        x: Sexp,
        first: isize,
        keys: *const i32,
        valid: *const u8,
        n: isize,
        bytes: *const u8,
        offsets: *const i32,
        ndict: isize,
    ) -> c_int;
    fn dk_set_raws(x: Sexp, first: isize, bytes: *const u8, offsets: *const i32, valid: *const u8, n: isize) -> c_int;
    fn dk_reserve(bytes: f64) -> c_int;
}

fn status(code: c_int) -> Res<()> {
    if code == 0 {
        Ok(())
    } else {
        Err(Fail::R)
    }
}

/// A new vector, as element `i` of the list `parent`.
pub fn alloc_elt(parent: Sexp, i: usize, kind: c_int, n: usize) -> Res<Sexp> {
    let mut out = std::ptr::null_mut();
    status(unsafe { dk_alloc_elt(parent, i as isize, kind, n as isize, &mut out) })?;
    Ok(out)
}

fn alloc_attr(x: Sexp, name: &CStr, kind: c_int, n: usize) -> Res<Sexp> {
    let mut out = std::ptr::null_mut();
    status(unsafe { dk_alloc_attr(x, name.as_ptr(), kind, n as isize, &mut out) })?;
    Ok(out)
}

/// `x[first..]` from text, NA for `None`.
fn set_texts<S: AsRef<str>>(x: Sexp, first: usize, v: &[Option<S>]) -> Res<()> {
    let mut bytes = Vec::new();
    let mut offsets = vec![0i32];
    let valid: Vec<u8> = v.iter().map(|s| s.is_some() as u8).collect();
    for s in v {
        bytes.extend_from_slice(s.as_ref().map_or(&b""[..], |s| s.as_ref().as_bytes()));
        offsets.push(i32::try_from(bytes.len()).map_err(|_| Fail::Message("text too long".into()))?);
    }
    status(unsafe {
        dk_set_strings(x, first as isize, bytes.as_ptr(), offsets.as_ptr(), valid.as_ptr(), v.len() as isize)
    })
}

/// A character vector (NA for `None`) as element `i` of `parent`.
pub fn texts_elt<S: AsRef<str>>(parent: Sexp, i: usize, v: &[Option<S>]) -> Res<Sexp> {
    let x = alloc_elt(parent, i, STRSXP, v.len())?;
    set_texts(x, 0, v)?;
    Ok(x)
}

pub fn strings_elt<S: AsRef<str>>(parent: Sexp, i: usize, v: &[S]) -> Res<Sexp> {
    texts_elt(parent, i, &v.iter().map(Some).collect::<Vec<_>>())
}

pub fn doubles_elt(parent: Sexp, i: usize, v: &[f64]) -> Res<()> {
    let x = alloc_elt(parent, i, REALSXP, v.len())?;
    slice(x, REALSXP, v.len()).doubles().copy_from_slice(v);
    Ok(())
}

pub fn logicals_elt(parent: Sexp, i: usize, v: &[bool]) -> Res<()> {
    let x = alloc_elt(parent, i, LGLSXP, v.len())?;
    for (d, &b) in slice(x, LGLSXP, v.len()).ints().iter_mut().zip(v) {
        *d = b as i32;
    }
    Ok(())
}

/// A named list as element `i` of `parent`.
pub fn named_list(parent: Sexp, i: usize, names: &[&str]) -> Res<Sexp> {
    let x = alloc_elt(parent, i, VECSXP, names.len())?;
    let n = alloc_attr(x, c"names", STRSXP, names.len())?;
    set_texts(n, 0, &names.iter().map(Some).collect::<Vec<_>>())?;
    Ok(x)
}

/// An R vector's data, to be written by rows from any thread.
#[derive(Clone, Copy)]
struct Slice {
    ptr: usize,
    len: usize,
}

fn slice(x: Sexp, kind: c_int, len: usize) -> Slice {
    let ptr = match kind {
        _ if len == 0 => 0,
        REALSXP => unsafe { REAL(x) as usize },
        INTSXP | LGLSXP => unsafe { INTEGER(x) as usize },
        _ => 0,
    };
    Slice { ptr, len }
}

impl Slice {
    fn doubles<'a>(self) -> &'a mut [f64] {
        if self.len == 0 {
            &mut []
        } else {
            unsafe { std::slice::from_raw_parts_mut(self.ptr as *mut f64, self.len) }
        }
    }
    fn ints<'a>(self) -> &'a mut [i32] {
        if self.len == 0 {
            &mut []
        } else {
            unsafe { std::slice::from_raw_parts_mut(self.ptr as *mut i32, self.len) }
        }
    }
}

// ---------------------------------------------------------------- kinds

/// How 64-bit integers (and unsigned 32-bit ones) read.
#[derive(Clone, Copy, PartialEq, Debug)]
pub enum Int64 {
    Double,
    Integer64,
    Character,
}

/// What a column becomes in R.
#[derive(Clone, PartialEq, Debug)]
pub enum Kind {
    Integer,
    Logical,
    /// FLOAT or DOUBLE; `integer` when a byte, int or long column was
    /// written as DOUBLE for `.a` to `.z`: integers again where the rows
    /// read hold none.
    Double {
        integer: bool,
    },
    Decimal,
    /// Days since 1970: DATE, or DOUBLE with `logical` date.
    Date,
    /// TIMESTAMP in ms or us, or DOUBLE seconds (`per_second` 1).
    Seconds {
        per_second: f64,
        tz: Option<String>,
    },
    Nanos {
        tz: Option<String>,
    },
    Time {
        per_second: f64,
    },
    Int64(Int64),
    /// Levels from the profile, or (`rows`) the values read, in order.
    Factor {
        levels: Vec<String>,
        ordered: bool,
        rows: bool,
    },
    /// A categorical holding `.a` to `.z`: DOUBLE level numbers.
    LetterLevels {
        levels: usize,
    },
    Text,
    Binary,
}

fn zone(col: &Column, e: Option<&ColumnProfile>) -> Option<String> {
    match e.and_then(|e| e.tz.as_deref()) {
        Some("") => None,
        Some(z) => Some(z.into()),
        None => Some(col.zone.clone().unwrap_or_else(|| "UTC".into())),
    }
}

pub fn kind_of(col: &Column, e: Option<&ColumnProfile>, int64: Int64) -> Result<Kind, String> {
    use ColumnType as T;
    Ok(match &col.kind {
        T::Int8 | T::Int16 | T::Int32 | T::UInt8 | T::UInt16 => Kind::Integer,
        T::Boolean => Kind::Logical,
        T::Float => Kind::Double { integer: false },
        T::Double => match (col.profile_logical, col.storage) {
            (Some(Logical::Date), _) => Kind::Date,
            (Some(Logical::Timestamp), _) => Kind::Seconds { per_second: 1.0, tz: zone(col, e) },
            (Some(Logical::Categorical), _) => {
                Kind::LetterLevels { levels: e.and_then(|e| e.categorical.as_ref()).map_or(0, |c| c.levels.len()) }
            }
            (None, Some(Storage::Byte | Storage::Int | Storage::Long)) => Kind::Double { integer: true },
            _ => Kind::Double { integer: false },
        },
        T::Int64 | T::UInt32 | T::UInt64 => Kind::Int64(int64),
        T::Date => Kind::Date,
        T::Timestamp(Unit::Nanos) => Kind::Nanos { tz: zone(col, e) },
        T::Timestamp(u) => Kind::Seconds { per_second: u.per_second(), tz: zone(col, e) },
        T::Time(u) => Kind::Time { per_second: u.per_second() },
        T::Decimal => Kind::Decimal,
        T::Text => match (e.and_then(|e| e.categorical.as_ref()), col.dictionary) {
            (Some(c), _) => Kind::Factor { levels: c.levels.clone(), ordered: c.ordered, rows: false },
            (None, true) => Kind::Factor { levels: Vec::new(), ordered: false, rows: true },
            _ => Kind::Text,
        },
        T::Binary => Kind::Binary,
        T::Unsupported(why) => return Err(format!("column \"{}\" is {why}", col.name)),
    })
}

/// Whether value labels apply: numbers that are not dates, times or factors.
pub fn labels_apply(kind: &Kind) -> bool {
    matches!(kind, Kind::Integer | Kind::Double { .. } | Kind::Decimal | Kind::Int64(Int64::Double))
}

/// The class `read_parquet()` gives a column by default.
pub fn r_type(kind: &Kind, labelled: bool) -> &'static str {
    match kind {
        _ if labelled && labels_apply(kind) => "datakit_labelled",
        Kind::LetterLevels { .. } => "datakit_labelled",
        Kind::Integer => "integer",
        Kind::Logical => "logical",
        Kind::Double { .. } | Kind::Decimal | Kind::Int64(_) => "double",
        Kind::Date => "Date",
        Kind::Seconds { .. } | Kind::Nanos { .. } => "POSIXct",
        Kind::Time { .. } => "difftime",
        Kind::Factor { ordered: true, .. } => "ordered",
        Kind::Factor { .. } => "factor",
        Kind::Text => "character",
        Kind::Binary => "list",
    }
}

fn r_type_of(kind: &Kind) -> c_int {
    match kind {
        Kind::Integer | Kind::Factor { .. } => INTSXP,
        Kind::Logical => LGLSXP,
        Kind::Text | Kind::Int64(Int64::Character) => STRSXP,
        Kind::Binary => VECSXP,
        _ => REALSXP,
    }
}

/// The profile's entry for a column and its value label set's name.
pub fn entry<'p>(p: Option<&'p Profile>, name: &str) -> Option<&'p ColumnProfile> {
    p?.columns.get(name)
}

// ---------------------------------------------------------------- read

/// What `read_parquet()`'s arguments ask of a read.
pub struct Options {
    pub int64: Int64,
    /// Drop nanoseconds below a microsecond.
    pub truncate: bool,
    pub threads: crate::Threads,
}

/// A batch of a column made on R's thread: its place, the row it starts
/// at, its array.
type Later = (usize, usize, ArrayRef);

/// The levels of a factor whose levels are the values read, in order,
/// and each one's code.
type Found = (Vec<String>, HashMap<Vec<u8>, i32>);

/// Read `selected` columns over `window`, as element 0 of `holder`:
/// list(columns, names, label, notes, warnings, integer, rows,
/// letter_levels, bytes).
pub fn read(file: &File, selected: &[usize], window: std::ops::Range<u64>, options: Options, holder: Sexp) -> Res<()> {
    let Options { int64, truncate, threads } = options;
    let rows = (window.end - window.start) as usize;
    let profile = file.profile.as_ref();
    let fields = ["columns", "names", "label", "notes", "warnings", "integer", "rows", "letter_levels", "bytes"];
    let out_list = named_list(holder, 0, &fields)?;
    let out = alloc_elt(out_list, 0, VECSXP, selected.len())?;
    let cols: Vec<&Column> = selected.iter().map(|&c| &file.columns[c]).collect();
    let mut kinds = Vec::with_capacity(cols.len());
    for c in &cols {
        if c.nested {
            return Err(Fail::Message(format!(
                "column \"{}\" is nested (a list, map or group), which is not read",
                c.name
            )));
        }
        kinds.push(kind_of(c, entry(profile, &c.name), int64).map_err(Fail::Message)?);
    }
    let width = |k: &Kind| if matches!(r_type_of(k), INTSXP | LGLSXP) { 4 } else { 8 };
    let bytes = kinds.iter().map(width).sum::<usize>() as f64 * rows as f64;
    let threads = threads.count();
    if bytes >= (64 << 20) as f64 {
        status(unsafe { dk_reserve(bytes) })?;
    }
    let mut xs = Vec::with_capacity(cols.len());
    let mut slices = Vec::with_capacity(cols.len());
    for (k, kind) in kinds.iter().enumerate() {
        let x = alloc_elt(out, k, r_type_of(kind), rows)?;
        xs.push(x);
        slices.push(slice(x, r_type_of(kind), rows));
    }
    // Text in dictionaries where every chunk read has one.
    let md = file.meta.metadata();
    let types: Vec<DataType> = selected
        .iter()
        .zip(&kinds)
        .map(|(&c, kind)| {
            let base = file.meta.schema().field(c).data_type().clone();
            if !matches!(kind, Kind::Text | Kind::Factor { .. }) {
                return base;
            }
            let mut first = 0u64;
            let dict = md.row_groups().iter().all(|g| {
                let r = g.num_rows() as u64;
                let inside = first < window.end && first + r > window.start;
                first += r;
                let chunk = g.column(file.columns[c].leaf);
                // Every data page dictionary-encoded, as far as the
                // footer says: a chunk whose dictionary grew too large
                // goes on in PLAIN, which arrow-rs would hash again.
                let plain = chunk.page_encoding_stats().is_some_and(|s| {
                    s.iter().any(|e| {
                        e.page_type == parquet::basic::PageType::DATA_PAGE
                            && e.encoding == parquet::basic::Encoding::PLAIN
                    })
                });
                !inside || (chunk.dictionary_page_offset().is_some() && !plain)
            });
            if dict {
                DataType::Dictionary(Box::new(DataType::Int32), Box::new(DataType::Utf8))
            } else {
                DataType::Utf8
            }
        })
        .collect();
    let level_maps: Vec<HashMap<&[u8], i32>> = kinds
        .iter()
        .map(|k| match k {
            Kind::Factor { levels, rows: false, .. } => {
                levels.iter().enumerate().map(|(i, l)| (l.as_bytes(), i as i32 + 1)).collect()
            }
            _ => HashMap::new(),
        })
        .collect();
    let names: Vec<&str> = cols.iter().map(|c| c.name.as_str()).collect();
    let bad_levels: Mutex<Vec<Option<(u64, f64)>>> = Mutex::new(vec![None; cols.len()]);
    let each =
        |at: usize, file_row: u64, places: &[usize], arrays: &[ArrayRef]| -> Result<Vec<Later>, (usize, String)> {
            let mut later = Vec::new();
            // An error old datakit found after the read waits for the
            // batch's other columns, which may hold one found during it.
            let mut after: Option<(usize, String)> = None;
            for (&k, a) in places.iter().zip(arrays) {
                let s = Slice { ptr: slices[k].ptr, len: rows };
                let c = Convert { name: names[k], at, file_row, n: a.len(), truncate };
                let done = match c.run(&kinds[k], a, s, &level_maps[k]) {
                    Ok(done) => done,
                    Err(e) => match e.strip_prefix(LATE) {
                        Some(m) => {
                            after.get_or_insert((LATE_KEY + k, m.to_string()));
                            continue;
                        }
                        None => return Err((k, e)),
                    },
                };
                match done {
                    Done::Later => later.push((k, at, a.clone())),
                    Done::BadLevel(row, v) => {
                        let mut b = bad_levels.lock().unwrap_or_else(|e| e.into_inner());
                        if b[k].is_none_or(|(r, _)| row < r) {
                            b[k] = Some((row, v));
                        }
                    }
                    Done::Ok => {}
                }
            }
            match after {
                Some(e) => Err(e),
                None => Ok(later),
            }
        };
    // Text is made on this thread while the others decode; a factor whose
    // levels are the rows' values waits for its rows in order.
    let mut found: Vec<Found> = vec![Default::default(); cols.len()];
    let mut in_order: Vec<Later> = Vec::new();
    let mut failed: Option<Fail> = None;
    let main = |(k, at, a): Later| {
        if matches!(kinds[k], Kind::Factor { rows: true, .. }) {
            in_order.push((k, at, a));
            return true;
        }
        match finish_later(&kinds[k], xs[k], slices[k], at, &a, &mut found[k]) {
            Ok(()) => true,
            Err(f) => {
                failed = Some(f);
                false
            }
        }
    };
    file.decode(selected, &types, &window, threads, each, main).map_err(Fail::Message)?;
    if let Some(f) = failed {
        return Err(f);
    }
    let mut warnings = file.warnings.clone();
    in_order.sort_by_key(|(k, at, _)| (*k, *at));
    for (k, at, a) in in_order {
        finish_later(&kinds[k], xs[k], slices[k], at, &a, &mut found[k])?;
    }
    let bad_levels = bad_levels.into_inner().unwrap_or_else(|e| e.into_inner());
    let all_names = file.names();
    let mut shared = Shared::default();
    let mut integer = Vec::with_capacity(cols.len());
    let mut letter_levels = Vec::with_capacity(cols.len());
    for (k, c) in cols.iter().enumerate() {
        let e = entry(profile, &c.name);
        let mut kind = kinds[k].clone();
        if let Kind::Factor { levels, rows: true, .. } = &mut kind {
            *levels = std::mem::take(&mut found[k].0);
        }
        if kind == (Kind::Double { integer: true }) && whole(slices[k].doubles()) {
            let y = alloc_elt(out, k, INTSXP, rows)?;
            for (d, &s) in slice(y, INTSXP, rows).ints().iter_mut().zip(slices[k].doubles().iter()) {
                *d = if s.is_nan() { NA_INTEGER } else { s as i32 };
            }
            xs[k] = y;
            kind = Kind::Integer;
        }
        let set = e
            .and_then(|e| e.value_labels.as_ref())
            .filter(|_| labels_apply(&kinds[k]))
            .and_then(|s| profile.and_then(|p| p.sets.get_key_value(s)));
        attributes(xs[k], &kind, e, set, &mut shared)?;
        if let Kind::LetterLevels { levels } = kind {
            if let Some((row, v)) = bad_levels[k] {
                warnings.push(format!(
                    "column \"{}\": row {} holds {}, which is not one of its {levels} level numbers; it is read as NA",
                    c.name,
                    row + 1,
                    number(v)
                ));
            }
            if let Some((set, name, w)) = profile.and_then(|p| p.categorical_labels(&c.name, &all_names)) {
                warnings.extend(w);
                labels_attr(xs[k], &set)?;
                text_attr(xs[k], c"label_set", &[&name], None)?;
                text_attr(xs[k], c"class", &labelled_class(REALSXP), Some(&mut shared))?;
            }
        }
        integer.push(
            matches!(
                c.kind,
                ColumnType::Int8 | ColumnType::Int16 | ColumnType::Int32 | ColumnType::UInt8 | ColumnType::UInt16
            ) || matches!(c.storage, Some(Storage::Byte | Storage::Int | Storage::Long)),
        );
        letter_levels.push(matches!(kind, Kind::LetterLevels { .. }));
    }
    strings_elt(out_list, 1, &names)?;
    if let Some(l) = profile.and_then(|p| p.label.as_deref()).filter(|l| !l.is_empty()) {
        strings_elt(out_list, 2, &[l])?;
    }
    strings_elt(out_list, 3, profile.map_or(&[][..], |p| &p.notes))?;
    strings_elt(out_list, 4, &warnings)?;
    logicals_elt(out_list, 5, &integer)?;
    doubles_elt(out_list, 6, &[rows as f64])?;
    logicals_elt(out_list, 7, &letter_levels)?;
    doubles_elt(out_list, 8, &[file.source.fetched.load(std::sync::atomic::Ordering::Relaxed) as f64])?;
    Ok(())
}

/// Whether doubles are all NA or whole numbers an R integer holds.
fn whole(v: &[f64]) -> bool {
    v.iter()
        .all(|&d| d.to_bits() == tagged::NA_BITS || (d.fract() == 0.0 && d > i32::MIN as f64 && d <= i32::MAX as f64))
}

/// A number as the messages give it: 1.5, 3.
fn number(v: f64) -> String {
    format!("{v}")
}

/// Marks an error old datakit found after the read, not during it: an
/// INT32 or INT64 holding R's NA, nanoseconds below a microsecond. Any
/// error found during the read is given first, as old datakit gave it.
const LATE: char = '\u{1}';
const LATE_KEY: usize = 1 << 40;

fn late(m: String) -> String {
    format!("{LATE}{m}")
}

enum Done {
    Ok,
    Later,
    BadLevel(u64, f64),
}

/// One batch of one column, written at row `at` of the R vector.
struct Convert<'a> {
    name: &'a str,
    at: usize,
    file_row: u64,
    n: usize,
    truncate: bool,
}

/// Each value of a primitive array, `None` for a null.
fn values<T: ArrowPrimitiveType>(
    a: &dyn Array,
    mut f: impl FnMut(usize, Option<T::Native>) -> Result<(), String>,
) -> Result<(), String> {
    let p = a.as_primitive::<T>();
    let v = p.values();
    match p.nulls() {
        None => v.iter().enumerate().try_for_each(|(i, &x)| f(i, Some(x))),
        Some(nulls) => v.iter().enumerate().try_for_each(|(i, &x)| f(i, nulls.is_valid(i).then_some(x))),
    }
}

/// `out[i] = f(value i)`, then `na` at each null: a loop the compiler
/// vectorises, and a pass over the null bitmap a word at a time.
fn map<T: ArrowPrimitiveType, U: Copy>(a: &dyn Array, out: &mut [U], na: U, f: impl Fn(T::Native) -> U) {
    let p = a.as_primitive::<T>();
    for (d, &v) in out.iter_mut().zip(p.values().iter()) {
        *d = f(v);
    }
    fill_nulls(a, out, na);
}

/// `na` at each null of `a`: 64 rows at a time where all are null, as
/// most rows of a survey's columns are.
fn fill_nulls<U: Copy>(a: &dyn Array, out: &mut [U], na: U) {
    let Some(nulls) = a.nulls().filter(|n| n.null_count() > 0) else { return };
    let len = out.len().min(a.len());
    for (k, word) in nulls.inner().bit_chunks().iter_padded().enumerate() {
        let at = k * 64;
        if word == 0 {
            out[at..(at + 64).min(len)].fill(na);
            continue;
        }
        let mut zeros = !word;
        while zeros != 0 {
            let i = at + zeros.trailing_zeros() as usize;
            if i < len {
                out[i] = na;
            }
            zeros &= zeros - 1;
        }
    }
}

impl Convert<'_> {
    fn run(&self, kind: &Kind, a: &ArrayRef, s: Slice, levels: &HashMap<&[u8], i32>) -> Result<Done, String> {
        let (at, n) = (self.at, self.n);
        let a = a.as_ref();
        match kind {
            Kind::Integer => {
                let o = &mut s.ints()[at..at + n];
                match a.data_type() {
                    DataType::Int8 => map::<Int8Type, _>(a, o, NA_INTEGER, i32::from),
                    DataType::Int16 => map::<Int16Type, _>(a, o, NA_INTEGER, i32::from),
                    DataType::UInt8 => map::<UInt8Type, _>(a, o, NA_INTEGER, i32::from),
                    DataType::UInt16 => map::<UInt16Type, _>(a, o, NA_INTEGER, i32::from),
                    _ => {
                        map::<Int32Type, _>(a, o, NA_INTEGER, |v| v);
                        let v = a.as_primitive::<Int32Type>();
                        if v.values().contains(&NA_INTEGER) {
                            if let Some(i) = (0..n).find(|&i| v.is_valid(i) && v.value(i) == NA_INTEGER) {
                                return Err(late(format!("column \"{}\": the value -2147483648 in row {} cannot be held as an R integer, whose NA it is", self.name, at + i + 1)));
                            }
                        }
                    }
                }
            }
            Kind::Logical => {
                let o = &mut s.ints()[at..at + n];
                let b = a.as_boolean().values();
                for (i, d) in o.iter_mut().enumerate() {
                    *d = b.value(i) as i32;
                }
                fill_nulls(a, o, NA_INTEGER);
            }
            Kind::Double { .. } | Kind::Date | Kind::Seconds { .. } | Kind::Time { .. } | Kind::LetterLevels { .. } => {
                let o = &mut s.doubles()[at..at + n];
                let per = match kind {
                    Kind::Seconds { per_second, .. } | Kind::Time { per_second } => *per_second,
                    _ => 1.0,
                };
                let na = tagged::na();
                match a.data_type() {
                    DataType::Float64 => map::<Float64Type, _>(a, o, na, |v| v),
                    DataType::Float32 => map::<Float32Type, _>(a, o, na, f64::from),
                    DataType::Date32 => map::<Date32Type, _>(a, o, na, f64::from),
                    DataType::Time32(_) => map::<Time32MillisecondType, _>(a, o, na, |v| f64::from(v) / per),
                    DataType::Time64(TimeUnit::Microsecond) => {
                        map::<Time64MicrosecondType, _>(a, o, na, |v| v as f64 / per)
                    }
                    DataType::Time64(_) => map::<Time64NanosecondType, _>(a, o, na, |v| v as f64 / per),
                    DataType::Timestamp(TimeUnit::Millisecond, _) => {
                        map::<TimestampMillisecondType, _>(a, o, na, |v| v as f64 / per)
                    }
                    DataType::Timestamp(_, _) => map::<TimestampMicrosecondType, _>(a, o, na, |v| v as f64 / per),
                    t => return Err(format!("column \"{}\": internal: {t} read as numbers", self.name)),
                }
                if let Kind::LetterLevels { levels } = kind {
                    let mut first = None;
                    for (i, d) in o.iter_mut().enumerate() {
                        let level = d.fract() == 0.0 && *d >= 1.0 && *d <= *levels as f64;
                        if !tagged::is_r_na(*d) && !level {
                            first.get_or_insert((self.file_row + i as u64, *d));
                            *d = na;
                        }
                    }
                    if let Some((row, v)) = first {
                        return Ok(Done::BadLevel(row, v));
                    }
                }
            }
            Kind::Nanos { .. } => {
                let o = &mut s.doubles()[at..at + n];
                values::<TimestampNanosecondType>(a, |i, v| {
                    o[i] = match v {
                        None => tagged::na(),
                        Some(v) if v % 1000 != 0 && !self.truncate => return Err(late(format!(
                            "column \"{}\": row {} is {v} nanoseconds, which is not a whole number of microseconds; read with timestamps = \"truncate\" to drop what is below a microsecond",
                            self.name, at + i + 1
                        ))),
                        Some(v) => v.div_euclid(1000) as f64 / 1e6,
                    };
                    Ok(())
                })?
            }
            Kind::Decimal => {
                let o = &mut s.doubles()[at..at + n];
                let scale = match a.data_type() {
                    DataType::Decimal128(_, s)
                    | DataType::Decimal256(_, s)
                    | DataType::Decimal64(_, s)
                    | DataType::Decimal32(_, s) => *s,
                    t => return Err(format!("column \"{}\": internal: {t} read as a decimal", self.name)),
                };
                let mut one = |i: usize, digits: Option<String>| -> Result<(), String> {
                    o[i] = match digits {
                        None => tagged::na(),
                        Some(d) => {
                            let text = decimal_text(&d, scale);
                            let digits = d.trim_start_matches('-');
                            if digits.trim_end_matches('0').len() > 15 {
                                return Err(format!(
                                    "column \"{}\": the value {text} in row {} has more than 15 significant digits, which a double cannot hold exactly",
                                    self.name,
                                    self.file_row + i as u64 + 1
                                ));
                            }
                            text.parse::<f64>().map_err(|e| e.to_string())?
                        }
                    };
                    Ok(())
                };
                match a.data_type() {
                    DataType::Decimal256(..) => values::<Decimal256Type>(a, |i, v| one(i, v.map(|v| v.to_string())))?,
                    DataType::Decimal64(..) => values::<Decimal64Type>(a, |i, v| one(i, v.map(|v| v.to_string())))?,
                    DataType::Decimal32(..) => values::<Decimal32Type>(a, |i, v| one(i, v.map(|v| v.to_string())))?,
                    _ => values::<Decimal128Type>(a, |i, v| one(i, v.map(|v| v.to_string())))?,
                }
            }
            Kind::Int64(mode @ (Int64::Double | Int64::Integer64)) => {
                let o = &mut s.doubles()[at..at + n];
                let row = |i: usize| self.file_row + i as u64 + 1;
                let double = |i: usize, v: i128| -> Result<f64, String> {
                    let d = v as f64;
                    if d as i128 != v {
                        return Err(format!(
                            "column \"{}\": the value {v} in row {} cannot be held exactly as a double; read with int64 = \"integer64\" or int64 = \"character\" to keep every digit",
                            self.name,
                            row(i)
                        ));
                    }
                    Ok(d)
                };
                let bits = |i: usize, v: i128| -> Result<f64, String> {
                    if v > i64::MAX as i128 {
                        return Err(format!(
                            "column \"{}\": the value {v} in row {} cannot be held exactly as a 64-bit integer; read with int64 = \"character\" to keep every digit",
                            self.name,
                            row(i)
                        ));
                    }
                    if v == i64::MIN as i128 {
                        return Err(late(format!(
                            "column \"{}\": the value -9223372036854775808 in row {} cannot be held as an integer64, whose NA it is; read with int64 = \"character\"",
                            self.name,
                            at + i + 1
                        )));
                    }
                    Ok(f64::from_bits(v as i64 as u64))
                };
                let na = if *mode == Int64::Double { tagged::na() } else { f64::from_bits(i64::MIN as u64) };
                let mut put = |i: usize, v: Option<i128>| -> Result<(), String> {
                    o[i] = match v {
                        None => na,
                        Some(v) if *mode == Int64::Double => double(i, v)?,
                        Some(v) => bits(i, v)?,
                    };
                    Ok(())
                };
                match a.data_type() {
                    DataType::UInt64 => values::<UInt64Type>(a, |i, v| put(i, v.map(i128::from)))?,
                    DataType::UInt32 => values::<UInt32Type>(a, |i, v| put(i, v.map(i128::from)))?,
                    _ => values::<Int64Type>(a, |i, v| put(i, v.map(i128::from)))?,
                }
            }
            Kind::Factor { rows: false, .. } => {
                let o = &mut s.ints()[at..at + n];
                let code = |i: usize, v: &[u8]| {
                    levels.get(v).copied().ok_or_else(|| {
                        format!(
                            "column \"{}\": the value \"{}\" in row {} is not one of the levels in the dta profile",
                            self.name,
                            String::from_utf8_lossy(v),
                            self.file_row + i as u64 + 1
                        )
                    })
                };
                let (keys, dict) = keyed(a)?;
                let map: Vec<Option<i32>> = (0..dict.len()).map(|k| levels.get(dict.get(k)).copied()).collect();
                for (i, k) in keys.iter().enumerate() {
                    o[i] = match k {
                        _ if a.is_null(i) => NA_INTEGER,
                        &k => match map[k as usize] {
                            Some(c) => c,
                            None => code(i, dict.get(k as usize))?,
                        },
                    };
                }
            }
            Kind::Text | Kind::Binary | Kind::Int64(Int64::Character) | Kind::Factor { rows: true, .. } => {
                return Ok(Done::Later)
            }
        }
        Ok(Done::Ok)
    }
}

/// An unscaled decimal's digits, with the point put in.
fn decimal_text(unscaled: &str, scale: i8) -> String {
    let (sign, digits) = match unscaled.strip_prefix('-') {
        Some(d) => ("-", d),
        None => ("", unscaled),
    };
    let scale = scale.max(0) as usize;
    if scale == 0 {
        return unscaled.to_string();
    }
    let padded = format!("{digits:0>width$}", width = scale + 1);
    let (int, frac) = padded.split_at(padded.len() - scale);
    format!("{sign}{int}.{frac}")
}

/// The bytes of a text or binary array (offsets of 32 bits).
struct Texts<'a> {
    values: &'a [u8],
    offsets: &'a [i32],
}

impl<'a> Texts<'a> {
    fn of(a: &'a dyn Array) -> Result<Texts<'a>, String> {
        match a.data_type() {
            DataType::Utf8 => {
                let t = a.as_string::<i32>();
                Ok(Texts { values: t.values(), offsets: t.value_offsets() })
            }
            DataType::Binary => {
                let t = a.as_binary::<i32>();
                Ok(Texts { values: t.values(), offsets: t.value_offsets() })
            }
            t => Err(format!("internal: text read as {t}")),
        }
    }
    fn len(&self) -> usize {
        self.offsets.len() - 1
    }
    fn get(&self, i: usize) -> &'a [u8] {
        &self.values[self.offsets[i] as usize..self.offsets[i + 1] as usize]
    }
}

/// A text column as a key per row (nulls among them) and the values the
/// keys index: a dictionary array's own, or each row its own value.
fn keyed(a: &dyn Array) -> Result<(std::borrow::Cow<'_, [i32]>, Texts<'_>), String> {
    match a.data_type() {
        DataType::Dictionary(..) => {
            let d = a.as_dictionary::<Int32Type>();
            let dict = Texts::of(d.values().as_ref())?;
            let keys = d.keys().values();
            if keys.iter().any(|&k| k < 0 || k as usize >= dict.len().max(1)) && dict.len() > 0 {
                return Err("internal: a dictionary key out of range".into());
            }
            Ok((std::borrow::Cow::Borrowed(&keys[..]), dict))
        }
        _ => Ok((std::borrow::Cow::Owned((0..a.len() as i32).collect()), Texts::of(a)?)),
    }
}

fn valid_bytes(a: &dyn Array) -> Option<Vec<u8>> {
    a.logical_nulls().map(|n| n.iter().map(u8::from).collect())
}

fn ptr(v: &Option<Vec<u8>>) -> *const u8 {
    v.as_ref().map_or(std::ptr::null(), |v| v.as_ptr())
}

/// The columns made on this thread, a batch at a time, in row order.
fn finish_later(kind: &Kind, x: Sexp, s: Slice, at: usize, a: &ArrayRef, found: &mut Found) -> Res<()> {
    let n = a.len() as isize;
    let valid = valid_bytes(a.as_ref());
    match (kind, a.data_type()) {
        (Kind::Factor { .. }, _) => {
            let o = &mut s.ints()[at..at + a.len()];
            let (keys, dict) = keyed(a.as_ref()).map_err(Fail::Message)?;
            let mut map: Vec<Option<i32>> = vec![None; dict.len()];
            for (i, &k) in keys.iter().enumerate() {
                if a.is_null(i) {
                    o[i] = NA_INTEGER;
                    continue;
                }
                o[i] = *map[k as usize].get_or_insert_with(|| {
                    let v = dict.get(k as usize);
                    if let Some(&c) = found.1.get(v) {
                        return c;
                    }
                    found.0.push(String::from_utf8_lossy(v).into_owned());
                    found.1.insert(v.to_vec(), found.0.len() as i32);
                    found.0.len() as i32
                });
            }
        }
        (Kind::Text, DataType::Dictionary(..)) => {
            let (keys, dict) = keyed(a.as_ref()).map_err(Fail::Message)?;
            status(unsafe {
                dk_set_dict_strings(
                    x,
                    at as isize,
                    keys.as_ptr(),
                    ptr(&valid),
                    n,
                    dict.values.as_ptr(),
                    dict.offsets.as_ptr(),
                    dict.len() as isize,
                )
            })?;
        }
        (Kind::Text, _) => {
            let t = Texts::of(a.as_ref()).map_err(Fail::Message)?;
            status(unsafe { dk_set_strings(x, at as isize, t.values.as_ptr(), t.offsets.as_ptr(), ptr(&valid), n) })?;
        }
        (Kind::Binary, DataType::FixedSizeBinary(len)) => {
            let b = a.as_fixed_size_binary();
            let bytes = if a.is_empty() { std::ptr::null() } else { b.value(0).as_ptr() };
            let offsets: Vec<i32> = (0..=a.len() as i32).map(|i| i * len).collect();
            status(unsafe { dk_set_raws(x, at as isize, bytes, offsets.as_ptr(), ptr(&valid), n) })?;
        }
        (Kind::Binary, _) => {
            let b = a.as_binary::<i32>();
            status(unsafe {
                dk_set_raws(x, at as isize, b.values().as_ptr(), b.value_offsets().as_ptr(), ptr(&valid), n)
            })?;
        }
        (Kind::Int64(_), t) => {
            let text: Vec<Option<String>> = match t {
                DataType::UInt64 => a.as_primitive::<UInt64Type>().iter().map(|v| v.map(|v| v.to_string())).collect(),
                DataType::UInt32 => a.as_primitive::<UInt32Type>().iter().map(|v| v.map(|v| v.to_string())).collect(),
                _ => a.as_primitive::<Int64Type>().iter().map(|v| v.map(|v| v.to_string())).collect(),
            };
            set_texts(x, at, &text)?;
        }
        _ => return Err(Fail::Message("internal: a column made later that is not text".into())),
    }
    Ok(())
}

// ---------------------------------------------------------------- attributes

/// Attribute values made once and given to every column that has the
/// same: a wide file then makes a few R objects for these, not some per
/// column. R copies a shared attribute before anything changes it.
#[derive(Default)]
pub struct Shared {
    texts: HashMap<(&'static CStr, Vec<String>), Sexp>,
    labels: HashMap<String, Sexp>,
}

fn text_attr(x: Sexp, name: &'static CStr, value: &[&str], shared: Option<&mut Shared>) -> Res<()> {
    let key = (name, value.iter().map(|s| s.to_string()).collect::<Vec<_>>());
    if let Some(&v) = shared.as_ref().and_then(|s| s.texts.get(&key)) {
        return status(unsafe { dk_set_attr(x, name.as_ptr(), v) });
    }
    let v = alloc_attr(x, name, STRSXP, value.len())?;
    set_texts(v, 0, &value.iter().map(Some).collect::<Vec<_>>())?;
    if let Some(s) = shared {
        s.texts.insert(key, v);
    }
    Ok(())
}

fn labelled_class(kind: c_int) -> [&'static str; 4] {
    ["datakit_labelled", "haven_labelled", "vctrs_vctr", if kind == INTSXP { "integer" } else { "double" }]
}

/// The `labels` attribute: codes named by their text, numbers ascending,
/// then NA, then `.a` to `.z`.
fn labels_attr(x: Sexp, set: &[Label]) -> Res<Sexp> {
    let mut labels: Vec<&Label> = set.iter().collect();
    labels.sort_by(|a, b| {
        a.missing.cmp(&b.missing).then(a.value.partial_cmp(&b.value).unwrap_or(std::cmp::Ordering::Equal))
    });
    let codes = alloc_attr(x, c"labels", REALSXP, labels.len())?;
    for (d, l) in slice(codes, REALSXP, labels.len()).doubles().iter_mut().zip(&labels) {
        *d = l.r_double();
    }
    let texts = alloc_attr(codes, c"names", STRSXP, labels.len())?;
    set_texts(texts, 0, &labels.iter().map(|l| Some(l.text.as_str())).collect::<Vec<_>>())?;
    Ok(codes)
}

/// The attributes a column read has: `label` and `format` from the
/// profile; the class of dates, times, factors and integer64; for
/// labelled numbers `labels` and datakit's labelled class.
fn attributes(
    x: Sexp,
    kind: &Kind,
    e: Option<&ColumnProfile>,
    set: Option<(&String, &Vec<Label>)>,
    sh: &mut Shared,
) -> Res<()> {
    if let Some(label) = e.and_then(|e| e.label.as_deref()).filter(|l| !l.is_empty()) {
        text_attr(x, c"label", &[label], None)?;
    }
    if let Some(format) = e.and_then(|e| e.format.as_deref()).filter(|f| !f.is_empty()) {
        text_attr(x, c"format", &[format], Some(sh))?;
    }
    match kind {
        Kind::Date => text_attr(x, c"class", &["Date"], Some(sh)),
        Kind::Seconds { tz, .. } | Kind::Nanos { tz } => {
            text_attr(x, c"class", &["POSIXct", "POSIXt"], Some(sh))?;
            match tz {
                Some(tz) => text_attr(x, c"tzone", &[tz], Some(sh)),
                None => Ok(()),
            }
        }
        Kind::Time { .. } => {
            text_attr(x, c"class", &["difftime"], Some(sh))?;
            text_attr(x, c"units", &["secs"], Some(sh))
        }
        Kind::Factor { levels, ordered, .. } => {
            let l: Vec<&str> = levels.iter().map(String::as_str).collect();
            text_attr(x, c"levels", &l, None)?;
            text_attr(x, c"class", if *ordered { &["ordered", "factor"][..] } else { &["factor"] }, Some(sh))
        }
        Kind::Int64(Int64::Integer64) => text_attr(x, c"class", &["integer64"], Some(sh)),
        Kind::Integer | Kind::Double { .. } | Kind::Decimal | Kind::Int64(Int64::Double) => {
            let Some((name, set)) = set else { return Ok(()) };
            match sh.labels.get(name) {
                Some(&v) => status(unsafe { dk_set_attr(x, c"labels".as_ptr(), v) })?,
                None => {
                    let v = labels_attr(x, set)?;
                    sh.labels.insert(name.clone(), v);
                }
            }
            let class = labelled_class(if *kind == Kind::Integer { INTSXP } else { REALSXP });
            text_attr(x, c"class", &class, Some(sh))
        }
        _ => Ok(()),
    }
}
