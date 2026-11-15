//! Opening a Parquet file and decoding its columns with arrow-rs.
//!
//! A file is a path or the bytes of a raw vector. Opening reads the
//! footer (and, for a window of rows, the offset index), the `dta`
//! profile and what `ARROW:schema` says of dictionaries and zones. A read
//! decodes the selected columns of each row group in the window, the
//! columns split into groups whose tasks run on threads. Each task first
//! fetches the bytes it needs, one read per run of adjacent ranges:
//! whole column chunks, or with the offset index the dictionary page and
//! the pages that hold the rows.

use std::collections::{HashMap, HashSet};
use std::ops::Range;
use std::sync::atomic::{AtomicBool, AtomicU64, AtomicUsize, Ordering};
use std::sync::{Arc, Mutex};

use arrow_array::{ArrayRef, RecordBatch};
use arrow_schema::{DataType, Field, Schema};
use bytes::{Buf, Bytes};
use parquet::arrow::arrow_reader::{
    ArrowReaderMetadata, ArrowReaderOptions, ParquetRecordBatchReaderBuilder, RowSelection, RowSelector,
};
use parquet::arrow::{parquet_to_arrow_schema, ProjectionMask};
use parquet::basic::{ConvertedType as C, LogicalType as L, Repetition, TimeUnit, Type as P};
use parquet::errors::ParquetError;
use parquet::file::metadata::PageIndexPolicy;
use parquet::file::reader::{ChunkReader, Length};
use parquet::schema::types::Type;

use crate::profile::{Logical, Physical, Profile, Storage};

// ---------------------------------------------------------------- source

enum Input {
    File(std::fs::File, u64),
    Bytes(Bytes),
}

/// Where the bytes come from, counting what is read.
pub struct Source {
    input: Input,
    pub fetched: AtomicU64,
}

impl Source {
    pub fn path(path: &str) -> Result<Arc<Source>, String> {
        let file = std::fs::File::open(path).map_err(|e| e.to_string())?;
        let len = file.metadata().map_err(|e| e.to_string())?.len();
        Ok(Arc::new(Source { input: Input::File(file, len), fetched: AtomicU64::new(0) }))
    }

    pub fn bytes(bytes: &[u8]) -> Arc<Source> {
        Arc::new(Source { input: Input::Bytes(Bytes::copy_from_slice(bytes)), fetched: AtomicU64::new(0) })
    }

    fn len(&self) -> u64 {
        match &self.input {
            Input::File(_, len) => *len,
            Input::Bytes(b) => b.len() as u64,
        }
    }

    fn read(&self, start: u64, len: usize) -> parquet::errors::Result<Bytes> {
        self.fetched.fetch_add(len as u64, Ordering::Relaxed);
        if start.checked_add(len as u64).is_none_or(|end| end > self.len()) {
            return Err(ParquetError::EOF(format!("the file ends before byte {}", start + len as u64)));
        }
        match &self.input {
            Input::Bytes(b) => Ok(b.slice(start as usize..start as usize + len)),
            Input::File(f, _) => {
                let mut buf = vec![0u8; len];
                read_at(f, &mut buf, start)?;
                Ok(buf.into())
            }
        }
    }
}

#[cfg(unix)]
fn read_at(f: &std::fs::File, buf: &mut [u8], at: u64) -> std::io::Result<()> {
    std::os::unix::fs::FileExt::read_exact_at(f, buf, at)
}

#[cfg(windows)]
fn read_at(f: &std::fs::File, mut buf: &mut [u8], mut at: u64) -> std::io::Result<()> {
    while !buf.is_empty() {
        match std::os::windows::fs::FileExt::seek_read(f, buf, at)? {
            0 => return Err(std::io::ErrorKind::UnexpectedEof.into()),
            n => {
                buf = &mut buf[n..];
                at += n as u64;
            }
        }
    }
    Ok(())
}

/// The ranges a task fetched, served to arrow-rs; anything else is read
/// from the source.
#[derive(Clone)]
struct Fetched {
    source: Arc<Source>,
    ranges: Arc<Vec<(u64, Bytes)>>,
}

impl Fetched {
    fn new(source: &Arc<Source>, mut want: Vec<Range<u64>>) -> parquet::errors::Result<Fetched> {
        want.sort_by_key(|r| r.start);
        let mut merged: Vec<Range<u64>> = Vec::with_capacity(want.len());
        for r in want {
            match merged.last_mut() {
                Some(last) if r.start <= last.end => last.end = last.end.max(r.end),
                _ => merged.push(r),
            }
        }
        let ranges = merged
            .into_iter()
            .map(|r| Ok((r.start, source.read(r.start, (r.end - r.start) as usize)?)))
            .collect::<parquet::errors::Result<_>>()?;
        Ok(Fetched { source: source.clone(), ranges: Arc::new(ranges) })
    }

    fn find(&self, start: u64, len: u64) -> Option<Bytes> {
        let i = self.ranges.partition_point(|r| r.0 <= start).checked_sub(1)?;
        let (at, bytes) = &self.ranges[i];
        let from = (start - at) as usize;
        (from as u64 + len <= bytes.len() as u64).then(|| bytes.slice(from..))
    }
}

impl Length for Fetched {
    fn len(&self) -> u64 {
        self.source.len()
    }
}

impl ChunkReader for Fetched {
    type T = bytes::buf::Reader<Bytes>;

    fn get_read(&self, start: u64) -> parquet::errors::Result<Self::T> {
        match self.find(start, 1) {
            Some(b) => Ok(b.reader()),
            None => {
                let len = (self.source.len().saturating_sub(start)).min(1 << 20) as usize;
                Ok(self.source.read(start, len)?.reader())
            }
        }
    }

    fn get_bytes(&self, start: u64, len: usize) -> parquet::errors::Result<Bytes> {
        match self.find(start, len as u64) {
            Some(b) => Ok(b.slice(..len)),
            None => self.source.read(start, len),
        }
    }
}

/// The whole source, for reading the footer.
struct Whole(Arc<Source>);

impl Length for Whole {
    fn len(&self) -> u64 {
        self.0.len()
    }
}

impl ChunkReader for Whole {
    type T = std::io::Cursor<Bytes>;
    fn get_read(&self, start: u64) -> parquet::errors::Result<Self::T> {
        let len = (self.0.len().saturating_sub(start)) as usize;
        Ok(std::io::Cursor::new(self.0.read(start, len)?))
    }
    fn get_bytes(&self, start: u64, len: usize) -> parquet::errors::Result<Bytes> {
        self.0.read(start, len)
    }
}

// ---------------------------------------------------------------- columns

/// About how many bytes of column chunks, uncompressed, one task decodes.
const TASK_BYTES: u64 = 1 << 20;

/// What a top-level column holds, as this package reads it.
#[derive(Clone, Debug, PartialEq)]
pub enum ColumnType {
    Int8,
    Int16,
    Int32,
    Int64,
    UInt8,
    UInt16,
    UInt32,
    UInt64,
    Float,
    Double,
    Boolean,
    /// STRING, ENUM or JSON.
    Text,
    /// BYTE_ARRAY without a text annotation, FIXED_LEN_BYTE_ARRAY, UUID.
    Binary,
    Date,
    /// INT96 reads as nanoseconds.
    Timestamp(Unit),
    Time(Unit),
    Decimal,
    /// A type not read; the text says what it is.
    Unsupported(String),
}

pub struct Column {
    pub name: String,
    pub nested: bool,
    pub physical: Option<P>,
    pub logical: Option<String>,
    pub kind: ColumnType,
    /// Its first leaf (column chunk).
    pub leaf: usize,
    /// `ARROW:schema` makes it a dictionary of strings.
    pub dictionary: bool,
    /// A timestamp's zone from `ARROW:schema` (or arrow-rs's "UTC" for
    /// an instant).
    pub zone: Option<String>,
    /// From the profile, for a DOUBLE column holding `.a` to `.z`.
    pub storage: Option<Storage>,
    pub profile_logical: Option<Logical>,
}

/// A unit of time.
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum Unit {
    Millis,
    Micros,
    Nanos,
}

impl Unit {
    pub fn per_second(self) -> f64 {
        match self {
            Unit::Millis => 1e3,
            Unit::Micros => 1e6,
            Unit::Nanos => 1e9,
        }
    }
}

fn unit(u: &TimeUnit) -> Unit {
    match u {
        TimeUnit::MILLIS => Unit::Millis,
        TimeUnit::MICROS => Unit::Micros,
        TimeUnit::NANOS => Unit::Nanos,
    }
}

fn column_type(t: &Type) -> ColumnType {
    use ColumnType::*;
    let info = t.get_basic_info();
    let conv = info.converted_type();
    let p = t.get_physical_type();
    match (p, info.logical_type_ref(), conv) {
        (P::BOOLEAN, _, _) => Boolean,
        (P::INT32, Some(L::Integer(i)), _) => match (i.bit_width, i.is_signed) {
            (8, true) => Int8,
            (16, true) => Int16,
            (32, true) => Int32,
            (8, false) => UInt8,
            (16, false) => UInt16,
            (32, false) => UInt32,
            (b, _) => Unsupported(format!("INT32 annotated INT({b}), which is not a valid annotation")),
        },
        (P::INT64, Some(L::Integer(i)), _) if i.bit_width == 64 => {
            if i.is_signed {
                Int64
            } else {
                UInt64
            }
        }
        (P::INT32, None, C::INT_8) => Int8,
        (P::INT32, None, C::INT_16) => Int16,
        (P::INT32, None, C::UINT_8) => UInt8,
        (P::INT32, None, C::UINT_16) => UInt16,
        (P::INT32, None, C::UINT_32) => UInt32,
        (P::INT64, None, C::UINT_64) => UInt64,
        (P::INT32, Some(L::Date), _) | (P::INT32, None, C::DATE) => Date,
        (_, Some(L::Decimal(_)), _) | (_, None, C::DECIMAL) => Decimal,
        (P::INT32, Some(L::Time(t)), _) if unit(&t.unit) == Unit::Millis => Time(Unit::Millis),
        (P::INT64, Some(L::Time(t)), _) if unit(&t.unit) != Unit::Millis => Time(unit(&t.unit)),
        (P::INT32, None, C::TIME_MILLIS) => Time(Unit::Millis),
        (P::INT64, None, C::TIME_MICROS) => Time(Unit::Micros),
        (P::INT64, Some(L::Timestamp(t)), _) => Timestamp(unit(&t.unit)),
        (P::INT64, None, C::TIMESTAMP_MILLIS) => Timestamp(Unit::Millis),
        (P::INT64, None, C::TIMESTAMP_MICROS) => Timestamp(Unit::Micros),
        (P::INT96, _, _) => Timestamp(Unit::Nanos),
        (P::FIXED_LEN_BYTE_ARRAY, Some(L::Float16), _) => Unsupported("FLOAT16, which is not read".into()),
        (_, _, C::INTERVAL) => Unsupported("an INTERVAL, which this version does not read".into()),
        (P::BYTE_ARRAY, Some(L::String | L::Enum | L::Json), _)
        | (P::BYTE_ARRAY, None, C::UTF8 | C::ENUM | C::JSON) => Text,
        (P::BYTE_ARRAY | P::FIXED_LEN_BYTE_ARRAY, None | Some(L::Bson | L::Uuid), _) => Binary,
        (P::INT32, None, _) => Int32,
        (P::INT64, None, _) => Int64,
        (P::FLOAT, _, _) => Float,
        (P::DOUBLE, _, _) => Double,
        (p, Some(l), _) => Unsupported(format!("{p} annotated {l:?}, which this version does not read")),
    }
}

fn unit_name(u: &TimeUnit) -> &'static str {
    match u {
        TimeUnit::MILLIS => "MILLIS",
        TimeUnit::MICROS => "MICROS",
        TimeUnit::NANOS => "NANOS",
    }
}

/// Parquet's logical type, or else its converted type, as text.
fn logical_name(t: &Type) -> Option<String> {
    let info = t.get_basic_info();
    let utc = |u: bool| if u { "UTC" } else { "local" };
    if let Some(l) = info.logical_type_ref() {
        return Some(match l {
            L::Decimal(d) => format!("DECIMAL({}, {})", d.precision, d.scale),
            L::Time(t) => format!("TIME({}, {})", unit_name(&t.unit), utc(t.is_adjusted_to_u_t_c)),
            L::Timestamp(t) => format!("TIMESTAMP({}, {})", unit_name(&t.unit), utc(t.is_adjusted_to_u_t_c)),
            L::Integer(i) => format!("INT({}, {})", i.bit_width, if i.is_signed { "signed" } else { "unsigned" }),
            L::Unknown => "NULL".into(),
            other => format!("{other:?}").to_uppercase(),
        });
    }
    (info.converted_type() != C::NONE).then(|| info.converted_type().to_string())
}

// ---------------------------------------------------------------- open

pub struct File {
    pub source: Arc<Source>,
    pub meta: ArrowReaderMetadata,
    pub columns: Vec<Column>,
    pub profile: Option<Profile>,
    pub warnings: Vec<String>,
}

/// An arrow-rs error as a message, without its prefixes.
fn err(e: impl std::fmt::Display) -> String {
    let mut m = e.to_string();
    for p in ["Parquet argument error: ", "Parquet error: ", "External: "] {
        while let Some(rest) = m.strip_prefix(p) {
            m = rest.to_string();
        }
    }
    match m.strip_prefix("Disabled feature at compile time: ") {
        Some(codec) => format!("the file is compressed with {codec}, which datakit does not read"),
        None => m,
    }
}

impl File {
    /// Open a file: check its magic numbers, read the footer (with the
    /// offset index when `offset_index`), the profile and `ARROW:schema`.
    pub fn open(source: Arc<Source>, offset_index: bool) -> Result<File, String> {
        let len = source.len();
        if len < 12 {
            return Err("not a Parquet file: it is shorter than 12 bytes".into());
        }
        let tail = source.read(len - 8, 8).map_err(err)?;
        if &tail[4..] == b"PARE" {
            return Err("the file is an encrypted Parquet file, which is not supported".into());
        }
        if &tail[4..] != b"PAR1" || &source.read(0, 4).map_err(err)?[..] != b"PAR1" {
            return Err("not a Parquet file: it does not start and end with PAR1".into());
        }
        let policy = if offset_index { PageIndexPolicy::Optional } else { PageIndexPolicy::Skip };
        let options = ArrowReaderOptions::new()
            .with_skip_arrow_metadata(true)
            .with_column_index_policy(PageIndexPolicy::Skip)
            .with_offset_index_policy(policy);
        let meta = ArrowReaderMetadata::load(&Whole(source.clone()), options).map_err(err)?;
        let descr = meta.metadata().file_metadata().schema_descr();
        let kv = meta.metadata().file_metadata().key_value_metadata();
        let mut warnings = Vec::new();
        let profile = kv.and_then(|kv| kv.iter().find(|e| e.key == crate::profile::KEY)).and_then(|e| {
            let (p, w) = Profile::parse(e.value.as_deref().unwrap_or("").as_bytes());
            warnings.extend(w);
            p
        });
        let hinted = match kv.filter(|kv| kv.iter().any(|e| e.key == "ARROW:schema")) {
            Some(kv) => parquet_to_arrow_schema(descr, Some(kv)).map_err(|e| {
                warnings.push(format!("the file's ARROW:schema entry could not be read ({e}); it is ignored"));
            }),
            None => Err(()),
        };
        let base = meta.schema();
        let mut columns = Vec::new();
        let mut leaf = 0;
        for (k, t) in descr.root_schema().get_fields().iter().enumerate() {
            let info = t.get_basic_info();
            let nested = t.is_group() || (info.has_repetition() && info.repetition() == Repetition::REPEATED);
            let field = hinted.as_ref().ok().and_then(|s| s.fields().get(k)).unwrap_or(&base.fields()[k]);
            let kind = if nested {
                ColumnType::Unsupported("a nested column (list, map or group), which is not read".into())
            } else {
                column_type(t)
            };
            columns.push(Column {
                name: t.name().to_string(),
                nested,
                physical: (!nested).then(|| t.get_physical_type()),
                logical: logical_name(t),
                dictionary: kind == ColumnType::Text
                    && matches!(field.data_type(), DataType::Dictionary(_, v) if matches!(**v, DataType::Utf8 | DataType::LargeUtf8 | DataType::Utf8View)),
                zone: match field.data_type() {
                    DataType::Timestamp(_, Some(z)) if !z.is_empty() => Some(z.to_string()),
                    _ => None,
                },
                kind,
                leaf,
                storage: None,
                profile_logical: None,
            });
            leaf += leaves(t);
        }
        let mut file = File { source, meta, columns, profile, warnings };
        if let Some(mut p) = file.profile.take() {
            let first: HashMap<String, usize> =
                file.first_data_columns().into_iter().map(|(n, k)| (n.to_string(), k)).collect();
            let mut warnings = std::mem::take(&mut file.warnings);
            let columns = &file.columns;
            p.check_columns(
                |name| {
                    first.get(name).map(|&k| match columns[k].kind {
                        ColumnType::Double => Physical::Double,
                        ColumnType::Text => Physical::Text,
                        _ => Physical::Other,
                    })
                },
                &mut warnings,
            );
            file.warnings = warnings;
            for (name, k) in first {
                if let Some(e) = p.columns.get(&name) {
                    file.columns[k].storage = e.storage;
                    file.columns[k].profile_logical = e.logical;
                }
            }
            file.profile = Some(p);
        }
        Ok(file)
    }

    /// Each name's first data column.
    fn first_data_columns(&self) -> HashMap<&str, usize> {
        let mut at = HashMap::with_capacity(self.columns.len());
        for (k, c) in self.columns.iter().enumerate().rev().filter(|(_, c)| !c.nested) {
            at.insert(c.name.as_str(), k);
        }
        at
    }

    pub fn rows(&self) -> u64 {
        self.meta.metadata().row_groups().iter().map(|g| g.num_rows().max(0) as u64).sum()
    }

    pub fn window(&self, skip: u64, n: u64) -> Range<u64> {
        let rows = self.rows();
        let start = skip.min(rows);
        start..start + n.min(rows - start)
    }

    /// The columns a read gives by default: every one, unless some are nested.
    pub fn data_columns(&self) -> Result<Vec<usize>, String> {
        let nested: Vec<String> = self.columns.iter().filter(|c| c.nested).map(|c| format!("\"{}\"", c.name)).collect();
        if !nested.is_empty() {
            return Err(format!(
                "the file has nested columns, which are not read: {}; select the columns wanted with col_select",
                nested.join(", ")
            ));
        }
        Ok((0..self.columns.len()).collect())
    }

    /// The columns named, by index; with `prefer`, the column of that
    /// name alone if there is one.
    pub fn select(&self, wanted: &[String], prefer: Option<&str>) -> Result<Vec<usize>, String> {
        let mut by_name = HashMap::with_capacity(self.columns.len());
        for (k, c) in self.columns.iter().enumerate().rev() {
            by_name.insert(c.name.as_str(), k);
        }
        if let Some(&k) = prefer.and_then(|p| by_name.get(p)) {
            return Ok(vec![k]);
        }
        wanted
            .iter()
            .map(|name| {
                by_name.get(name.as_str()).copied().ok_or_else(|| {
                    let shown: Vec<String> = self.columns.iter().take(20).map(|c| format!("\"{}\"", c.name)).collect();
                    let more = match self.columns.len() {
                        n if n > 20 => format!(" and {} more", n - 20),
                        _ => String::new(),
                    };
                    format!("column \"{name}\" is not in the file; its columns are {}{more}", shown.join(", "))
                })
            })
            .collect()
    }

    /// Every column name, for making a categorical's set name.
    pub fn names(&self) -> HashSet<&str> {
        self.columns.iter().map(|c| c.name.as_str()).collect()
    }

    /// Decode `columns` (top-level, none nested) over the rows of `window`,
    /// as `types` say, on `threads` threads. `each` gets every batch on the
    /// thread that decoded it: the row its first row is at in the window,
    /// its first row in the file, and each column's position in `columns`
    /// with its array. What it returns goes to `main` on this thread, which
    /// runs while the others decode; `main` returns false to stop.
    pub fn decode<L, F, M>(
        &self,
        columns: &[usize],
        types: &[DataType],
        window: &Range<u64>,
        threads: usize,
        each: F,
        mut main: M,
    ) -> Result<(), String>
    where
        L: Send,
        F: Fn(usize, u64, &[usize], &[ArrayRef]) -> Result<Vec<L>, (usize, String)> + Sync,
        M: FnMut(L) -> bool,
    {
        let md = self.meta.metadata();
        // The schema arrow-rs reads into: the file's, with the types asked
        // for the selected columns.
        let mut fields: Vec<Field> = self.meta.schema().fields().iter().map(|f| f.as_ref().clone()).collect();
        for (&c, t) in columns.iter().zip(types) {
            fields[c] = fields[c].clone().with_data_type(t.clone());
        }
        let schema = Arc::new(Schema::new_with_metadata(fields, self.meta.schema().metadata().clone()));
        let options = ArrowReaderOptions::new().with_schema(schema);
        let meta = ArrowReaderMetadata::try_new(md.clone(), options).map_err(err)?;
        // Selected columns in file order, with their place in `columns`.
        let mut order: Vec<(usize, usize)> = columns.iter().enumerate().map(|(k, &c)| (c, k)).collect();
        order.sort();
        let mut tasks = Vec::new();
        let mut first = 0u64;
        for (g, rg) in md.row_groups().iter().enumerate() {
            let rows = rg.num_rows().max(0) as u64;
            let (lo, hi) = (window.start.max(first), window.end.min(first + rows));
            if lo < hi && !order.is_empty() {
                // Groups of columns of about TASK_BYTES decoded, so that
                // what arrow-rs decodes is converted while in cache and
                // its buffers are reused, and threads share the work.
                let (mut start, mut acc) = (0, 0u64);
                for (i, &(c, _)) in order.iter().enumerate() {
                    acc += rg.column(self.columns[c].leaf).uncompressed_size().max(0) as u64;
                    if acc >= TASK_BYTES {
                        tasks.push((g, first, lo - first..hi - first, start..i + 1));
                        start = i + 1;
                        acc = 0;
                    }
                }
                if start < order.len() {
                    tasks.push((g, first, lo - first..hi - first, start..order.len()));
                }
            }
            first += rows;
        }
        let next = AtomicUsize::new(0);
        let stop = AtomicBool::new(false);
        let failed: Mutex<Option<(usize, usize, String)>> = Mutex::new(None);
        let (tx, rx) = std::sync::mpsc::channel::<L>();
        let work = |tx: std::sync::mpsc::Sender<L>| loop {
            let i = next.fetch_add(1, Ordering::Relaxed);
            if stop.load(Ordering::Relaxed) {
                break;
            }
            let Some((g, first, local, part)) = tasks.get(i).cloned() else { break };
            let cols = &order[part];
            let result = self.task(&meta, g, &local, cols).map_err(|e| (cols[0].1, e)).and_then(|batches| {
                let at = (first + local.start - window.start) as usize;
                let places: Vec<usize> = cols.iter().map(|&(_, k)| k).collect();
                let mut row = at;
                for b in batches {
                    for item in each(row, window.start + row as u64, &places, b.columns())? {
                        let _ = tx.send(item);
                    }
                    row += b.num_rows();
                }
                Ok(())
            });
            if let Err((col, message)) = result {
                let mut f = failed.lock().unwrap_or_else(|e| e.into_inner());
                if f.as_ref().is_none_or(|(c, gg, _)| (col, g) < (*c, *gg)) {
                    *f = Some((col, g, message));
                }
            }
        };
        if tasks.len() <= 1 {
            work(tx);
            for item in rx.try_iter() {
                if !main(item) {
                    break;
                }
            }
        } else {
            std::thread::scope(|s| {
                for _ in 0..threads.clamp(1, tasks.len()) {
                    let tx = tx.clone();
                    s.spawn(|| work(tx));
                }
                drop(tx);
                for item in rx {
                    if !stop.load(Ordering::Relaxed) && !main(item) {
                        stop.store(true, Ordering::Relaxed);
                    }
                }
            });
        }
        match failed.into_inner().unwrap_or_else(|e| e.into_inner()) {
            Some((_, _, message)) => Err(message),
            None => Ok(()),
        }
    }

    /// Decode rows `local` of row group `g` for `cols` (file index, place).
    fn task(
        &self,
        meta: &ArrowReaderMetadata,
        g: usize,
        local: &Range<u64>,
        cols: &[(usize, usize)],
    ) -> Result<Vec<RecordBatch>, String> {
        let md = meta.metadata();
        let rg = md.row_group(g);
        let whole = local.start == 0 && local.end == rg.num_rows() as u64;
        let index = md.page_index_for_row_group(g);
        let mut want = Vec::new();
        for &(c, _) in cols {
            let leaf = self.columns[c].leaf;
            let (start, len) = rg.column(leaf).byte_range();
            match index.page_locations(leaf).filter(|_| !whole) {
                Some(pages) if !pages.is_empty() => {
                    let first = pages[0].offset as u64;
                    if first > start {
                        want.push(start..first);
                    }
                    for (i, p) in pages.iter().enumerate() {
                        let end = pages.get(i + 1).map_or(rg.num_rows(), |q| q.first_row_index);
                        if end as u64 > local.start && (p.first_row_index as u64) < local.end {
                            want.push(p.offset as u64..p.offset as u64 + p.compressed_page_size as u64);
                        }
                    }
                }
                _ => want.push(start..start + len),
            }
        }
        let input = Fetched::new(&self.source, want).map_err(err)?;
        let mask = ProjectionMask::roots(md.file_metadata().schema_descr(), cols.iter().map(|&(c, _)| c));
        let n = (local.end - local.start) as usize;
        let mut builder = ParquetRecordBatchReaderBuilder::new_with_metadata(input, meta.clone())
            .with_projection(mask)
            .with_row_groups(vec![g])
            .with_batch_size(n.max(1));
        if !whole {
            let mut s = Vec::new();
            if local.start > 0 {
                s.push(RowSelector::skip(local.start as usize));
            }
            s.push(RowSelector::select(n));
            builder = builder.with_row_selection(RowSelection::from(s));
        }
        builder.build().map_err(err)?.map(|b| b.map_err(err)).collect()
    }
}

fn leaves(t: &Type) -> usize {
    if t.is_group() {
        t.get_fields().iter().map(|f| leaves(f)).sum()
    } else {
        1
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use arrow_array::{Float64Array, Int64Array, StringArray};
    use parquet::arrow::ArrowWriter;
    use parquet::file::properties::WriterProperties;

    /// 2,000 rows in two row groups of ten pages of 100 rows each, with
    /// an offset index; numbers PLAIN, text in a dictionary. `DK_PAGES_FIXTURE=path cargo test` also writes it
    /// to `path`, as tests/testthat/fixtures/parquet/pages.parquet was.
    fn pages_file() -> Vec<u8> {
        let n = 2000;
        let batch = RecordBatch::try_from_iter([
            ("i", Arc::new(Int64Array::from_iter_values(0..n)) as ArrayRef),
            ("x", Arc::new(Float64Array::from_iter_values((0..n).map(|i| i as f64 / 4.0))) as ArrayRef),
            ("s", Arc::new(StringArray::from_iter_values((0..n).map(|i| format!("row {}", i % 300)))) as ArrayRef),
        ])
        .unwrap();
        let props = WriterProperties::builder()
            .set_compression(parquet::basic::Compression::SNAPPY)
            .set_data_page_row_count_limit(100)
            .set_write_batch_size(100)
            .set_max_row_group_row_count(Some(1000))
            .set_column_dictionary_enabled("i".into(), false)
            .set_column_dictionary_enabled("x".into(), false)
            .build();
        let mut out = Vec::new();
        let mut w = ArrowWriter::try_new(&mut out, batch.schema(), Some(props)).unwrap();
        w.write(&batch).unwrap();
        w.close().unwrap();
        if let Ok(path) = std::env::var("DK_PAGES_FIXTURE") {
            std::fs::write(path, &out).unwrap();
        }
        out
    }

    /// Read `cols` over `window`; the bytes fetched for it and the
    /// first value of column 0.
    fn read(bytes: &[u8], cols: &[usize], window: Range<u64>) -> (u64, Option<String>) {
        let file = File::open(Source::bytes(bytes), true).unwrap();
        let before = file.source.fetched.load(Ordering::Relaxed);
        let types: Vec<DataType> = cols.iter().map(|&c| file.meta.schema().field(c).data_type().clone()).collect();
        let first = Mutex::new(None);
        file.decode(
            cols,
            &types,
            &window,
            2,
            |at, _, places, arrays| {
                if at == 0 && cols[0] == 0 && places[0] == 0 {
                    let a = &arrays[0];
                    let v = arrow_array::cast::AsArray::as_primitive::<arrow_array::types::Int64Type>(a.as_ref());
                    *first.lock().unwrap() = Some(v.value(0).to_string());
                }
                Ok(Vec::<()>::new())
            },
            |_| true,
        )
        .unwrap();
        (file.source.fetched.load(Ordering::Relaxed) - before, first.into_inner().unwrap())
    }

    /// The bytes of the dictionary pages and the pages holding `window`,
    /// from the offset index.
    fn pages_of(bytes: &[u8], cols: &[usize], window: Range<u64>) -> u64 {
        let file = File::open(Source::bytes(bytes), true).unwrap();
        let md = file.meta.metadata();
        let mut total = 0;
        let mut first = 0;
        for (g, rg) in md.row_groups().iter().enumerate() {
            let rows = rg.num_rows() as u64;
            for &c in cols {
                let leaf = file.columns[c].leaf;
                let pages = md.page_index_for_row_group(g).page_locations(leaf).unwrap().clone();
                let mut wanted = 0;
                for (k, p) in pages.iter().enumerate() {
                    let end = first + pages.get(k + 1).map_or(rows, |q| q.first_row_index as u64);
                    if end > window.start && first + (p.first_row_index as u64) < window.end {
                        wanted += p.compressed_page_size as u64;
                    }
                }
                if wanted > 0 {
                    total += wanted + (pages[0].offset as u64 - rg.column(leaf).byte_range().0);
                }
            }
            first += rows;
        }
        total
    }

    #[test]
    fn a_window_fetches_only_its_pages() {
        let bytes = pages_file();
        let file = File::open(Source::bytes(&bytes), true).unwrap();
        assert_eq!(file.meta.metadata().num_row_groups(), 2);
        for cols in [&[0][..], &[1], &[2], &[0, 1, 2]] {
            for window in [5..6, 150..160, 199..201, 990..1010, 1500..1700] {
                let (fetched, first) = read(&bytes, cols, window.clone());
                assert_eq!(fetched, pages_of(&bytes, cols, window.clone()), "{cols:?} {window:?}");
                if cols[0] == 0 {
                    assert_eq!(first, Some(window.start.to_string()));
                }
            }
            // A whole row group: its column chunks.
            let (fetched, _) = read(&bytes, cols, 0..1000);
            let rg = file.meta.metadata().row_group(0);
            assert_eq!(fetched, cols.iter().map(|&c| rg.column(file.columns[c].leaf).byte_range().1).sum::<u64>());
        }
    }

    #[test]
    fn damaged_files_are_errors() {
        let bytes = pages_file();
        assert!(File::open(Source::bytes(&bytes[..bytes.len() / 2]), false).is_err());
        assert!(File::open(Source::bytes(&bytes[..11]), false).err().unwrap().contains("shorter than 12 bytes"));
        let mut cut = bytes[..bytes.len() - 60].to_vec();
        cut.extend_from_slice(&bytes[bytes.len() - 8..]);
        assert!(File::open(Source::bytes(&cut), false).is_err());
    }
}
