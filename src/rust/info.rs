//! `read_parquet_info()`: what the footer and the profile say, without
//! reading the data.

use parquet::basic::{Compression, Type as P};

use crate::read::{ColumnType, File};
use crate::to_r::{
    doubles_elt, entry, kind_of, labels_apply, named_list, r_type, strings_elt, texts_elt, Int64, Kind, Sexp,
};
use crate::Res;

fn codec(c: Compression) -> &'static str {
    match c {
        Compression::UNCOMPRESSED => "none",
        Compression::SNAPPY => "snappy",
        Compression::GZIP(_) => "gzip",
        Compression::LZO => "lzo",
        Compression::BROTLI(_) => "brotli",
        Compression::LZ4 => "lz4",
        Compression::ZSTD(_) => "zstd",
        Compression::LZ4_RAW => "lz4_raw",
    }
}

fn physical(p: P) -> &'static str {
    match p {
        P::BOOLEAN => "BOOLEAN",
        P::INT32 => "INT32",
        P::INT64 => "INT64",
        P::INT96 => "INT96",
        P::FLOAT => "FLOAT",
        P::DOUBLE => "DOUBLE",
        P::BYTE_ARRAY => "BYTE_ARRAY",
        P::FIXED_LEN_BYTE_ARRAY => "FIXED_LEN_BYTE_ARRAY",
    }
}

/// The file's description as element 0 of `holder`: list(rows,
/// row_groups, created_by, compression, label, notes, columns, warnings,
/// key_value).
pub fn info(file: &File, holder: Sexp) -> Res<()> {
    let names =
        ["rows", "row_groups", "created_by", "compression", "label", "notes", "columns", "warnings", "key_value"];
    let out = named_list(holder, 0, &names)?;
    let md = file.meta.metadata();
    doubles_elt(out, 0, &[file.rows() as f64])?;
    let g = named_list(out, 1, &["rows", "compressed_bytes", "uncompressed_bytes"])?;
    let groups = md.row_groups();
    doubles_elt(g, 0, &groups.iter().map(|r| r.num_rows() as f64).collect::<Vec<_>>())?;
    doubles_elt(
        g,
        1,
        &groups.iter().map(|r| r.columns().iter().map(|c| c.compressed_size() as f64).sum()).collect::<Vec<_>>(),
    )?;
    doubles_elt(
        g,
        2,
        &groups.iter().map(|r| r.columns().iter().map(|c| c.uncompressed_size() as f64).sum()).collect::<Vec<_>>(),
    )?;
    if let Some(by) = md.file_metadata().created_by() {
        strings_elt(out, 2, &[by])?;
    }
    let mut codecs: Vec<&str> = Vec::new();
    for c in groups.iter().flat_map(|r| r.columns()) {
        if !codecs.contains(&codec(c.compression())) {
            codecs.push(codec(c.compression()));
        }
    }
    strings_elt(out, 3, &codecs)?;
    let profile = file.profile.as_ref();
    if let Some(l) = profile.and_then(|p| p.label.as_deref()).filter(|l| !l.is_empty()) {
        strings_elt(out, 4, &[l])?;
    }
    strings_elt(out, 5, profile.map_or(&[][..], |p| &p.notes))?;
    let fields =
        ["name", "role", "r_type", "physical_type", "logical_type", "label", "value_labels", "storage", "logical"];
    let list = named_list(out, 6, &fields)?;
    let mut text: Vec<Vec<Option<String>>> = vec![Vec::with_capacity(file.columns.len()); fields.len()];
    let mut warnings = file.warnings.clone();
    let all = file.names();
    for c in &file.columns {
        let e = entry(profile, &c.name);
        let kind = (!c.nested).then(|| kind_of(c, e, Int64::Double).ok()).flatten();
        let mut set = e.and_then(|e| e.value_labels.clone()).filter(|_| kind.as_ref().is_some_and(labels_apply));
        if let Some(Kind::LetterLevels { .. }) = kind {
            if let Some((_, name, w)) = profile.and_then(|p| p.categorical_labels(&c.name, &all)) {
                warnings.extend(w);
                set = Some(name);
            }
        }
        let categorical = c.kind == ColumnType::Text && e.is_some_and(|e| e.categorical.is_some());
        text[0].push(Some(c.name.clone()));
        text[1].push(Some(if c.nested { "nested" } else { "data" }.into()));
        text[2].push(kind.as_ref().map(|k| r_type(k, set.is_some()).into()));
        text[3].push(c.physical.map(|p| physical(p).into()));
        text[4].push(c.logical.clone());
        text[5].push(e.and_then(|e| e.label.clone()).filter(|l| !l.is_empty()));
        text[6].push(set);
        text[7].push(c.storage.map(|s| s.name().into()));
        text[8].push(c.profile_logical.map(|l| l.name().into()).or_else(|| categorical.then(|| "categorical".into())));
    }
    for (k, v) in text.iter().enumerate() {
        texts_elt(list, k, v)?;
    }
    strings_elt(out, 7, &warnings)?;
    let kv = md.file_metadata().key_value_metadata().map_or(&[][..], |v| &v[..]);
    let pairs = named_list(out, 8, &["key", "value"])?;
    texts_elt(pairs, 0, &kv.iter().map(|e| Some(e.key.as_str())).collect::<Vec<_>>())?;
    texts_elt(pairs, 1, &kv.iter().map(|e| e.value.as_deref()).collect::<Vec<_>>())?;
    Ok(())
}
