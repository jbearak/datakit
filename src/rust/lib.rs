//! datakit's Parquet reader on arrow-rs: the `.Call` entries init.c
//! calls.
//!
//! R reports errors by jumping up the stack (longjmp), which must never
//! pass through Rust frames. So Rust calls R only through the shims in
//! init.c, each of which catches a jump and returns 1; Rust then returns
//! normally, and init.c raises the error. A panic is caught here and
//! becomes an R error too.

mod info;
mod profile;
mod read;
mod tagged;
mod to_r;

use std::ffi::{c_char, c_int, CStr};
use std::panic::{catch_unwind, AssertUnwindSafe};

use read::{File, Source};
use to_r::{Int64, Sexp};

/// Why a call failed: a message of our own, or an R error waiting in init.c.
pub(crate) enum Fail {
    Message(String),
    R,
}

pub(crate) type Res<T> = Result<T, Fail>;

/// The message of the last panic, on any thread: the hook keeps it
/// rather than printing it, and the error says it.
static PANIC: std::sync::Mutex<String> = std::sync::Mutex::new(String::new());

/// Run `f`: 0 if it succeeded, 1 with a message in `err`, 2 if an R
/// error waits in init.c.
fn guard(err: *mut c_char, err_len: usize, f: impl FnOnce() -> Res<()>) -> c_int {
    static HOOK: std::sync::Once = std::sync::Once::new();
    HOOK.call_once(|| {
        std::panic::set_hook(Box::new(|info| {
            let what = info.payload().downcast_ref::<String>().cloned();
            let what = what.or_else(|| info.payload().downcast_ref::<&str>().map(|s| s.to_string()));
            *PANIC.lock().unwrap_or_else(|e| e.into_inner()) = what.unwrap_or_default();
        }))
    });
    let message = match catch_unwind(AssertUnwindSafe(f)) {
        Ok(Ok(())) => return 0,
        Ok(Err(Fail::R)) => return 2,
        Ok(Err(Fail::Message(m))) => m,
        Err(_) => {
            let what = std::mem::take(&mut *PANIC.lock().unwrap_or_else(|e| e.into_inner()));
            format!("datakit's Parquet reader failed: {what}; the file may be damaged")
        }
    };
    let bytes = message.as_bytes();
    let n = bytes.len().min(err_len.saturating_sub(1));
    unsafe {
        std::ptr::copy_nonoverlapping(bytes.as_ptr(), err as *mut u8, n);
        *err.add(n) = 0;
    }
    1
}

unsafe fn text(s: *const c_char) -> Option<String> {
    (!s.is_null()).then(|| CStr::from_ptr(s).to_string_lossy().into_owned())
}

/// Open the file at `path`, or the `raw_len` bytes at `raw` when `path`
/// is NULL; `f` runs on it. A path prefixes the messages.
unsafe fn with_file(
    path: *const c_char,
    raw: *const u8,
    raw_len: usize,
    offset_index: bool,
    f: impl FnOnce(&File) -> Res<()>,
) -> Res<()> {
    let path = text(path);
    let prefix = |m: String| {
        Fail::Message(match &path {
            Some(p) => format!("{p}: {m}"),
            None => m,
        })
    };
    let source = match &path {
        Some(p) => Source::path(p).map_err(prefix)?,
        None if raw_len == 0 => Source::bytes(&[]),
        None => Source::bytes(std::slice::from_raw_parts(raw, raw_len)),
    };
    let file = File::open(source, offset_index).map_err(prefix)?;
    f(&file).map_err(|e| match e {
        Fail::Message(m) => prefix(m),
        r => r,
    })
}

/// # Safety
/// The pointers come from init.c: `path` NULL or a C string, `raw`
/// `raw_len` bytes, `err` `err_len` bytes.
#[no_mangle]
pub unsafe extern "C" fn dk_parquet_info_rs(
    path: *const c_char,
    raw: *const u8,
    raw_len: usize,
    holder: Sexp,
    err: *mut c_char,
    err_len: usize,
) -> c_int {
    guard(err, err_len, || with_file(path, raw, raw_len, false, |file| info::info(file, holder)))
}

/// Read columns `names` (`n_names` C strings; all when `n_names` is
/// negative) over rows `skip` to `skip + n_max`. `prefer` names a column
/// read alone if the file has it. `int64` is 0 for doubles, 1 for
/// integer64, 2 for character; `truncate` drops nanoseconds below a
/// microsecond. `threads` 0 chooses by the size of the read; `max_threads`
/// 0 sets no limit.
///
/// # Safety
/// As for [`dk_parquet_info_rs`]; `names` holds `n_names` C strings.
#[no_mangle]
#[allow(clippy::too_many_arguments)]
pub unsafe extern "C" fn dk_parquet_read_rs(
    path: *const c_char,
    raw: *const u8,
    raw_len: usize,
    names: *const *const c_char,
    n_names: isize,
    prefer: *const c_char,
    skip: f64,
    n_max: f64,
    int64: c_int,
    truncate: c_int,
    threads: c_int,
    max_threads: c_int,
    holder: Sexp,
    err: *mut c_char,
    err_len: usize,
) -> c_int {
    let wanted: Option<Vec<String>> =
        (n_names >= 0).then(|| (0..n_names).map(|i| text(*names.offset(i)).unwrap_or_default()).collect());
    let prefer = text(prefer);
    let int64 = [Int64::Double, Int64::Integer64, Int64::Character][int64.clamp(0, 2) as usize];
    let (skip, n) = (skip as u64, if n_max.is_finite() { n_max as u64 } else { u64::MAX });
    let window = skip > 0 || n_max.is_finite();
    guard(err, err_len, || {
        with_file(path, raw, raw_len, window, |file| {
            let selected = match &wanted {
                Some(w) => file.select(w, prefer.as_deref()),
                None => file.data_columns(),
            }
            .map_err(Fail::Message)?;
            let threads = Threads { asked: threads.max(0) as usize, most: max_threads.max(0) as usize };
            to_r::read(
                file,
                &selected,
                file.window(skip, n),
                to_r::Options { int64, truncate: truncate != 0, threads },
                holder,
            )
        })
    })
}

/// Threads for a read: those asked for (0 for the rule), at most `most`
/// (0 for no limit).
#[derive(Clone, Copy)]
pub(crate) struct Threads {
    asked: usize,
    most: usize,
}

impl Threads {
    /// The rule, from plan 0007's test (dta-parser) on the four files
    /// plan 0001 names: one thread decodes, while R's thread makes the
    /// text. A second decoding thread made no read faster by half a
    /// thread's work (DHS 0.31, NSFG 0.26, groups and long none), since
    /// what R's thread does alone (allocating, text, attributes) is much
    /// of each read.
    pub(crate) fn count(self) -> usize {
        let n = self.asked.max(1);
        if self.most > 0 {
            n.min(self.most)
        } else {
            n
        }
    }
}
