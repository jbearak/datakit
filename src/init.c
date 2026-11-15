// Registration, and the C side of the Parquet reader in rust/.
//
// R reports errors by jumping (longjmp) up the stack, which must never
// pass through Rust frames. So Rust calls R only through the shims here:
// each runs its R calls under R_UnwindProtect, catches a jump and returns
// 1, leaving the error in `token`. Rust then returns normally, dropping
// what it holds, and the entry points below resume the error with
// R_ContinueUnwind. Errors of Rust's own come back as a message, raised
// with Rf_error after Rust has returned.

#include <setjmp.h>
#include <stdint.h>
#include <string.h>
#include <R.h>
#include <Rinternals.h>
#include <R_ext/Rdynload.h>

SEXP dta_na_tag(SEXP x);
SEXP dta_missing_rank(SEXP x);
SEXP dta_na_groups_tagged(SEXP x, SEXP key, SEXP loc);

static SEXP token;

// A jump that does not save or restore the signal mask, which setjmp
// does on macOS with a system call: a wide file makes thousands of
// these calls.
#ifdef _WIN32
typedef jmp_buf shim_jmp_buf;
#define SHIM_SETJMP(jb) setjmp(jb)
#define SHIM_LONGJMP(jb) longjmp(jb, 1)
#else
typedef sigjmp_buf shim_jmp_buf;
#define SHIM_SETJMP(jb) sigsetjmp(jb, 0)
#define SHIM_LONGJMP(jb) siglongjmp(jb, 1)
#endif

static void on_jump(void *jb, Rboolean jump) {
  if (jump) SHIM_LONGJMP(*(shim_jmp_buf *) jb);
}

// Run fn(data); 0 if it returned, 1 if it raised an R error.
static int try_r(SEXP (*fn)(void *), void *data, SEXP *out) {
  shim_jmp_buf jb;
  if (SHIM_SETJMP(jb)) return 1;
  SEXP result = R_UnwindProtect(fn, data, on_jump, &jb, token);
  if (out) *out = result;
  return 0;
}

struct alloc { SEXP x; R_xlen_t i; const char *name; SEXPTYPE type; R_xlen_t n; SEXP value; };

static SEXP do_alloc_elt(void *p) {
  struct alloc *a = p;
  return SET_VECTOR_ELT(a->x, a->i, Rf_allocVector(a->type, a->n));
}

// A new vector as element i of the list parent.
int dk_alloc_elt(SEXP parent, R_xlen_t i, int type, R_xlen_t n, SEXP *out) {
  struct alloc a = {parent, i, NULL, (SEXPTYPE) type, n, NULL};
  return try_r(do_alloc_elt, &a, out);
}

static SEXP do_alloc_attr(void *p) {
  struct alloc *a = p;
  SEXP value = PROTECT(Rf_allocVector(a->type, a->n));
  Rf_setAttrib(a->x, Rf_install(a->name), value);
  UNPROTECT(1);
  return value;
}

// A new vector as attribute `name` of x.
int dk_alloc_attr(SEXP x, const char *name, int type, R_xlen_t n, SEXP *out) {
  struct alloc a = {x, 0, name, (SEXPTYPE) type, n, NULL};
  return try_r(do_alloc_attr, &a, out);
}

static SEXP do_set_attr(void *p) {
  struct alloc *a = p;
  Rf_setAttrib(a->x, Rf_install(a->name), a->value);
  return R_NilValue;
}

// Attribute `name` of x set to value, already reachable (another
// column's), so that columns share it.
int dk_set_attr(SEXP x, const char *name, SEXP value) {
  struct alloc a = {x, 0, name, NILSXP, 0, value};
  return try_r(do_set_attr, &a, NULL);
}

// Room in R's heap for about `bytes` of vectors about to be made: R
// grows its heap a step at a time, with a collection at each step, which
// took a quarter of a large first read. One vector of that size, never
// written and dropped at once, grows it in one step.
static SEXP do_reserve(void *p) {
  return Rf_allocVector(RAWSXP, (R_xlen_t) *(double *) p);
}

int dk_reserve(double bytes) {
  return try_r(do_reserve, &bytes, NULL);
}

// Strings or raw vectors x[first + i], i < n: the bytes from offsets[i]
// to offsets[i + 1], NA (or NULL) where valid is not NULL and valid[i]
// is 0. With keys, row i is dictionary entry keys[i] instead, each
// entry made once.
struct texts { SEXP x; R_xlen_t first, n, ndict; const char *bytes; const int32_t *offsets, *keys; const unsigned char *valid; };

static SEXP mk(const struct texts *t, R_xlen_t i) {
  return Rf_mkCharLenCE(t->bytes + t->offsets[i], t->offsets[i + 1] - t->offsets[i], CE_UTF8);
}

static SEXP do_strings(void *p) {
  struct texts *t = p;
  for (R_xlen_t i = 0; i < t->n; i++)
    SET_STRING_ELT(t->x, t->first + i, t->valid && !t->valid[i] ? NA_STRING : mk(t, i));
  return R_NilValue;
}

static SEXP do_dict_strings(void *p) {
  struct texts *t = p;
  SEXP dict = PROTECT(Rf_allocVector(STRSXP, t->ndict));
  for (R_xlen_t i = 0; i < t->ndict; i++) SET_STRING_ELT(dict, i, mk(t, i));
  for (R_xlen_t i = 0; i < t->n; i++) {
    int32_t k = t->keys[i];
    int na = (t->valid && !t->valid[i]) || k < 0 || k >= t->ndict;
    SET_STRING_ELT(t->x, t->first + i, na ? NA_STRING : STRING_ELT(dict, k));
  }
  UNPROTECT(1);
  return R_NilValue;
}

static SEXP do_raws(void *p) {
  struct texts *t = p;
  for (R_xlen_t i = 0; i < t->n; i++) {
    if (t->valid && !t->valid[i]) continue;
    R_xlen_t len = t->offsets[i + 1] - t->offsets[i];
    SEXP r = Rf_allocVector(RAWSXP, len);
    if (len) memcpy(RAW(r), t->bytes + t->offsets[i], len);
    SET_VECTOR_ELT(t->x, t->first + i, r);
  }
  return R_NilValue;
}

int dk_set_strings(SEXP x, R_xlen_t first, const char *bytes, const int32_t *offsets, const unsigned char *valid,
                   R_xlen_t n) {
  struct texts t = {x, first, n, 0, bytes, offsets, NULL, valid};
  return try_r(do_strings, &t, NULL);
}

int dk_set_dict_strings(SEXP x, R_xlen_t first, const int32_t *keys, const unsigned char *valid, R_xlen_t n,
                        const char *bytes, const int32_t *offsets, R_xlen_t ndict) {
  struct texts t = {x, first, n, ndict, bytes, offsets, keys, valid};
  return try_r(do_dict_strings, &t, NULL);
}

int dk_set_raws(SEXP x, R_xlen_t first, const char *bytes, const int32_t *offsets, const unsigned char *valid,
                R_xlen_t n) {
  struct texts t = {x, first, n, 0, bytes, offsets, NULL, valid};
  return try_r(do_raws, &t, NULL);
}

// In Rust (rust/lib.rs): each fills element 0 of holder and returns 0,
// 1 with a message in err, or 2 when an R error waits in `token`.
int dk_parquet_info_rs(const char *path, const unsigned char *raw, size_t raw_len, SEXP holder, char *err,
                       size_t err_len);
int dk_parquet_read_rs(const char *path, const unsigned char *raw, size_t raw_len, const char **names,
                       R_xlen_t n_names, const char *prefer, double skip, double n_max, int int64, int truncate,
                       int threads, int max_threads, SEXP holder, char *err, size_t err_len);

static SEXP finish(int status, SEXP holder, const char *err) {
  if (status == 2) R_ContinueUnwind(token);
  if (status == 1) Rf_error("%s", err);
  UNPROTECT(1);
  return VECTOR_ELT(holder, 0);
}

// `file`: a path, or a raw vector holding a whole file.
static void file_arg(SEXP file, const char **path, const unsigned char **raw, size_t *raw_len) {
  static const unsigned char empty[1] = {0};
  *path = NULL;
  *raw = NULL;
  *raw_len = 0;
  if (TYPEOF(file) == RAWSXP) {
    *raw = XLENGTH(file) ? RAW(file) : empty;
    *raw_len = (size_t) XLENGTH(file);
  } else if (Rf_isString(file) && XLENGTH(file) == 1 && STRING_ELT(file, 0) != NA_STRING) {
    *path = R_ExpandFileName(Rf_translateChar(STRING_ELT(file, 0)));
  } else {
    Rf_error("file must be a path or a raw vector");
  }
}

static SEXP parquet_info(SEXP file) {
  const char *path;
  const unsigned char *raw;
  size_t raw_len;
  file_arg(file, &path, &raw, &raw_len);
  SEXP holder = PROTECT(Rf_allocVector(VECSXP, 1));
  char err[8192] = "";
  return finish(dk_parquet_info_rs(path, raw, raw_len, holder, err, sizeof err), holder, err);
}

// cols: NULL for every column, or names; a "prefer" attribute names a
// column read alone if the file has it (see parquet.R). options: integer
// c(int64, truncate, threads, max_threads).
static SEXP parquet_read(SEXP file, SEXP cols, SEXP skip, SEXP n_max, SEXP options) {
  const char *path;
  const unsigned char *raw;
  size_t raw_len;
  file_arg(file, &path, &raw, &raw_len);
  if (!Rf_isNull(cols) && TYPEOF(cols) != STRSXP) Rf_error("columns must be names");
  if (TYPEOF(options) != INTSXP || XLENGTH(options) != 4) Rf_error("internal: read options must be 4 integers");
  double s = Rf_asReal(skip), n = Rf_asReal(n_max);
  if (ISNAN(s) || s < 0 || ISNAN(n) || n < 0) Rf_error("skip and n_max must be numbers >= 0");
  R_xlen_t n_names = Rf_isNull(cols) ? -1 : XLENGTH(cols);
  const char **names = (const char **) R_alloc(n_names > 0 ? n_names : 1, sizeof(char *));
  for (R_xlen_t i = 0; i < n_names; i++) {
    if (STRING_ELT(cols, i) == NA_STRING) Rf_error("column names must not be NA");
    names[i] = Rf_translateCharUTF8(STRING_ELT(cols, i));
  }
  const char *prefer = NULL;
  if (n_names >= 0) {
    SEXP p = Rf_getAttrib(cols, Rf_install("prefer"));
    if (Rf_isString(p) && XLENGTH(p) == 1 && STRING_ELT(p, 0) != NA_STRING) prefer = Rf_translateCharUTF8(STRING_ELT(p, 0));
  }
  const int *o = INTEGER(options);
  SEXP holder = PROTECT(Rf_allocVector(VECSXP, 1));
  char err[8192] = "";
  return finish(dk_parquet_read_rs(path, raw, raw_len, names, n_names, prefer, s, n, o[0], o[1], o[2], o[3], holder,
                                   err, sizeof err),
                holder, err);
}

static const R_CallMethodDef routines[] = {
  {"dta_na_tag", (DL_FUNC) &dta_na_tag, 1},
  {"dta_missing_rank", (DL_FUNC) &dta_missing_rank, 1},
  {"dta_na_groups_tagged", (DL_FUNC) &dta_na_groups_tagged, 3},
  {"dk_parquet_info", (DL_FUNC) &parquet_info, 1},
  {"dk_parquet_read", (DL_FUNC) &parquet_read, 5},
  {NULL, NULL, 0}
};

void R_init_datakit(DllInfo *dll) {
  token = R_MakeUnwindCont();
  R_PreserveObject(token);
  R_registerRoutines(dll, NULL, routines, NULL, NULL);
  R_useDynamicSymbols(dll, FALSE);
  R_forceSymbols(dll, TRUE);
}
