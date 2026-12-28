/*
 * Self-contained ADBC 1.0 / 1.1 dynamic loader and C ABI shim for adbc-hs.
 *
 * Loads any ADBC driver shared library (.so / .dylib / .dll) via dlopen or
 * LoadLibrary, negotiates ADBC_VERSION_1_1_0 / ADBC_VERSION_1_0_0, and
 * exposes flat, NULL-safe C entry points for Haskell FFI.
 */

#ifndef ADBC_EXPORT
#define ADBC_EXPORT
#endif
#include "arrow-adbc/adbc.h"

#include <ctype.h>
#include <inttypes.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#ifdef _WIN32
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
typedef HMODULE dl_handle_t;
static dl_handle_t dl_open_lib(const char* path) {
  if (!path) return NULL;
  int wlen = MultiByteToWideChar(CP_UTF8, 0, path, -1, NULL, 0);
  if (wlen <= 0) return NULL;
  wchar_t* wpath = (wchar_t*)malloc((size_t)wlen * sizeof(wchar_t));
  if (!wpath) return NULL;
  if (MultiByteToWideChar(CP_UTF8, 0, path, -1, wpath, wlen) == 0) {
    free(wpath);
    return NULL;
  }
  HMODULE h = LoadLibraryW(wpath);
  free(wpath);
  return h;
}
static void* dl_sym_lib(dl_handle_t h, const char* sym) {
  return (void*)GetProcAddress(h, sym);
}
static void dl_close_lib(dl_handle_t h) {
  if (h) FreeLibrary(h);
}
static void dl_last_error(char* buf, size_t len) {
  DWORD err = GetLastError();
  snprintf(buf, len, "LoadLibrary/GetProcAddress failed (Windows error %lu)",
           (unsigned long)err);
}
#else
#include <dlfcn.h>
typedef void* dl_handle_t;
static dl_handle_t dl_open_lib(const char* path) {
  return dlopen(path, RTLD_NOW | RTLD_LOCAL);
}
static void* dl_sym_lib(dl_handle_t h, const char* sym) { return dlsym(h, sym); }
static void dl_close_lib(dl_handle_t h) {
  if (h) dlclose(h);
}
static void dl_last_error(char* buf, size_t len) {
  const char* err = dlerror();
  snprintf(buf, len, "%s", err ? err : "unknown dlopen/dlsym error");
}
#endif

typedef struct adbc_hs_driver {
  dl_handle_t dl_handle;
  int version;
  struct AdbcDriver driver;
} adbc_hs_driver_t;

static void release_static_error(struct AdbcError* error) {
  if (error && error->message) {
    free(error->message);
    error->message = NULL;
  }
  if (error) {
    error->release = NULL;
  }
}

static void set_error_msg(struct AdbcError* error, const char* msg) {
  if (!error) return;
  if (error->release) {
    error->release(error);
  }
  memset(error, 0, sizeof(*error));
  if (msg) {
    size_t n = strlen(msg);
    char* copy = (char*)malloc(n + 1);
    if (copy) {
      memcpy(copy, msg, n + 1);
      error->message = copy;
      error->release = release_static_error;
    }
  }
}

static void copy_error_before_dlclose(struct AdbcError* dst, const struct AdbcError* src,
                                      const char* fallback) {
  if (!dst) return;
  const char* msg = (src && src->message) ? src->message : fallback;
  set_error_msg(dst, msg);
  if (src) {
    memcpy(dst->sqlstate, src->sqlstate, 5);
    if (src->vendor_code != ADBC_ERROR_VENDOR_CODE_PRIVATE_DATA) {
      dst->vendor_code = src->vendor_code;
    }
  }
}

static const uint8_t kEmptyBytes[1] = {0};

/*
 * Derive the standard ADBC entrypoint name from a library path per adbc.h:
 *   libadbc_driver_bigquery.so.2.0 -> AdbcDriverBigqueryInit
 *   adbc_driver_sqlite.dll         -> AdbcDriverSqliteInit
 *   proprietary_driver.so          -> AdbcProprietaryDriverInit
 */
void adbc_hs_derive_entrypoint(const char* path, char* out, size_t out_len) {
  if (!out || out_len == 0) return;
  out[0] = '\0';
  if (!path || !path[0]) return;

  const char* base = path;
  for (const char* p = path; *p; ++p) {
    if (*p == '/' || *p == '\\') {
      base = p + 1;
    }
  }
  if (strncmp(base, "lib", 3) == 0) {
    base += 3;
  }

  char stem[256];
  size_t stem_len = 0;
  while (base[stem_len] && base[stem_len] != '.' && stem_len + 1 < sizeof(stem)) {
    stem[stem_len] = base[stem_len];
    stem_len++;
  }
  stem[stem_len] = '\0';

  char pascal_name[256];
  size_t pi = 0;
  int cap_next = 1;
  for (size_t i = 0; i < stem_len && pi + 1 < sizeof(pascal_name); ++i) {
    unsigned char c = (unsigned char)stem[i];
    if (c == '_' || c == '-') {
      cap_next = 1;
    } else {
      pascal_name[pi++] = cap_next ? (char)toupper(c) : (char)tolower(c);
      cap_next = 0;
    }
  }
  pascal_name[pi] = '\0';

  if (strncmp(pascal_name, "Adbc", 4) == 0) {
    snprintf(out, out_len, "%sInit", pascal_name);
  } else {
    snprintf(out, out_len, "Adbc%sInit", pascal_name);
  }
}

/* --- Error helpers (stack-friendly & heap-compatible) --- */

size_t adbc_hs_error_sizeof(void) { return sizeof(struct AdbcError); }

void adbc_hs_error_init(struct AdbcError* err, int is_v11) {
  if (!err) return;
  memset(err, 0, sizeof(*err));
  if (is_v11) {
    err->vendor_code = ADBC_ERROR_VENDOR_CODE_PRIVATE_DATA;
  }
}

void adbc_hs_error_release(struct AdbcError* err) {
  if (!err) return;
  if (err->release) {
    err->release(err);
    err->release = NULL;
  }
}

struct AdbcError* adbc_hs_error_alloc(int is_v11) {
  struct AdbcError* err = (struct AdbcError*)calloc(1, sizeof(struct AdbcError));
  if (err && is_v11) {
    err->vendor_code = ADBC_ERROR_VENDOR_CODE_PRIVATE_DATA;
  }
  return err;
}

const char* adbc_hs_error_message(const struct AdbcError* err) {
  return (err && err->message) ? err->message : NULL;
}

int32_t adbc_hs_error_vendor_code(const struct AdbcError* err) {
  if (!err) return 0;
  if (err->vendor_code == ADBC_ERROR_VENDOR_CODE_PRIVATE_DATA) return 0;
  return err->vendor_code;
}

void adbc_hs_error_sqlstate(const struct AdbcError* err, char out[6]) {
  if (!out) return;
  if (!err) {
    out[0] = '\0';
    return;
  }
  memcpy(out, err->sqlstate, 5);
  out[5] = '\0';
}

int adbc_hs_error_detail_count(adbc_hs_driver_t* drv, const struct AdbcError* err) {
  if (!drv || !err) return 0;
  if (drv->version < ADBC_VERSION_1_1_0) return 0;
  if (!drv->driver.ErrorGetDetailCount || !drv->driver.ErrorGetDetail) return 0;
  if (err->vendor_code != ADBC_ERROR_VENDOR_CODE_PRIVATE_DATA) return 0;
  int n = drv->driver.ErrorGetDetailCount(err);
  return n > 0 ? n : 0;
}

int adbc_hs_error_detail(adbc_hs_driver_t* drv, const struct AdbcError* err, int index,
                         const char** out_key, const uint8_t** out_val, size_t* out_len) {
  if (!drv || !err || !out_key || !out_val || !out_len) return 0;
  if (drv->version < ADBC_VERSION_1_1_0 || !drv->driver.ErrorGetDetail) return 0;
  if (err->vendor_code != ADBC_ERROR_VENDOR_CODE_PRIVATE_DATA) return 0;
  struct AdbcErrorDetail detail = drv->driver.ErrorGetDetail(err, index);
  if (!detail.key) return 0;
  *out_key = detail.key;
  *out_val = detail.value;
  *out_len = detail.value_length;
  return 1;
}

void adbc_hs_error_release_and_free(struct AdbcError* err) {
  if (!err) return;
  adbc_hs_error_release(err);
  free(err);
}

/* --- Arrow C struct helpers --- */

struct ArrowArrayStream* adbc_hs_arrow_stream_alloc(void) {
  return (struct ArrowArrayStream*)calloc(1, sizeof(struct ArrowArrayStream));
}

void adbc_hs_arrow_stream_release_and_free(struct ArrowArrayStream* stream) {
  if (!stream) return;
  if (stream->release) {
    stream->release(stream);
  }
  free(stream);
}

struct ArrowSchema* adbc_hs_arrow_schema_alloc(void) {
  return (struct ArrowSchema*)calloc(1, sizeof(struct ArrowSchema));
}

void adbc_hs_arrow_schema_release_and_free(struct ArrowSchema* schema) {
  if (!schema) return;
  if (schema->release) {
    schema->release(schema);
  }
  free(schema);
}

/* --- Driver lifecycle --- */

AdbcStatusCode adbc_hs_driver_load(const char* library_path, const char* entrypoint,
                                   adbc_hs_driver_t** out_driver,
                                   struct AdbcError* error) {
  if (!library_path || !library_path[0] || !out_driver) {
    set_error_msg(error, "adbc-hs: library_path and out_driver must be non-NULL");
    return ADBC_STATUS_INVALID_ARGUMENT;
  }
  *out_driver = NULL;

  dl_handle_t handle = dl_open_lib(library_path);
  if (!handle) {
    char buf[512];
    char dl_err[384];
    dl_last_error(dl_err, sizeof(dl_err));
    snprintf(buf, sizeof(buf), "adbc-hs: failed to load driver library '%s': %s",
             library_path, dl_err);
    set_error_msg(error, buf);
    return ADBC_STATUS_IO;
  }

  AdbcDriverInitFunc init_fn = NULL;
  char derived[300];
  derived[0] = '\0';

  if (entrypoint && entrypoint[0]) {
    init_fn = (AdbcDriverInitFunc)dl_sym_lib(handle, entrypoint);
  } else {
    adbc_hs_derive_entrypoint(library_path, derived, sizeof(derived));
    if (derived[0]) {
      init_fn = (AdbcDriverInitFunc)dl_sym_lib(handle, derived);
    }
    if (!init_fn) {
      init_fn = (AdbcDriverInitFunc)dl_sym_lib(handle, "AdbcDriverInit");
    }
  }

  if (!init_fn) {
    char buf[512];
    if (entrypoint && entrypoint[0]) {
      snprintf(buf, sizeof(buf), "adbc-hs: entrypoint '%s' not found in '%s'", entrypoint,
               library_path);
    } else {
      snprintf(buf, sizeof(buf), "adbc-hs: neither '%s' nor 'AdbcDriverInit' found in '%s'",
               derived, library_path);
    }
    dl_close_lib(handle);
    set_error_msg(error, buf);
    return ADBC_STATUS_NOT_FOUND;
  }

  adbc_hs_driver_t* drv = (adbc_hs_driver_t*)calloc(1, sizeof(adbc_hs_driver_t));
  if (!drv) {
    dl_close_lib(handle);
    set_error_msg(error, "adbc-hs: out of memory allocating driver");
    return ADBC_STATUS_INTERNAL;
  }
  drv->dl_handle = handle;

  /* Negotiate ADBC 1.1.0 first, falling back to 1.0.0. */
  struct AdbcError init_err = ADBC_ERROR_INIT;
  AdbcStatusCode rc = init_fn(ADBC_VERSION_1_1_0, &drv->driver, &init_err);
  if (rc == ADBC_STATUS_OK) {
    drv->version = ADBC_VERSION_1_1_0;
    if (init_err.release) init_err.release(&init_err);
    *out_driver = drv;
    return ADBC_STATUS_OK;
  }

  if (rc == ADBC_STATUS_NOT_IMPLEMENTED) {
    if (init_err.release) init_err.release(&init_err);
    memset(&drv->driver, 0, sizeof(drv->driver));
    struct AdbcError v10_err;
    memset(&v10_err, 0, sizeof(v10_err));
    rc = init_fn(ADBC_VERSION_1_0_0, &drv->driver, &v10_err);
    if (rc == ADBC_STATUS_OK) {
      drv->version = ADBC_VERSION_1_0_0;
      if (v10_err.release) v10_err.release(&v10_err);
      *out_driver = drv;
      return ADBC_STATUS_OK;
    }
    copy_error_before_dlclose(error, &v10_err, "driver init failed");
    if (v10_err.release) v10_err.release(&v10_err);
  } else {
    copy_error_before_dlclose(error, &init_err,
                              "adbc-hs: driver initialization failed");
    if (init_err.release) init_err.release(&init_err);
  }

  dl_close_lib(handle);
  free(drv);
  return rc;
}

int adbc_hs_driver_version(const adbc_hs_driver_t* drv) {
  return drv ? drv->version : 0;
}

AdbcStatusCode adbc_hs_driver_release(adbc_hs_driver_t* drv, struct AdbcError* error) {
  if (!drv) return ADBC_STATUS_OK;
  AdbcStatusCode rc = ADBC_STATUS_OK;
  if (drv->driver.release) {
    rc = drv->driver.release(&drv->driver, error);
  }
  dl_close_lib(drv->dl_handle);
  free(drv);
  return rc;
}

/* --- Unified Option Dispatch (ADBC 1.0 / 1.1) ---
 * kind: 0 = Database, 1 = Connection, 2 = Statement
 */

static void format_double_c_locale(double val, char* buf, size_t len) {
  snprintf(buf, len, "%.17g", val);
  for (char* p = buf; *p; ++p) {
    if (*p == ',') {
      *p = '.';
    }
  }
}

AdbcStatusCode adbc_hs_option_set_string(adbc_hs_driver_t* drv, int kind, void* handle,
                                         const char* key, const char* value,
                                         struct AdbcError* error) {
  if (!drv || !handle) {
    set_error_msg(error, "adbc-hs: invalid driver or handle");
    return ADBC_STATUS_INVALID_STATE;
  }
  switch (kind) {
    case 0:
      if (!drv->driver.DatabaseSetOption) {
        set_error_msg(error, "adbc-hs: DatabaseSetOption is not implemented");
        return ADBC_STATUS_NOT_IMPLEMENTED;
      }
      return drv->driver.DatabaseSetOption((struct AdbcDatabase*)handle, key, value,
                                           error);
    case 1:
      if (!drv->driver.ConnectionSetOption) {
        set_error_msg(error, "adbc-hs: ConnectionSetOption is not implemented");
        return ADBC_STATUS_NOT_IMPLEMENTED;
      }
      return drv->driver.ConnectionSetOption((struct AdbcConnection*)handle, key, value,
                                             error);
    case 2:
      if (!drv->driver.StatementSetOption) {
        set_error_msg(error, "adbc-hs: StatementSetOption is not implemented");
        return ADBC_STATUS_NOT_IMPLEMENTED;
      }
      return drv->driver.StatementSetOption((struct AdbcStatement*)handle, key, value,
                                            error);
    default:
      set_error_msg(error, "adbc-hs: invalid option target kind");
      return ADBC_STATUS_INVALID_ARGUMENT;
  }
}

AdbcStatusCode adbc_hs_option_set_bytes(adbc_hs_driver_t* drv, int kind, void* handle,
                                        const char* key, const uint8_t* value,
                                        size_t length, struct AdbcError* error) {
  if (!drv || !handle) {
    set_error_msg(error, "adbc-hs: invalid driver or handle");
    return ADBC_STATUS_INVALID_STATE;
  }
  if (drv->version < ADBC_VERSION_1_1_0) {
    set_error_msg(error, "adbc-hs: SetOptionBytes is not implemented in ADBC 1.0.0");
    return ADBC_STATUS_NOT_IMPLEMENTED;
  }
  const uint8_t* safe_val = (length == 0 && !value) ? kEmptyBytes : value;
  switch (kind) {
    case 0:
      if (!drv->driver.DatabaseSetOptionBytes) {
        set_error_msg(error, "adbc-hs: DatabaseSetOptionBytes is not implemented");
        return ADBC_STATUS_NOT_IMPLEMENTED;
      }
      return drv->driver.DatabaseSetOptionBytes((struct AdbcDatabase*)handle, key,
                                                safe_val, length, error);
    case 1:
      if (!drv->driver.ConnectionSetOptionBytes) {
        set_error_msg(error, "adbc-hs: ConnectionSetOptionBytes is not implemented");
        return ADBC_STATUS_NOT_IMPLEMENTED;
      }
      return drv->driver.ConnectionSetOptionBytes((struct AdbcConnection*)handle, key,
                                                  safe_val, length, error);
    case 2:
      if (!drv->driver.StatementSetOptionBytes) {
        set_error_msg(error, "adbc-hs: StatementSetOptionBytes is not implemented");
        return ADBC_STATUS_NOT_IMPLEMENTED;
      }
      return drv->driver.StatementSetOptionBytes((struct AdbcStatement*)handle, key,
                                                 safe_val, length, error);
    default:
      set_error_msg(error, "adbc-hs: invalid option target kind");
      return ADBC_STATUS_INVALID_ARGUMENT;
  }
}

AdbcStatusCode adbc_hs_option_set_int(adbc_hs_driver_t* drv, int kind, void* handle,
                                      const char* key, int64_t value,
                                      struct AdbcError* error) {
  if (!drv || !handle) {
    set_error_msg(error, "adbc-hs: invalid driver or handle");
    return ADBC_STATUS_INVALID_STATE;
  }
  if (drv->version < ADBC_VERSION_1_1_0) {
    /* ADBC 1.0.0 compatibility fallback: format as decimal string. */
    char buf[32];
    snprintf(buf, sizeof(buf), "%" PRId64, value);
    return adbc_hs_option_set_string(drv, kind, handle, key, buf, error);
  }
  switch (kind) {
    case 0:
      if (!drv->driver.DatabaseSetOptionInt) {
        set_error_msg(error, "adbc-hs: DatabaseSetOptionInt is not implemented");
        return ADBC_STATUS_NOT_IMPLEMENTED;
      }
      return drv->driver.DatabaseSetOptionInt((struct AdbcDatabase*)handle, key, value,
                                              error);
    case 1:
      if (!drv->driver.ConnectionSetOptionInt) {
        set_error_msg(error, "adbc-hs: ConnectionSetOptionInt is not implemented");
        return ADBC_STATUS_NOT_IMPLEMENTED;
      }
      return drv->driver.ConnectionSetOptionInt((struct AdbcConnection*)handle, key,
                                                value, error);
    case 2:
      if (!drv->driver.StatementSetOptionInt) {
        set_error_msg(error, "adbc-hs: StatementSetOptionInt is not implemented");
        return ADBC_STATUS_NOT_IMPLEMENTED;
      }
      return drv->driver.StatementSetOptionInt((struct AdbcStatement*)handle, key, value,
                                               error);
    default:
      set_error_msg(error, "adbc-hs: invalid option target kind");
      return ADBC_STATUS_INVALID_ARGUMENT;
  }
}

AdbcStatusCode adbc_hs_option_set_double(adbc_hs_driver_t* drv, int kind, void* handle,
                                         const char* key, double value,
                                         struct AdbcError* error) {
  if (!drv || !handle) {
    set_error_msg(error, "adbc-hs: invalid driver or handle");
    return ADBC_STATUS_INVALID_STATE;
  }
  if (drv->version < ADBC_VERSION_1_1_0) {
    /* ADBC 1.0.0 compatibility fallback: format locale-independently. */
    char buf[64];
    format_double_c_locale(value, buf, sizeof(buf));
    return adbc_hs_option_set_string(drv, kind, handle, key, buf, error);
  }
  switch (kind) {
    case 0:
      if (!drv->driver.DatabaseSetOptionDouble) {
        set_error_msg(error, "adbc-hs: DatabaseSetOptionDouble is not implemented");
        return ADBC_STATUS_NOT_IMPLEMENTED;
      }
      return drv->driver.DatabaseSetOptionDouble((struct AdbcDatabase*)handle, key, value,
                                                 error);
    case 1:
      if (!drv->driver.ConnectionSetOptionDouble) {
        set_error_msg(error, "adbc-hs: ConnectionSetOptionDouble is not implemented");
        return ADBC_STATUS_NOT_IMPLEMENTED;
      }
      return drv->driver.ConnectionSetOptionDouble((struct AdbcConnection*)handle, key,
                                                   value, error);
    case 2:
      if (!drv->driver.StatementSetOptionDouble) {
        set_error_msg(error, "adbc-hs: StatementSetOptionDouble is not implemented");
        return ADBC_STATUS_NOT_IMPLEMENTED;
      }
      return drv->driver.StatementSetOptionDouble((struct AdbcStatement*)handle, key,
                                                  value, error);
    default:
      set_error_msg(error, "adbc-hs: invalid option target kind");
      return ADBC_STATUS_INVALID_ARGUMENT;
  }
}

AdbcStatusCode adbc_hs_option_get_string(adbc_hs_driver_t* drv, int kind, void* handle,
                                         const char* key, char* value, size_t* length,
                                         struct AdbcError* error) {
  if (!drv || !handle) {
    set_error_msg(error, "adbc-hs: invalid driver or handle");
    return ADBC_STATUS_INVALID_STATE;
  }
  if (drv->version < ADBC_VERSION_1_1_0) {
    set_error_msg(error, "adbc-hs: GetOption is not implemented in ADBC 1.0.0");
    return ADBC_STATUS_NOT_IMPLEMENTED;
  }
  switch (kind) {
    case 0:
      if (!drv->driver.DatabaseGetOption) {
        set_error_msg(error, "adbc-hs: DatabaseGetOption is not implemented");
        return ADBC_STATUS_NOT_IMPLEMENTED;
      }
      return drv->driver.DatabaseGetOption((struct AdbcDatabase*)handle, key, value,
                                           length, error);
    case 1:
      if (!drv->driver.ConnectionGetOption) {
        set_error_msg(error, "adbc-hs: ConnectionGetOption is not implemented");
        return ADBC_STATUS_NOT_IMPLEMENTED;
      }
      return drv->driver.ConnectionGetOption((struct AdbcConnection*)handle, key, value,
                                             length, error);
    case 2:
      if (!drv->driver.StatementGetOption) {
        set_error_msg(error, "adbc-hs: StatementGetOption is not implemented");
        return ADBC_STATUS_NOT_IMPLEMENTED;
      }
      return drv->driver.StatementGetOption((struct AdbcStatement*)handle, key, value,
                                            length, error);
    default:
      set_error_msg(error, "adbc-hs: invalid option target kind");
      return ADBC_STATUS_INVALID_ARGUMENT;
  }
}

AdbcStatusCode adbc_hs_option_get_bytes(adbc_hs_driver_t* drv, int kind, void* handle,
                                        const char* key, uint8_t* value, size_t* length,
                                        struct AdbcError* error) {
  if (!drv || !handle) {
    set_error_msg(error, "adbc-hs: invalid driver or handle");
    return ADBC_STATUS_INVALID_STATE;
  }
  if (drv->version < ADBC_VERSION_1_1_0) {
    set_error_msg(error, "adbc-hs: GetOptionBytes is not implemented in ADBC 1.0.0");
    return ADBC_STATUS_NOT_IMPLEMENTED;
  }
  switch (kind) {
    case 0:
      if (!drv->driver.DatabaseGetOptionBytes) {
        set_error_msg(error, "adbc-hs: DatabaseGetOptionBytes is not implemented");
        return ADBC_STATUS_NOT_IMPLEMENTED;
      }
      return drv->driver.DatabaseGetOptionBytes((struct AdbcDatabase*)handle, key, value,
                                                length, error);
    case 1:
      if (!drv->driver.ConnectionGetOptionBytes) {
        set_error_msg(error, "adbc-hs: ConnectionGetOptionBytes is not implemented");
        return ADBC_STATUS_NOT_IMPLEMENTED;
      }
      return drv->driver.ConnectionGetOptionBytes((struct AdbcConnection*)handle, key,
                                                  value, length, error);
    case 2:
      if (!drv->driver.StatementGetOptionBytes) {
        set_error_msg(error, "adbc-hs: StatementGetOptionBytes is not implemented");
        return ADBC_STATUS_NOT_IMPLEMENTED;
      }
      return drv->driver.StatementGetOptionBytes((struct AdbcStatement*)handle, key,
                                                 value, length, error);
    default:
      set_error_msg(error, "adbc-hs: invalid option target kind");
      return ADBC_STATUS_INVALID_ARGUMENT;
  }
}

AdbcStatusCode adbc_hs_option_get_int(adbc_hs_driver_t* drv, int kind, void* handle,
                                      const char* key, int64_t* value,
                                      struct AdbcError* error) {
  if (!drv || !handle) {
    set_error_msg(error, "adbc-hs: invalid driver or handle");
    return ADBC_STATUS_INVALID_STATE;
  }
  if (drv->version < ADBC_VERSION_1_1_0) {
    set_error_msg(error, "adbc-hs: GetOptionInt is not implemented in ADBC 1.0.0");
    return ADBC_STATUS_NOT_IMPLEMENTED;
  }
  switch (kind) {
    case 0:
      if (!drv->driver.DatabaseGetOptionInt) {
        set_error_msg(error, "adbc-hs: DatabaseGetOptionInt is not implemented");
        return ADBC_STATUS_NOT_IMPLEMENTED;
      }
      return drv->driver.DatabaseGetOptionInt((struct AdbcDatabase*)handle, key, value,
                                              error);
    case 1:
      if (!drv->driver.ConnectionGetOptionInt) {
        set_error_msg(error, "adbc-hs: ConnectionGetOptionInt is not implemented");
        return ADBC_STATUS_NOT_IMPLEMENTED;
      }
      return drv->driver.ConnectionGetOptionInt((struct AdbcConnection*)handle, key,
                                                value, error);
    case 2:
      if (!drv->driver.StatementGetOptionInt) {
        set_error_msg(error, "adbc-hs: StatementGetOptionInt is not implemented");
        return ADBC_STATUS_NOT_IMPLEMENTED;
      }
      return drv->driver.StatementGetOptionInt((struct AdbcStatement*)handle, key, value,
                                               error);
    default:
      set_error_msg(error, "adbc-hs: invalid option target kind");
      return ADBC_STATUS_INVALID_ARGUMENT;
  }
}

AdbcStatusCode adbc_hs_option_get_double(adbc_hs_driver_t* drv, int kind, void* handle,
                                         const char* key, double* value,
                                         struct AdbcError* error) {
  if (!drv || !handle) {
    set_error_msg(error, "adbc-hs: invalid driver or handle");
    return ADBC_STATUS_INVALID_STATE;
  }
  if (drv->version < ADBC_VERSION_1_1_0) {
    set_error_msg(error, "adbc-hs: GetOptionDouble is not implemented in ADBC 1.0.0");
    return ADBC_STATUS_NOT_IMPLEMENTED;
  }
  switch (kind) {
    case 0:
      if (!drv->driver.DatabaseGetOptionDouble) {
        set_error_msg(error, "adbc-hs: DatabaseGetOptionDouble is not implemented");
        return ADBC_STATUS_NOT_IMPLEMENTED;
      }
      return drv->driver.DatabaseGetOptionDouble((struct AdbcDatabase*)handle, key, value,
                                                 error);
    case 1:
      if (!drv->driver.ConnectionGetOptionDouble) {
        set_error_msg(error, "adbc-hs: ConnectionGetOptionDouble is not implemented");
        return ADBC_STATUS_NOT_IMPLEMENTED;
      }
      return drv->driver.ConnectionGetOptionDouble((struct AdbcConnection*)handle, key,
                                                   value, error);
    case 2:
      if (!drv->driver.StatementGetOptionDouble) {
        set_error_msg(error, "adbc-hs: StatementGetOptionDouble is not implemented");
        return ADBC_STATUS_NOT_IMPLEMENTED;
      }
      return drv->driver.StatementGetOptionDouble((struct AdbcStatement*)handle, key,
                                                  value, error);
    default:
      set_error_msg(error, "adbc-hs: invalid option target kind");
      return ADBC_STATUS_INVALID_ARGUMENT;
  }
}

/* --- Database lifecycle --- */

struct AdbcDatabase* adbc_hs_database_alloc(void) {
  return (struct AdbcDatabase*)calloc(1, sizeof(struct AdbcDatabase));
}

void adbc_hs_database_free(struct AdbcDatabase* db) { free(db); }

AdbcStatusCode adbc_hs_database_new(adbc_hs_driver_t* drv, struct AdbcDatabase* db,
                                    struct AdbcError* error) {
  if (!drv || !drv->driver.DatabaseNew) {
    set_error_msg(error, "adbc-hs: DatabaseNew is not implemented");
    return ADBC_STATUS_NOT_IMPLEMENTED;
  }
  db->private_driver = &drv->driver;
  return drv->driver.DatabaseNew(db, error);
}

AdbcStatusCode adbc_hs_database_set_option(adbc_hs_driver_t* drv, struct AdbcDatabase* db,
                                           const char* key, const char* value,
                                           struct AdbcError* error) {
  return adbc_hs_option_set_string(drv, 0, db, key, value, error);
}

AdbcStatusCode adbc_hs_database_init(adbc_hs_driver_t* drv, struct AdbcDatabase* db,
                                     struct AdbcError* error) {
  if (!drv || !drv->driver.DatabaseInit) {
    set_error_msg(error, "adbc-hs: DatabaseInit is not implemented");
    return ADBC_STATUS_NOT_IMPLEMENTED;
  }
  return drv->driver.DatabaseInit(db, error);
}

AdbcStatusCode adbc_hs_database_release(adbc_hs_driver_t* drv, struct AdbcDatabase* db,
                                        struct AdbcError* error) {
  if (!drv || !drv->driver.DatabaseRelease || !db) return ADBC_STATUS_OK;
  return drv->driver.DatabaseRelease(db, error);
}

/* --- Connection lifecycle --- */

struct AdbcConnection* adbc_hs_connection_alloc(void) {
  return (struct AdbcConnection*)calloc(1, sizeof(struct AdbcConnection));
}

void adbc_hs_connection_free(struct AdbcConnection* conn) { free(conn); }

AdbcStatusCode adbc_hs_connection_new(adbc_hs_driver_t* drv, struct AdbcConnection* conn,
                                      struct AdbcError* error) {
  if (!drv || !drv->driver.ConnectionNew) {
    set_error_msg(error, "adbc-hs: ConnectionNew is not implemented");
    return ADBC_STATUS_NOT_IMPLEMENTED;
  }
  conn->private_driver = &drv->driver;
  return drv->driver.ConnectionNew(conn, error);
}

AdbcStatusCode adbc_hs_connection_set_option(adbc_hs_driver_t* drv,
                                             struct AdbcConnection* conn, const char* key,
                                             const char* value, struct AdbcError* error) {
  return adbc_hs_option_set_string(drv, 1, conn, key, value, error);
}

AdbcStatusCode adbc_hs_connection_init(adbc_hs_driver_t* drv, struct AdbcConnection* conn,
                                       struct AdbcDatabase* db, struct AdbcError* error) {
  if (!drv || !drv->driver.ConnectionInit) {
    set_error_msg(error, "adbc-hs: ConnectionInit is not implemented");
    return ADBC_STATUS_NOT_IMPLEMENTED;
  }
  return drv->driver.ConnectionInit(conn, db, error);
}

AdbcStatusCode adbc_hs_connection_release(adbc_hs_driver_t* drv,
                                          struct AdbcConnection* conn,
                                          struct AdbcError* error) {
  if (!drv || !drv->driver.ConnectionRelease || !conn) return ADBC_STATUS_OK;
  return drv->driver.ConnectionRelease(conn, error);
}

AdbcStatusCode adbc_hs_connection_commit(adbc_hs_driver_t* drv,
                                         struct AdbcConnection* conn,
                                         struct AdbcError* error) {
  if (!drv || !drv->driver.ConnectionCommit) {
    set_error_msg(error, "adbc-hs: ConnectionCommit is not implemented");
    return ADBC_STATUS_NOT_IMPLEMENTED;
  }
  return drv->driver.ConnectionCommit(conn, error);
}

AdbcStatusCode adbc_hs_connection_rollback(adbc_hs_driver_t* drv,
                                           struct AdbcConnection* conn,
                                           struct AdbcError* error) {
  if (!drv || !drv->driver.ConnectionRollback) {
    set_error_msg(error, "adbc-hs: ConnectionRollback is not implemented");
    return ADBC_STATUS_NOT_IMPLEMENTED;
  }
  return drv->driver.ConnectionRollback(conn, error);
}

AdbcStatusCode adbc_hs_connection_get_info(adbc_hs_driver_t* drv,
                                           struct AdbcConnection* conn,
                                           const uint32_t* info_codes,
                                           size_t info_codes_length,
                                           struct ArrowArrayStream* out,
                                           struct AdbcError* error) {
  if (!drv || !drv->driver.ConnectionGetInfo) {
    set_error_msg(error, "adbc-hs: ConnectionGetInfo is not implemented");
    return ADBC_STATUS_NOT_IMPLEMENTED;
  }
  return drv->driver.ConnectionGetInfo(conn, info_codes, info_codes_length, out, error);
}

AdbcStatusCode adbc_hs_connection_get_objects(adbc_hs_driver_t* drv,
                                              struct AdbcConnection* conn, int depth,
                                              const char* catalog, const char* db_schema,
                                              const char* table_name,
                                              const char** table_type,
                                              const char* column_name,
                                              struct ArrowArrayStream* out,
                                              struct AdbcError* error) {
  if (!drv || !drv->driver.ConnectionGetObjects) {
    set_error_msg(error, "adbc-hs: ConnectionGetObjects is not implemented");
    return ADBC_STATUS_NOT_IMPLEMENTED;
  }
  return drv->driver.ConnectionGetObjects(conn, depth, catalog, db_schema, table_name,
                                          table_type, column_name, out, error);
}

AdbcStatusCode adbc_hs_connection_get_table_schema(adbc_hs_driver_t* drv,
                                                   struct AdbcConnection* conn,
                                                   const char* catalog,
                                                   const char* db_schema,
                                                   const char* table_name,
                                                   struct ArrowSchema* schema,
                                                   struct AdbcError* error) {
  if (!drv || !drv->driver.ConnectionGetTableSchema) {
    set_error_msg(error, "adbc-hs: ConnectionGetTableSchema is not implemented");
    return ADBC_STATUS_NOT_IMPLEMENTED;
  }
  return drv->driver.ConnectionGetTableSchema(conn, catalog, db_schema, table_name,
                                              schema, error);
}

AdbcStatusCode adbc_hs_connection_get_table_types(adbc_hs_driver_t* drv,
                                                  struct AdbcConnection* conn,
                                                  struct ArrowArrayStream* out,
                                                  struct AdbcError* error) {
  if (!drv || !drv->driver.ConnectionGetTableTypes) {
    set_error_msg(error, "adbc-hs: ConnectionGetTableTypes is not implemented");
    return ADBC_STATUS_NOT_IMPLEMENTED;
  }
  return drv->driver.ConnectionGetTableTypes(conn, out, error);
}

AdbcStatusCode adbc_hs_connection_cancel(adbc_hs_driver_t* drv,
                                         struct AdbcConnection* conn,
                                         struct AdbcError* error) {
  if (!drv || drv->version < ADBC_VERSION_1_1_0 || !drv->driver.ConnectionCancel) {
    set_error_msg(error, "adbc-hs: ConnectionCancel is not implemented");
    return ADBC_STATUS_NOT_IMPLEMENTED;
  }
  return drv->driver.ConnectionCancel(conn, error);
}

/* --- Statement lifecycle --- */

struct AdbcStatement* adbc_hs_statement_alloc(void) {
  return (struct AdbcStatement*)calloc(1, sizeof(struct AdbcStatement));
}

void adbc_hs_statement_free(struct AdbcStatement* stmt) { free(stmt); }

AdbcStatusCode adbc_hs_statement_new(adbc_hs_driver_t* drv, struct AdbcConnection* conn,
                                     struct AdbcStatement* stmt,
                                     struct AdbcError* error) {
  if (!drv || !drv->driver.StatementNew) {
    set_error_msg(error, "adbc-hs: StatementNew is not implemented");
    return ADBC_STATUS_NOT_IMPLEMENTED;
  }
  stmt->private_driver = &drv->driver;
  return drv->driver.StatementNew(conn, stmt, error);
}

AdbcStatusCode adbc_hs_statement_release(adbc_hs_driver_t* drv,
                                         struct AdbcStatement* stmt,
                                         struct AdbcError* error) {
  if (!drv || !drv->driver.StatementRelease || !stmt) return ADBC_STATUS_OK;
  return drv->driver.StatementRelease(stmt, error);
}

AdbcStatusCode adbc_hs_statement_set_option(adbc_hs_driver_t* drv,
                                            struct AdbcStatement* stmt, const char* key,
                                            const char* value, struct AdbcError* error) {
  return adbc_hs_option_set_string(drv, 2, stmt, key, value, error);
}

AdbcStatusCode adbc_hs_statement_set_sql_query(adbc_hs_driver_t* drv,
                                               struct AdbcStatement* stmt,
                                               const char* query,
                                               struct AdbcError* error) {
  if (!drv || !drv->driver.StatementSetSqlQuery) {
    set_error_msg(error, "adbc-hs: StatementSetSqlQuery is not implemented");
    return ADBC_STATUS_NOT_IMPLEMENTED;
  }
  return drv->driver.StatementSetSqlQuery(stmt, query, error);
}

AdbcStatusCode adbc_hs_statement_prepare(adbc_hs_driver_t* drv,
                                         struct AdbcStatement* stmt,
                                         struct AdbcError* error) {
  if (!drv || !drv->driver.StatementPrepare) {
    set_error_msg(error, "adbc-hs: StatementPrepare is not implemented");
    return ADBC_STATUS_NOT_IMPLEMENTED;
  }
  return drv->driver.StatementPrepare(stmt, error);
}

AdbcStatusCode adbc_hs_statement_get_parameter_schema(adbc_hs_driver_t* drv,
                                                      struct AdbcStatement* stmt,
                                                      struct ArrowSchema* schema,
                                                      struct AdbcError* error) {
  if (!drv || !drv->driver.StatementGetParameterSchema) {
    set_error_msg(error, "adbc-hs: StatementGetParameterSchema is not implemented");
    return ADBC_STATUS_NOT_IMPLEMENTED;
  }
  return drv->driver.StatementGetParameterSchema(stmt, schema, error);
}

AdbcStatusCode adbc_hs_statement_bind(adbc_hs_driver_t* drv, struct AdbcStatement* stmt,
                                      struct ArrowArray* values,
                                      struct ArrowSchema* schema,
                                      struct AdbcError* error) {
  if (!drv || !drv->driver.StatementBind) {
    set_error_msg(error, "adbc-hs: StatementBind is not implemented");
    return ADBC_STATUS_NOT_IMPLEMENTED;
  }
  if (!values || !schema) {
    set_error_msg(error, "adbc-hs: StatementBind requires non-NULL values and schema");
    return ADBC_STATUS_INVALID_ARGUMENT;
  }
  return drv->driver.StatementBind(stmt, values, schema, error);
}

AdbcStatusCode adbc_hs_statement_bind_stream(adbc_hs_driver_t* drv,
                                             struct AdbcStatement* stmt,
                                             struct ArrowArrayStream* stream,
                                             struct AdbcError* error) {
  if (!drv || !drv->driver.StatementBindStream) {
    set_error_msg(error, "adbc-hs: StatementBindStream is not implemented");
    return ADBC_STATUS_NOT_IMPLEMENTED;
  }
  if (!stream) {
    set_error_msg(error, "adbc-hs: StatementBindStream requires non-NULL stream");
    return ADBC_STATUS_INVALID_ARGUMENT;
  }
  return drv->driver.StatementBindStream(stmt, stream, error);
}

AdbcStatusCode adbc_hs_statement_execute_query(adbc_hs_driver_t* drv,
                                               struct AdbcStatement* stmt,
                                               struct ArrowArrayStream* out,
                                               int64_t* rows_affected,
                                               struct AdbcError* error) {
  if (!drv || !drv->driver.StatementExecuteQuery) {
    set_error_msg(error, "adbc-hs: StatementExecuteQuery is not implemented");
    return ADBC_STATUS_NOT_IMPLEMENTED;
  }
  return drv->driver.StatementExecuteQuery(stmt, out, rows_affected, error);
}

AdbcStatusCode adbc_hs_statement_execute_schema(adbc_hs_driver_t* drv,
                                                struct AdbcStatement* stmt,
                                                struct ArrowSchema* schema,
                                                struct AdbcError* error) {
  if (!drv || drv->version < ADBC_VERSION_1_1_0 || !drv->driver.StatementExecuteSchema) {
    set_error_msg(error, "adbc-hs: StatementExecuteSchema is not implemented");
    return ADBC_STATUS_NOT_IMPLEMENTED;
  }
  return drv->driver.StatementExecuteSchema(stmt, schema, error);
}

AdbcStatusCode adbc_hs_statement_cancel(adbc_hs_driver_t* drv, struct AdbcStatement* stmt,
                                        struct AdbcError* error) {
  if (!drv || drv->version < ADBC_VERSION_1_1_0 || !drv->driver.StatementCancel) {
    set_error_msg(error, "adbc-hs: StatementCancel is not implemented");
    return ADBC_STATUS_NOT_IMPLEMENTED;
  }
  return drv->driver.StatementCancel(stmt, error);
}

/* --- Partitioned execution (ADBC 1.0) --- */

struct AdbcPartitions* adbc_hs_partitions_alloc(void) {
  return (struct AdbcPartitions*)calloc(1, sizeof(struct AdbcPartitions));
}

size_t adbc_hs_partitions_count(const struct AdbcPartitions* p) {
  return p ? p->num_partitions : 0;
}

int adbc_hs_partitions_get(const struct AdbcPartitions* p, size_t idx,
                           const uint8_t** out_data, size_t* out_len) {
  if (!p || idx >= p->num_partitions || !p->partitions || !p->partition_lengths) {
    return 0;
  }
  if (out_data) *out_data = p->partitions[idx];
  if (out_len) *out_len = p->partition_lengths[idx];
  return 1;
}

void adbc_hs_partitions_release_and_free(struct AdbcPartitions* p) {
  if (!p) return;
  if (p->release) {
    p->release(p);
  }
  free(p);
}

AdbcStatusCode adbc_hs_statement_execute_partitions(adbc_hs_driver_t* drv,
                                                    struct AdbcStatement* stmt,
                                                    struct ArrowSchema* schema,
                                                    struct AdbcPartitions* partitions,
                                                    int64_t* rows_affected,
                                                    struct AdbcError* error) {
  if (!drv || !drv->driver.StatementExecutePartitions) {
    set_error_msg(error, "adbc-hs: StatementExecutePartitions is not implemented");
    return ADBC_STATUS_NOT_IMPLEMENTED;
  }
  return drv->driver.StatementExecutePartitions(stmt, schema, partitions, rows_affected,
                                                error);
}

AdbcStatusCode adbc_hs_connection_read_partition(adbc_hs_driver_t* drv,
                                                 struct AdbcConnection* conn,
                                                 const uint8_t* serialized_partition,
                                                 size_t serialized_length,
                                                 struct ArrowArrayStream* out,
                                                 struct AdbcError* error) {
  if (!drv || !drv->driver.ConnectionReadPartition) {
    set_error_msg(error, "adbc-hs: ConnectionReadPartition is not implemented");
    return ADBC_STATUS_NOT_IMPLEMENTED;
  }
  const uint8_t* safe_part =
      (serialized_length == 0 && !serialized_partition) ? kEmptyBytes
                                                        : serialized_partition;
  return drv->driver.ConnectionReadPartition(conn, safe_part, serialized_length, out,
                                             error);
}

/* --- Substrait plans (ADBC 1.0) --- */

AdbcStatusCode adbc_hs_statement_set_substrait_plan(adbc_hs_driver_t* drv,
                                                    struct AdbcStatement* stmt,
                                                    const uint8_t* plan, size_t length,
                                                    struct AdbcError* error) {
  if (!drv || !drv->driver.StatementSetSubstraitPlan) {
    set_error_msg(error, "adbc-hs: StatementSetSubstraitPlan is not implemented");
    return ADBC_STATUS_NOT_IMPLEMENTED;
  }
  const uint8_t* safe_plan = (length == 0 && !plan) ? kEmptyBytes : plan;
  return drv->driver.StatementSetSubstraitPlan(stmt, safe_plan, length, error);
}

/* --- Statistics (ADBC 1.1) --- */

AdbcStatusCode adbc_hs_connection_get_statistics(adbc_hs_driver_t* drv,
                                                 struct AdbcConnection* conn,
                                                 const char* catalog,
                                                 const char* db_schema,
                                                 const char* table_name,
                                                 char approximate,
                                                 struct ArrowArrayStream* out,
                                                 struct AdbcError* error) {
  if (!drv || drv->version < ADBC_VERSION_1_1_0 || !drv->driver.ConnectionGetStatistics) {
    set_error_msg(error, "adbc-hs: ConnectionGetStatistics is not implemented");
    return ADBC_STATUS_NOT_IMPLEMENTED;
  }
  return drv->driver.ConnectionGetStatistics(conn, catalog, db_schema, table_name,
                                             approximate, out, error);
}

AdbcStatusCode adbc_hs_connection_get_statistic_names(adbc_hs_driver_t* drv,
                                                      struct AdbcConnection* conn,
                                                      struct ArrowArrayStream* out,
                                                      struct AdbcError* error) {
  if (!drv || drv->version < ADBC_VERSION_1_1_0 ||
      !drv->driver.ConnectionGetStatisticNames) {
    set_error_msg(error, "adbc-hs: ConnectionGetStatisticNames is not implemented");
    return ADBC_STATUS_NOT_IMPLEMENTED;
  }
  return drv->driver.ConnectionGetStatisticNames(conn, out, error);
}

/* --- Stream error extraction (ADBC 1.1) --- */

const struct AdbcError* adbc_hs_error_from_array_stream(adbc_hs_driver_t* drv,
                                                        struct ArrowArrayStream* stream,
                                                        AdbcStatusCode* status) {
  if (!drv || drv->version < ADBC_VERSION_1_1_0 || !drv->driver.ErrorFromArrayStream ||
      !stream) {
    if (status) *status = ADBC_STATUS_OK;
    return NULL;
  }
  return drv->driver.ErrorFromArrayStream(stream, status);
}

/* --- Arrow C Stream verification helper (for tests & standalone consumers) --- */

int adbc_hs_arrow_stream_inspect(struct ArrowArrayStream* stream, int64_t* out_n_cols,
                                 int64_t* out_n_batches, int64_t* out_total_rows) {
  if (!stream || !stream->release || !stream->get_schema || !stream->get_next) return -1;
  struct ArrowSchema schema;
  memset(&schema, 0, sizeof(schema));
  int rc = stream->get_schema(stream, &schema);
  if (rc != 0) return rc;
  if (out_n_cols) *out_n_cols = schema.n_children;
  if (schema.release) schema.release(&schema);

  int64_t batches = 0;
  int64_t rows = 0;
  for (;;) {
    struct ArrowArray batch;
    memset(&batch, 0, sizeof(batch));
    rc = stream->get_next(stream, &batch);
    if (rc != 0) return rc;
    if (!batch.release) break;
    batches++;
    rows += batch.length;
    batch.release(&batch);
  }
  if (out_n_batches) *out_n_batches = batches;
  if (out_total_rows) *out_total_rows = rows;
  return 0;
}
