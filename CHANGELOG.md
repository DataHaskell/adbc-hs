# Revision history for adbc

## 0.1.0.0 -- 2026-12-27

* Initial release.
* Dynamic ADBC 1.0/1.1 driver loading via `dlopen` / `LoadLibrary` with
  automatic ABI negotiation (`ADBC_VERSION_1_1_0` with fallback to
  `ADBC_VERSION_1_0_0`) and entrypoint derivation.
* ADBC 1.1 TOML driver manifest discovery and `LoadFlags` support
  (`Database.ADBC.DriverResolve`).
* Exception-safe, thread-safe `Database`, `Connection`, and `Statement`
  handles with `Optionable` typed options, transactions, metadata
  (`getInfo`, `getObjects`, `getTableSchema`, `getTableTypes`,
  `getStatistics`, `getStatisticNames`), partitioned execution, Substrait
  plans, cancellation, and bulk ingestion (`ingestStream`).
* Zero-copy Arrow C Data & Stream Interface pointer exposure
  (`ArrowSchema`, `ArrowArray`, `ArrowArrayStream`) and low-level FFI
  bindings (`Database.ADBC.FFI`).
