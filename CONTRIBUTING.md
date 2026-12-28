# Contributing to adbc-hs

`adbc-hs` follows the conventions and testing rigor of
[Apache Arrow ADBC](https://github.com/apache/arrow-adbc).

## Conventions

- **Commits**: Use [Conventional Commits](https://www.conventionalcommits.org/)
  with types `build`, `chore`, `ci`, `docs`, `feat`, `fix`, `perf`, `refactor`,
  `revert`, `style`, `test` and scopes such as `cbits`, `driver`, `ffi`,
  `resolve`, or `tests`.
- **C Code (`cbits/`, `tests/mock_driver.c`)**: Formatted per `.clang-format`
  (Google style, 90-column limit, matching `arrow-adbc`) and must compile
  cleanly under `-Wall -Wextra -Werror`.
- **Haskell Code (`src/`, `tests/`)**: Must compile cleanly under `-Wall
  -Wincomplete-patterns -Wincomplete-uni-patterns -Wunused-imports
  -Wunused-local-binds -Wunused-packages`.
- **Vendored `adbc.h`**: `cbits/arrow-adbc/adbc.h` is synced verbatim from
  `apache/arrow-adbc` (`c/include/arrow-adbc/adbc.h`).

## Running Tests

```shell
cabal test --test-show-details=direct
```

The test suite mirrors `arrow-adbc`'s C driver manager, ABI compatibility, and
validation suites:

- `Test.ADBC.DriverManager` — entrypoint derivation, TOML driver manifests,
  `LoadFlags`, and ADBC 1.1 typed options (`Optionable`) including buffer
  resizing.
- `Test.ADBC.VersionCompat` — ADBC 1.0.0 ↔ 1.1.0 ABI negotiation, numeric
  setter fallback, and structured ADBC 1.1 error details.
- `Test.ADBC.Validation` — Database, Connection, and Statement lifecycle,
  transactions, metadata (`getInfo`, `getObjects`, `getTableSchema`,
  `getTableTypes`), cancellation, and driver config validation/redaction.
