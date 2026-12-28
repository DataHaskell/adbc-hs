{-# LANGUAGE OverloadedStrings #-}

-- | Vendor-agnostic ADBC driver specification and validation.
--
-- For strongly-typed per-vendor configurations (BigQuery, DuckDB, PostgreSQL,
-- SQLite, Snowflake, Flight SQL), see the companion @adbc-drivers@ package.
module Database.ADBC.Driver (
    DriverSource (..),
    OptionValue (..),
    DriverSpec (..),
    driverSpec,
    validateDriverSpec,
) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Int (Int64)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

-- | Typed ADBC 1.1 option value (mirrors Rust @adbc_core::options::OptionValue@).
data OptionValue
    = OptionString !Text
    | OptionBytes !ByteString
    | OptionInt !Int64
    | OptionDouble !Double
    deriving (Eq, Show)

-- | How to locate an ADBC driver binary.
data DriverSource
    = -- | Logical driver slug resolved via ADBC 1.1 TOML manifests or system library names
      -- (e.g. @"bigquery"@, @"postgresql"@, @"sqlite"@).
      DriverSlug !Text
    | -- | Explicit path to an ADBC 1.1 @.toml@ driver manifest.
      DriverManifestFile !FilePath
    | -- | Explicit path to a compiled driver shared library (@.so@ / @.dylib@ / @.dll@).
      DriverSharedLibrary !FilePath
    deriving (Eq, Show)

-- | Vendor-agnostic ADBC driver specification passed to 'Database.ADBC.openDatabase'.
-- 'Show' redacts option values to prevent credential leakage in logs.
data DriverSpec = DriverSpec
    { driverSource :: !DriverSource
    , driverEntrypoint :: !(Maybe Text)
    , driverOptions :: ![(Text, Text)]
    , driverTypedOptions :: ![(Text, OptionValue)]
    -- ^ Typed pre-@AdbcDatabaseInit@ options (ADBC 1.1 @OptionBytes@/@OptionInt@/@OptionDouble@).
    }
    deriving (Eq)

instance Show DriverSpec where
    show cfg =
        "DriverSpec {driverSource = "
            ++ show (driverSource cfg)
            ++ ", driverEntrypoint = "
            ++ show (driverEntrypoint cfg)
            ++ ", driverOptions = "
            ++ show [(k, "<redacted>" :: Text) | (k, _) <- driverOptions cfg]
            ++ ", driverTypedOptions = "
            ++ show [(k, "<redacted>" :: Text) | (k, _) <- driverTypedOptions cfg]
            ++ "}"

-- | Smart constructor for t'DriverSpec' with automatic entrypoint discovery.
driverSpec :: DriverSource -> [(Text, Text)] -> DriverSpec
driverSpec src opts =
    DriverSpec
        { driverSource = src
        , driverEntrypoint = Nothing
        , driverOptions = opts
        , driverTypedOptions = []
        }

-- | Validate a t'DriverSpec' before any FFI call (safe slugs, non-empty keys, no embedded NULs).
validateDriverSpec :: DriverSpec -> Either Text ()
validateDriverSpec spec = do
    case driverSource spec of
        DriverSlug s
            | T.null (T.strip s) -> Left "ADBC driver slug must be non-empty"
            | T.any (\c -> c == '/' || c == '\\') s || ".." `T.isInfixOf` s ->
                Left "ADBC driver slug must not contain path separators or '..'"
        DriverManifestFile p
            | null p -> Left "ADBC driver manifest path must be non-empty"
        DriverSharedLibrary p
            | null p -> Left "ADBC driver shared library path must be non-empty"
        _ -> Right ()
    mapM_ checkOption (driverOptions spec)
    mapM_ checkTypedOption (driverTypedOptions spec)
  where
    hasNul = BS.elem 0 . TE.encodeUtf8
    checkOption (k, v)
        | T.null k = Left "ADBC driver option key must be non-empty"
        | hasNul k || hasNul v = Left ("ADBC driver option '" <> k <> "' contains an embedded NUL byte")
        | otherwise = Right ()
    checkTypedOption (k, v)
        | T.null k = Left "ADBC driver option key must be non-empty"
        | hasNul k = Left ("ADBC driver option '" <> k <> "' contains an embedded NUL byte")
        | OptionString s <- v
        , hasNul s =
            Left ("ADBC driver option '" <> k <> "' contains an embedded NUL byte")
        | otherwise = Right ()
