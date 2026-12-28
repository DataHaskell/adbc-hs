{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Driver manager, manifest discovery, entrypoint derivation, and typed option
-- tests mirroring @c/driver_manager/adbc_driver_manager_test.cc@.
module Test.ADBC.DriverManager (driverManagerTests) where

import Control.Exception (bracket, try)
import Control.Monad (when)
import qualified Data.ByteString as BS
import Data.Int (Int64)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory (doesFileExist, getTemporaryDirectory, removeFile)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.FilePath (takeFileName, (</>))
import Test.HUnit

import qualified Database.ADBC as ADBC
import Database.ADBC.DriverResolve (
    ManifestError (..),
    ManifestParseError (..),
    currentPlatformKey,
    deriveEntrypoint,
    parseDriverManifest,
    parseDriverManifestDetailed,
 )

driverManagerTests :: FilePath -> Test
driverManagerTests driverSo =
    TestLabel
        "DriverManager"
        ( TestList
            [ TestLabel "EntrypointDerivation" testEntrypointDerivation
            , TestLabel "CustomInitFunc" (testCustomInitFunc driverSo)
            , TestLabel "ManifestEnvAndFlags" (testManifestEnvAndFlags driverSo)
            , TestLabel "ManifestRelativePaths" (testManifestRelativePaths driverSo)
            , TestLabel "ManifestValidationErrors" testManifestValidationErrors
            , TestLabel "ManifestInlineTableAndDottedKeys" testManifestInlineAndDotted
            , TestLabel "TypedOptionsDatabase" (testTypedOptionsDatabase driverSo)
            , TestLabel "TypedOptionsConnection" (testTypedOptionsConnection driverSo)
            , TestLabel "TypedOptionsStatement" (testTypedOptionsStatement driverSo)
            ]
        )

testManifestInlineAndDotted :: Test
testManifestInlineAndDotted = TestCase $ do
    let inlineToml =
            T.unlines
                [ "manifest_version = 1"
                , "[Driver]"
                , "entrypoint = \"AdbcDriverDemoInit\""
                , "shared = { linux_amd64 = \"/opt/libdemo.so\", macos_arm64 = \"/opt/libdemo.dylib\" }"
                ]
    assertEqual
        "inline table linux_amd64"
        (Right ("/opt/libdemo.so", Just "AdbcDriverDemoInit"))
        (parseDriverManifestDetailed "linux_amd64" inlineToml)
    assertEqual
        "inline table macos_arm64"
        (Right ("/opt/libdemo.dylib", Just "AdbcDriverDemoInit"))
        (parseDriverManifestDetailed "macos_arm64" inlineToml)

    let dottedToml =
            T.unlines
                [ "manifest_version = 1"
                , "Driver.shared.linux_amd64 = \"/usr/lib/libdotted.so\""
                , "Driver.entrypoint = \"AdbcDriverDottedInit\""
                ]
    assertEqual
        "dotted keys"
        (Right ("/usr/lib/libdotted.so", Just "AdbcDriverDottedInit"))
        (parseDriverManifestDetailed "linux_amd64" dottedToml)

    let multilineInlineToml =
            T.unlines
                [ "manifest_version = 1"
                , "[Driver]"
                , "shared = {"
                , "  linux_amd64 = \"/opt/multiline.so\","
                , "  macos_arm64 = \"/opt/multiline.dylib\""
                , "}"
                ]
    assertEqual
        "multi-line inline table"
        (Right ("/opt/multiline.so", Nothing))
        (parseDriverManifestDetailed "linux_amd64" multilineInlineToml)

    assertEqual
        "unclosed inline table rejected"
        (Left ParseUnclosedInlineTable)
        (parseDriverManifestDetailed "linux_amd64" "[Driver]\nshared = {\n linux_amd64 = \"/opt/x.so\"\n")

testEntrypointDerivation :: Test
testEntrypointDerivation = TestCase $ do
    e1 <- deriveEntrypoint "libadbc_driver_sqlite.so"
    assertEqual "linux sqlite" "AdbcDriverSqliteInit" e1

    e2 <- deriveEntrypoint "/usr/local/lib/libadbc_driver_bigquery.so.2.0"
    assertEqual "versioned so" "AdbcDriverBigqueryInit" e2

    e3 <- deriveEntrypoint "C:\\drivers\\adbc_driver_duckdb.dll"
    assertEqual "windows dll" "AdbcDriverDuckdbInit" e3

    e4 <- deriveEntrypoint "proprietary_driver.so"
    assertEqual "non-adbc prefix" "AdbcProprietaryDriverInit" e4

    e5 <- deriveEntrypoint "libmy-custom_driver.dylib"
    assertEqual "hyphenated dylib" "AdbcMyCustomDriverInit" e5

testCustomInitFunc :: FilePath -> Test
testCustomInitFunc driverSo = TestCase $ do
    -- Explicit AdbcDriverInit entrypoint
    let drvDefault =
            (ADBC.driverSpec (ADBC.DriverSharedLibrary driverSo) [])
                { ADBC.driverEntrypoint = Just "AdbcDriverInit"
                }
    ADBC.withDatabase drvDefault $ \db -> do
        ver <- ADBC.databaseDriverVersion db
        assertEqual "AdbcDriverInit negotiates 1.1.0" ADBC.AdbcV1_1_0 ver

    -- Invalid entrypoint fails with StatusNotFound
    let drvBad =
            (ADBC.driverSpec (ADBC.DriverSharedLibrary driverSo) [])
                { ADBC.driverEntrypoint = Just "ThisSymbolDoesNotExist"
                }
    badRes <- try (ADBC.openDatabase drvBad)
    case badRes of
        Right db -> ADBC.closeDatabase db >> assertFailure "expected error on bad entrypoint"
        Left (e :: ADBC.AdbcException) -> do
            assertEqual "status" ADBC.StatusNotFound (ADBC.adbcStatus e)
            assertBool
                "mentions missing symbol"
                ("ThisSymbolDoesNotExist" `T.isInfixOf` ADBC.adbcMessage e)

    -- Failing init preserves custom driver status, vendor_code, sqlstate, and message
    let drvFail =
            (ADBC.driverSpec (ADBC.DriverSharedLibrary driverSo) [])
                { ADBC.driverEntrypoint = Just "AdbcDriverFailInit"
                }
    failRes <- try (ADBC.openDatabase drvFail)
    case failRes of
        Right db -> ADBC.closeDatabase db >> assertFailure "expected error on failing init"
        Left (e :: ADBC.AdbcException) -> do
            assertEqual "preserves StatusInternal" ADBC.StatusInternal (ADBC.adbcStatus e)
            assertEqual "preserves vendor_code" 99 (ADBC.adbcVendorCode e)
            assertEqual "preserves sqlstate" (Just (ADBC.SqlState "HY000")) (ADBC.adbcSqlState e)
            assertBool
                "preserves custom driver message"
                ("custom driver bootstrap failure" `T.isInfixOf` ADBC.adbcMessage e)

testManifestEnvAndFlags :: FilePath -> Test
testManifestEnvAndFlags driverSo = TestCase $ do
    let sampleToml :: Text
        sampleToml =
            T.unlines
                [ "manifest_version = 1"
                , "name = \"Mock\""
                , "[Driver]"
                , "entrypoint = \"AdbcDriverMockDriverInit\""
                , "[Driver.shared]"
                , currentPlatformKey <> " = \"" <> T.pack driverSo <> "\" # inline comment"
                ]
    assertEqual
        "parseDriverManifest"
        (Just (driverSo, Just "AdbcDriverMockDriverInit"))
        (parseDriverManifest currentPlatformKey sampleToml)

    tmp <- getTemporaryDirectory
    let mFile = tmp </> "mock_slug_dm.toml"
    bracket
        ( do
            oldEnv <- lookupEnv "ADBC_DRIVER_PATH"
            TIO.writeFile mFile sampleToml
            setEnv "ADBC_DRIVER_PATH" tmp
            pure oldEnv
        )
        ( \oldEnv -> do
            case oldEnv of
                Nothing -> unsetEnv "ADBC_DRIVER_PATH"
                Just v -> setEnv "ADBC_DRIVER_PATH" v
            doesFileExist mFile >>= \e -> when e (removeFile mFile)
        )
        ( \_ -> do
            -- Default flags find manifest via ADBC_DRIVER_PATH
            ADBC.withDatabase
                (ADBC.driverSpec (ADBC.DriverSlug "mock_slug_dm") [])
                $ \db -> do
                    ver <- ADBC.databaseDriverVersion db
                    assertEqual "loaded via ADBC_DRIVER_PATH" ADBC.AdbcV1_1_0 ver

            -- Disabling all search flags prevents finding the manifest
            let noSearch =
                    ADBC.LoadFlags
                        { ADBC.loadFlagSearchEnv = False
                        , ADBC.loadFlagSearchUser = False
                        , ADBC.loadFlagSearchSystem = False
                        , ADBC.loadFlagAllowRelativePaths = False
                        }
            res <-
                try
                    ( ADBC.openDatabaseWithFlags
                        noSearch
                        (ADBC.driverSpec (ADBC.DriverSlug "mock_slug_dm") [])
                    )
            case res of
                Right db -> ADBC.closeDatabase db >> assertFailure "expected NotFound with all flags disabled"
                Left (e :: ADBC.AdbcException) ->
                    assertEqual "StatusNotFound when search disabled" ADBC.StatusNotFound (ADBC.adbcStatus e)
        )

testManifestRelativePaths :: FilePath -> Test
testManifestRelativePaths driverSo = TestCase $ do
    tmp <- getTemporaryDirectory
    let relName = takeFileName driverSo
        mFile = tmp </> "mock_rel.toml"
        relToml =
            T.unlines
                [ "manifest_version = 1"
                , "[Driver]"
                , "shared = '" <> T.pack relName <> "'"
                ]
    bracket
        (TIO.writeFile mFile relToml)
        (\() -> doesFileExist mFile >>= \e -> when e (removeFile mFile))
        ( \() -> do
            -- Allowed by default LoadFlags
            ADBC.withDatabase
                (ADBC.driverSpec (ADBC.DriverManifestFile mFile) [])
                $ \db -> do
                    ver <- ADBC.databaseDriverVersion db
                    assertEqual "relative manifest path loads" ADBC.AdbcV1_1_0 ver

            -- Disallowed when loadFlagAllowRelativePaths = False
            let noRel = ADBC.defaultLoadFlags{ADBC.loadFlagAllowRelativePaths = False}
            res <-
                try
                    ( ADBC.openDatabaseWithFlags
                        noRel
                        (ADBC.driverSpec (ADBC.DriverManifestFile mFile) [])
                    )
            case res of
                Right db -> ADBC.closeDatabase db >> assertFailure "expected ManifestRelativePathDisallowed"
                Left (ManifestRelativePathDisallowed _ p) ->
                    assertEqual "rejected relative path" relName p
                Left other ->
                    assertFailure ("unexpected ManifestError: " ++ show other)
        )

testManifestValidationErrors :: Test
testManifestValidationErrors = TestCase $ do
    -- Unsupported manifest_version
    assertEqual
        "unsupported manifest_version"
        (Left (ParseUnsupportedVersion "2"))
        ( parseDriverManifestDetailed
            "linux_amd64"
            "manifest_version = 2\n[Driver]\nshared = \"/tmp/x.so\"\n"
        )

    -- Missing Driver.shared
    assertEqual
        "missing Driver.shared"
        (Left ParseMissingDriverShared)
        (parseDriverManifestDetailed "linux_amd64" "manifest_version = 1\nname = \"Empty\"\n")

    -- Wrong architecture reports available architectures
    assertEqual
        "wrong arch"
        (Left (ParseMissingPlatform "linux_amd64" ["macos_arm64", "windows_amd64"]))
        ( parseDriverManifestDetailed
            "linux_amd64"
            ( T.unlines
                [ "manifest_version = 1"
                , "[Driver.shared]"
                , "macos_arm64 = \"/tmp/a.dylib\""
                , "windows_amd64 = \"C:\\\\a.dll\""
                ]
            )
        )

    -- Empty shared library path
    assertEqual
        "empty shared path"
        (Left (ParseEmptySharedLibrary "linux_amd64"))
        ( parseDriverManifestDetailed
            "linux_amd64"
            "manifest_version = 1\n[Driver.shared]\nlinux_amd64 = \"\"\n"
        )

assertOptionRoundTrip :: ADBC.Optionable h => String -> h -> IO ()
assertOptionRoundTrip label h = do
    -- Short string
    ADBC.setOption h "str_opt" (ADBC.OptionString "hello-adbc")
    s <- ADBC.getOptionString h "str_opt"
    assertEqual (label ++ " short string") "hello-adbc" s

    -- Long string (> 128 bytes) exercises ADBC 1.1 two-attempt resize protocol
    let longStr = T.replicate 40 "0123456789"
    ADBC.setOption h "long_str_opt" (ADBC.OptionString longStr)
    sLong <- ADBC.getOptionString h "long_str_opt"
    assertEqual (label ++ " long string (>128B)") longStr sLong

    -- Binary bytes with embedded NULs + > 128 bytes, plus empty ByteString
    let binVal = BS.pack ([0, 1, 2, 0, 255, 128] ++ replicate 200 0xAB)
    ADBC.setOption h "bytes_opt" (ADBC.OptionBytes binVal)
    b <- ADBC.getOptionBytes h "bytes_opt"
    assertEqual (label ++ " bytes with NULs (>128B)") binVal b

    ADBC.setOption h "empty_bytes_opt" (ADBC.OptionBytes BS.empty)
    bEmpty <- ADBC.getOptionBytes h "empty_bytes_opt"
    assertEqual (label ++ " empty bytes") BS.empty bEmpty

    -- Int64 boundary values
    forM_ [minBound :: Int64, -1, 0, 42, maxBound :: Int64] $ \n -> do
        ADBC.setOption h "int_opt" (ADBC.OptionInt n)
        got <- ADBC.getOptionInt h "int_opt"
        assertEqual (label ++ " int " ++ show n) n got

    -- Double values
    forM_ [1.2345678901234567, 1e-12, -0.0, 1e200 :: Double] $ \d -> do
        ADBC.setOption h "double_opt" (ADBC.OptionDouble d)
        got <- ADBC.getOptionDouble h "double_opt"
        assertEqual (label ++ " double " ++ show d) d got

    -- Nonexistent option returns StatusNotFound
    missingRes <- try (ADBC.getOptionString h "nonexistent_option_key")
    case missingRes of
        Right v -> assertFailure (label ++ ": expected NotFound, got " ++ show v)
        Left (e :: ADBC.AdbcException) ->
            assertEqual (label ++ " missing option") ADBC.StatusNotFound (ADBC.adbcStatus e)

    -- Embedded NUL byte in string option rejected before FFI
    nulRes <- try (ADBC.setOption h "nul_opt" (ADBC.OptionString "abc\0def"))
    case nulRes of
        Right () -> assertFailure (label ++ ": expected InvalidArgument on NUL byte")
        Left (e :: ADBC.AdbcException) ->
            assertEqual (label ++ " NUL rejected") ADBC.StatusInvalidArgument (ADBC.adbcStatus e)
  where
    forM_ = flip mapM_

testTypedOptionsDatabase :: FilePath -> Test
testTypedOptionsDatabase driverSo = TestCase $ do
    let drv = ADBC.driverSpec (ADBC.DriverSharedLibrary driverSo) []
    ADBC.withDatabase drv $ \db ->
        assertOptionRoundTrip "Database" db

testTypedOptionsConnection :: FilePath -> Test
testTypedOptionsConnection driverSo = TestCase $ do
    let drv = ADBC.driverSpec (ADBC.DriverSharedLibrary driverSo) []
    ADBC.withDatabase drv $ \db ->
        ADBC.withConnection db ADBC.defaultConnectionConfig $ \conn ->
            assertOptionRoundTrip "Connection" conn

testTypedOptionsStatement :: FilePath -> Test
testTypedOptionsStatement driverSo = TestCase $ do
    let drv = ADBC.driverSpec (ADBC.DriverSharedLibrary driverSo) []
    ADBC.withDatabase drv $ \db ->
        ADBC.withConnection db ADBC.defaultConnectionConfig $ \conn ->
            ADBC.withStatement conn $ \stmt ->
                assertOptionRoundTrip "Statement" stmt
