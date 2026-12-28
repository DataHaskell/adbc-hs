{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | ADBC 1.0.0 <-> 1.1.0 ABI compatibility tests mirroring
-- @c/driver_manager/adbc_version_100_compatibility_test.cc@.
module Test.ADBC.VersionCompat (versionCompatTests) where

import Control.Exception (try)
import Control.Monad (forM_)
import qualified Data.ByteString as BS
import Data.Int (Int64)
import Test.HUnit

import qualified Database.ADBC as ADBC

versionCompatTests :: FilePath -> Test
versionCompatTests driverSo =
    TestLabel
        "VersionCompat"
        ( TestList
            [ TestLabel "NegotiateV100Fallback" (testNegotiateV100Fallback driverSo)
            , TestLabel "V100NumericSettersFallback" (testV100NumericSettersFallback driverSo)
            , TestLabel "V100BytesAndV110ApisUnsupported" (testV100Unsupported driverSo)
            , TestLabel "V110NoFallbackForMissingNumericSetters" (testV110NoFallback driverSo)
            , TestLabel "V110ErrorDetailsVsV100" (testErrorDetails driverSo)
            ]
        )

mkV100Driver :: FilePath -> ADBC.DriverSpec
mkV100Driver driverSo =
    (ADBC.driverSpec (ADBC.DriverSharedLibrary driverSo) [])
        { ADBC.driverEntrypoint = Just "AdbcDriverV100Init"
        }

testNegotiateV100Fallback :: FilePath -> Test
testNegotiateV100Fallback driverSo = TestCase $
    ADBC.withDatabase (mkV100Driver driverSo) $ \db -> do
        ver <- ADBC.databaseDriverVersion db
        assertEqual "falls back to ADBC 1.0.0" ADBC.AdbcV1_0_0 ver

testV100NumericSettersFallback :: FilePath -> Test
testV100NumericSettersFallback driverSo = TestCase $
    ADBC.withDatabase (mkV100Driver driverSo) $ \db -> do
        forM_ [minBound :: Int64, 0, 42, maxBound :: Int64] $ \n ->
            ADBC.setOption db "opt_int" (ADBC.OptionInt n)
        forM_ [1.2345678901234567, 1e-12, -0.0, 1e200 :: Double] $ \d ->
            ADBC.setOption db "opt_dbl" (ADBC.OptionDouble d)
        ADBC.withConnection db ADBC.defaultConnectionConfig $ \conn -> do
            ADBC.setOption conn "opt_int" (ADBC.OptionInt 7)
            ADBC.setOption conn "opt_dbl" (ADBC.OptionDouble 3.14)
            ADBC.withStatement conn $ \stmt -> do
                ADBC.setOption stmt "opt_int" (ADBC.OptionInt (-99))
                ADBC.setOption stmt "opt_dbl" (ADBC.OptionDouble 2.71828)

testV100Unsupported :: FilePath -> Test
testV100Unsupported driverSo = TestCase $
    ADBC.withDatabase (mkV100Driver driverSo) $ \db -> do
        assertNotImpl "db SetOptionBytes" (ADBC.setOption db "b" (ADBC.OptionBytes "abc"))
        assertNotImpl "db GetOptionString" (ADBC.getOptionString db "k")
        assertNotImpl "db GetOptionBytes" (ADBC.getOptionBytes db "k")
        assertNotImpl "db GetOptionInt" (ADBC.getOptionInt db "k")
        assertNotImpl "db GetOptionDouble" (ADBC.getOptionDouble db "k")

        ADBC.withConnection db ADBC.defaultConnectionConfig $ \conn -> do
            assertNotImpl "conn SetOptionBytes" (ADBC.setOption conn "b" (ADBC.OptionBytes "abc"))
            assertNotImpl "conn Cancel" (ADBC.cancelConnection conn)

            ADBC.withStatement conn $ \stmt -> do
                assertNotImpl "stmt SetOptionBytes" (ADBC.setOption stmt "b" (ADBC.OptionBytes "abc"))
                assertNotImpl "stmt Cancel" (ADBC.cancelStatement stmt)
                ADBC.setSqlQuery stmt "SELECT 1"
                assertNotImpl "stmt ExecuteSchema" (ADBC.executeSchema stmt (\_ -> pure ()))

testV110NoFallback :: FilePath -> Test
testV110NoFallback driverSo = TestCase $ do
    let drv =
            (ADBC.driverSpec (ADBC.DriverSharedLibrary driverSo) [])
                { ADBC.driverEntrypoint = Just "AdbcDriverV110NoNumInit"
                }
    ADBC.withDatabase drv $ \db -> do
        ver <- ADBC.databaseDriverVersion db
        assertEqual "negotiates ADBC 1.1.0" ADBC.AdbcV1_1_0 ver
        ADBC.withConnection db ADBC.defaultConnectionConfig $ \conn ->
            ADBC.withStatement conn $ \stmt -> do
                assertNotImpl
                    "1.1.0 driver does not fall back on SetOptionInt"
                    (ADBC.setOption stmt "opt" (ADBC.OptionInt 1))
                assertNotImpl
                    "1.1.0 driver does not fall back on SetOptionDouble"
                    (ADBC.setOption stmt "opt" (ADBC.OptionDouble 1.5))

testErrorDetails :: FilePath -> Test
testErrorDetails driverSo = TestCase $ do
    -- ADBC 1.1.0 driver returns structured error details
    let drv11 = ADBC.driverSpec (ADBC.DriverSharedLibrary driverSo) []
    ADBC.withDatabase drv11 $ \db ->
        ADBC.withConnection db ADBC.defaultConnectionConfig $ \conn ->
            ADBC.withStatement conn $ \stmt -> do
                ADBC.setSqlQuery stmt "ERROR_WITH_DETAILS"
                res <- try (ADBC.executeUpdate stmt)
                case res of
                    Right _ -> assertFailure "expected AdbcException"
                    Left (e :: ADBC.AdbcException) -> do
                        assertEqual "status" ADBC.StatusInvalidData (ADBC.adbcStatus e)
                        assertEqual "sqlstate" (Just (ADBC.SqlState "22000")) (ADBC.adbcSqlState e)
                        assertEqual
                            "ADBC 1.1.0 error details"
                            [ ("adbc.mock.detail", "extra-context")
                            , ("adbc.mock.binary", BS.pack [0x00, 0x01, 0xFF])
                            ]
                            (ADBC.adbcDetails e)

    -- ADBC 1.0.0 driver returns empty error details
    ADBC.withDatabase (mkV100Driver driverSo) $ \db ->
        ADBC.withConnection db ADBC.defaultConnectionConfig $ \conn ->
            ADBC.withStatement conn $ \stmt -> do
                ADBC.setSqlQuery stmt "ERROR_WITH_DETAILS"
                res <- try (ADBC.executeUpdate stmt)
                case res of
                    Right _ -> assertFailure "expected AdbcException"
                    Left (e :: ADBC.AdbcException) -> do
                        assertEqual "status" ADBC.StatusInvalidData (ADBC.adbcStatus e)
                        assertEqual "ADBC 1.0.0 has no error details" [] (ADBC.adbcDetails e)

assertNotImpl :: String -> IO a -> IO ()
assertNotImpl label action = do
    res <- try action
    case res of
        Right _ -> assertFailure (label ++ ": expected StatusNotImplemented")
        Left (e :: ADBC.AdbcException) ->
            assertEqual label ADBC.StatusNotImplemented (ADBC.adbcStatus e)
