{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Exception (bracket)
import Control.Monad (when)
import Data.Maybe (fromMaybe)
import System.Directory (doesFileExist, getTemporaryDirectory, removeFile)
import System.Environment (lookupEnv)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import qualified System.Info as SysInfo
import System.Process (callProcess)
import Test.HUnit

import Test.ADBC.DriverManager (driverManagerTests)
import Test.ADBC.SQLite (sqliteIntegrationTests)
import Test.ADBC.Validation (validationTests)
import Test.ADBC.VersionCompat (versionCompatTests)

withCompiledMockDriver :: (FilePath -> IO a) -> IO a
withCompiledMockDriver action = do
    tmp <- getTemporaryDirectory
    mCc <- lookupEnv "CC"
    let (defaultCc, libName, extraFlags) = case SysInfo.os of
            "mingw32" -> ("gcc", "adbc_driver_mock_driver.dll", ["-shared"])
            "darwin" -> ("cc", "libadbc_driver_mock_driver.dylib", ["-dynamiclib", "-fPIC"])
            _ -> ("cc", "libadbc_driver_mock_driver.so", ["-shared", "-fPIC"])
        cc = fromMaybe defaultCc mCc
        libPath = tmp </> libName
    bracket
        ( do
            callProcess
                cc
                ( [ "-Wall"
                  , "-Wextra"
                  ]
                    ++ extraFlags
                    ++ [ "-Icbits"
                       , "tests/mock_driver.c"
                       , "-o"
                       , libPath
                       ]
                )
            pure libPath
        )
        (\p -> doesFileExist p >>= \e -> when e (removeFile p))
        action

main :: IO ()
main =
    withCompiledMockDriver $ \driverSo -> do
        testCounts <-
            runTestTT $
                TestList
                    [ driverManagerTests driverSo
                    , versionCompatTests driverSo
                    , validationTests driverSo
                    , sqliteIntegrationTests
                    ]
        when (errors testCounts + failures testCounts > 0) exitFailure
