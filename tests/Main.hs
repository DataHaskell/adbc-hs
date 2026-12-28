{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Exception (bracket)
import Control.Monad (when)
import Data.Maybe (catMaybes, listToMaybe)
import System.Directory (doesFileExist, findExecutable, getTemporaryDirectory, removeFile)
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

findCCompiler :: IO String
findCCompiler = do
    mCc <- lookupEnv "CC"
    case mCc of
        Just c | not (null c) -> pure c
        _ -> do
            let (fallback, candidates) = case SysInfo.os of
                    "mingw32" -> ("clang", ["clang", "gcc", "cc"])
                    _ -> ("cc", ["cc", "clang", "gcc"])
            found <- mapM findExecutable candidates
            case listToMaybe (catMaybes found) of
                Just exe -> pure exe
                Nothing -> pure fallback

withCompiledMockDriver :: (FilePath -> IO a) -> IO a
withCompiledMockDriver action = do
    tmp <- getTemporaryDirectory
    cc <- findCCompiler
    let (libName, extraFlags) = case SysInfo.os of
            "mingw32" -> ("adbc_driver_mock_driver.dll", ["-shared"])
            "darwin" -> ("libadbc_driver_mock_driver.dylib", ["-dynamiclib", "-fPIC"])
            _ -> ("libadbc_driver_mock_driver.so", ["-shared", "-fPIC"])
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
