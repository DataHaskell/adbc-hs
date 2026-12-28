{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Real-driver integration tests against @adbc_driver_sqlite@ (when installed).
module Test.ADBC.SQLite (sqliteIntegrationTests) where

import Control.Exception (finally, try)
import Foreign (nullPtr)
import Test.HUnit

import qualified Database.ADBC as ADBC

sqliteIntegrationTests :: Test
sqliteIntegrationTests =
    TestLabel "RealSQLiteDriver" (TestCase runSqliteIntegration)

runSqliteIntegration :: Assertion
runSqliteIntegration = do
    let spec = ADBC.driverSpec (ADBC.DriverSlug "sqlite") [("uri", ":memory:")]
    mDb <- try (ADBC.openDatabase spec)
    case mDb of
        Left (e :: ADBC.AdbcException)
            | ADBC.adbcStatus e == ADBC.StatusNotFound ->
                -- SQLite driver not installed in this environment; skip gracefully.
                pure ()
            | otherwise ->
                assertFailure ("unexpected error opening SQLite ADBC driver: " ++ show e)
        Right db -> do
            let cleanup = ADBC.closeDatabase db
            ( do
                    ADBC.withConnection db ADBC.defaultConnectionConfig $ \conn -> do
                        -- DDL & DML
                        ADBC.withStatement conn $ \stmt -> do
                            ADBC.setSqlQuery stmt "CREATE TABLE items (id INTEGER, label TEXT)"
                            _ <- ADBC.executeUpdate stmt
                            ADBC.setSqlQuery
                                stmt
                                "INSERT INTO items VALUES (1, 'alpha'), (2, 'beta'), (3, 'gamma')"
                            _ <- ADBC.executeUpdate stmt
                            -- Real Arrow C Stream consumption (get_schema + get_next)
                            ADBC.setSqlQuery stmt "SELECT id, label FROM items ORDER BY id"
                            ADBC.executeQuery stmt $ \streamPtr _ -> do
                                summary <- ADBC.inspectArrowStream streamPtr
                                assertEqual
                                    "SQLite SELECT stream summary (2 cols, 1 batch, 3 rows)"
                                    (Right (ADBC.StreamSummary 2 1 3))
                                    summary

                        -- Metadata APIs over real Arrow C Streams
                        ADBC.getInfo conn Nothing $ \streamPtr -> do
                            res <- ADBC.inspectArrowStream streamPtr
                            case res of
                                Right s -> assertBool "getInfo returned rows" (ADBC.streamRows s > 0)
                                Left rc -> assertFailure ("getInfo stream failed: " ++ show rc)

                        ADBC.getTableTypes conn $ \streamPtr -> do
                            res <- ADBC.inspectArrowStream streamPtr
                            case res of
                                Right s -> assertBool "getTableTypes returned rows" (ADBC.streamRows s > 0)
                                Left rc -> assertFailure ("getTableTypes stream failed: " ++ show rc)

                        ADBC.getObjects conn ADBC.ObjectDepthTables Nothing Nothing Nothing Nothing Nothing $ \streamPtr -> do
                            res <- ADBC.inspectArrowStream streamPtr
                            case res of
                                Right s -> assertBool "getObjects returned rows" (ADBC.streamRows s > 0)
                                Left rc -> assertFailure ("getObjects stream failed: " ++ show rc)

                        ADBC.getTableSchema conn (ADBC.tableRef "items") $ \schemaPtr ->
                            assertBool "non-null ArrowSchema for items" (schemaPtr /= nullPtr)
                )
                `finally` cleanup
