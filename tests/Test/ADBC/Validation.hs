{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Database, Connection, Statement, and Driver validation tests mirroring
-- @c/validation/adbc_validation_{database,connection,statement}.cc@.
module Test.ADBC.Validation (validationTests) where

import Control.Exception (try)
import Control.Monad (forM_)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import Foreign (nullPtr)
import Test.HUnit

import qualified Database.ADBC as ADBC

validationTests :: FilePath -> Test
validationTests driverSo =
    TestLabel
        "Validation"
        ( TestList
            [ TestLabel "DatabaseLifecycle" (testDatabaseLifecycle driverSo)
            , TestLabel "DatabaseInitError" (testDatabaseInitError driverSo)
            , TestLabel "MissingDriver" testMissingDriver
            , TestLabel "ConnectionLifecycleAndBusy" (testConnectionLifecycleAndBusy driverSo)
            , TestLabel "ConnectionConfigAndTransactions" (testConnectionConfigAndTx driverSo)
            , TestLabel "ConnectionMetadata" (testConnectionMetadata driverSo)
            , TestLabel "StatementPrepareAndSchemas" (testStatementPrepareAndSchemas driverSo)
            , TestLabel "StatementExecuteAndErrors" (testStatementExecuteAndErrors driverSo)
            , TestLabel "StatementOptionsAndClose" (testStatementOptionsAndClose driverSo)
            , TestLabel "CoreEnumRoundTrips" testCoreEnumRoundTrips
            , TestLabel "DriverSpecRedactionAndValidation" testDriverSpecRedactionAndValidation
            , TestLabel "DeferredDatabaseCloseRefcount" (testDeferredDatabaseClose driverSo)
            , TestLabel "ConnectionGetOptionWhileStatementActive" (testConnGetOptionWhileActive driverSo)
            , TestLabel "ArrowStreamInspection" (testArrowStreamInspection driverSo)
            , TestLabel "ExtendedAdbc11Surface" (testExtendedAdbc11Surface driverSo)
            ]
        )

testDatabaseLifecycle :: FilePath -> Test
testDatabaseLifecycle driverSo = TestCase $ do
    let drv = ADBC.driverSpec (ADBC.DriverSharedLibrary driverSo) []
    db <- ADBC.openDatabase drv
    ver <- ADBC.databaseDriverVersion db
    assertEqual "negotiated 1.1.0" ADBC.AdbcV1_1_0 ver
    ADBC.closeDatabase db
    -- Double close is idempotent
    ADBC.closeDatabase db
    -- Use after close returns StatusInvalidState
    res <- try (ADBC.databaseDriverVersion db)
    case res of
        Right _ -> assertFailure "expected StatusInvalidState after closeDatabase"
        Left (e :: ADBC.AdbcException) ->
            assertEqual "use after close" ADBC.StatusInvalidState (ADBC.adbcStatus e)

testDatabaseInitError :: FilePath -> Test
testDatabaseInitError driverSo = TestCase $ do
    let drv =
            ADBC.driverSpec (ADBC.DriverSharedLibrary driverSo) [("fail_init", "true")]
    res <- try (ADBC.openDatabase drv)
    case res of
        Right db -> do
            ADBC.closeDatabase db
            assertFailure "expected AdbcException on fail_init"
        Left (e :: ADBC.AdbcException) -> do
            assertEqual "status" ADBC.StatusInvalidArgument (ADBC.adbcStatus e)
            assertEqual "vendor code" 42 (ADBC.adbcVendorCode e)
            assertEqual "sqlstate" (Just (ADBC.SqlState "HY000")) (ADBC.adbcSqlState e)
            assertBool
                "error message"
                ("mock database init failed" `T.isInfixOf` ADBC.adbcMessage e)

testMissingDriver :: Test
testMissingDriver = TestCase $ do
    let drv = ADBC.driverSpec (ADBC.DriverSlug "nonexistent_driver_slug") []
    res <- try (ADBC.openDatabase drv)
    case res of
        Right db -> do
            ADBC.closeDatabase db
            assertFailure "expected AdbcException for missing driver"
        Left (e :: ADBC.AdbcException) -> do
            assertEqual "NotFound status on missing driver" ADBC.StatusNotFound (ADBC.adbcStatus e)
            assertBool
                "actionable install hint"
                ("dbc install nonexistent_driver_slug" `T.isInfixOf` ADBC.adbcMessage e)

testConnectionLifecycleAndBusy :: FilePath -> Test
testConnectionLifecycleAndBusy driverSo = TestCase $ do
    let drv = ADBC.driverSpec (ADBC.DriverSharedLibrary driverSo) []
    escapedConn <-
        ADBC.withDatabase drv $ \db ->
            ADBC.withConnection db ADBC.defaultConnectionConfig $ \conn -> do
                -- Reentrant operation on same connection returns ConnectionBusy (no deadlock)
                ADBC.withStatement conn $ \_ -> do
                    busyRes <- try (ADBC.commit conn)
                    assertEqual "reentrant call returns ConnectionBusy" (Left ADBC.ConnectionBusy) busyRes
                    -- Cancel is safe even while a statement is active
                    ADBC.cancelConnection conn
                pure conn
    -- Double close is idempotent
    ADBC.closeConnection escapedConn
    closedRes <- try (ADBC.commit escapedConn)
    assertEqual "escaped connection returns ConnectionClosed" (Left ADBC.ConnectionClosed) closedRes
    cancelClosedRes <- try (ADBC.cancelConnection escapedConn)
    assertEqual "cancel on closed connection returns ConnectionClosed" (Left ADBC.ConnectionClosed) cancelClosedRes

testConnectionConfigAndTx :: FilePath -> Test
testConnectionConfigAndTx driverSo = TestCase $ do
    let drv = ADBC.driverSpec (ADBC.DriverSharedLibrary driverSo) []
        cfg =
            ADBC.ConnectionConfig
                { ADBC.connReadOnly = True
                , ADBC.connAutoCommit = Just False
                , ADBC.connIsolationLevel = Just ADBC.IsolationSnapshot
                , ADBC.connCurrentCatalog = Just "main_cat"
                , ADBC.connCurrentDbSchema = Just "public"
                , ADBC.connOptions = []
                }
    ADBC.withDatabase drv $ \db ->
        ADBC.withConnection db cfg $ \conn -> do
            ro <- ADBC.getOptionString conn "adbc.connection.readonly"
            assertEqual "readonly option" "true" ro
            ac <- ADBC.getOptionString conn "adbc.connection.autocommit"
            assertEqual "autocommit option" "false" ac
            iso <- ADBC.getOptionString conn "adbc.connection.transaction.isolation_level"
            assertEqual "snapshot isolation" "adbc.connection.transaction.isolation.snapshot" iso
            cat <- ADBC.getOptionString conn "adbc.connection.catalog"
            assertEqual "catalog option" "main_cat" cat
            sch <- ADBC.getOptionString conn "adbc.connection.db_schema"
            assertEqual "db_schema option" "public" sch
            ADBC.commit conn
            ADBC.rollback conn

testConnectionMetadata :: FilePath -> Test
testConnectionMetadata driverSo = TestCase $ do
    let drv = ADBC.driverSpec (ADBC.DriverSharedLibrary driverSo) []
    ADBC.withDatabase drv $ \db ->
        ADBC.withConnection db ADBC.defaultConnectionConfig $ \conn -> do
            -- GetInfo (all & filtered)
            ADBC.getInfo conn Nothing $ \streamPtr ->
                assertBool "getInfo(Nothing) non-null stream" (streamPtr /= nullPtr)
            ADBC.getInfo conn (Just [ADBC.InfoVendorName, ADBC.InfoDriverAdbcVersion]) $ \streamPtr ->
                assertBool "getInfo(Just) non-null stream" (streamPtr /= nullPtr)

            -- GetObjects across all ObjectDepth levels
            forM_
                [ ADBC.ObjectDepthAll
                , ADBC.ObjectDepthCatalogs
                , ADBC.ObjectDepthSchemas
                , ADBC.ObjectDepthTables
                , ADBC.ObjectDepthColumns
                ]
                $ \depth ->
                    ADBC.getObjects
                        conn
                        depth
                        (Just "cat")
                        (Just "sch")
                        (Just "tbl")
                        (Just ["TABLE", "VIEW"])
                        (Just "col")
                        (\streamPtr -> assertBool "getObjects non-null stream" (streamPtr /= nullPtr))

            -- GetTableTypes
            ADBC.getTableTypes conn $ \streamPtr ->
                assertBool "getTableTypes non-null stream" (streamPtr /= nullPtr)

            -- GetTableSchema (found)
            ADBC.getTableSchema conn (ADBC.tableRef "mock_table") $ \schemaPtr ->
                assertBool "getTableSchema non-null schema" (schemaPtr /= nullPtr)

            -- GetTableSchema (not found)
            nfRes <- try (ADBC.getTableSchema conn (ADBC.tableRef "nonexistent_table") (\_ -> pure ()))
            case nfRes of
                Right () -> assertFailure "expected StatusNotFound for nonexistent_table"
                Left (e :: ADBC.AdbcException) -> do
                    assertEqual "status" ADBC.StatusNotFound (ADBC.adbcStatus e)
                    assertEqual "sqlstate" (Just (ADBC.SqlState "42P01")) (ADBC.adbcSqlState e)

testStatementPrepareAndSchemas :: FilePath -> Test
testStatementPrepareAndSchemas driverSo = TestCase $ do
    let drv = ADBC.driverSpec (ADBC.DriverSharedLibrary driverSo) []
    ADBC.withDatabase drv $ \db ->
        ADBC.withConnection db ADBC.defaultConnectionConfig $ \conn ->
            ADBC.withStatement conn $ \stmt -> do
                -- Prepare without query fails with StatusInvalidState
                prepNoSql <- try (ADBC.prepare stmt)
                case prepNoSql of
                    Right () -> assertFailure "expected InvalidState preparing without SQL"
                    Left (e :: ADBC.AdbcException) ->
                        assertEqual "prepare no SQL" ADBC.StatusInvalidState (ADBC.adbcStatus e)

                -- ExecuteSchema without query fails with StatusInvalidState
                schemaNoSql <- try (ADBC.executeSchema stmt (\_ -> pure ()))
                case schemaNoSql of
                    Right () -> assertFailure "expected InvalidState executeSchema without SQL"
                    Left (e :: ADBC.AdbcException) ->
                        assertEqual "executeSchema no SQL" ADBC.StatusInvalidState (ADBC.adbcStatus e)

                -- Set SQL, prepare, getParameterSchema, executeSchema
                ADBC.setSqlQuery stmt "SELECT id, name FROM mock WHERE id = ?"
                ADBC.prepare stmt
                ADBC.getParameterSchema stmt $ \schemaPtr ->
                    assertBool "getParameterSchema non-null" (schemaPtr /= nullPtr)
                ADBC.executeSchema stmt $ \schemaPtr ->
                    assertBool "executeSchema non-null" (schemaPtr /= nullPtr)
                ADBC.cancelStatement stmt

testStatementExecuteAndErrors :: FilePath -> Test
testStatementExecuteAndErrors driverSo = TestCase $ do
    let drv =
            ADBC.driverSpec (ADBC.DriverSharedLibrary driverSo) [("id_offset", "10")]
    ADBC.withDatabase drv $ \db ->
        ADBC.withConnection db ADBC.defaultConnectionConfig $ \conn ->
            ADBC.withStatement conn $ \stmt -> do
                -- Normal query
                ADBC.setSqlQuery stmt "SELECT id, name FROM mock"
                ADBC.executeQuery stmt $ \streamPtr rows -> do
                    assertBool "non-null ArrowArrayStream" (streamPtr /= nullPtr)
                    assertEqual "rows affected" (ADBC.RowsAffected 2) rows

                -- Multi-batch query
                ADBC.setSqlQuery stmt "MULTI_BATCH"
                ADBC.executeQuery stmt $ \streamPtr rows -> do
                    assertBool "non-null ArrowArrayStream" (streamPtr /= nullPtr)
                    assertEqual "multi-batch rows" (ADBC.RowsAffected 6) rows

                -- Unknown rows affected (-1 -> RowsAffectedUnknown)
                ADBC.setSqlQuery stmt "ROWS_UNKNOWN"
                ADBC.executeQuery stmt $ \_ rows ->
                    assertEqual "unknown rows in query" ADBC.RowsAffectedUnknown rows
                uRows <- ADBC.executeUpdate stmt
                assertEqual "unknown rows in update" ADBC.RowsAffectedUnknown uRows

                -- Normal update
                ADBC.setSqlQuery stmt "UPDATE mock SET id = 1"
                n <- ADBC.executeUpdate stmt
                assertEqual "update rows affected" (ADBC.RowsAffected 3) n

                -- Query error with SQLSTATE and vendor code
                ADBC.setSqlQuery stmt "ERROR"
                res <- try (ADBC.executeUpdate stmt)
                case res of
                    Right _ -> assertFailure "expected AdbcException"
                    Left (e :: ADBC.AdbcException) -> do
                        assertEqual "status" ADBC.StatusInvalidArgument (ADBC.adbcStatus e)
                        assertEqual "vendor" 1064 (ADBC.adbcVendorCode e)
                        assertEqual "sqlstate" (Just (ADBC.SqlState "42000")) (ADBC.adbcSqlState e)

testStatementOptionsAndClose :: FilePath -> Test
testStatementOptionsAndClose driverSo = TestCase $ do
    let drv = ADBC.driverSpec (ADBC.DriverSharedLibrary driverSo) []
    escapedStmt <-
        ADBC.withDatabase drv $ \db ->
            ADBC.withConnection db ADBC.defaultConnectionConfig $ \conn ->
                ADBC.withStatement conn $ \stmt -> do
                    ADBC.setStatementOption
                        stmt
                        (ADBC.StmtTargetTable (ADBC.TableRef (Just "cat") (Just "sch") "tbl"))
                    ADBC.setStatementOption stmt (ADBC.StmtIngestMode ADBC.IngestCreateAppend)
                    ADBC.setStatementOption stmt (ADBC.StmtTemporary True)
                    ADBC.setStatementOption stmt (ADBC.StmtRawOption "custom.key" "custom.val")

                    assertEqual "target_catalog" "cat" =<< ADBC.getOptionString stmt "adbc.ingest.target_catalog"
                    assertEqual "target_db_schema" "sch" =<< ADBC.getOptionString stmt "adbc.ingest.target_db_schema"
                    assertEqual "target_table" "tbl" =<< ADBC.getOptionString stmt "adbc.ingest.target_table"
                    assertEqual "ingest_mode" "adbc.ingest.mode.create_append" =<< ADBC.getOptionString stmt "adbc.ingest.mode"
                    assertEqual "temporary" "true" =<< ADBC.getOptionString stmt "adbc.ingest.temporary"
                    assertEqual "raw_option" "custom.val" =<< ADBC.getOptionString stmt "custom.key"
                    pure stmt
    -- Escaped statement fails with StatusInvalidState
    res <- try (ADBC.setSqlQuery escapedStmt "SELECT 1")
    case res of
        Right () -> assertFailure "expected StatusInvalidState on closed statement"
        Left (e :: ADBC.AdbcException) ->
            assertEqual "closed statement" ADBC.StatusInvalidState (ADBC.adbcStatus e)

testCoreEnumRoundTrips :: Test
testCoreEnumRoundTrips = TestCase $ do
    forM_ [0 .. 14] $ \code ->
        assertEqual ("status round-trip " ++ show code) code (ADBC.fromAdbcStatus (ADBC.toAdbcStatus code))
    assertEqual "unknown status preserved" (ADBC.StatusOther 99) (ADBC.toAdbcStatus 99)
    assertEqual "unknown status code" 99 (ADBC.fromAdbcStatus (ADBC.StatusOther 99))

    forM_ [0, 1, 2, 3, 4, 5, 6, 100, 101, 102, 103, 10000] $ \code ->
        assertEqual ("infoCode round-trip " ++ show code) code (ADBC.infoCodeToWord32 (ADBC.word32ToInfoCode code))

    -- Non-printable SQLSTATE bytes are sanitized in Show (matching Rust error.rs)
    let badSqlStateErr =
            ADBC.AdbcException
                { ADBC.adbcStatus = ADBC.StatusInternal
                , ADBC.adbcMessage = "bad state"
                , ADBC.adbcVendorCode = 0
                , ADBC.adbcSqlState = Just (ADBC.SqlState "HV\1\2\3")
                , ADBC.adbcDetails = []
                }
    assertBool
        "non-printable SQLSTATE replaced with U+FFFD"
        ("HV\xFFFD\xFFFD\xFFFD" `T.isInfixOf` T.pack (show badSqlStateErr))

testDriverSpecRedactionAndValidation :: Test
testDriverSpecRedactionAndValidation = TestCase $ do
    let secret = "SENTINEL_OPT_SECRET_999"
        specStr = show (ADBC.driverSpec (ADBC.DriverSlug "demo") [("password", secret)])
    assertBool "DriverSpec option values redacted" (not (secret `T.isInfixOf` T.pack specStr))

    -- Pre-FFI validation rejects empty slug and embedded NUL before loading any driver
    resEmpty <- try (ADBC.openDatabase (ADBC.driverSpec (ADBC.DriverSlug "   ") []))
    case resEmpty of
        Right db -> ADBC.closeDatabase db >> assertFailure "expected empty slug validation failure"
        Left (e :: ADBC.AdbcException) ->
            assertEqual "InvalidArgument on empty slug" ADBC.StatusInvalidArgument (ADBC.adbcStatus e)

    resNul <- try (ADBC.openDatabase (ADBC.driverSpec (ADBC.DriverSlug "demo") [("k", "bad\0val")]))
    case resNul of
        Right db -> ADBC.closeDatabase db >> assertFailure "expected NUL validation failure"
        Left (e :: ADBC.AdbcException) ->
            assertEqual "InvalidArgument on NUL option" ADBC.StatusInvalidArgument (ADBC.adbcStatus e)

testDeferredDatabaseClose :: FilePath -> Test
testDeferredDatabaseClose driverSo = TestCase $ do
    let spec = ADBC.driverSpec (ADBC.DriverSharedLibrary driverSo) []
    db <- ADBC.openDatabase spec
    conn <- ADBC.openConnection db ADBC.defaultConnectionConfig
    -- Close database while connection is still open: must defer teardown & dlclose
    ADBC.closeDatabase db
    -- New connections on closed database are rejected
    resNew <- try (ADBC.openConnection db ADBC.defaultConnectionConfig)
    case resNew of
        Right c2 -> ADBC.closeConnection c2 >> assertFailure "expected StatusInvalidState"
        Left (e :: ADBC.AdbcException) ->
            assertEqual "closed db rejects new connections" ADBC.StatusInvalidState (ADBC.adbcStatus e)
    -- Existing connection remains safe and usable until closed
    ADBC.withStatement conn $ \stmt -> do
        ADBC.setSqlQuery stmt "SELECT id, name FROM mock"
        ADBC.executeQuery stmt $ \streamPtr _ -> do
            s <- ADBC.inspectArrowStream streamPtr
            assertEqual "query succeeds after deferred db close" (Right (ADBC.StreamSummary 2 1 2)) s
    -- Closing the last connection finishes native teardown cleanly
    ADBC.closeConnection conn

testConnGetOptionWhileActive :: FilePath -> Test
testConnGetOptionWhileActive driverSo = TestCase $ do
    let spec = ADBC.driverSpec (ADBC.DriverSharedLibrary driverSo) []
    ADBC.withDatabase spec $ \db ->
        ADBC.withConnection db ADBC.defaultConnectionConfig $ \conn -> do
            ADBC.setOption conn "adbc.test.flag" (ADBC.OptionString "yes")
            ADBC.withStatement conn $ \_stmt -> do
                -- Per adbc.h, ConnectionGetOption* is thread-safe and must not throw ConnectionBusy
                v <- ADBC.getOptionString conn "adbc.test.flag"
                assertEqual "getOptionString succeeds while statement active" "yes" v

testArrowStreamInspection :: FilePath -> Test
testArrowStreamInspection driverSo = TestCase $ do
    let spec = ADBC.driverSpec (ADBC.DriverSharedLibrary driverSo) []
    ADBC.withDatabase spec $ \db ->
        ADBC.withConnection db ADBC.defaultConnectionConfig $ \conn ->
            ADBC.withStatement conn $ \stmt -> do
                ADBC.setSqlQuery stmt "MULTI_BATCH"
                ADBC.executeQuery stmt $ \streamPtr _ -> do
                    s <- ADBC.inspectArrowStream streamPtr
                    assertEqual "3 batches of 2 rows" (Right (ADBC.StreamSummary 2 3 6)) s

testExtendedAdbc11Surface :: FilePath -> Test
testExtendedAdbc11Surface driverSo = TestCase $ do
    -- DriverSlug path traversal rejected before FFI
    assertBool
        "DriverSlug with .. rejected"
        (either (const True) (const False) (ADBC.validateDriverSpec (ADBC.driverSpec (ADBC.DriverSlug "../evil") [])))
    assertBool
        "DriverSlug with / rejected"
        (either (const True) (const False) (ADBC.validateDriverSpec (ADBC.driverSpec (ADBC.DriverSlug "a/b") [])))

    -- StatisticKey enum round-trips
    forM_ [0 .. 6] $ \k ->
        assertEqual ("StatisticKey " ++ show k) k (ADBC.statisticKeyToInt16 (ADBC.int16ToStatisticKey k))
    assertEqual "StatisticRowCount name" (Just "adbc.statistic.row_count") (ADBC.statisticKeyName ADBC.StatisticRowCount)

    -- Pre-init typed Database options & pre-init custom ConnectionConfig options
    let spec =
            (ADBC.driverSpec (ADBC.DriverSharedLibrary driverSo) [])
                { ADBC.driverTypedOptions =
                    [ ("pre_db_int", ADBC.OptionInt 12345)
                    , ("pre_db_bytes", ADBC.OptionBytes BS.empty)
                    ]
                }
        connCfg =
            ADBC.defaultConnectionConfig
                { ADBC.connOptions = [("pre_conn_str", ADBC.OptionString "tls-ok")]
                }
    ADBC.withDatabase spec $ \db -> do
        preDbInt <- ADBC.getOptionInt db "pre_db_int"
        assertEqual "pre-init typed DB option" 12345 preDbInt
        ADBC.withConnection db connCfg $ \conn -> do
            preConnStr <- ADBC.getOptionString conn "pre_conn_str"
            assertEqual "pre-init custom conn option" "tls-ok" preConnStr

            -- Happy-path getStatistics & getStatisticNames
            ADBC.getStatistics conn Nothing Nothing Nothing True $ \streamPtr -> do
                s <- ADBC.inspectArrowStream streamPtr
                assertEqual "getStatistics returns 1 batch of 2 rows" (Right (ADBC.StreamSummary 2 1 2)) s

            ADBC.getStatisticNames conn $ \streamPtr -> do
                s <- ADBC.inspectArrowStream streamPtr
                assertEqual "getStatisticNames returns empty stream" (Right (ADBC.StreamSummary 2 0 0)) s

            -- Happy-path readPartition (non-empty and empty ByteString)
            ADBC.readPartition conn "part0" $ \streamPtr -> do
                s <- ADBC.inspectArrowStream streamPtr
                assertEqual "readPartition streams 2 rows" (Right (ADBC.StreamSummary 2 1 2)) s
            ADBC.readPartition conn BS.empty $ \streamPtr -> do
                s <- ADBC.inspectArrowStream streamPtr
                assertEqual "readPartition empty bytes" (Right (ADBC.StreamSummary 2 1 2)) s

            ADBC.withStatement conn $ \stmt -> do
                -- Happy-path setSubstraitPlan (non-empty and empty ByteString)
                ADBC.setSubstraitPlan stmt "plan-bytes"
                ADBC.setSubstraitPlan stmt BS.empty

                -- Happy-path executePartitions (2 partitions)
                ADBC.setSqlQuery stmt "SELECT id, name FROM mock"
                ADBC.executePartitions stmt $ \schemaPtr parts rows -> do
                    assertBool "non-null schema" (schemaPtr /= nullPtr)
                    assertEqual "2 partitions" ["part0", "part1"] parts
                    assertEqual "4 rows affected" (ADBC.RowsAffected 4) rows

                -- 0-partition executePartitions (regression test for CSize 0 - 1 underflow!)
                ADBC.setSqlQuery stmt "ZERO_PARTITIONS"
                ADBC.executePartitions stmt $ \_ parts rows -> do
                    assertEqual "0 partitions" [] parts
                    assertEqual "0 rows affected" (ADBC.RowsAffected 0) rows

                -- Statement GetOption* inside executeQuery callback (no deadlock!)
                ADBC.setOption stmt "adbc.statement.exec.progress" (ADBC.OptionDouble 0.75)
                ADBC.setSqlQuery stmt "SELECT id, name FROM mock"
                ADBC.executeQuery stmt $ \streamPtr _ -> do
                    prog <- ADBC.getOptionDouble stmt "adbc.statement.exec.progress"
                    assertEqual "progress polled inside executeQuery" 0.75 prog
                    -- Non-NULL AdbcError with ADBC_STATUS_OK must return Nothing
                    mErr <- ADBC.errorFromArrayStream conn streamPtr
                    assertEqual "no stream error when status == OK" Nothing mErr

                -- Mid-stream error populates errorFromArrayStream with status/sqlstate/vendor_code
                ADBC.setSqlQuery stmt "MID_STREAM_ERROR"
                ADBC.executeQuery stmt $ \streamPtr _ -> do
                    res <- ADBC.inspectArrowStream streamPtr
                    assertEqual "mid-stream EIO" (Left 5) res
                    mErr <- ADBC.errorFromArrayStream conn streamPtr
                    case mErr of
                        Nothing -> assertFailure "expected Just AdbcException after mid-stream failure"
                        Just e -> do
                            assertEqual "stream error status" ADBC.StatusIO (ADBC.adbcStatus e)
                            assertEqual "stream error vendor_code" 77 (ADBC.adbcVendorCode e)
                            assertEqual "stream error sqlstate" (Just (ADBC.SqlState "08006")) (ADBC.adbcSqlState e)
                            assertBool
                                "stream error message"
                                ("mid-stream" `T.isInfixOf` ADBC.adbcMessage e)
