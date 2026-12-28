{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

-- | High-level, strongly-typed, exception-safe Haskell bindings to
-- Apache Arrow ADBC 1.0/1.1.
--
-- Loads any ADBC-compliant driver shared library (BigQuery, PostgreSQL,
-- Snowflake, SQLite, DuckDB, Flight SQL, etc.) dynamically at runtime with
-- zero C++ or system-header build dependencies, and exposes Arrow C Data /
-- Stream Interface pointers for zero-copy integration.
--
-- === Quickstart
--
-- @
-- {\-# LANGUAGE OverloadedStrings #-\}
--
-- import qualified Database.ADBC as ADBC
--
-- main :: IO ()
-- main = do
--     let spec = ADBC.driverSpec (ADBC.DriverSlug \"sqlite\") [(\"uri\", \":memory:\")]
--     ADBC.withDatabase spec $ \\db ->
--         ADBC.withConnection db ADBC.defaultConnectionConfig $ \\conn ->
--             ADBC.withStatement conn $ \\stmt -> do
--                 ADBC.setSqlQuery stmt \"SELECT 42 AS answer\"
--                 ADBC.executeQuery stmt $ \\streamPtr _rowsAffected -> do
--                     summary <- ADBC.inspectArrowStream streamPtr
--                     print summary
-- @
module Database.ADBC (
    -- * Driver Specification & Discovery
    DriverSource (..),
    DriverSpec (..),
    driverSpec,
    validateDriverSpec,
    LoadFlags (..),
    defaultLoadFlags,

    -- * Connection, Table, Metadata, & Execution Types
    AdbcVersion (..),
    AdbcStatus (..),
    toAdbcStatus,
    fromAdbcStatus,
    SqlState (..),
    AdbcException (..),
    ConnectionStateError (..),
    ConnectionConfig (..),
    IsolationLevel (..),
    defaultConnectionConfig,
    InfoCode (..),
    infoCodeToWord32,
    word32ToInfoCode,
    StatisticKey (..),
    statisticKeyToInt16,
    int16ToStatisticKey,
    statisticKeyName,
    ObjectDepth (..),
    TableRef (..),
    tableRef,
    IngestMode (..),
    RowsAffected (..),
    StatementOption (..),
    StreamSummary (..),
    inspectArrowStream,

    -- * Typed ADBC 1.1 Options (Rust @Optionable@ / Go unified dispatch)
    OptionValue (..),
    Optionable (..),

    -- * Database
    Database,
    openDatabase,
    openDatabaseWithFlags,
    closeDatabase,
    withDatabase,
    withDatabaseWithFlags,
    databaseDriverVersion,

    -- * Connection
    Connection,
    openConnection,
    closeConnection,
    withConnection,
    commit,
    rollback,
    getInfo,
    getObjects,
    getTableSchema,
    getTableTypes,
    getStatistics,
    getStatisticNames,
    readPartition,
    errorFromArrayStream,
    cancelConnection,

    -- * Statement
    Statement,
    withStatement,
    setSqlQuery,
    setSubstraitPlan,
    setStatementOption,
    prepare,
    getParameterSchema,
    bindBatch,
    bindStream,
    executeQuery,
    executeUpdate,
    executeSchema,
    executePartitions,
    cancelStatement,
    ingestStream,

    -- * Arrow C Interface phantom tags (re-exported from 'Database.ADBC.FFI')
    FFI.ArrowSchema,
    FFI.ArrowArray,
    FFI.ArrowArrayStream,
) where

import Control.Concurrent.MVar (
    MVar,
    modifyMVar,
    newEmptyMVar,
    newMVar,
    putMVar,
    takeMVar,
    tryTakeMVar,
    withMVar,
 )
import Control.Exception (Exception, bracket, finally, mask, mask_, onException, throwIO, try)
import Control.Monad (forM, forM_, void, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BSU
import Data.Char (ord)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Int (Int16, Int32, Int64)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import Data.Word (Word32, Word8)
import Foreign (
    Ptr,
    alloca,
    allocaBytes,
    castPtr,
    nullPtr,
    peek,
    poke,
    withArray,
    withArray0,
 )
import Foreign.C.String (CString)
import Foreign.C.Types (CDouble (..), CInt (..), CSize (..))
import System.IO.Unsafe (unsafePerformIO)

import Database.ADBC.Driver (
    DriverSource (..),
    DriverSpec (..),
    OptionValue (..),
    driverSpec,
    validateDriverSpec,
 )
import Database.ADBC.DriverResolve (
    LoadFlags (..),
    ResolvedDriver (..),
    defaultLoadFlags,
    resolveDriverWithFlags,
 )
import qualified Database.ADBC.FFI as FFI

-- * Core Domain Types

-- | Negotiated ADBC C ABI revision.
data AdbcVersion
    = AdbcV1_0_0
    | AdbcV1_1_0
    deriving (Eq, Ord, Show)

-- | ADBC status codes defined in @adbc.h@.
data AdbcStatus
    = StatusOk
    | StatusUnknown
    | StatusNotImplemented
    | StatusNotFound
    | StatusAlreadyExists
    | StatusInvalidArgument
    | StatusInvalidState
    | StatusInvalidData
    | StatusIntegrity
    | StatusInternal
    | StatusIO
    | StatusCancelled
    | StatusTimeout
    | StatusUnauthenticated
    | StatusUnauthorized
    | StatusOther !FFI.AdbcStatusCode
    deriving (Eq, Show)

-- | Convert a raw C @AdbcStatusCode@ to 'AdbcStatus'.
toAdbcStatus :: FFI.AdbcStatusCode -> AdbcStatus
toAdbcStatus 0 = StatusOk
toAdbcStatus 1 = StatusUnknown
toAdbcStatus 2 = StatusNotImplemented
toAdbcStatus 3 = StatusNotFound
toAdbcStatus 4 = StatusAlreadyExists
toAdbcStatus 5 = StatusInvalidArgument
toAdbcStatus 6 = StatusInvalidState
toAdbcStatus 7 = StatusInvalidData
toAdbcStatus 8 = StatusIntegrity
toAdbcStatus 9 = StatusInternal
toAdbcStatus 10 = StatusIO
toAdbcStatus 11 = StatusCancelled
toAdbcStatus 12 = StatusTimeout
toAdbcStatus 13 = StatusUnauthenticated
toAdbcStatus 14 = StatusUnauthorized
toAdbcStatus n = StatusOther n

-- | Convert an 'AdbcStatus' back to its raw C @AdbcStatusCode@.
fromAdbcStatus :: AdbcStatus -> FFI.AdbcStatusCode
fromAdbcStatus StatusOk = 0
fromAdbcStatus StatusUnknown = 1
fromAdbcStatus StatusNotImplemented = 2
fromAdbcStatus StatusNotFound = 3
fromAdbcStatus StatusAlreadyExists = 4
fromAdbcStatus StatusInvalidArgument = 5
fromAdbcStatus StatusInvalidState = 6
fromAdbcStatus StatusInvalidData = 7
fromAdbcStatus StatusIntegrity = 8
fromAdbcStatus StatusInternal = 9
fromAdbcStatus StatusIO = 10
fromAdbcStatus StatusCancelled = 11
fromAdbcStatus StatusTimeout = 12
fromAdbcStatus StatusUnauthenticated = 13
fromAdbcStatus StatusUnauthorized = 14
fromAdbcStatus (StatusOther n) = n

-- | Standard 5-character SQLSTATE code returned by a database driver.
newtype SqlState = SqlState {unSqlState :: Text}
    deriving (Eq, Ord, Show)

-- | Exception raised when an ADBC C API call returns a non-OK status.
data AdbcException = AdbcException
    { adbcStatus :: !AdbcStatus
    , adbcMessage :: !Text
    , adbcVendorCode :: !Int32
    , adbcSqlState :: !(Maybe SqlState)
    , adbcDetails :: ![(Text, ByteString)]
    -- ^ Structured ADBC 1.1 error details (empty for ADBC 1.0 drivers).
    }
    deriving (Eq)

instance Show AdbcException where
    show e =
        "AdbcException ("
            ++ show (adbcStatus e)
            ++ "): "
            ++ T.unpack (adbcMessage e)
            ++ maybe "" (\(SqlState s) -> " [SQLSTATE " ++ sanitizeSqlState s ++ "]") (adbcSqlState e)
      where
        sanitizeSqlState =
            map (\c -> if ord c >= 32 && ord c <= 126 then c else '\xFFFD') . T.unpack

instance Exception AdbcException

-- | Lifecycle errors raised when a t'Connection' is used while closed or busy.
--
-- ADBC connections allow one active statement at a time. A concurrent or
-- reentrant call (for example, issuing a query from inside a streaming
-- callback on the same connection) fails immediately with 'ConnectionBusy'
-- instead of deadlocking.
data ConnectionStateError
    = ConnectionBusy
    | ConnectionClosed
    deriving (Eq)

instance Show ConnectionStateError where
    show ConnectionBusy =
        "ADBC connection is busy (concurrent or reentrant operation on the same connection)"
    show ConnectionClosed =
        "ADBC connection is closed"

instance Exception ConnectionStateError

-- | Standard ADBC transaction isolation levels (@adbc.connection.transaction.isolation_level@).
data IsolationLevel
    = IsolationDefault
    | IsolationReadUncommitted
    | IsolationReadCommitted
    | IsolationRepeatableRead
    | IsolationSnapshot
    | IsolationLinearizable
    | IsolationSerializable
    deriving (Eq, Show)

encodeIsolationLevel :: IsolationLevel -> Text
encodeIsolationLevel IsolationDefault = "adbc.connection.transaction.isolation.default"
encodeIsolationLevel IsolationReadUncommitted = "adbc.connection.transaction.isolation.read_uncommitted"
encodeIsolationLevel IsolationReadCommitted = "adbc.connection.transaction.isolation.read_committed"
encodeIsolationLevel IsolationRepeatableRead = "adbc.connection.transaction.isolation.repeatable_read"
encodeIsolationLevel IsolationSnapshot = "adbc.connection.transaction.isolation.snapshot"
encodeIsolationLevel IsolationLinearizable = "adbc.connection.transaction.isolation.linearizable"
encodeIsolationLevel IsolationSerializable = "adbc.connection.transaction.isolation.serializable"

-- | Typed connection options passed to @AdbcConnectionSetOption@ before
-- @AdbcConnectionInit@. 'Show' redacts values in 'connOptions'.
data ConnectionConfig = ConnectionConfig
    { connReadOnly :: !Bool
    , connAutoCommit :: !(Maybe Bool)
    , connIsolationLevel :: !(Maybe IsolationLevel)
    , connCurrentCatalog :: !(Maybe Text)
    , connCurrentDbSchema :: !(Maybe Text)
    , connOptions :: ![(Text, OptionValue)]
    -- ^ Custom typed pre-@AdbcConnectionInit@ driver-specific options.
    }
    deriving (Eq)

instance Show ConnectionConfig where
    show cfg =
        "ConnectionConfig {connReadOnly = "
            ++ show (connReadOnly cfg)
            ++ ", connAutoCommit = "
            ++ show (connAutoCommit cfg)
            ++ ", connIsolationLevel = "
            ++ show (connIsolationLevel cfg)
            ++ ", connCurrentCatalog = "
            ++ show (connCurrentCatalog cfg)
            ++ ", connCurrentDbSchema = "
            ++ show (connCurrentDbSchema cfg)
            ++ ", connOptions = "
            ++ show [(k, "<redacted>" :: Text) | (k, _) <- connOptions cfg]
            ++ "}"

-- | Default connection configuration (driver defaults, read-write).
defaultConnectionConfig :: ConnectionConfig
defaultConnectionConfig =
    ConnectionConfig
        { connReadOnly = False
        , connAutoCommit = Nothing
        , connIsolationLevel = Nothing
        , connCurrentCatalog = Nothing
        , connCurrentDbSchema = Nothing
        , connOptions = []
        }

encodeConnectionConfig :: ConnectionConfig -> [(Text, Text)]
encodeConnectionConfig cfg =
    catMaybes
        [ if connReadOnly cfg
            then Just ("adbc.connection.readonly", "true")
            else Nothing
        , ("adbc.connection.autocommit",) . encodeBool <$> connAutoCommit cfg
        , ("adbc.connection.transaction.isolation_level",) . encodeIsolationLevel
            <$> connIsolationLevel cfg
        , ("adbc.connection.catalog",) <$> connCurrentCatalog cfg
        , ("adbc.connection.db_schema",) <$> connCurrentDbSchema cfg
        ]
  where
    encodeBool True = "true"
    encodeBool False = "false"

-- | Standard ADBC metadata info codes for 'getInfo' (per @adbc.h@).
data InfoCode
    = InfoVendorName
    | InfoVendorVersion
    | InfoVendorArrowVersion
    | InfoVendorSql
    | InfoVendorSubstrait
    | InfoVendorSubstraitMinVersion
    | InfoVendorSubstraitMaxVersion
    | InfoDriverName
    | InfoDriverVersion
    | InfoDriverArrowVersion
    | InfoDriverAdbcVersion
    | InfoOther !Word32
    deriving (Eq, Ord, Show)

-- | Convert an 'InfoCode' to its raw ADBC @uint32_t@ code.
infoCodeToWord32 :: InfoCode -> Word32
infoCodeToWord32 InfoVendorName = 0
infoCodeToWord32 InfoVendorVersion = 1
infoCodeToWord32 InfoVendorArrowVersion = 2
infoCodeToWord32 InfoVendorSql = 3
infoCodeToWord32 InfoVendorSubstrait = 4
infoCodeToWord32 InfoVendorSubstraitMinVersion = 5
infoCodeToWord32 InfoVendorSubstraitMaxVersion = 6
infoCodeToWord32 InfoDriverName = 100
infoCodeToWord32 InfoDriverVersion = 101
infoCodeToWord32 InfoDriverArrowVersion = 102
infoCodeToWord32 InfoDriverAdbcVersion = 103
infoCodeToWord32 (InfoOther code) = code

-- | Convert a raw ADBC @uint32_t@ info code to an 'InfoCode'.
word32ToInfoCode :: Word32 -> InfoCode
word32ToInfoCode 0 = InfoVendorName
word32ToInfoCode 1 = InfoVendorVersion
word32ToInfoCode 2 = InfoVendorArrowVersion
word32ToInfoCode 3 = InfoVendorSql
word32ToInfoCode 4 = InfoVendorSubstrait
word32ToInfoCode 5 = InfoVendorSubstraitMinVersion
word32ToInfoCode 6 = InfoVendorSubstraitMaxVersion
word32ToInfoCode 100 = InfoDriverName
word32ToInfoCode 101 = InfoDriverVersion
word32ToInfoCode 102 = InfoDriverArrowVersion
word32ToInfoCode 103 = InfoDriverAdbcVersion
word32ToInfoCode n = InfoOther n

-- | Standard ADBC 1.1 table/column statistic keys (per @adbc.h@).
data StatisticKey
    = StatisticAverageByteWidth
    | StatisticDistinctCount
    | StatisticMaxByteWidth
    | StatisticMaxValue
    | StatisticMinValue
    | StatisticNullCount
    | StatisticRowCount
    | StatisticOther !Int16
    deriving (Eq, Ord, Show)

-- | Convert a 'StatisticKey' to its raw ADBC 1.1 @int16_t@ key.
statisticKeyToInt16 :: StatisticKey -> Int16
statisticKeyToInt16 StatisticAverageByteWidth = 0
statisticKeyToInt16 StatisticDistinctCount = 1
statisticKeyToInt16 StatisticMaxByteWidth = 2
statisticKeyToInt16 StatisticMaxValue = 3
statisticKeyToInt16 StatisticMinValue = 4
statisticKeyToInt16 StatisticNullCount = 5
statisticKeyToInt16 StatisticRowCount = 6
statisticKeyToInt16 (StatisticOther k) = k

-- | Convert a raw ADBC 1.1 @int16_t@ statistic key to a 'StatisticKey'.
int16ToStatisticKey :: Int16 -> StatisticKey
int16ToStatisticKey 0 = StatisticAverageByteWidth
int16ToStatisticKey 1 = StatisticDistinctCount
int16ToStatisticKey 2 = StatisticMaxByteWidth
int16ToStatisticKey 3 = StatisticMaxValue
int16ToStatisticKey 4 = StatisticMinValue
int16ToStatisticKey 5 = StatisticNullCount
int16ToStatisticKey 6 = StatisticRowCount
int16ToStatisticKey k = StatisticOther k

-- | Canonical @adbc.statistic.*@ name for predefined ADBC 1.1 statistic keys.
statisticKeyName :: StatisticKey -> Maybe Text
statisticKeyName StatisticAverageByteWidth = Just "adbc.statistic.byte_width"
statisticKeyName StatisticDistinctCount = Just "adbc.statistic.distinct_count"
statisticKeyName StatisticMaxByteWidth = Just "adbc.statistic.max_byte_width"
statisticKeyName StatisticMaxValue = Just "adbc.statistic.max_value"
statisticKeyName StatisticMinValue = Just "adbc.statistic.min_value"
statisticKeyName StatisticNullCount = Just "adbc.statistic.null_count"
statisticKeyName StatisticRowCount = Just "adbc.statistic.row_count"
statisticKeyName (StatisticOther _) = Nothing

-- | Hierarchy depth for 'getObjects' (per @adbc.h@).
data ObjectDepth
    = ObjectDepthAll
    | ObjectDepthCatalogs
    | ObjectDepthSchemas
    | ObjectDepthTables
    | ObjectDepthColumns
    deriving (Eq, Show)

objectDepthToCInt :: ObjectDepth -> CInt
objectDepthToCInt ObjectDepthAll = 0
objectDepthToCInt ObjectDepthCatalogs = 1
objectDepthToCInt ObjectDepthSchemas = 2
objectDepthToCInt ObjectDepthTables = 3
objectDepthToCInt ObjectDepthColumns = 0

-- | Structured reference to a table (avoids positional catalog/schema/table mix-ups).
data TableRef = TableRef
    { tableCatalog :: !(Maybe Text)
    , tableSchema :: !(Maybe Text)
    , tableName :: !Text
    }
    deriving (Eq, Show)

-- | Unqualified table reference.
tableRef :: Text -> TableRef
tableRef name = TableRef Nothing Nothing name

-- | Bulk ingestion mode for 'ingestStream' (@adbc.ingest.mode@).
data IngestMode
    = IngestCreate
    | IngestAppend
    | IngestReplace
    | IngestCreateAppend
    deriving (Eq, Show)

ingestModeOption :: IngestMode -> Text
ingestModeOption IngestCreate = "adbc.ingest.mode.create"
ingestModeOption IngestAppend = "adbc.ingest.mode.append"
ingestModeOption IngestReplace = "adbc.ingest.mode.replace"
ingestModeOption IngestCreateAppend = "adbc.ingest.mode.create_append"

-- | Row count reported by a driver after executing a statement.
data RowsAffected
    = RowsAffected !Int64
    | RowsAffectedUnknown
    deriving (Eq, Show)

-- | Typed statement options (with an explicit escape hatch for driver-specific options).
data StatementOption
    = StmtTargetTable !TableRef
    | StmtIngestMode !IngestMode
    | StmtTemporary !Bool
    | StmtRawOption !Text !Text
    deriving (Eq, Show)

encodeStatementOption :: StatementOption -> [(Text, Text)]
encodeStatementOption (StmtTargetTable ref) =
    catMaybes
        [ ("adbc.ingest.target_catalog",) <$> tableCatalog ref
        , ("adbc.ingest.target_db_schema",) <$> tableSchema ref
        ]
        ++ [("adbc.ingest.target_table", tableName ref)]
encodeStatementOption (StmtIngestMode mode) =
    [("adbc.ingest.mode", ingestModeOption mode)]
encodeStatementOption (StmtTemporary flag) =
    [("adbc.ingest.temporary", if flag then "true" else "false")]
encodeStatementOption (StmtRawOption k v) = [(k, v)]

-- | Uniform interface for getting and setting typed ADBC 1.0/1.1 options
-- on t'Database', t'Connection', and t'Statement' handles (mirrors Rust @Optionable@).
class Optionable h where
    setOption :: h -> Text -> OptionValue -> IO ()
    getOptionString :: h -> Text -> IO Text
    getOptionBytes :: h -> Text -> IO ByteString
    getOptionInt :: h -> Text -> IO Int64
    getOptionDouble :: h -> Text -> IO Double

-- * Handle Lifecycle Gate (Eliminates TOCTOU Races on Thread-Safe Calls)

data GateState = GateState
    { gateClosing :: !Bool
    , gateInFlight :: !Int
    , gateDrainWaiters :: ![MVar ()]
    }

newtype HandleGate = HandleGate (MVar GateState)

newHandleGate :: IO HandleGate
newHandleGate = HandleGate <$> newMVar (GateState False 0 [])

-- | Execute a thread-safe operation (e.g. @GetOption*@, @Cancel@) while
-- holding an in-flight lease on the handle so teardown cannot free or
-- @dlclose@ the driver underneath it.
withGate :: HandleGate -> IO a -> IO a -> IO a
withGate (HandleGate mv) onClosed action =
    mask $ \restore -> do
        entered <- modifyMVar mv $ \st ->
            if gateClosing st
                then pure (st, False)
                else pure (st{gateInFlight = gateInFlight st + 1}, True)
        if not entered
            then onClosed
            else
                restore action
                    `finally` mask_
                        ( modifyMVar mv $ \st -> do
                            let n = max 0 (gateInFlight st - 1)
                            if gateClosing st && n == 0
                                then do
                                    forM_ (gateDrainWaiters st) (`putMVar` ())
                                    pure (st{gateInFlight = 0, gateDrainWaiters = []}, ())
                                else pure (st{gateInFlight = n}, ())
                        )

-- | Mark the handle as closing and wait for all in-flight thread-safe calls
-- to finish before returning @True@. Returns @False@ if already closing.
closeGate :: HandleGate -> IO Bool
closeGate (HandleGate mv) = do
    res <- modifyMVar mv $ \st ->
        if gateClosing st
            then pure (st, Nothing)
            else
                if gateInFlight st == 0
                    then pure (st{gateClosing = True}, Just Nothing)
                    else do
                        waiter <- newEmptyMVar
                        pure
                            ( st
                                { gateClosing = True
                                , gateDrainWaiters = waiter : gateDrainWaiters st
                                }
                            , Just (Just waiter)
                            )
    case res of
        Nothing -> pure False
        Just Nothing -> pure True
        Just (Just waiter) -> takeMVar waiter >> pure True

-- * Handle Types

-- | An initialized ADBC database and its loaded driver.
-- Tracks active child t'Connection' handles so 'closeDatabase' defers native
-- teardown and @dlclose@ until the last child connection closes.
data Database = Database
    { dbDriver :: !(Ptr FFI.AdbcDriverHandle)
    , dbHandle :: !(Ptr FFI.AdbcDatabaseHandle)
    , dbVersion :: !AdbcVersion
    , dbLock :: !(MVar ())
    , dbClosed :: !(IORef Bool)
    , dbReleased :: !(IORef Bool)
    , dbActiveConns :: !(IORef Int)
    }

-- | A thread-safe ADBC connection belonging to a t'Database'.
data Connection = Connection
    { connDb :: !Database
    , connHandle :: !(Ptr FFI.AdbcConnectionHandle)
    , connLock :: !(MVar ())
    , connGate :: !HandleGate
    , connClosed :: !(IORef Bool)
    }

-- | A thread-safe ADBC statement bound to a t'Connection'.
data Statement = Statement
    { stmtConn :: !Connection
    , stmtHandle :: !(Ptr FFI.AdbcStatementHandle)
    , stmtLock :: !(MVar ())
    , stmtGate :: !HandleGate
    , stmtClosed :: !(IORef Bool)
    }

-- | Summary produced by 'inspectArrowStream' when consuming an 'FFI.ArrowArrayStream'.
data StreamSummary = StreamSummary
    { streamColumns :: !Int64
    , streamBatches :: !Int64
    , streamRows :: !Int64
    }
    deriving (Eq, Show)

-- | Consume an 'FFI.ArrowArrayStream' via its C callbacks (@get_schema@ / @get_next@),
-- returning the column count, batch count, and total row count (or the non-zero C errno).
inspectArrowStream :: Ptr FFI.ArrowArrayStream -> IO (Either CInt StreamSummary)
inspectArrowStream streamPtr =
    alloca $ \colsPtr ->
        alloca $ \batchesPtr ->
            alloca $ \rowsPtr -> do
                poke colsPtr 0
                poke batchesPtr 0
                poke rowsPtr 0
                rc <- FFI.c_adbc_arrow_stream_inspect streamPtr colsPtr batchesPtr rowsPtr
                if rc /= 0
                    then pure (Left rc)
                    else do
                        c <- peek colsPtr
                        b <- peek batchesPtr
                        r <- peek rowsPtr
                        pure (Right (StreamSummary c b r))

-- * Internal Error, Stack-Allocation, & UTF-8 Helpers

-- | Cached @sizeof(struct AdbcError)@ queried once from C.
adbcErrorSize :: Int
adbcErrorSize = fromIntegral (unsafePerformIO FFI.c_adbc_error_sizeof)
{-# NOINLINE adbcErrorSize #-}

withUtf8CString :: Text -> (CString -> IO a) -> IO a
withUtf8CString txt action =
    let bs = TE.encodeUtf8 txt
     in if BS.elem 0 bs
            then
                throwIO
                    ( AdbcException
                        StatusInvalidArgument
                        "ADBC string argument contains an embedded NUL byte"
                        0
                        Nothing
                        []
                    )
            else BS.useAsCString bs action

withMaybeUtf8CString :: Maybe Text -> (CString -> IO a) -> IO a
withMaybeUtf8CString Nothing action = action nullPtr
withMaybeUtf8CString (Just txt) action = withUtf8CString txt action

withUtf8CStringList :: [Text] -> ([CString] -> IO a) -> IO a
withUtf8CStringList [] action = action []
withUtf8CStringList (t : ts) action =
    withUtf8CString t $ \c ->
        withUtf8CStringList ts $ \cs ->
            action (c : cs)

-- | Decode a C string as UTF-8 with lenient replacement so non-ASCII error
-- messages never throw a locale-dependent 'IOError' under @LANG=C@.
peekUtf8Text :: CString -> IO Text
peekUtf8Text ptr = TE.decodeUtf8With TEE.lenientDecode <$> BS.packCString ptr

-- | Stack-allocated ADBC error wrapper (avoids per-call C @malloc@/@free@).
withAdbcError ::
    Maybe (Ptr FFI.AdbcDriverHandle) ->
    AdbcVersion ->
    (Ptr FFI.AdbcErrorHandle -> IO FFI.AdbcStatusCode) ->
    IO ()
withAdbcError mDrv ver call =
    let isV11 = if ver >= AdbcV1_1_0 then 1 else 0
     in allocaBytes adbcErrorSize $ \errPtr ->
            bracket
                (FFI.c_adbc_error_init errPtr isV11 >> pure errPtr)
                FFI.c_adbc_error_release
                $ \_ -> do
                    rc <- call errPtr
                    when (rc /= 0) $ do
                        msgPtr <- FFI.c_adbc_error_message errPtr
                        msg <-
                            if msgPtr == nullPtr
                                then pure ("ADBC call failed with status " <> T.pack (show (toAdbcStatus rc)))
                                else peekUtf8Text msgPtr
                        vendor <- FFI.c_adbc_error_vendor_code errPtr
                        sqlState <- allocaBytes 6 $ \buf -> do
                            FFI.c_adbc_error_sqlstate errPtr buf
                            s <- peekUtf8Text buf
                            pure
                                ( if T.null s || T.all (== '\0') s || s == "00000"
                                    then Nothing
                                    else Just (SqlState s)
                                )
                        details <- case mDrv of
                            Just drvPtr | ver >= AdbcV1_1_0 -> readErrorDetails drvPtr errPtr
                            _ -> pure []
                        throwIO
                            ( AdbcException
                                { adbcStatus = toAdbcStatus rc
                                , adbcMessage = msg
                                , adbcVendorCode = vendor
                                , adbcSqlState = sqlState
                                , adbcDetails = details
                                }
                            )

readErrorDetails ::
    Ptr FFI.AdbcDriverHandle ->
    Ptr FFI.AdbcErrorHandle ->
    IO [(Text, ByteString)]
readErrorDetails drvPtr errPtr = do
    count <- FFI.c_adbc_error_detail_count drvPtr errPtr
    if count <= 0
        then pure []
        else
            alloca $ \keyPtr ->
                alloca $ \valPtr ->
                    alloca $ \lenPtr ->
                        let go i acc
                                | i >= count = pure (reverse acc)
                                | otherwise = do
                                    ok <- FFI.c_adbc_error_detail drvPtr errPtr i keyPtr valPtr lenPtr
                                    if ok == 0
                                        then go (i + 1) acc
                                        else do
                                            ck <- peek keyPtr
                                            cv <- peek valPtr
                                            cl <- peek lenPtr
                                            k <- peekUtf8Text ck
                                            v <-
                                                if cv == nullPtr || cl == 0
                                                    then pure BS.empty
                                                    else BS.packCStringLen (castPtr cv, fromIntegral cl)
                                            go (i + 1) ((k, v) : acc)
                         in go 0 []

-- * Unified Option Helpers (Go 2-attempt ADBC 1.1 length protocol)

setOptionImpl ::
    Ptr FFI.AdbcDriverHandle ->
    AdbcVersion ->
    CInt ->
    Ptr () ->
    Text ->
    OptionValue ->
    IO ()
setOptionImpl drv ver kind handle key val =
    withUtf8CString key $ \ck ->
        case val of
            OptionString s ->
                withUtf8CString s $ \cv ->
                    withAdbcError (Just drv) ver $
                        FFI.c_adbc_option_set_string drv kind handle ck cv
            OptionBytes bs ->
                BSU.unsafeUseAsCStringLen bs $ \(ptr, len) ->
                    withAdbcError (Just drv) ver $
                        FFI.c_adbc_option_set_bytes
                            drv
                            kind
                            handle
                            ck
                            (if len == 0 then nullPtr else castPtr ptr)
                            (fromIntegral len)
            OptionInt n ->
                withAdbcError (Just drv) ver $
                    FFI.c_adbc_option_set_int drv kind handle ck n
            OptionDouble d ->
                withAdbcError (Just drv) ver $
                    FFI.c_adbc_option_set_double drv kind handle ck (CDouble d)

-- | Read a variable-length option using the ADBC 1.1 two-attempt length protocol.
-- Starts with a 128-byte stack buffer; resizes once if the driver reports a larger length.
getBufferOptionImpl ::
    Ptr FFI.AdbcDriverHandle ->
    AdbcVersion ->
    CInt ->
    Ptr () ->
    Text ->
    Bool ->
    IO ByteString
getBufferOptionImpl drv ver kind handle key isBytes =
    withUtf8CString key $ \ck ->
        let initialCap :: Int
            initialCap = 128
            tryRead :: Int -> Int -> IO ByteString
            tryRead cap attempt =
                allocaBytes (max 1 cap) $ \buf ->
                    alloca $ \lenPtr -> do
                        poke lenPtr (fromIntegral cap :: CSize)
                        withAdbcError (Just drv) ver $
                            if isBytes
                                then FFI.c_adbc_option_get_bytes drv kind handle ck (castPtr buf :: Ptr Word8) lenPtr
                                else FFI.c_adbc_option_get_string drv kind handle ck buf lenPtr
                        reqLen <- fromIntegral <$> peek lenPtr
                        if reqLen <= cap
                            then BS.packCStringLen (buf, reqLen)
                            else
                                if attempt == 0
                                    then tryRead reqLen 1
                                    else
                                        throwIO
                                            ( AdbcException
                                                StatusInvalidState
                                                "ADBC option length changed while reading"
                                                0
                                                Nothing
                                                []
                                            )
         in tryRead initialCap 0

getStringOptionImpl ::
    Ptr FFI.AdbcDriverHandle ->
    AdbcVersion ->
    CInt ->
    Ptr () ->
    Text ->
    IO Text
getStringOptionImpl drv ver kind handle key = do
    raw <- getBufferOptionImpl drv ver kind handle key False
    if BS.null raw || BS.last raw /= 0
        then
            throwIO
                ( AdbcException
                    StatusInvalidData
                    "ADBC option string is not NUL-terminated"
                    0
                    Nothing
                    []
                )
        else case TE.decodeUtf8' (BS.init raw) of
            Left err ->
                throwIO
                    ( AdbcException
                        StatusInvalidData
                        ("ADBC option string is not valid UTF-8: " <> T.pack (show err))
                        0
                        Nothing
                        []
                    )
            Right txt -> pure txt

getIntOptionImpl ::
    Ptr FFI.AdbcDriverHandle ->
    AdbcVersion ->
    CInt ->
    Ptr () ->
    Text ->
    IO Int64
getIntOptionImpl drv ver kind handle key =
    withUtf8CString key $ \ck ->
        alloca $ \outPtr -> do
            withAdbcError (Just drv) ver $
                FFI.c_adbc_option_get_int drv kind handle ck outPtr
            peek outPtr

getDoubleOptionImpl ::
    Ptr FFI.AdbcDriverHandle ->
    AdbcVersion ->
    CInt ->
    Ptr () ->
    Text ->
    IO Double
getDoubleOptionImpl drv ver kind handle key =
    withUtf8CString key $ \ck ->
        alloca $ \outPtr -> do
            withAdbcError (Just drv) ver $
                FFI.c_adbc_option_get_double drv kind handle ck outPtr
            CDouble d <- peek outPtr
            pure d

-- * Optionable Instances

withOpenDb ::
    Database ->
    (Ptr FFI.AdbcDriverHandle -> Ptr FFI.AdbcDatabaseHandle -> AdbcVersion -> IO a) ->
    IO a
withOpenDb db action =
    withMVar (dbLock db) $ \() -> do
        closed <- readIORef (dbClosed db)
        when closed $
            throwIO (AdbcException StatusInvalidState "ADBC database is closed" 0 Nothing [])
        action (dbDriver db) (dbHandle db) (dbVersion db)

instance Optionable Database where
    setOption db key val =
        withOpenDb db $ \drv dbPtr ver ->
            setOptionImpl drv ver 0 (castPtr dbPtr) key val
    getOptionString db key =
        withOpenDb db $ \drv dbPtr ver ->
            getStringOptionImpl drv ver 0 (castPtr dbPtr) key
    getOptionBytes db key =
        withOpenDb db $ \drv dbPtr ver ->
            getBufferOptionImpl drv ver 0 (castPtr dbPtr) key True
    getOptionInt db key =
        withOpenDb db $ \drv dbPtr ver ->
            getIntOptionImpl drv ver 0 (castPtr dbPtr) key
    getOptionDouble db key =
        withOpenDb db $ \drv dbPtr ver ->
            getDoubleOptionImpl drv ver 0 (castPtr dbPtr) key

instance Optionable Connection where
    setOption conn key val =
        withOpenConn conn $ \drv connPtr ver ->
            setOptionImpl drv ver 1 (castPtr connPtr) key val
    getOptionString conn key =
        withOpenConnThreadSafe conn $ \drv connPtr ver ->
            getStringOptionImpl drv ver 1 (castPtr connPtr) key
    getOptionBytes conn key =
        withOpenConnThreadSafe conn $ \drv connPtr ver ->
            getBufferOptionImpl drv ver 1 (castPtr connPtr) key True
    getOptionInt conn key =
        withOpenConnThreadSafe conn $ \drv connPtr ver ->
            getIntOptionImpl drv ver 1 (castPtr connPtr) key
    getOptionDouble conn key =
        withOpenConnThreadSafe conn $ \drv connPtr ver ->
            getDoubleOptionImpl drv ver 1 (castPtr connPtr) key

instance Optionable Statement where
    setOption stmt key val =
        withOpenStmt stmt $ \drv stmtPtr ver ->
            setOptionImpl drv ver 2 (castPtr stmtPtr) key val
    getOptionString stmt key =
        withOpenStmtThreadSafe stmt $ \drv stmtPtr ver ->
            getStringOptionImpl drv ver 2 (castPtr stmtPtr) key
    getOptionBytes stmt key =
        withOpenStmtThreadSafe stmt $ \drv stmtPtr ver ->
            getBufferOptionImpl drv ver 2 (castPtr stmtPtr) key True
    getOptionInt stmt key =
        withOpenStmtThreadSafe stmt $ \drv stmtPtr ver ->
            getIntOptionImpl drv ver 2 (castPtr stmtPtr) key
    getOptionDouble stmt key =
        withOpenStmtThreadSafe stmt $ \drv stmtPtr ver ->
            getDoubleOptionImpl drv ver 2 (castPtr stmtPtr) key

-- * Database Lifecycle

-- | Load an ADBC driver and initialize a t'Database' using 'defaultLoadFlags'.
openDatabase :: DriverSpec -> IO Database
openDatabase = openDatabaseWithFlags defaultLoadFlags

-- | Load an ADBC driver and initialize a t'Database' with explicit t'LoadFlags'.
openDatabaseWithFlags :: LoadFlags -> DriverSpec -> IO Database
openDatabaseWithFlags flags spec = do
    case validateDriverSpec spec of
        Left errMsg ->
            throwIO (AdbcException StatusInvalidArgument errMsg 0 Nothing [])
        Right () -> pure ()
    resolved <- resolveDriverWithFlags flags (driverSource spec) (driverEntrypoint spec)
    mask $ \restore -> do
        drvPtr <- loadFirstCandidate (driverSource spec) resolved
        rawVer <- FFI.c_adbc_driver_version drvPtr
        let ver = if rawVer >= FFI.adbcVersion110 then AdbcV1_1_0 else AdbcV1_0_0
        dbPtr <- FFI.c_adbc_database_alloc
        when (dbPtr == nullPtr) $ do
            releaseDriverQuiet drvPtr
            throwIO (AdbcException StatusInternal "out of memory allocating AdbcDatabase" 0 Nothing [])
        let cleanupBeforeInit = do
                FFI.c_adbc_database_free dbPtr
                releaseDriverQuiet drvPtr
        ( do
                restore $ withAdbcError (Just drvPtr) ver $ FFI.c_adbc_database_new drvPtr dbPtr
                ( do
                        restore $
                            forM_ (driverOptions spec) $ \(k, v) ->
                                withUtf8CString k $ \ck ->
                                    withUtf8CString v $ \cv ->
                                        withAdbcError (Just drvPtr) ver $
                                            FFI.c_adbc_database_set_option drvPtr dbPtr ck cv
                        restore $
                            forM_ (driverTypedOptions spec) $ \(k, v) ->
                                setOptionImpl drvPtr ver 0 (castPtr dbPtr) k v
                        restore $ withAdbcError (Just drvPtr) ver $ FFI.c_adbc_database_init drvPtr dbPtr
                    )
                    `onException` releaseDatabaseQuiet drvPtr dbPtr ver
            )
            `onException` cleanupBeforeInit
        lock <- newMVar ()
        closedRef <- newIORef False
        releasedRef <- newIORef False
        activeRef <- newIORef 0
        pure (Database drvPtr dbPtr ver lock closedRef releasedRef activeRef)

describeSource :: DriverSource -> Text
describeSource (DriverSlug s) = s
describeSource (DriverManifestFile p) = T.pack p
describeSource (DriverSharedLibrary p) = T.pack p

loadFirstCandidate :: DriverSource -> ResolvedDriver -> IO (Ptr FFI.AdbcDriverHandle)
loadFirstCandidate src resolved =
    go (resolvedCandidates resolved) Nothing
  where
    label = describeSource src
    tryLoadOne libPath =
        alloca $ \outDrvPtr -> do
            poke outDrvPtr nullPtr
            withUtf8CString (T.pack libPath) $ \cLib ->
                withMaybeUtf8CString (resolvedEntrypoint resolved) $ \cEntry ->
                    withAdbcError Nothing AdbcV1_1_0 $ \errPtr ->
                        FFI.c_adbc_driver_load cLib cEntry outDrvPtr errPtr
            peek outDrvPtr

    go [] lastErr =
        let dirsMsg =
                if null (resolvedSearchedDirs resolved)
                    then ""
                    else
                        " (searched: "
                            <> T.intercalate ", " (map T.pack (resolvedSearchedDirs resolved))
                            <> ")"
            hint = case src of
                DriverSlug slug ->
                    " — install it via `dbc install "
                        <> slug
                        <> "` or set ADBC_DRIVER_PATH"
                _ -> ""
            detail = maybe "" (\e -> "; last error: " <> adbcMessage e) lastErr
         in throwIO
                ( AdbcException
                    StatusNotFound
                    ( "adbc-hs: could not locate ADBC driver '"
                        <> label
                        <> "'"
                        <> dirsMsg
                        <> hint
                        <> detail
                    )
                    0
                    Nothing
                    []
                )
    go (c : cs) _ = do
        res <- try (tryLoadOne c)
        case res of
            Right drvPtr -> pure drvPtr
            Left (e :: AdbcException)
                -- Library loaded and entrypoint ran, but driver init itself
                -- failed: preserve the driver's exact status, sqlstate, and vendor_code.
                | adbcStatus e /= StatusIO && adbcStatus e /= StatusNotFound ->
                    throwIO e
                | otherwise -> go cs (Just e)

releaseDriverQuiet :: Ptr FFI.AdbcDriverHandle -> IO ()
releaseDriverQuiet drvPtr =
    allocaBytes adbcErrorSize $ \errPtr ->
        bracket
            (FFI.c_adbc_error_init errPtr 0 >> pure errPtr)
            FFI.c_adbc_error_release
            (\_ -> void (FFI.c_adbc_driver_release drvPtr errPtr))

releaseDatabaseQuiet :: Ptr FFI.AdbcDriverHandle -> Ptr FFI.AdbcDatabaseHandle -> AdbcVersion -> IO ()
releaseDatabaseQuiet drvPtr dbPtr ver =
    let isV11 = if ver >= AdbcV1_1_0 then 1 else 0
     in allocaBytes adbcErrorSize $ \errPtr ->
            bracket
                (FFI.c_adbc_error_init errPtr isV11 >> pure errPtr)
                FFI.c_adbc_error_release
                (\_ -> void (FFI.c_adbc_database_release drvPtr dbPtr errPtr))

-- | Release an ADBC t'Database' and its underlying driver. Idempotent.
-- If child t'Connection' handles are still open, native teardown and @dlclose@
-- are deferred until the last child connection is closed.
closeDatabase :: Database -> IO ()
closeDatabase db =
    withMVar (dbLock db) $ \() -> do
        writeIORef (dbClosed db) True
        maybeReleaseDatabaseLocked db

maybeReleaseDatabaseLocked :: Database -> IO ()
maybeReleaseDatabaseLocked db = do
    closed <- readIORef (dbClosed db)
    released <- readIORef (dbReleased db)
    active <- readIORef (dbActiveConns db)
    when (closed && not released && active == 0) $ do
        writeIORef (dbReleased db) True
        releaseDatabaseQuiet (dbDriver db) (dbHandle db) (dbVersion db)
        FFI.c_adbc_database_free (dbHandle db)
        releaseDriverQuiet (dbDriver db)

-- | Open a t'Database', run an action, and release it afterwards.
withDatabase :: DriverSpec -> (Database -> IO a) -> IO a
withDatabase spec = bracket (openDatabase spec) closeDatabase

-- | Open a t'Database' with explicit t'LoadFlags', run an action, and release it.
withDatabaseWithFlags :: LoadFlags -> DriverSpec -> (Database -> IO a) -> IO a
withDatabaseWithFlags flags spec = bracket (openDatabaseWithFlags flags spec) closeDatabase

-- | Return the negotiated ADBC ABI revision.
databaseDriverVersion :: Database -> IO AdbcVersion
databaseDriverVersion db =
    withOpenDb db $ \_ _ ver -> pure ver

-- * Connection Lifecycle

-- | Open a new ADBC t'Connection' from a t'Database' with typed t'ConnectionConfig'.
openConnection :: Database -> ConnectionConfig -> IO Connection
openConnection db cfg =
    withOpenDb db $ \drv dbPtr ver ->
        mask $ \restore -> do
            connPtr <- FFI.c_adbc_connection_alloc
            when (connPtr == nullPtr) $
                throwIO (AdbcException StatusInternal "out of memory allocating AdbcConnection" 0 Nothing [])
            ( do
                    restore $ withAdbcError (Just drv) ver $ FFI.c_adbc_connection_new drv connPtr
                    ( do
                            restore $
                                forM_ (encodeConnectionConfig cfg) $ \(k, v) ->
                                    withUtf8CString k $ \ck ->
                                        withUtf8CString v $ \cv ->
                                            withAdbcError (Just drv) ver $
                                                FFI.c_adbc_connection_set_option drv connPtr ck cv
                            restore $
                                forM_ (connOptions cfg) $ \(k, v) ->
                                    setOptionImpl drv ver 1 (castPtr connPtr) k v
                            restore $
                                withAdbcError (Just drv) ver $
                                    FFI.c_adbc_connection_init drv connPtr dbPtr
                        )
                        `onException` releaseConnectionQuiet drv connPtr ver
                )
                `onException` FFI.c_adbc_connection_free connPtr
            lock <- newMVar ()
            gate <- newHandleGate
            closedRef <- newIORef False
            modifyIORef' (dbActiveConns db) (+ 1)
            pure (Connection db connPtr lock gate closedRef)

releaseConnectionQuiet :: Ptr FFI.AdbcDriverHandle -> Ptr FFI.AdbcConnectionHandle -> AdbcVersion -> IO ()
releaseConnectionQuiet drvPtr connPtr ver =
    let isV11 = if ver >= AdbcV1_1_0 then 1 else 0
     in allocaBytes adbcErrorSize $ \errPtr ->
            bracket
                (FFI.c_adbc_error_init errPtr isV11 >> pure errPtr)
                FFI.c_adbc_error_release
                (\_ -> void (FFI.c_adbc_connection_release drvPtr connPtr errPtr))

-- | Close an ADBC t'Connection'. Idempotent.
-- Waits for any in-flight thread-safe calls (@GetOption*@, @Cancel@) to
-- drain before releasing native resources or allowing @dlclose@.
closeConnection :: Connection -> IO ()
closeConnection conn = do
    didClose <-
        withMVar (connLock conn) $ \() -> do
            already <- readIORef (connClosed conn)
            if already
                then pure False
                else do
                    writeIORef (connClosed conn) True
                    void (closeGate (connGate conn))
                    let db = connDb conn
                    releaseConnectionQuiet (dbDriver db) (connHandle conn) (dbVersion db)
                    FFI.c_adbc_connection_free (connHandle conn)
                    pure True
    when didClose $ do
        let db = connDb conn
        withMVar (dbLock db) $ \() -> do
            modifyIORef' (dbActiveConns db) (\n -> max 0 (n - 1))
            maybeReleaseDatabaseLocked db

-- | Open a t'Connection', run an action, and close it afterwards.
withConnection :: Database -> ConnectionConfig -> (Connection -> IO a) -> IO a
withConnection db cfg = bracket (openConnection db cfg) closeConnection

withOpenConn ::
    Connection ->
    (Ptr FFI.AdbcDriverHandle -> Ptr FFI.AdbcConnectionHandle -> AdbcVersion -> IO a) ->
    IO a
withOpenConn conn action =
    mask $ \restore -> do
        mTok <- tryTakeMVar (connLock conn)
        case mTok of
            Nothing -> throwIO ConnectionBusy
            Just () ->
                ( do
                    closed <- readIORef (connClosed conn)
                    when closed $ throwIO ConnectionClosed
                    let db = connDb conn
                    restore (action (dbDriver db) (connHandle conn) (dbVersion db))
                )
                    `finally` putMVar (connLock conn) ()

-- | Non-exclusive, TOCTOU-safe gate for operations guaranteed thread-safe by
-- @adbc.h@ (e.g. @ConnectionGetOption*@, @ConnectionCancel@, @ErrorFromArrayStream@).
withOpenConnThreadSafe ::
    Connection ->
    (Ptr FFI.AdbcDriverHandle -> Ptr FFI.AdbcConnectionHandle -> AdbcVersion -> IO a) ->
    IO a
withOpenConnThreadSafe conn action =
    withGate (connGate conn) (throwIO ConnectionClosed) $ do
        let db = connDb conn
        action (dbDriver db) (connHandle conn) (dbVersion db)

-- | Commit the active transaction on a t'Connection'.
commit :: Connection -> IO ()
commit conn =
    withOpenConn conn $ \drv connPtr ver ->
        withAdbcError (Just drv) ver $ FFI.c_adbc_connection_commit drv connPtr

-- | Roll back the active transaction on a t'Connection'.
rollback :: Connection -> IO ()
rollback conn =
    withOpenConn conn $ \drv connPtr ver ->
        withAdbcError (Just drv) ver $ FFI.c_adbc_connection_rollback drv connPtr

-- | Retrieve metadata about the database and driver as an 'FFI.ArrowArrayStream'.
-- Passing @Nothing@ requests all available metadata; @Just codes@ filters to the
-- requested 'InfoCode' values.
getInfo ::
    Connection ->
    Maybe [InfoCode] ->
    (Ptr FFI.ArrowArrayStream -> IO a) ->
    IO a
getInfo conn mCodes consumer =
    withOpenConn conn $ \drv connPtr ver ->
        bracket FFI.c_adbc_arrow_stream_alloc FFI.c_adbc_arrow_stream_release_and_free $ \streamPtr -> do
            when (streamPtr == nullPtr) $
                throwIO (AdbcException StatusInternal "out of memory allocating ArrowArrayStream" 0 Nothing [])
            case mCodes of
                Nothing ->
                    withAdbcError (Just drv) ver $
                        FFI.c_adbc_connection_get_info drv connPtr nullPtr 0 streamPtr
                Just codes ->
                    let rawCodes = map infoCodeToWord32 codes
                     in withArray rawCodes $ \codesPtr ->
                            withAdbcError (Just drv) ver $
                                FFI.c_adbc_connection_get_info
                                    drv
                                    connPtr
                                    codesPtr
                                    (fromIntegral (length rawCodes))
                                    streamPtr
            consumer streamPtr

-- | Retrieve a hierarchical view of catalogs, schemas, tables, and columns
-- as an 'FFI.ArrowArrayStream'.
getObjects ::
    Connection ->
    ObjectDepth ->
    Maybe Text ->
    Maybe Text ->
    Maybe Text ->
    Maybe [Text] ->
    Maybe Text ->
    (Ptr FFI.ArrowArrayStream -> IO a) ->
    IO a
getObjects conn depth mCatalog mSchema mTable mTableTypes mColumn consumer =
    withOpenConn conn $ \drv connPtr ver ->
        bracket FFI.c_adbc_arrow_stream_alloc FFI.c_adbc_arrow_stream_release_and_free $ \streamPtr -> do
            when (streamPtr == nullPtr) $
                throwIO (AdbcException StatusInternal "out of memory allocating ArrowArrayStream" 0 Nothing [])
            withMaybeUtf8CString mCatalog $ \cCat ->
                withMaybeUtf8CString mSchema $ \cSch ->
                    withMaybeUtf8CString mTable $ \cTbl ->
                        withMaybeUtf8CString mColumn $ \cCol ->
                            let invoke cTypes =
                                    withAdbcError (Just drv) ver $
                                        FFI.c_adbc_connection_get_objects
                                            drv
                                            connPtr
                                            (objectDepthToCInt depth)
                                            cCat
                                            cSch
                                            cTbl
                                            cTypes
                                            cCol
                                            streamPtr
                             in case mTableTypes of
                                    Nothing -> invoke nullPtr
                                    Just types ->
                                        withUtf8CStringList types $ \cStrs ->
                                            withArray0 nullPtr cStrs invoke
            consumer streamPtr

-- | Retrieve a table's Arrow schema, passing it to the callback and releasing it afterwards.
getTableSchema ::
    Connection ->
    TableRef ->
    (Ptr FFI.ArrowSchema -> IO a) ->
    IO a
getTableSchema conn ref consumer =
    withOpenConn conn $ \drv connPtr ver ->
        bracket FFI.c_adbc_arrow_schema_alloc FFI.c_adbc_arrow_schema_release_and_free $ \schemaPtr -> do
            when (schemaPtr == nullPtr) $
                throwIO (AdbcException StatusInternal "out of memory allocating ArrowSchema" 0 Nothing [])
            withMaybeUtf8CString (tableCatalog ref) $ \cCat ->
                withMaybeUtf8CString (tableSchema ref) $ \cSch ->
                    withUtf8CString (tableName ref) $ \cTbl ->
                        withAdbcError (Just drv) ver $
                            FFI.c_adbc_connection_get_table_schema drv connPtr cCat cSch cTbl schemaPtr
            consumer schemaPtr

-- | Retrieve supported table types as an 'FFI.ArrowArrayStream'.
getTableTypes :: Connection -> (Ptr FFI.ArrowArrayStream -> IO a) -> IO a
getTableTypes conn consumer =
    withOpenConn conn $ \drv connPtr ver ->
        bracket FFI.c_adbc_arrow_stream_alloc FFI.c_adbc_arrow_stream_release_and_free $ \streamPtr -> do
            when (streamPtr == nullPtr) $
                throwIO (AdbcException StatusInternal "out of memory allocating ArrowArrayStream" 0 Nothing [])
            withAdbcError (Just drv) ver $
                FFI.c_adbc_connection_get_table_types drv connPtr streamPtr
            consumer streamPtr

-- | Retrieve statistics about tables and columns as an 'FFI.ArrowArrayStream' (ADBC 1.1.0).
getStatistics ::
    Connection ->
    Maybe Text ->
    Maybe Text ->
    Maybe Text ->
    Bool ->
    (Ptr FFI.ArrowArrayStream -> IO a) ->
    IO a
getStatistics conn mCatalog mSchema mTable approximate consumer =
    withOpenConn conn $ \drv connPtr ver ->
        bracket FFI.c_adbc_arrow_stream_alloc FFI.c_adbc_arrow_stream_release_and_free $ \streamPtr -> do
            when (streamPtr == nullPtr) $
                throwIO (AdbcException StatusInternal "out of memory allocating ArrowArrayStream" 0 Nothing [])
            withMaybeUtf8CString mCatalog $ \cCat ->
                withMaybeUtf8CString mSchema $ \cSch ->
                    withMaybeUtf8CString mTable $ \cTbl ->
                        withAdbcError (Just drv) ver $
                            FFI.c_adbc_connection_get_statistics
                                drv
                                connPtr
                                cCat
                                cSch
                                cTbl
                                (if approximate then 1 else 0)
                                streamPtr
            consumer streamPtr

-- | Retrieve custom statistic names as an 'FFI.ArrowArrayStream' (ADBC 1.1.0).
getStatisticNames :: Connection -> (Ptr FFI.ArrowArrayStream -> IO a) -> IO a
getStatisticNames conn consumer =
    withOpenConn conn $ \drv connPtr ver ->
        bracket FFI.c_adbc_arrow_stream_alloc FFI.c_adbc_arrow_stream_release_and_free $ \streamPtr -> do
            when (streamPtr == nullPtr) $
                throwIO (AdbcException StatusInternal "out of memory allocating ArrowArrayStream" 0 Nothing [])
            withAdbcError (Just drv) ver $
                FFI.c_adbc_connection_get_statistic_names drv connPtr streamPtr
            consumer streamPtr

-- | Construct a result stream from a serialized partition descriptor returned by
-- 'executePartitions' (ADBC 1.0.0).
readPartition ::
    Connection ->
    ByteString ->
    (Ptr FFI.ArrowArrayStream -> IO a) ->
    IO a
readPartition conn partBytes consumer =
    withOpenConn conn $ \drv connPtr ver ->
        bracket FFI.c_adbc_arrow_stream_alloc FFI.c_adbc_arrow_stream_release_and_free $ \streamPtr -> do
            when (streamPtr == nullPtr) $
                throwIO (AdbcException StatusInternal "out of memory allocating ArrowArrayStream" 0 Nothing [])
            BSU.unsafeUseAsCStringLen partBytes $ \(ptr, len) ->
                withAdbcError (Just drv) ver $
                    FFI.c_adbc_connection_read_partition
                        drv
                        connPtr
                        (castPtr ptr)
                        (fromIntegral len)
                        streamPtr
            consumer streamPtr

-- | Extract structured ADBC 1.1 error metadata from an 'FFI.ArrowArrayStream' after
-- a stream callback fails (returns 'Nothing' if no error is attached or on ADBC 1.0).
errorFromArrayStream ::
    Connection ->
    Ptr FFI.ArrowArrayStream ->
    IO (Maybe AdbcException)
errorFromArrayStream conn streamPtr =
    withOpenConnThreadSafe conn $ \drv _ ver ->
        if ver < AdbcV1_1_0 || streamPtr == nullPtr
            then pure Nothing
            else alloca $ \statusPtr -> do
                poke statusPtr 0
                errPtr <- FFI.c_adbc_error_from_array_stream drv streamPtr statusPtr
                rc <- peek statusPtr
                if errPtr == nullPtr || rc == 0
                    then pure Nothing
                    else do
                        msgPtr <- FFI.c_adbc_error_message errPtr
                        msg <-
                            if msgPtr == nullPtr
                                then pure ("ADBC stream error (" <> T.pack (show (toAdbcStatus rc)) <> ")")
                                else peekUtf8Text msgPtr
                        vendor <- FFI.c_adbc_error_vendor_code errPtr
                        sqlState <- allocaBytes 6 $ \buf -> do
                            FFI.c_adbc_error_sqlstate errPtr buf
                            s <- peekUtf8Text buf
                            pure
                                ( if T.null s || T.all (== '\0') s || s == "00000"
                                    then Nothing
                                    else Just (SqlState s)
                                )
                        details <- readErrorDetails drv errPtr
                        pure
                            ( Just
                                ( AdbcException
                                    { adbcStatus = toAdbcStatus rc
                                    , adbcMessage = msg
                                    , adbcVendorCode = vendor
                                    , adbcSqlState = sqlState
                                    , adbcDetails = details
                                    }
                                )
                            )

-- | Cancel an in-progress operation on a t'Connection' (ADBC 1.1.0).
-- Safe to invoke concurrently from another thread while an operation is running.
cancelConnection :: Connection -> IO ()
cancelConnection conn =
    withOpenConnThreadSafe conn $ \drv connPtr ver ->
        withAdbcError (Just drv) ver $
            FFI.c_adbc_connection_cancel drv connPtr

-- * Statement Lifecycle & Execution

-- | Create an ADBC t'Statement' on a t'Connection', run an action, and release it.
withStatement :: Connection -> (Statement -> IO a) -> IO a
withStatement conn action =
    withOpenConn conn $ \drv connPtr ver ->
        bracket
            ( do
                stmtPtr <- FFI.c_adbc_statement_alloc
                when (stmtPtr == nullPtr) $
                    throwIO (AdbcException StatusInternal "out of memory allocating AdbcStatement" 0 Nothing [])
                (withAdbcError (Just drv) ver $ FFI.c_adbc_statement_new drv connPtr stmtPtr)
                    `onException` FFI.c_adbc_statement_free stmtPtr
                sLock <- newMVar ()
                sGate <- newHandleGate
                closedRef <- newIORef False
                pure (Statement conn stmtPtr sLock sGate closedRef)
            )
            ( \stmt ->
                withMVar (stmtLock stmt) $ \() -> do
                    already <- readIORef (stmtClosed stmt)
                    when (not already) $ do
                        writeIORef (stmtClosed stmt) True
                        void (closeGate (stmtGate stmt))
                        let isV11 = if ver >= AdbcV1_1_0 then 1 else 0
                        allocaBytes adbcErrorSize $ \errPtr ->
                            bracket
                                (FFI.c_adbc_error_init errPtr isV11 >> pure errPtr)
                                FFI.c_adbc_error_release
                                (\_ -> void (FFI.c_adbc_statement_release drv (stmtHandle stmt) errPtr))
                        FFI.c_adbc_statement_free (stmtHandle stmt)
            )
            action

withOpenStmt ::
    Statement ->
    (Ptr FFI.AdbcDriverHandle -> Ptr FFI.AdbcStatementHandle -> AdbcVersion -> IO a) ->
    IO a
withOpenStmt stmt action =
    mask $ \restore -> do
        mTok <- tryTakeMVar (stmtLock stmt)
        case mTok of
            Nothing -> throwIO ConnectionBusy
            Just () ->
                ( do
                    closed <- readIORef (stmtClosed stmt)
                    when closed $
                        throwIO (AdbcException StatusInvalidState "ADBC statement is closed" 0 Nothing [])
                    let db = connDb (stmtConn stmt)
                    restore (action (dbDriver db) (stmtHandle stmt) (dbVersion db))
                )
                    `finally` putMVar (stmtLock stmt) ()

-- | Non-exclusive, TOCTOU-safe gate for operations guaranteed thread-safe on
-- t'Statement' by @adbc.h@ (e.g. @StatementGetOption*@ for progress polling,
-- @StatementCancel@).
withOpenStmtThreadSafe ::
    Statement ->
    (Ptr FFI.AdbcDriverHandle -> Ptr FFI.AdbcStatementHandle -> AdbcVersion -> IO a) ->
    IO a
withOpenStmtThreadSafe stmt action =
    withGate
        (stmtGate stmt)
        (throwIO (AdbcException StatusInvalidState "ADBC statement is closed" 0 Nothing []))
        $ do
            let db = connDb (stmtConn stmt)
            action (dbDriver db) (stmtHandle stmt) (dbVersion db)

-- | Set the SQL query text on a t'Statement'.
setSqlQuery :: Statement -> Text -> IO ()
setSqlQuery stmt sqlText =
    withOpenStmt stmt $ \drv stmtPtr ver ->
        withUtf8CString sqlText $ \cSql ->
            withAdbcError (Just drv) ver $ FFI.c_adbc_statement_set_sql_query drv stmtPtr cSql

-- | Set a serialized Substrait plan on a t'Statement' (ADBC 1.0.0).
setSubstraitPlan :: Statement -> ByteString -> IO ()
setSubstraitPlan stmt planBytes =
    withOpenStmt stmt $ \drv stmtPtr ver ->
        BSU.unsafeUseAsCStringLen planBytes $ \(ptr, len) ->
            withAdbcError (Just drv) ver $
                FFI.c_adbc_statement_set_substrait_plan drv stmtPtr (castPtr ptr) (fromIntegral len)

-- | Set a typed 'StatementOption' on a t'Statement'.
setStatementOption :: Statement -> StatementOption -> IO ()
setStatementOption stmt opt =
    withOpenStmt stmt $ \drv stmtPtr ver ->
        forM_ (encodeStatementOption opt) $ \(key, val) ->
            withUtf8CString key $ \ck ->
                withUtf8CString val $ \cv ->
                    withAdbcError (Just drv) ver $ FFI.c_adbc_statement_set_option drv stmtPtr ck cv

-- | Prepare a t'Statement' for repeated or parameterized execution.
prepare :: Statement -> IO ()
prepare stmt =
    withOpenStmt stmt $ \drv stmtPtr ver ->
        withAdbcError (Just drv) ver $ FFI.c_adbc_statement_prepare drv stmtPtr

-- | Retrieve the Arrow schema of bind parameters for a prepared t'Statement'.
getParameterSchema :: Statement -> (Ptr FFI.ArrowSchema -> IO a) -> IO a
getParameterSchema stmt consumer =
    withOpenStmt stmt $ \drv stmtPtr ver ->
        bracket FFI.c_adbc_arrow_schema_alloc FFI.c_adbc_arrow_schema_release_and_free $ \schemaPtr -> do
            when (schemaPtr == nullPtr) $
                throwIO (AdbcException StatusInternal "out of memory allocating ArrowSchema" 0 Nothing [])
            withAdbcError (Just drv) ver $
                FFI.c_adbc_statement_get_parameter_schema drv stmtPtr schemaPtr
            consumer schemaPtr

-- | Bind an Arrow record batch (e.g. prepared statement parameters) to a t'Statement'.
-- Per the ADBC spec, ownership of the Arrow structs transfers to the driver.
bindBatch :: Statement -> Ptr array -> Ptr schema -> IO ()
bindBatch stmt arrPtr schemaPtr =
    withOpenStmt stmt $ \drv stmtPtr ver ->
        withAdbcError (Just drv) ver $
            FFI.c_adbc_statement_bind drv stmtPtr (castPtr arrPtr) (castPtr schemaPtr)

-- | Bind an 'FFI.ArrowArrayStream' (e.g. for bulk ingestion) to a t'Statement'.
-- Per the ADBC spec, ownership of the stream transfers to the driver.
bindStream :: Statement -> Ptr stream -> IO ()
bindStream stmt streamPtr =
    withOpenStmt stmt $ \drv stmtPtr ver ->
        withAdbcError (Just drv) ver $
            FFI.c_adbc_statement_bind_stream drv stmtPtr (castPtr streamPtr)

-- | Execute a query statement and pass the resulting 'FFI.ArrowArrayStream' to a consumer.
--
-- The stream is guaranteed to be released (if not already consumed/released by the
-- callback) before 'executeQuery' returns.
executeQuery ::
    Statement ->
    (Ptr FFI.ArrowArrayStream -> RowsAffected -> IO a) ->
    IO a
executeQuery stmt consumer =
    withOpenStmt stmt $ \drv stmtPtr ver ->
        bracket FFI.c_adbc_arrow_stream_alloc FFI.c_adbc_arrow_stream_release_and_free $ \streamPtr -> do
            when (streamPtr == nullPtr) $
                throwIO (AdbcException StatusInternal "out of memory allocating ArrowArrayStream" 0 Nothing [])
            rowsAffected <-
                alloca $ \rowsPtr -> do
                    poke rowsPtr (-1)
                    withAdbcError (Just drv) ver $
                        FFI.c_adbc_statement_execute_query drv stmtPtr streamPtr rowsPtr
                    n <- peek rowsPtr
                    pure (if n < 0 then RowsAffectedUnknown else RowsAffected n)
            consumer streamPtr rowsAffected

-- | Execute a statement that does not return a result set (DDL / DML / ingestion).
executeUpdate :: Statement -> IO RowsAffected
executeUpdate stmt =
    withOpenStmt stmt $ \drv stmtPtr ver ->
        alloca $ \rowsPtr -> do
            poke rowsPtr (-1)
            withAdbcError (Just drv) ver $
                FFI.c_adbc_statement_execute_query drv stmtPtr nullPtr rowsPtr
            n <- peek rowsPtr
            pure (if n < 0 then RowsAffectedUnknown else RowsAffected n)

-- | Obtain the result schema of a t'Statement' without executing it (ADBC 1.1.0).
executeSchema :: Statement -> (Ptr FFI.ArrowSchema -> IO a) -> IO a
executeSchema stmt consumer =
    withOpenStmt stmt $ \drv stmtPtr ver ->
        bracket FFI.c_adbc_arrow_schema_alloc FFI.c_adbc_arrow_schema_release_and_free $ \schemaPtr -> do
            when (schemaPtr == nullPtr) $
                throwIO (AdbcException StatusInternal "out of memory allocating ArrowSchema" 0 Nothing [])
            withAdbcError (Just drv) ver $
                FFI.c_adbc_statement_execute_schema drv stmtPtr schemaPtr
            consumer schemaPtr

-- | Execute a statement and obtain a schema plus serialized partition descriptors
-- for parallel reading via 'readPartition' (ADBC 1.0.0).
executePartitions ::
    Statement ->
    (Ptr FFI.ArrowSchema -> [ByteString] -> RowsAffected -> IO a) ->
    IO a
executePartitions stmt consumer =
    withOpenStmt stmt $ \drv stmtPtr ver ->
        bracket FFI.c_adbc_arrow_schema_alloc FFI.c_adbc_arrow_schema_release_and_free $ \schemaPtr ->
            bracket FFI.c_adbc_partitions_alloc FFI.c_adbc_partitions_release_and_free $ \partsPtr -> do
                when (schemaPtr == nullPtr || partsPtr == nullPtr) $
                    throwIO (AdbcException StatusInternal "out of memory allocating partition handles" 0 Nothing [])
                rowsAffected <-
                    alloca $ \rowsPtr -> do
                        poke rowsPtr (-1)
                        withAdbcError (Just drv) ver $
                            FFI.c_adbc_statement_execute_partitions drv stmtPtr schemaPtr partsPtr rowsPtr
                        n <- peek rowsPtr
                        pure (if n < 0 then RowsAffectedUnknown else RowsAffected n)
                cnt <- FFI.c_adbc_partitions_count partsPtr
                partList <-
                    if cnt == 0
                        then pure []
                        else forM [0 .. cnt - 1] $ \idx ->
                            alloca $ \dataPtrPtr ->
                                alloca $ \lenPtr -> do
                                    ok <- FFI.c_adbc_partitions_get partsPtr idx dataPtrPtr lenPtr
                                    if ok == 0
                                        then pure BS.empty
                                        else do
                                            dp <- peek dataPtrPtr
                                            dl <- peek lenPtr
                                            if dp == nullPtr || dl == 0
                                                then pure BS.empty
                                                else BS.packCStringLen (castPtr dp, fromIntegral dl)
                consumer schemaPtr partList rowsAffected

-- | Cancel an in-progress operation on a t'Statement' (ADBC 1.1.0).
-- Safe to invoke concurrently from another thread while a query is executing.
cancelStatement :: Statement -> IO ()
cancelStatement stmt =
    withOpenStmtThreadSafe stmt $ \drv stmtPtr ver ->
        withAdbcError (Just drv) ver $
            FFI.c_adbc_statement_cancel drv stmtPtr

-- | Bulk-ingest an 'FFI.ArrowArrayStream' into a target table using ADBC's standard
-- @adbc.ingest.target_table@ and @adbc.ingest.mode@ statement options.
ingestStream ::
    Connection ->
    TableRef ->
    IngestMode ->
    Ptr stream ->
    IO RowsAffected
ingestStream conn target mode streamPtr =
    withStatement conn $ \stmt -> do
        setStatementOption stmt (StmtTargetTable target)
        setStatementOption stmt (StmtIngestMode mode)
        bindStream stmt streamPtr
        executeUpdate stmt
