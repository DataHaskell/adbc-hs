{-# LANGUAGE ForeignFunctionInterface #-}

-- | Low-level FFI bindings to the ADBC 1.0/1.1 C shim.
module Database.ADBC.FFI (
    -- * Phantom C struct tags
    AdbcDriverHandle,
    AdbcDatabaseHandle,
    AdbcConnectionHandle,
    AdbcStatementHandle,
    AdbcErrorHandle,
    AdbcPartitionsHandle,
    ArrowSchema,
    ArrowArray,
    ArrowArrayStream,

    -- * Status codes & ABI versions
    AdbcStatusCode,
    adbcVersion100,
    adbcVersion110,

    -- * Entrypoint derivation
    c_adbc_derive_entrypoint,

    -- * Error helpers (stack-allocated & heap-allocated)
    c_adbc_error_sizeof,
    c_adbc_error_init,
    c_adbc_error_release,
    c_adbc_error_alloc,
    c_adbc_error_message,
    c_adbc_error_vendor_code,
    c_adbc_error_sqlstate,
    c_adbc_error_detail_count,
    c_adbc_error_detail,
    c_adbc_error_release_and_free,

    -- * Arrow C struct helpers
    c_adbc_arrow_stream_alloc,
    c_adbc_arrow_stream_release_and_free,
    c_adbc_arrow_schema_alloc,
    c_adbc_arrow_schema_release_and_free,

    -- * Driver lifecycle
    c_adbc_driver_load,
    c_adbc_driver_version,
    c_adbc_driver_release,

    -- * Unified typed option dispatch (kind: 0=Database, 1=Connection, 2=Statement)
    c_adbc_option_set_string,
    c_adbc_option_set_bytes,
    c_adbc_option_set_int,
    c_adbc_option_set_double,
    c_adbc_option_get_string,
    c_adbc_option_get_bytes,
    c_adbc_option_get_int,
    c_adbc_option_get_double,

    -- * Database lifecycle
    c_adbc_database_alloc,
    c_adbc_database_free,
    c_adbc_database_new,
    c_adbc_database_set_option,
    c_adbc_database_init,
    c_adbc_database_release,

    -- * Connection lifecycle
    c_adbc_connection_alloc,
    c_adbc_connection_free,
    c_adbc_connection_new,
    c_adbc_connection_set_option,
    c_adbc_connection_init,
    c_adbc_connection_release,
    c_adbc_connection_commit,
    c_adbc_connection_rollback,
    c_adbc_connection_get_info,
    c_adbc_connection_get_objects,
    c_adbc_connection_get_table_schema,
    c_adbc_connection_get_table_types,
    c_adbc_connection_cancel,

    -- * Statement lifecycle
    c_adbc_statement_alloc,
    c_adbc_statement_free,
    c_adbc_statement_new,
    c_adbc_statement_release,
    c_adbc_statement_set_option,
    c_adbc_statement_set_sql_query,
    c_adbc_statement_prepare,
    c_adbc_statement_get_parameter_schema,
    c_adbc_statement_bind,
    c_adbc_statement_bind_stream,
    c_adbc_statement_execute_query,
    c_adbc_statement_execute_schema,
    c_adbc_statement_cancel,

    -- * Partitioned execution, Substrait, Statistics, & Stream Errors
    c_adbc_partitions_alloc,
    c_adbc_partitions_count,
    c_adbc_partitions_get,
    c_adbc_partitions_release_and_free,
    c_adbc_statement_execute_partitions,
    c_adbc_connection_read_partition,
    c_adbc_statement_set_substrait_plan,
    c_adbc_connection_get_statistics,
    c_adbc_connection_get_statistic_names,
    c_adbc_error_from_array_stream,
    c_adbc_arrow_stream_inspect,
) where

import Data.Int (Int32, Int64)
import Data.Word (Word32, Word8)
import Foreign (Ptr)
import Foreign.C.String (CString)
import Foreign.C.Types (CChar (..), CDouble (..), CInt (..), CSize (..))

-- | Opaque phantom tag for the loaded ADBC C driver handle.
data AdbcDriverHandle

-- | Opaque phantom tag for C @struct AdbcDatabase@.
data AdbcDatabaseHandle

-- | Opaque phantom tag for C @struct AdbcConnection@.
data AdbcConnectionHandle

-- | Opaque phantom tag for C @struct AdbcStatement@.
data AdbcStatementHandle

-- | Opaque phantom tag for C @struct AdbcError@.
data AdbcErrorHandle

-- | Opaque phantom tag for C @struct AdbcPartitions@.
data AdbcPartitionsHandle

-- | Opaque phantom tag for the Arrow C Data Interface @struct ArrowSchema@.
data ArrowSchema

-- | Opaque phantom tag for the Arrow C Data Interface @struct ArrowArray@.
data ArrowArray

-- | Opaque phantom tag for the Arrow C Stream Interface @struct ArrowArrayStream@.
data ArrowArrayStream

-- | Raw ADBC status code (@AdbcStatusCode@ in @adbc.h@).
type AdbcStatusCode = Word8

-- | ADBC C ABI version constant for 1.0.0 (@ADBC_VERSION_1_0_0@).
adbcVersion100 :: CInt
adbcVersion100 = 1000000

-- | ADBC C ABI version constant for 1.1.0 (@ADBC_VERSION_1_1_0@).
adbcVersion110 :: CInt
adbcVersion110 = 1001000

-- * Entrypoint derivation

foreign import ccall unsafe "adbc_hs_derive_entrypoint"
    c_adbc_derive_entrypoint :: CString -> CString -> CSize -> IO ()

-- * Error helpers

foreign import ccall unsafe "adbc_hs_error_sizeof"
    c_adbc_error_sizeof :: IO CSize

foreign import ccall unsafe "adbc_hs_error_init"
    c_adbc_error_init :: Ptr AdbcErrorHandle -> CInt -> IO ()

foreign import ccall safe "adbc_hs_error_release"
    c_adbc_error_release :: Ptr AdbcErrorHandle -> IO ()

foreign import ccall unsafe "adbc_hs_error_alloc"
    c_adbc_error_alloc :: CInt -> IO (Ptr AdbcErrorHandle)

foreign import ccall unsafe "adbc_hs_error_message"
    c_adbc_error_message :: Ptr AdbcErrorHandle -> IO CString

foreign import ccall unsafe "adbc_hs_error_vendor_code"
    c_adbc_error_vendor_code :: Ptr AdbcErrorHandle -> IO Int32

foreign import ccall unsafe "adbc_hs_error_sqlstate"
    c_adbc_error_sqlstate :: Ptr AdbcErrorHandle -> CString -> IO ()

foreign import ccall safe "adbc_hs_error_detail_count"
    c_adbc_error_detail_count :: Ptr AdbcDriverHandle -> Ptr AdbcErrorHandle -> IO CInt

foreign import ccall safe "adbc_hs_error_detail"
    c_adbc_error_detail ::
        Ptr AdbcDriverHandle ->
        Ptr AdbcErrorHandle ->
        CInt ->
        Ptr CString ->
        Ptr (Ptr Word8) ->
        Ptr CSize ->
        IO CInt

foreign import ccall safe "adbc_hs_error_release_and_free"
    c_adbc_error_release_and_free :: Ptr AdbcErrorHandle -> IO ()

-- * Arrow C struct helpers

foreign import ccall unsafe "adbc_hs_arrow_stream_alloc"
    c_adbc_arrow_stream_alloc :: IO (Ptr ArrowArrayStream)

foreign import ccall safe "adbc_hs_arrow_stream_release_and_free"
    c_adbc_arrow_stream_release_and_free :: Ptr ArrowArrayStream -> IO ()

foreign import ccall unsafe "adbc_hs_arrow_schema_alloc"
    c_adbc_arrow_schema_alloc :: IO (Ptr ArrowSchema)

foreign import ccall safe "adbc_hs_arrow_schema_release_and_free"
    c_adbc_arrow_schema_release_and_free :: Ptr ArrowSchema -> IO ()

-- * Driver lifecycle

foreign import ccall safe "adbc_hs_driver_load"
    c_adbc_driver_load ::
        CString ->
        CString ->
        Ptr (Ptr AdbcDriverHandle) ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

foreign import ccall unsafe "adbc_hs_driver_version"
    c_adbc_driver_version :: Ptr AdbcDriverHandle -> IO CInt

foreign import ccall safe "adbc_hs_driver_release"
    c_adbc_driver_release ::
        Ptr AdbcDriverHandle -> Ptr AdbcErrorHandle -> IO AdbcStatusCode

-- * Unified typed option dispatch

foreign import ccall safe "adbc_hs_option_set_string"
    c_adbc_option_set_string ::
        Ptr AdbcDriverHandle ->
        CInt ->
        Ptr () ->
        CString ->
        CString ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

foreign import ccall safe "adbc_hs_option_set_bytes"
    c_adbc_option_set_bytes ::
        Ptr AdbcDriverHandle ->
        CInt ->
        Ptr () ->
        CString ->
        Ptr Word8 ->
        CSize ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

foreign import ccall safe "adbc_hs_option_set_int"
    c_adbc_option_set_int ::
        Ptr AdbcDriverHandle ->
        CInt ->
        Ptr () ->
        CString ->
        Int64 ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

foreign import ccall safe "adbc_hs_option_set_double"
    c_adbc_option_set_double ::
        Ptr AdbcDriverHandle ->
        CInt ->
        Ptr () ->
        CString ->
        CDouble ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

foreign import ccall safe "adbc_hs_option_get_string"
    c_adbc_option_get_string ::
        Ptr AdbcDriverHandle ->
        CInt ->
        Ptr () ->
        CString ->
        CString ->
        Ptr CSize ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

foreign import ccall safe "adbc_hs_option_get_bytes"
    c_adbc_option_get_bytes ::
        Ptr AdbcDriverHandle ->
        CInt ->
        Ptr () ->
        CString ->
        Ptr Word8 ->
        Ptr CSize ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

foreign import ccall safe "adbc_hs_option_get_int"
    c_adbc_option_get_int ::
        Ptr AdbcDriverHandle ->
        CInt ->
        Ptr () ->
        CString ->
        Ptr Int64 ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

foreign import ccall safe "adbc_hs_option_get_double"
    c_adbc_option_get_double ::
        Ptr AdbcDriverHandle ->
        CInt ->
        Ptr () ->
        CString ->
        Ptr CDouble ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

-- * Database lifecycle

foreign import ccall unsafe "adbc_hs_database_alloc"
    c_adbc_database_alloc :: IO (Ptr AdbcDatabaseHandle)

foreign import ccall unsafe "adbc_hs_database_free"
    c_adbc_database_free :: Ptr AdbcDatabaseHandle -> IO ()

foreign import ccall safe "adbc_hs_database_new"
    c_adbc_database_new ::
        Ptr AdbcDriverHandle ->
        Ptr AdbcDatabaseHandle ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

foreign import ccall safe "adbc_hs_database_set_option"
    c_adbc_database_set_option ::
        Ptr AdbcDriverHandle ->
        Ptr AdbcDatabaseHandle ->
        CString ->
        CString ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

foreign import ccall safe "adbc_hs_database_init"
    c_adbc_database_init ::
        Ptr AdbcDriverHandle ->
        Ptr AdbcDatabaseHandle ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

foreign import ccall safe "adbc_hs_database_release"
    c_adbc_database_release ::
        Ptr AdbcDriverHandle ->
        Ptr AdbcDatabaseHandle ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

-- * Connection lifecycle

foreign import ccall unsafe "adbc_hs_connection_alloc"
    c_adbc_connection_alloc :: IO (Ptr AdbcConnectionHandle)

foreign import ccall unsafe "adbc_hs_connection_free"
    c_adbc_connection_free :: Ptr AdbcConnectionHandle -> IO ()

foreign import ccall safe "adbc_hs_connection_new"
    c_adbc_connection_new ::
        Ptr AdbcDriverHandle ->
        Ptr AdbcConnectionHandle ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

foreign import ccall safe "adbc_hs_connection_set_option"
    c_adbc_connection_set_option ::
        Ptr AdbcDriverHandle ->
        Ptr AdbcConnectionHandle ->
        CString ->
        CString ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

foreign import ccall safe "adbc_hs_connection_init"
    c_adbc_connection_init ::
        Ptr AdbcDriverHandle ->
        Ptr AdbcConnectionHandle ->
        Ptr AdbcDatabaseHandle ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

foreign import ccall safe "adbc_hs_connection_release"
    c_adbc_connection_release ::
        Ptr AdbcDriverHandle ->
        Ptr AdbcConnectionHandle ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

foreign import ccall safe "adbc_hs_connection_commit"
    c_adbc_connection_commit ::
        Ptr AdbcDriverHandle ->
        Ptr AdbcConnectionHandle ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

foreign import ccall safe "adbc_hs_connection_rollback"
    c_adbc_connection_rollback ::
        Ptr AdbcDriverHandle ->
        Ptr AdbcConnectionHandle ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

foreign import ccall safe "adbc_hs_connection_get_info"
    c_adbc_connection_get_info ::
        Ptr AdbcDriverHandle ->
        Ptr AdbcConnectionHandle ->
        Ptr Word32 ->
        CSize ->
        Ptr ArrowArrayStream ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

foreign import ccall safe "adbc_hs_connection_get_objects"
    c_adbc_connection_get_objects ::
        Ptr AdbcDriverHandle ->
        Ptr AdbcConnectionHandle ->
        CInt ->
        CString ->
        CString ->
        CString ->
        Ptr CString ->
        CString ->
        Ptr ArrowArrayStream ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

foreign import ccall safe "adbc_hs_connection_get_table_schema"
    c_adbc_connection_get_table_schema ::
        Ptr AdbcDriverHandle ->
        Ptr AdbcConnectionHandle ->
        CString ->
        CString ->
        CString ->
        Ptr ArrowSchema ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

foreign import ccall safe "adbc_hs_connection_get_table_types"
    c_adbc_connection_get_table_types ::
        Ptr AdbcDriverHandle ->
        Ptr AdbcConnectionHandle ->
        Ptr ArrowArrayStream ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

foreign import ccall safe "adbc_hs_connection_cancel"
    c_adbc_connection_cancel ::
        Ptr AdbcDriverHandle ->
        Ptr AdbcConnectionHandle ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

-- * Statement lifecycle

foreign import ccall unsafe "adbc_hs_statement_alloc"
    c_adbc_statement_alloc :: IO (Ptr AdbcStatementHandle)

foreign import ccall unsafe "adbc_hs_statement_free"
    c_adbc_statement_free :: Ptr AdbcStatementHandle -> IO ()

foreign import ccall safe "adbc_hs_statement_new"
    c_adbc_statement_new ::
        Ptr AdbcDriverHandle ->
        Ptr AdbcConnectionHandle ->
        Ptr AdbcStatementHandle ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

foreign import ccall safe "adbc_hs_statement_release"
    c_adbc_statement_release ::
        Ptr AdbcDriverHandle ->
        Ptr AdbcStatementHandle ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

foreign import ccall safe "adbc_hs_statement_set_option"
    c_adbc_statement_set_option ::
        Ptr AdbcDriverHandle ->
        Ptr AdbcStatementHandle ->
        CString ->
        CString ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

foreign import ccall safe "adbc_hs_statement_set_sql_query"
    c_adbc_statement_set_sql_query ::
        Ptr AdbcDriverHandle ->
        Ptr AdbcStatementHandle ->
        CString ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

foreign import ccall safe "adbc_hs_statement_prepare"
    c_adbc_statement_prepare ::
        Ptr AdbcDriverHandle ->
        Ptr AdbcStatementHandle ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

foreign import ccall safe "adbc_hs_statement_get_parameter_schema"
    c_adbc_statement_get_parameter_schema ::
        Ptr AdbcDriverHandle ->
        Ptr AdbcStatementHandle ->
        Ptr ArrowSchema ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

foreign import ccall safe "adbc_hs_statement_bind"
    c_adbc_statement_bind ::
        Ptr AdbcDriverHandle ->
        Ptr AdbcStatementHandle ->
        Ptr ArrowArray ->
        Ptr ArrowSchema ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

foreign import ccall safe "adbc_hs_statement_bind_stream"
    c_adbc_statement_bind_stream ::
        Ptr AdbcDriverHandle ->
        Ptr AdbcStatementHandle ->
        Ptr ArrowArrayStream ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

foreign import ccall safe "adbc_hs_statement_execute_query"
    c_adbc_statement_execute_query ::
        Ptr AdbcDriverHandle ->
        Ptr AdbcStatementHandle ->
        Ptr ArrowArrayStream ->
        Ptr Int64 ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

foreign import ccall safe "adbc_hs_statement_execute_schema"
    c_adbc_statement_execute_schema ::
        Ptr AdbcDriverHandle ->
        Ptr AdbcStatementHandle ->
        Ptr ArrowSchema ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

foreign import ccall safe "adbc_hs_statement_cancel"
    c_adbc_statement_cancel ::
        Ptr AdbcDriverHandle ->
        Ptr AdbcStatementHandle ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

-- * Partitioned execution, Substrait, Statistics, & Stream Errors

foreign import ccall unsafe "adbc_hs_partitions_alloc"
    c_adbc_partitions_alloc :: IO (Ptr AdbcPartitionsHandle)

foreign import ccall unsafe "adbc_hs_partitions_count"
    c_adbc_partitions_count :: Ptr AdbcPartitionsHandle -> IO CSize

foreign import ccall unsafe "adbc_hs_partitions_get"
    c_adbc_partitions_get ::
        Ptr AdbcPartitionsHandle ->
        CSize ->
        Ptr (Ptr Word8) ->
        Ptr CSize ->
        IO CInt

foreign import ccall safe "adbc_hs_partitions_release_and_free"
    c_adbc_partitions_release_and_free :: Ptr AdbcPartitionsHandle -> IO ()

foreign import ccall safe "adbc_hs_statement_execute_partitions"
    c_adbc_statement_execute_partitions ::
        Ptr AdbcDriverHandle ->
        Ptr AdbcStatementHandle ->
        Ptr ArrowSchema ->
        Ptr AdbcPartitionsHandle ->
        Ptr Int64 ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

foreign import ccall safe "adbc_hs_connection_read_partition"
    c_adbc_connection_read_partition ::
        Ptr AdbcDriverHandle ->
        Ptr AdbcConnectionHandle ->
        Ptr Word8 ->
        CSize ->
        Ptr ArrowArrayStream ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

foreign import ccall safe "adbc_hs_statement_set_substrait_plan"
    c_adbc_statement_set_substrait_plan ::
        Ptr AdbcDriverHandle ->
        Ptr AdbcStatementHandle ->
        Ptr Word8 ->
        CSize ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

foreign import ccall safe "adbc_hs_connection_get_statistics"
    c_adbc_connection_get_statistics ::
        Ptr AdbcDriverHandle ->
        Ptr AdbcConnectionHandle ->
        CString ->
        CString ->
        CString ->
        CChar ->
        Ptr ArrowArrayStream ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

foreign import ccall safe "adbc_hs_connection_get_statistic_names"
    c_adbc_connection_get_statistic_names ::
        Ptr AdbcDriverHandle ->
        Ptr AdbcConnectionHandle ->
        Ptr ArrowArrayStream ->
        Ptr AdbcErrorHandle ->
        IO AdbcStatusCode

foreign import ccall safe "adbc_hs_error_from_array_stream"
    c_adbc_error_from_array_stream ::
        Ptr AdbcDriverHandle ->
        Ptr ArrowArrayStream ->
        Ptr AdbcStatusCode ->
        IO (Ptr AdbcErrorHandle)

foreign import ccall safe "adbc_hs_arrow_stream_inspect"
    c_adbc_arrow_stream_inspect ::
        Ptr ArrowArrayStream ->
        Ptr Int64 ->
        Ptr Int64 ->
        Ptr Int64 ->
        IO CInt
