{-# LANGUAGE OverloadedStrings #-}

-- | Platform-independent ADBC driver discovery via 'DriverSource',
-- t'LoadFlags', and ADBC 1.1 TOML driver manifests (@<slug>.toml@).
module Database.ADBC.DriverResolve (
    LoadFlags (..),
    defaultLoadFlags,
    ResolvedDriver (..),
    ManifestError (..),
    ManifestParseError (..),
    resolveDriver,
    resolveDriverWithFlags,
    parseDriverManifest,
    parseDriverManifestDetailed,
    currentPlatformKey,
    deriveEntrypoint,
) where

import Control.Exception (Exception, throwIO)
import Control.Monad (filterM)
import qualified Data.ByteString as BS
import Data.Char (isSpace)
import Data.Maybe (catMaybes, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import qualified Data.Text.IO as TIO
import Foreign (allocaBytes)
import System.Directory (doesFileExist, getHomeDirectory)
import System.Environment (lookupEnv)
import System.FilePath (
    isRelative,
    searchPathSeparator,
    takeDirectory,
    (</>),
 )
import qualified System.Info as SysInfo

import Database.ADBC.Driver (DriverSource (..))
import qualified Database.ADBC.FFI as FFI

-- | Controls which locations are searched when resolving an ADBC driver
-- manifest or shared library (mirrors @AdbcLoadFlags@ in @adbc_driver_manager.h@).
data LoadFlags = LoadFlags
    { loadFlagSearchEnv :: !Bool
    -- ^ Search directories listed in @ADBC_DRIVER_PATH@, @VIRTUAL_ENV@, and @CONDA_PREFIX@.
    , loadFlagSearchUser :: !Bool
    -- ^ Search the per-user ADBC driver configuration directory.
    , loadFlagSearchSystem :: !Bool
    -- ^ Search system-wide ADBC driver directories (e.g. @/etc/adbc/drivers@).
    , loadFlagAllowRelativePaths :: !Bool
    -- ^ Allow relative shared library paths inside driver manifests.
    }
    deriving (Eq, Show)

-- | Default t'LoadFlags' enabling environment, user, system, and relative path lookup.
defaultLoadFlags :: LoadFlags
defaultLoadFlags =
    LoadFlags
        { loadFlagSearchEnv = True
        , loadFlagSearchUser = True
        , loadFlagSearchSystem = True
        , loadFlagAllowRelativePaths = True
        }

-- | Pure parse error for an ADBC 1.1 TOML driver manifest.
data ManifestParseError
    = ParseUnsupportedVersion !Text
    | ParseMissingDriverShared
    | ParseMissingPlatform !Text ![Text]
    | ParseEmptySharedLibrary !Text
    | ParseUnclosedInlineTable
    deriving (Eq, Show)

-- | Exception raised when an ADBC TOML driver manifest is invalid or lacks
-- a shared library entry for the current platform.
data ManifestError
    = ManifestUnsupportedVersion
        { manifestPath :: !FilePath
        , manifestVersion :: !Text
        }
    | ManifestMissingDriverShared
        { manifestPath :: !FilePath
        }
    | ManifestMissingSharedLibrary
        { manifestPath :: !FilePath
        , manifestPlatform :: !Text
        , manifestAvailablePlatforms :: ![Text]
        }
    | ManifestEmptySharedLibrary
        { manifestPath :: !FilePath
        , manifestPlatform :: !Text
        }
    | ManifestRelativePathDisallowed
        { manifestPath :: !FilePath
        , manifestLibraryPath :: !FilePath
        }
    | ManifestUnclosedInlineTable
        { manifestPath :: !FilePath
        }
    deriving (Eq)

instance Show ManifestError where
    show (ManifestUnsupportedVersion path ver) =
        "adbc-hs: driver manifest '"
            ++ path
            ++ "' has unsupported manifest_version '"
            ++ T.unpack ver
            ++ "' (expected 1)"
    show (ManifestMissingDriverShared path) =
        "adbc-hs: driver manifest '"
            ++ path
            ++ "' is missing Driver.shared"
    show (ManifestMissingSharedLibrary path plat avail) =
        "adbc-hs: driver manifest '"
            ++ path
            ++ "' does not define [Driver.shared]."
            ++ T.unpack plat
            ++ if null avail
                then " or Driver.shared"
                else " (available: " ++ T.unpack (T.intercalate ", " avail) ++ ")"
    show (ManifestEmptySharedLibrary path plat) =
        "adbc-hs: driver manifest '"
            ++ path
            ++ "' has empty library path for "
            ++ T.unpack plat
    show (ManifestRelativePathDisallowed path libPath) =
        "adbc-hs: driver manifest '"
            ++ path
            ++ "' specifies relative library path '"
            ++ libPath
            ++ "' but relative paths are disallowed by LoadFlags"
    show (ManifestUnclosedInlineTable path) =
        "adbc-hs: driver manifest '"
            ++ path
            ++ "' contains an unclosed inline table '{'"

instance Exception ManifestError

-- | Result of resolving a 'DriverSource' before @dlopen@.
data ResolvedDriver = ResolvedDriver
    { resolvedCandidates :: ![FilePath]
    -- ^ Shared library paths or sonames to try in order.
    , resolvedEntrypoint :: !(Maybe Text)
    -- ^ Optional entrypoint discovered from a manifest or known driver convention.
    , resolvedSearchedDirs :: ![FilePath]
    -- ^ Manifest / library directories searched (for diagnostics).
    }
    deriving (Eq, Show)

-- | Platform key used in @[Driver.shared]@ tables of ADBC TOML manifests
-- (e.g. @"linux_amd64"@, @"macos_arm64"@, @"windows_amd64"@).
currentPlatformKey :: Text
currentPlatformKey = osPart <> "_" <> archPart
  where
    osPart = case SysInfo.os of
        "darwin" -> "macos"
        "mingw32" -> "windows"
        other -> T.pack other
    archPart = case SysInfo.arch of
        "x86_64" -> "amd64"
        "aarch64" -> "arm64"
        "i386" -> "386"
        "powerpc64le" -> "ppc64le"
        other -> T.pack other

-- | Derive the default ADBC entrypoint symbol name from a library path per @adbc.h@.
deriveEntrypoint :: FilePath -> IO Text
deriveEntrypoint path =
    BS.useAsCString (TE.encodeUtf8 (T.pack path)) $ \cPath ->
        allocaBytes 300 $ \outBuf -> do
            FFI.c_adbc_derive_entrypoint cPath outBuf 300
            TE.decodeUtf8With TEE.lenientDecode <$> BS.packCString outBuf

-- | Resolve a 'DriverSource' using 'defaultLoadFlags'.
resolveDriver :: DriverSource -> Maybe Text -> IO ResolvedDriver
resolveDriver = resolveDriverWithFlags defaultLoadFlags

-- | Resolve a 'DriverSource' respecting the given t'LoadFlags'.
resolveDriverWithFlags :: LoadFlags -> DriverSource -> Maybe Text -> IO ResolvedDriver
resolveDriverWithFlags _ (DriverSharedLibrary libPath) explicitEntry =
    pure
        ( ResolvedDriver
            { resolvedCandidates = [libPath]
            , resolvedEntrypoint = explicitEntry
            , resolvedSearchedDirs = []
            }
        )
resolveDriverWithFlags flags (DriverManifestFile mPath) explicitEntry = do
    exists <- doesFileExist mPath
    if not exists
        then
            pure
                ( ResolvedDriver
                    { resolvedCandidates = []
                    , resolvedEntrypoint = explicitEntry
                    , resolvedSearchedDirs = [takeDirectory mPath]
                    }
                )
        else resolveFromManifest flags mPath explicitEntry [takeDirectory mPath]
resolveDriverWithFlags flags (DriverSlug rawSlug) explicitEntry = do
    let slug = T.unpack rawSlug
    searchDirs <- driverSearchDirs flags
    mManifest <- findManifest slug searchDirs
    case mManifest of
        Just mPath ->
            resolveFromManifest flags mPath explicitEntry searchDirs
        Nothing -> do
            extraLibDirs <- extraLibrarySearchDirs flags
            let libNames = platformLibraryNames slug
                allLibDirs = searchDirs ++ extraLibDirs
                dirCandidates =
                    [ d </> name
                    | d <- allLibDirs
                    , name <- libNames
                    ]
            existingInDirs <- filterM doesFileExist dirCandidates
            let candidates =
                    if loadFlagSearchSystem flags
                        then existingInDirs ++ libNames
                        else existingInDirs
                inferredEntry =
                    case explicitEntry of
                        Just e -> Just e
                        Nothing -> knownDriverEntrypoint rawSlug
            pure
                ( ResolvedDriver
                    { resolvedCandidates = candidates
                    , resolvedEntrypoint = inferredEntry
                    , resolvedSearchedDirs = allLibDirs
                    }
                )

resolveFromManifest ::
    LoadFlags -> FilePath -> Maybe Text -> [FilePath] -> IO ResolvedDriver
resolveFromManifest flags mPath explicitEntry searchDirs = do
    content <- TIO.readFile mPath
    case parseDriverManifestDetailed currentPlatformKey content of
        Left (ParseUnsupportedVersion ver) ->
            throwIO (ManifestUnsupportedVersion mPath ver)
        Left ParseMissingDriverShared ->
            throwIO (ManifestMissingDriverShared mPath)
        Left (ParseMissingPlatform plat avail) ->
            throwIO (ManifestMissingSharedLibrary mPath plat avail)
        Left (ParseEmptySharedLibrary plat) ->
            throwIO (ManifestEmptySharedLibrary mPath plat)
        Left ParseUnclosedInlineTable ->
            throwIO (ManifestUnclosedInlineTable mPath)
        Right (libPath, mEntry) -> do
            resolvedPath <-
                if isRelative libPath
                    then
                        if loadFlagAllowRelativePaths flags
                            then pure (takeDirectory mPath </> libPath)
                            else throwIO (ManifestRelativePathDisallowed mPath libPath)
                    else pure libPath
            pure
                ( ResolvedDriver
                    { resolvedCandidates = [resolvedPath]
                    , resolvedEntrypoint =
                        case explicitEntry of
                            Just e -> Just e
                            Nothing -> mEntry
                    , resolvedSearchedDirs = searchDirs
                    }
                )

knownDriverEntrypoint :: Text -> Maybe Text
knownDriverEntrypoint "duckdb" = Just "duckdb_adbc_init"
knownDriverEntrypoint _ = Nothing

platformLibraryNames :: String -> [FilePath]
platformLibraryNames slug = case SysInfo.os of
    "darwin" ->
        [ "libadbc_driver_" ++ slug ++ ".dylib"
        , "lib" ++ slug ++ ".dylib"
        ]
    "mingw32" ->
        [ "adbc_driver_" ++ slug ++ ".dll"
        , slug ++ ".dll"
        ]
    _ ->
        [ "libadbc_driver_" ++ slug ++ ".so"
        , "lib" ++ slug ++ ".so"
        ]

driverSearchDirs :: LoadFlags -> IO [FilePath]
driverSearchDirs flags = do
    envDirs <-
        if loadFlagSearchEnv flags
            then do
                envPath <- lookupEnv "ADBC_DRIVER_PATH"
                let fromEnv = maybe [] splitSearchPath envPath
                mVenv <- lookupEnv "VIRTUAL_ENV"
                mConda <- lookupEnv "CONDA_PREFIX"
                pure
                    ( fromEnv
                        ++ catMaybes
                            [ (</> "etc" </> "adbc" </> "drivers") <$> mVenv
                            , (</> "etc" </> "adbc" </> "drivers") <$> mConda
                            ]
                    )
            else pure []
    userDirs <-
        if loadFlagSearchUser flags
            then userDriverDirs
            else pure []
    let sysDirs =
            if loadFlagSearchSystem flags
                then case SysInfo.os of
                    "darwin" ->
                        [ "/Library/Application Support/ADBC/Drivers"
                        , "/etc/adbc/drivers"
                        ]
                    "mingw32" -> []
                    _ -> ["/etc/adbc/drivers"]
                else []
    pure (envDirs ++ userDirs ++ sysDirs)

-- | Additional directories searched for driver shared libraries when no TOML
-- manifest is found (e.g. Conda environments and Homebrew on macOS).
extraLibrarySearchDirs :: LoadFlags -> IO [FilePath]
extraLibrarySearchDirs flags = do
    condaLibs <-
        if loadFlagSearchEnv flags
            then do
                mConda <- lookupEnv "CONDA_PREFIX"
                pure $ case (SysInfo.os, mConda) of
                    ("mingw32", Just c) -> [c </> "Library" </> "bin"]
                    (_, Just c) -> [c </> "lib"]
                    _ -> []
            else pure []
    let sysLibs =
            if loadFlagSearchSystem flags
                then case SysInfo.os of
                    "darwin" -> ["/opt/homebrew/lib", "/usr/local/lib"]
                    _ -> []
                else []
    pure (condaLibs ++ sysLibs)

userDriverDirs :: IO [FilePath]
userDriverDirs = case SysInfo.os of
    "darwin" -> do
        home <- getHomeDirectory
        pure [home </> "Library" </> "Application Support" </> "ADBC" </> "Drivers"]
    "mingw32" -> do
        mLocal <- lookupEnv "LOCALAPPDATA"
        mRoaming <- lookupEnv "APPDATA"
        pure
            ( catMaybes
                [ (</> "ADBC" </> "Drivers") <$> mLocal
                , (</> "ADBC" </> "Drivers") <$> mRoaming
                ]
            )
    _ -> do
        mXdg <- lookupEnv "XDG_CONFIG_HOME"
        home <- getHomeDirectory
        let base = maybe (home </> ".config") id mXdg
        pure [base </> "adbc" </> "drivers"]

splitSearchPath :: String -> [FilePath]
splitSearchPath [] = []
splitSearchPath s =
    let (chunk, rest) = break (== searchPathSeparator) s
        tailParts = case rest of
            [] -> []
            (_ : xs) -> splitSearchPath xs
     in if null chunk then tailParts else chunk : tailParts

findManifest :: String -> [FilePath] -> IO (Maybe FilePath)
findManifest slug dirs = do
    let candidates = [d </> (slug ++ ".toml") | d <- dirs]
    existing <- filterM doesFileExist candidates
    pure (listToMaybe existing)

-- | Parse an ADBC 1.1 TOML driver manifest, extracting the shared library path
-- for @platformKey@ (e.g. @"linux_amd64"@) and optional @entrypoint@.
parseDriverManifest :: Text -> Text -> Maybe (FilePath, Maybe Text)
parseDriverManifest platformKey src =
    case parseDriverManifestDetailed platformKey src of
        Right res -> Just res
        Left _ -> Nothing

-- | Parse an ADBC 1.1 TOML driver manifest with structured diagnostics
-- matching the ADBC driver manager specification.
parseDriverManifestDetailed ::
    Text -> Text -> Either ManifestParseError (FilePath, Maybe Text)
parseDriverManifestDetailed platformKey src = do
    logicalLines <- joinMultilineTables (map (T.strip . stripComment) (T.lines src))
    let (_, pairs) = foldl step ("", []) logicalLines
    case lookup "manifest_version" pairs of
        Nothing -> Right ()
        Just v
            | T.strip v == "1" -> Right ()
            | otherwise -> Left (ParseUnsupportedVersion (T.strip v))
    let mPlatformShared = lookup ("Driver.shared." <> platformKey) pairs
        mTopShared =
            case lookup "Driver.shared" pairs of
                Just v -> Just v
                Nothing -> lookup "shared" pairs
        availPlatforms =
            [ T.drop (T.length "Driver.shared.") k
            | (k, _) <- pairs
            , "Driver.shared." `T.isPrefixOf` k
            ]
        mEntry =
            case lookup "Driver.entrypoint" pairs of
                Just v -> Just v
                Nothing -> lookup "entrypoint" pairs
    rawLib <- case mPlatformShared of
        Just p -> Right p
        Nothing -> case mTopShared of
            Just p -> Right p
            Nothing ->
                if null availPlatforms
                    then Left ParseMissingDriverShared
                    else Left (ParseMissingPlatform platformKey (reverse availPlatforms))
    if T.null (T.strip rawLib)
        then Left (ParseEmptySharedLibrary platformKey)
        else Right (T.unpack rawLib, mEntry)
  where
    step (sec, acc) rawLine =
        let line = T.strip (stripComment rawLine)
         in if T.null line
                then (sec, acc)
                else
                    if "[" `T.isPrefixOf` line && "]" `T.isSuffixOf` line
                        then
                            let newSec = normalizeKey (T.drop 1 (T.dropEnd 1 line))
                             in (newSec, acc)
                        else case T.breakOn "=" line of
                            (kRaw, vWithEq)
                                | not (T.null vWithEq) ->
                                    let k = normalizeKey kRaw
                                        vRaw = T.strip (T.drop 1 vWithEq)
                                        fullKey = if T.null sec then k else sec <> "." <> k
                                        newPairs = parseTomlValue fullKey vRaw
                                     in (sec, reverse newPairs ++ acc)
                            _ -> (sec, acc)

    normalizeKey :: Text -> Text
    normalizeKey =
        T.intercalate "." . map (unquoteTomlString . T.strip) . splitOutsideQuotes '.'

    parseTomlValue :: Text -> Text -> [(Text, Text)]
    parseTomlValue prefix val
        | "{" `T.isPrefixOf` val && "}" `T.isSuffixOf` val =
            let inner = T.strip (T.drop 1 (T.dropEnd 1 val))
             in concatMap (parseInlineEntry prefix) (splitOutsideQuotes ',' inner)
        | otherwise = [(prefix, unquoteTomlString val)]

    parseInlineEntry :: Text -> Text -> [(Text, Text)]
    parseInlineEntry prefix entry =
        case T.breakOn "=" (T.strip entry) of
            (kRaw, vWithEq)
                | not (T.null vWithEq) ->
                    let k = normalizeKey kRaw
                        vRaw = T.strip (T.drop 1 vWithEq)
                     in parseTomlValue (prefix <> "." <> k) vRaw
            _ -> []

splitOutsideQuotes :: Char -> Text -> [Text]
splitOutsideQuotes sep = map T.pack . go Nothing (0 :: Int) "" . T.unpack
  where
    go _ _ acc [] = [reverse acc | not (null acc)]
    go Nothing 0 acc (c : xs)
        | c == sep = reverse acc : go Nothing 0 "" xs
    go Nothing d acc ('{' : xs) = go Nothing (d + 1) ('{' : acc) xs
    go Nothing d acc ('}' : xs) = go Nothing (max 0 (d - 1)) ('}' : acc) xs
    go Nothing d acc ('"' : xs) = go (Just '"') d ('"' : acc) xs
    go Nothing d acc ('\'' : xs) = go (Just '\'') d ('\'' : acc) xs
    go (Just '"') d acc ('\\' : c : xs) = go (Just '"') d (c : '\\' : acc) xs
    go (Just '"') d acc ('"' : xs) = go Nothing d ('"' : acc) xs
    go (Just '\'') d acc ('\'' : xs) = go Nothing d ('\'' : acc) xs
    go q d acc (c : xs) = go q d (c : acc) xs

-- | Join lines while inside a TOML inline table (@{ ... }@), rejecting unclosed braces.
joinMultilineTables :: [Text] -> Either ManifestParseError [Text]
joinMultilineTables = go (0 :: Int) Nothing []
  where
    go d mBuf acc []
        | d > 0 = Left ParseUnclosedInlineTable
        | otherwise = Right (reverse (maybe acc (: acc) mBuf))
    go 0 Nothing acc (l : ls)
        | T.null l = go 0 Nothing acc ls
        | otherwise =
            let d' = braceDelta 0 l
             in if d' > 0
                    then go d' (Just l) acc ls
                    else go 0 Nothing (l : acc) ls
    go d (Just buf) acc (l : ls)
        | T.null l = go d (Just buf) acc ls
        | otherwise =
            let combined = buf <> " " <> l
                d' = braceDelta d l
             in if d' > 0
                    then go d' (Just combined) acc ls
                    else go 0 Nothing (combined : acc) ls
    go d Nothing acc ls = go d (Just "") acc ls

    braceDelta :: Int -> Text -> Int
    braceDelta start = count Nothing start . T.unpack
      where
        count _ d [] = d
        count Nothing d ('{' : xs) = count Nothing (d + 1) xs
        count Nothing d ('}' : xs) = count Nothing (max 0 (d - 1)) xs
        count Nothing d ('"' : xs) = count (Just '"') d xs
        count Nothing d ('\'' : xs) = count (Just '\'') d xs
        count (Just '"') d ('\\' : _ : xs) = count (Just '"') d xs
        count (Just '"') d ('"' : xs) = count Nothing d xs
        count (Just '\'') d ('\'' : xs) = count Nothing d xs
        count q d (_ : xs) = count q d xs

stripComment :: Text -> Text
stripComment = go False Nothing . T.unpack
  where
    go _ _ [] = ""
    go False Nothing ('#' : _) = ""
    go False Nothing ('"' : xs) = T.cons '"' (go False (Just '"') xs)
    go False Nothing ('\'' : xs) = T.cons '\'' (go False (Just '\'') xs)
    go False (Just '"') ('\\' : c : xs) = T.cons '\\' (T.cons c (go False (Just '"') xs))
    go False (Just '"') ('"' : xs) = T.cons '"' (go False Nothing xs)
    go False (Just '\'') ('\'' : xs) = T.cons '\'' (go False Nothing xs)
    go esc q (c : xs) = T.cons c (go esc q xs)

unquoteTomlString :: Text -> Text
unquoteTomlString t
    | "\"" `T.isPrefixOf` t && "\"" `T.isSuffixOf` t && T.length t >= 2 =
        unescapeBasic (T.drop 1 (T.dropEnd 1 t))
    | "'" `T.isPrefixOf` t && "'" `T.isSuffixOf` t && T.length t >= 2 =
        T.drop 1 (T.dropEnd 1 t)
    | otherwise = T.dropWhileEnd isSpace t

unescapeBasic :: Text -> Text
unescapeBasic = T.pack . go . T.unpack
  where
    go [] = []
    go ('\\' : '\\' : xs) = '\\' : go xs
    go ('\\' : '"' : xs) = '"' : go xs
    go ('\\' : 'n' : xs) = '\n' : go xs
    go ('\\' : 't' : xs) = '\t' : go xs
    go (c : xs) = c : go xs
