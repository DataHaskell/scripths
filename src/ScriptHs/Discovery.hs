{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | API discovery (@search@, @browse@, @info@, @type@) sharing the exact same
package resolution plan ("ScriptHs.Run.resolveEnv") as script execution (R2, R3).

Because discovery runs GHCi inside the resolved throwaway Cabal project, local
source edits are reflected immediately and a released Hackage version is never
silently substituted for an explicitly requested local checkout.
-}
module ScriptHs.Discovery (
    DiscoveryKind (..),
    DiscoveryStatus (..),
    SymbolMatch (..),
    DiscoveryResult (..),
    searchApi,
    browseModule,
    browseModuleFiltered,
    infoSymbol,
    typeExpr,

    -- * Rendering
    renderDiscoveryText,
    encodeDiscoveryJson,

    -- * Pure helpers exposed for testing
    parseBrowseOutput,
    filterBrowseMatches,
    parseGhcEnvironment,
    matchPackageUnitId,
    simplifyBrowseType,
    rankMatches,
    suggestImportLine,
    splitCamelTokens,
    splitQualified,
    sanitizeSingleLineExpr,
) where

import Control.Exception (IOException, catch, finally)
import Data.Char (isAlphaNum, isDigit, isLower, isUpper, toLower)
import Data.List (nub, sortBy)
import Data.Maybe (fromMaybe, isNothing, mapMaybe)
import Data.Ord (Down (..), comparing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory (doesFileExist, removeFile)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (CreateProcess (cwd), proc)

import ScriptHs.Compiled (isValidModuleName)
import ScriptHs.Diagnostic (
    Diagnostic (..),
    DiagnosticKind (..),
    PackageEntry (..),
    encodeDiagnosticJson,
    isErrorDiagnostic,
    parseStderrDiagnostics,
    renderDiagnosticText,
 )
import ScriptHs.Json (JValue (..), encodeJson, jObject)
import ScriptHs.Parser (CabalMeta (..))
import ScriptHs.Repl (scripthsIO, scrubInternalNames)
import ScriptHs.Run (
    ProcessOutcome (..),
    ResolvedEnv (..),
    ResolvedLocalPkg (..),
    RunOptions (..),
    acquireBuildDir,
    cabalArgsWithBuildDir,
    cabalExecGhciArgs,
    findReusableWorkspace,
    ghcSupportsJsonDiagnostics,
    resolveEnv,
    runProcessBounded,
    splitStreamByMarkers,
    vlog,
 )

-- | Which discovery operation was requested.
data DiscoveryKind
    = DiscoverSearch
    | DiscoverBrowse
    | DiscoverInfo
    | DiscoverType
    deriving (Show, Eq)

discoveryKindText :: DiscoveryKind -> Text
discoveryKindText DiscoverSearch = "search"
discoveryKindText DiscoverBrowse = "browse"
discoveryKindText DiscoverInfo = "info"
discoveryKindText DiscoverType = "type"

-- | Outcome of a discovery request, distinguishing absence from unavailability.
data DiscoveryStatus
    = DiscoveryOk
    | DiscoveryNotFound
    | DiscoveryFailed
    | DiscoveryUnavailable
    | DiscoveryTimeout
    deriving (Show, Eq)

discoveryStatusText :: DiscoveryStatus -> Text
discoveryStatusText DiscoveryOk = "ok"
discoveryStatusText DiscoveryNotFound = "not_found"
discoveryStatusText DiscoveryFailed = "failed"
discoveryStatusText DiscoveryUnavailable = "unavailable"
discoveryStatusText DiscoveryTimeout = "timeout"

-- | A single exported symbol discovered from an active package or module.
data SymbolMatch = SymbolMatch
    { smQualifiedName :: Text
    , smName :: Text
    , smModule :: Text
    , smType :: Text
    , smPackage :: Text
    , smVersion :: Maybe Text
    , smOrigin :: Text
    , smImport :: Text
    , smDoc :: Maybe Text
    }
    deriving (Show, Eq)

-- | Structured result returned by all discovery functions.
data DiscoveryResult = DiscoveryResult
    { drKind :: DiscoveryKind
    , drQuery :: Text
    , drStatus :: DiscoveryStatus
    , drExitCode :: Int
    , drPackages :: [PackageEntry]
    , drMatches :: [SymbolMatch]
    , drRawText :: Maybe Text
    -- ^ For @info@ and @type@, the raw GHCi output (scrubbed).
    , drDiagnostics :: [Diagnostic]
    , drMessage :: Maybe Text
    -- ^ Human-readable note (e.g. honest absence report or unavailability reason).
    , drDurationMs :: Int
    }
    deriving (Show, Eq)

-- | Search exported symbols by name, intent, or type signature.
searchApi :: RunOptions -> Int -> Text -> IO DiscoveryResult
searchApi opts limit query = do
    t0 <- getMonotonicTimeNSec
    let sentinelPath = discoveryProjectKey opts
    envRes <- resolveEnv opts sentinelPath mempty [] []
    case envRes of
        Left err -> do
            dur <- elapsedMs t0
            pure (unavailableResult DiscoverSearch query dur err)
        Right env -> do
            targetMods <- collectTargetModulesIO env opts
            vlog
                opts
                ("search indexing " <> T.pack (show (length targetMods)) <> " module(s)")
            if null targetMods
                then do
                    dur <- elapsedMs t0
                    pure
                        DiscoveryResult
                            { drKind = DiscoverSearch
                            , drQuery = query
                            , drStatus = DiscoveryNotFound
                            , drExitCode = 0
                            , drPackages = rePackageEntries env
                            , drMatches = []
                            , drRawText = Nothing
                            , drDiagnostics = []
                            , drMessage = Just ("No modules indexed for query: " <> query)
                            , drDurationMs = dur
                            }
                else do
                    res <- runGhciBrowse env opts targetMods
                    dur <- elapsedMs t0
                    case res of
                        Left (st, code, msg, diags) ->
                            pure
                                DiscoveryResult
                                    { drKind = DiscoverSearch
                                    , drQuery = query
                                    , drStatus = st
                                    , drExitCode = code
                                    , drPackages = rePackageEntries env
                                    , drMatches = []
                                    , drRawText = Nothing
                                    , drDiagnostics = diags
                                    , drMessage = Just msg
                                    , drDurationMs = dur
                                    }
                        Right modOutputs -> do
                            localDocs <- loadLocalDocs (reLocalPkgs env)
                            let allSyms =
                                    concatMap
                                        ( \(mName, pkgName, mVer, origin, raw) ->
                                            attachDocs localDocs $
                                                parseBrowseOutput mName pkgName mVer origin raw
                                        )
                                        modOutputs
                                ranked = take (max 1 limit) (rankMatches query allSyms)
                                (st, mMsg)
                                    | null ranked =
                                        ( DiscoveryNotFound
                                        , Just ("No matching exports found for '" <> query <> "'.")
                                        )
                                    | otherwise = (DiscoveryOk, Nothing)
                            pure
                                DiscoveryResult
                                    { drKind = DiscoverSearch
                                    , drQuery = query
                                    , drStatus = st
                                    , drExitCode = 0
                                    , drPackages = rePackageEntries env
                                    , drMatches = ranked
                                    , drRawText = Nothing
                                    , drDiagnostics = []
                                    , drMessage = mMsg
                                    , drDurationMs = dur
                                    }

-- | Browse all exports of a specific module.
browseModule :: RunOptions -> Text -> IO DiscoveryResult
browseModule opts = browseModuleFiltered opts []

{- | Browse exports of a specific module, optionally filtering results with one
or more @--match@ patterns while keeping module headers, full signatures, and
attached Haddock docs intact.
-}
browseModuleFiltered :: RunOptions -> [Text] -> Text -> IO DiscoveryResult
browseModuleFiltered opts matchPats rawModName = do
    t0 <- getMonotonicTimeNSec
    let modName = T.strip rawModName
    case validateMatchPatterns matchPats of
        Left err -> do
            dur <- elapsedMs t0
            pure
                DiscoveryResult
                    { drKind = DiscoverBrowse
                    , drQuery = modName
                    , drStatus = DiscoveryFailed
                    , drExitCode = 2
                    , drPackages = []
                    , drMatches = []
                    , drRawText = Nothing
                    , drDiagnostics = []
                    , drMessage = Just ("Invalid --match regex: " <> err)
                    , drDurationMs = dur
                    }
        Right ()
            | not (isValidModuleName modName) -> do
                dur <- elapsedMs t0
                pure
                    DiscoveryResult
                        { drKind = DiscoverBrowse
                        , drQuery = modName
                        , drStatus = DiscoveryFailed
                        , drExitCode = 2
                        , drPackages = []
                        , drMatches = []
                        , drRawText = Nothing
                        , drDiagnostics = []
                        , drMessage = Just ("Invalid Haskell module name: " <> modName)
                        , drDurationMs = dur
                        }
            | otherwise -> do
                let sentinelPath = discoveryProjectKey opts
                envRes <- resolveEnv opts sentinelPath mempty [] []
                case envRes of
                    Left err -> do
                        dur <- elapsedMs t0
                        pure (unavailableResult DiscoverBrowse modName dur err)
                    Right env -> do
                        let (pkgName, mVer, origin) = moduleOrigin env modName
                        res <- runGhciBrowse env opts [(modName, pkgName, mVer, origin)]
                        dur <- elapsedMs t0
                        case res of
                            Left (st, code, msg, diags) ->
                                pure
                                    DiscoveryResult
                                        { drKind = DiscoverBrowse
                                        , drQuery = modName
                                        , drStatus = st
                                        , drExitCode = code
                                        , drPackages = rePackageEntries env
                                        , drMatches = []
                                        , drRawText = Nothing
                                        , drDiagnostics = diags
                                        , drMessage = Just msg
                                        , drDurationMs = dur
                                        }
                            Right [(_, _, _, _, raw)] -> do
                                localDocs <- loadLocalDocs (reLocalPkgs env)
                                let allSyms =
                                        attachDocs localDocs $
                                            parseBrowseOutput modName pkgName mVer origin raw
                                    syms = case filterBrowseMatches matchPats allSyms of
                                        Right xs -> xs
                                        Left _ -> []
                                if null allSyms
                                    then
                                        pure
                                            DiscoveryResult
                                                { drKind = DiscoverBrowse
                                                , drQuery = modName
                                                , drStatus = DiscoveryNotFound
                                                , drExitCode = 0
                                                , drPackages = rePackageEntries env
                                                , drMatches = []
                                                , drRawText = Nothing
                                                , drDiagnostics = []
                                                , drMessage =
                                                    Just ("Module '" <> modName <> "' has no exports or could not be found.")
                                                , drDurationMs = dur
                                                }
                                    else
                                        if null syms
                                            then
                                                pure
                                                    DiscoveryResult
                                                        { drKind = DiscoverBrowse
                                                        , drQuery = modName
                                                        , drStatus = DiscoveryNotFound
                                                        , drExitCode = 0
                                                        , drPackages = rePackageEntries env
                                                        , drMatches = []
                                                        , drRawText = Nothing
                                                        , drDiagnostics = []
                                                        , drMessage =
                                                            Just
                                                                ( "No exports in '"
                                                                    <> modName
                                                                    <> "' matched: "
                                                                    <> T.intercalate ", " matchPats
                                                                )
                                                        , drDurationMs = dur
                                                        }
                                            else
                                                pure
                                                    DiscoveryResult
                                                        { drKind = DiscoverBrowse
                                                        , drQuery = modName
                                                        , drStatus = DiscoveryOk
                                                        , drExitCode = 0
                                                        , drPackages = rePackageEntries env
                                                        , drMatches = syms
                                                        , drRawText = Nothing
                                                        , drDiagnostics = []
                                                        , drMessage = Nothing
                                                        , drDurationMs = dur
                                                        }
                            Right _ ->
                                pure (unavailableResult DiscoverBrowse modName dur "unexpected browse output")

-- | Inspect a qualified or unqualified symbol with GHCi @:info@.
infoSymbol :: RunOptions -> Text -> IO DiscoveryResult
infoSymbol opts sym = do
    t0 <- getMonotonicTimeNSec
    let cleanSym = sanitizeSingleLineExpr sym
        sentinelPath = discoveryProjectKey opts
    envRes <- resolveEnv opts sentinelPath mempty [] []
    case envRes of
        Left err -> do
            dur <- elapsedMs t0
            pure (unavailableResult DiscoverInfo cleanSym dur err)
        Right env -> do
            let (mMod, bareSym) = splitQualified cleanSym
                importLines = case mMod of
                    Just m -> ["import qualified " <> m]
                    Nothing ->
                        [ "import " <> m
                        | p <- reLocalPkgs env
                        , m <- rlpExposedModules p
                        ]
                cmd = ":info " <> cleanSym
            runGhciSingleQuery
                env
                opts
                DiscoverInfo
                cleanSym
                importLines
                cmd
                t0
                bareSym
                mMod

-- | Infer the type of an expression with GHCi @:type@.
typeExpr :: RunOptions -> Text -> IO DiscoveryResult
typeExpr opts expr = do
    t0 <- getMonotonicTimeNSec
    let cleanExpr = sanitizeSingleLineExpr expr
        sentinelPath = discoveryProjectKey opts
    envRes <- resolveEnv opts sentinelPath mempty [] []
    case envRes of
        Left err -> do
            dur <- elapsedMs t0
            pure (unavailableResult DiscoverType cleanExpr dur err)
        Right env -> do
            let referencedMods = extractQualifiedModules cleanExpr
                localMods = concatMap rlpExposedModules (reLocalPkgs env)
                importLines =
                    nub $
                        ["import qualified " <> m | m <- referencedMods]
                            ++ ["import qualified " <> m | m <- localMods]
                cmd = ":type " <> cleanExpr
            runGhciSingleQuery
                env
                opts
                DiscoverType
                cleanExpr
                importLines
                cmd
                t0
                cleanExpr
                Nothing

runGhciSingleQuery ::
    ResolvedEnv ->
    RunOptions ->
    DiscoveryKind ->
    Text ->
    [Text] ->
    Text ->
    Word64 ->
    Text ->
    Maybe Text ->
    IO DiscoveryResult
runGhciSingleQuery env opts kind query importLines cmd t0 bareSym mMod = do
    nowNs <- getMonotonicTimeNSec
    let nonce = T.pack (show (nowNs `mod` 1000000007))
        startMark = "---SCRIPTHS_DISC_START_" <> nonce <> "---"
        endMark = "---SCRIPTHS_DISC_END_" <> nonce <> "---"
        ghciScript =
            T.unlines $
                [ "import qualified System.IO as " <> scripthsIO
                ]
                    ++ importLines
                    ++ [ scripthsIO
                            <> ".hPutStrLn "
                            <> scripthsIO
                            <> ".stdout "
                            <> T.pack (show (T.unpack startMark))
                       , scripthsIO
                            <> ".hPutStrLn "
                            <> scripthsIO
                            <> ".stderr "
                            <> T.pack (show (T.unpack startMark))
                       , scripthsIO <> ".hFlush " <> scripthsIO <> ".stdout"
                       , scripthsIO <> ".hFlush " <> scripthsIO <> ".stderr"
                       , cmd
                       , scripthsIO <> ".hFlush " <> scripthsIO <> ".stdout"
                       , scripthsIO <> ".hFlush " <> scripthsIO <> ".stderr"
                       , scripthsIO
                            <> ".hPutStrLn "
                            <> scripthsIO
                            <> ".stdout "
                            <> T.pack (show (T.unpack endMark))
                       , scripthsIO
                            <> ".hPutStrLn "
                            <> scripthsIO
                            <> ".stderr "
                            <> T.pack (show (T.unpack endMark))
                       , scripthsIO <> ".hFlush " <> scripthsIO <> ".stdout"
                       , scripthsIO <> ".hFlush " <> scripthsIO <> ".stderr"
                       ]
        ghciPath = reProjectDir env </> ("discover-" <> T.unpack nonce <> ".ghci")
    TIO.writeFile ghciPath ghciScript
    jsonDiag <- ghcSupportsJsonDiagnostics
    mWorkspace <- findReusableWorkspace env opts
    outcome <- case mWorkspace of
        Just (wsRoot, pkgFlags) -> do
            let args =
                    cabalExecGhciArgs
                        (roOffline opts)
                        jsonDiag
                        wsRoot
                        pkgFlags
                        (reMeta env)
                        ghciPath
                cp = (proc "cabal" args){cwd = Just (reUserCwd env)}
            vlog opts ("discovery reusing workspace packagedb at " <> T.pack wsRoot)
            vlog opts ("running: cabal " <> T.unwords (map T.pack args))
            runProcessBounded cp (roTimeoutMs opts) (roMaxOutputBytes opts)
                `finally` ignoreIO (removeFile ghciPath)
        Nothing -> do
            (mBuildDir, releaseBuildDir) <- acquireBuildDir (reProjectDir env) nonce
            let args =
                    "-v0"
                        : cabalArgsWithBuildDir
                            (roOffline opts)
                            jsonDiag
                            mBuildDir
                            (reProjectDir env)
                            ghciPath
                cp = (proc "cabal" args){cwd = Just (reUserCwd env)}
            vlog
                opts
                ("discovery using throwaway cabal repl in " <> T.pack (reProjectDir env))
            vlog opts ("running: cabal " <> T.unwords (map T.pack args))
            runProcessBounded cp (roTimeoutMs opts) (roMaxOutputBytes opts)
                `finally` (ignoreIO (removeFile ghciPath) >> releaseBuildDir)
    dur <- elapsedMs t0
    case outcome of
        ProcessTimedOut{} ->
            pure
                DiscoveryResult
                    { drKind = kind
                    , drQuery = query
                    , drStatus = DiscoveryTimeout
                    , drExitCode = 124
                    , drPackages = rePackageEntries env
                    , drMatches = []
                    , drRawText = Nothing
                    , drDiagnostics = []
                    , drMessage = Just "discovery timed out"
                    , drDurationMs = dur
                    }
        ProcessFinished _ rawOut _ rawErr _ -> do
            let hasStart = startMark `T.isInfixOf` rawOut && startMark `T.isInfixOf` rawErr
            if not hasStart
                then do
                    let combined = scrubInternalNames (if T.null (T.strip rawErr) then rawOut else rawErr)
                    pure (unavailableResult kind query dur (T.strip combined))
                else do
                    let bodyOut = extractBetween startMark endMark rawOut
                        bodyErr = scrubInternalNames (extractBetween startMark endMark rawErr)
                        (diags, userErr) = parseStderrDiagnostics bodyErr
                        errDiags = filter isErrorDiagnostic diags
                        hasErr = not (null errDiags) || "Not in scope:" `T.isInfixOf` userErr
                        isNotFoundErr =
                            "Not in scope:" `T.isInfixOf` userErr
                                || (not (null errDiags) && all (\d -> diagKind d == NameError) errDiags)
                    if hasErr
                        then
                            if kind == DiscoverInfo && isNotFoundErr
                                then
                                    pure
                                        DiscoveryResult
                                            { drKind = kind
                                            , drQuery = query
                                            , drStatus = DiscoveryNotFound
                                            , drExitCode = 0
                                            , drPackages = rePackageEntries env
                                            , drMatches = []
                                            , drRawText = Nothing
                                            , drDiagnostics = diags
                                            , drMessage =
                                                Just
                                                    ( "Symbol '"
                                                        <> query
                                                        <> "' is not exported"
                                                        <> maybe "" (" by " <>) mMod
                                                        <> "."
                                                    )
                                            , drDurationMs = dur
                                            }
                                else
                                    pure
                                        DiscoveryResult
                                            { drKind = kind
                                            , drQuery = query
                                            , drStatus = DiscoveryFailed
                                            , drExitCode = 1
                                            , drPackages = rePackageEntries env
                                            , drMatches = []
                                            , drRawText = Nothing
                                            , drDiagnostics = diags
                                            , drMessage =
                                                if null diags && not (T.null (T.strip userErr))
                                                    then Just (T.strip userErr)
                                                    else Nothing
                                            , drDurationMs = dur
                                            }
                        else do
                            let cleaned = T.strip (scrubInternalNames bodyOut)
                                matchOpt = case (kind, mMod) of
                                    (DiscoverInfo, Just m) ->
                                        let (pkgName, mVer, origin) = moduleOrigin env m
                                         in [ SymbolMatch
                                                { smQualifiedName = m <> "." <> bareSym
                                                , smName = bareSym
                                                , smModule = m
                                                , smType = extractInfoType cleaned
                                                , smPackage = pkgName
                                                , smVersion = mVer
                                                , smOrigin = origin
                                                , smImport = suggestImportLine m
                                                , smDoc = Nothing
                                                }
                                            ]
                                    _ -> []
                            pure
                                DiscoveryResult
                                    { drKind = kind
                                    , drQuery = query
                                    , drStatus = DiscoveryOk
                                    , drExitCode = 0
                                    , drPackages = rePackageEntries env
                                    , drMatches = matchOpt
                                    , drRawText = Just cleaned
                                    , drDiagnostics = []
                                    , drMessage = Nothing
                                    , drDurationMs = dur
                                    }

runGhciBrowse ::
    ResolvedEnv ->
    RunOptions ->
    [(Text, Text, Maybe Text, Text)] ->
    IO
        ( Either
            (DiscoveryStatus, Int, Text, [Diagnostic])
            [(Text, Text, Maybe Text, Text, Text)]
        )
runGhciBrowse env opts mods = do
    t0 <- getMonotonicTimeNSec
    let nonce = T.pack (show (t0 `mod` 1000000007))
        startMark = "---SCRIPTHS_BROWSE_START_" <> nonce <> "---"
        endMark cid = "---SCRIPTHS_BROWSE_MOD_" <> nonce <> "_" <> cid <> "_END---"
        modIds = [m | (m, _, _, _) <- mods]
        browseCmds =
            concat
                [ [ ":browse! " <> m
                  , scripthsIO <> ".hFlush " <> scripthsIO <> ".stdout"
                  , scripthsIO
                        <> ".hPutStrLn "
                        <> scripthsIO
                        <> ".stdout "
                        <> T.pack (show (T.unpack (endMark m)))
                  , scripthsIO <> ".hFlush " <> scripthsIO <> ".stdout"
                  ]
                | m <- modIds
                ]
        ghciScript =
            T.unlines $
                [ "import qualified System.IO as " <> scripthsIO
                , scripthsIO
                    <> ".hPutStrLn "
                    <> scripthsIO
                    <> ".stdout "
                    <> T.pack (show (T.unpack startMark))
                , scripthsIO <> ".hFlush " <> scripthsIO <> ".stdout"
                ]
                    ++ browseCmds
        ghciPath = reProjectDir env </> ("browse-" <> T.unpack nonce <> ".ghci")
    TIO.writeFile ghciPath ghciScript
    jsonDiag <- ghcSupportsJsonDiagnostics
    mWorkspace <- findReusableWorkspace env opts
    outcome <- case mWorkspace of
        Just (wsRoot, pkgFlags) -> do
            let args =
                    cabalExecGhciArgs
                        (roOffline opts)
                        jsonDiag
                        wsRoot
                        pkgFlags
                        (reMeta env)
                        ghciPath
                cp = (proc "cabal" args){cwd = Just (reUserCwd env)}
            vlog opts ("discovery reusing workspace packagedb at " <> T.pack wsRoot)
            vlog opts ("running: cabal " <> T.unwords (map T.pack args))
            runProcessBounded cp (roTimeoutMs opts) (roMaxOutputBytes opts)
                `finally` ignoreIO (removeFile ghciPath)
        Nothing -> do
            (mBuildDir, releaseBuildDir) <- acquireBuildDir (reProjectDir env) nonce
            let args =
                    "-v0"
                        : cabalArgsWithBuildDir
                            (roOffline opts)
                            jsonDiag
                            mBuildDir
                            (reProjectDir env)
                            ghciPath
                cp = (proc "cabal" args){cwd = Just (reUserCwd env)}
            vlog
                opts
                ("discovery using throwaway cabal repl in " <> T.pack (reProjectDir env))
            vlog opts ("running: cabal " <> T.unwords (map T.pack args))
            runProcessBounded cp (roTimeoutMs opts) (roMaxOutputBytes opts)
                `finally` (ignoreIO (removeFile ghciPath) >> releaseBuildDir)
    case outcome of
        ProcessTimedOut{} ->
            pure (Left (DiscoveryTimeout, 124, "discovery timed out", []))
        ProcessFinished _ rawOut _ rawErr _ -> do
            if not (startMark `T.isInfixOf` rawOut)
                then do
                    let combined = scrubInternalNames (if T.null (T.strip rawErr) then rawOut else rawErr)
                        (diags, _) = parseStderrDiagnostics combined
                    pure (Left (DiscoveryUnavailable, 3, T.strip combined, diags))
                else do
                    let afterStart = case T.breakOn startMark rawOut of
                            (_, "") -> rawOut
                            (_, rest) ->
                                let r = T.drop (T.length startMark) rest
                                 in fromMaybe r (T.stripPrefix "\n" r)
                        parts = splitStreamByMarkers endMark modIds afterStart
                        zipped =
                            [ (m, pkg, mVer, orig, txt)
                            | ((m, pkg, mVer, orig), (_, txt, _)) <- zip mods parts
                            ]
                    pure (Right zipped)

{- | Collect @(moduleName, packageName, version, origin)@ to index.
Dynamically queries @cabal exec -- ghc-pkg@ for any non-local @-d@ dependencies
so arbitrary Hackage and GHC boot packages are searchable without hardcoding.
-}
collectTargetModulesIO ::
    ResolvedEnv -> RunOptions -> IO [(Text, Text, Maybe Text, Text)]
collectTargetModulesIO env opts = do
    let localMods =
            [ (m, rlpName p, rlpVersion p, "local checkout")
            | p <- reLocalPkgs env
            , m <- rlpExposedModules p
            ]
        localPkgNames = map rlpName (reLocalPkgs env)
        depNames =
            nub
                [ nm
                | d <- metaDeps (reMeta env)
                , let nm = T.takeWhile (\c -> isAlphaNum c || c == '-' || c == '_') (T.stripStart d)
                , not (T.null nm)
                , nm `notElem` localPkgNames
                ]
    extraDepMods <-
        if null depNames
            then pure []
            else do
                (pkgDbs, unitIds) <- readCabalGhcEnvironment env opts
                vlog
                    opts
                    ( "search package-dbs: "
                        <> T.pack (show (length pkgDbs))
                        <> ", units: "
                        <> T.pack (show (length unitIds))
                    )
                concat <$> mapM (queryPackageModules opts pkgDbs unitIds) depNames
    let baseDefaults =
            [ (m, "base", Nothing, "package")
            | null localMods && null extraDepMods
            , m <-
                [ "Prelude"
                , "Data.List"
                , "Data.Maybe"
                , "Data.Char"
                , "Data.Either"
                , "Data.Ord"
                , "Data.Function"
                ]
            ]
    pure (nub (localMods ++ extraDepMods ++ baseDefaults))

{- | Ask @cabal exec@ for the active @GHC_ENVIRONMENT@ file contents so we can
query @ghc-pkg@ against the exact Cabal store package DBs and resolved unit IDs.
-}
readCabalGhcEnvironment :: ResolvedEnv -> RunOptions -> IO ([FilePath], [Text])
readCabalGhcEnvironment env opts = do
    let args =
            [ "exec"
            , "-v0"
            , "--project-dir=" ++ reProjectDir env
            ]
                ++ ["--offline" | roOffline opts]
                ++ ["--", "sh", "-c", "cat \"$GHC_ENVIRONMENT\""]
        boundMs = Just (maybe 30000 (min 30000) (roTimeoutMs opts))
    out <- runProcessBounded (proc "cabal" args) boundMs (Just 262144)
    case out of
        ProcessFinished ExitSuccess txt _ _ _ -> pure (parseGhcEnvironment txt)
        _ -> pure ([], [])

-- | Parse @package-db@ and @package-id@ lines from a GHC environment file.
parseGhcEnvironment :: Text -> ([FilePath], [Text])
parseGhcEnvironment txt =
    let ls = map T.strip (T.lines txt)
        dbs =
            [ T.unpack (T.strip r)
            | l <- ls
            , Just r <- [T.stripPrefix "package-db " l]
            , not (T.null (T.strip r))
            ]
        uids =
            [ T.strip r
            | l <- ls
            , Just r <- [T.stripPrefix "package-id " l]
            , not (T.null (T.strip r))
            ]
     in (nub dbs, nub uids)

{- | Find the resolved unit ID matching a package name (e.g. @"dataframe"@
matches @"dataframe-2.9.0.0-..."@ but not @"dataframe-core-2.9.0.0-..."@).
-}
matchPackageUnitId :: Text -> [Text] -> Maybe Text
matchPackageUnitId pkg uids =
    case filter isMatch uids of
        (u : _) -> Just u
        [] -> Nothing
  where
    prefix = pkg <> "-"
    isMatch u =
        case T.stripPrefix prefix u of
            Just rest -> case T.uncons rest of
                Just (c, _) -> isDigit c
                Nothing -> False
            Nothing -> False

queryPackageModules ::
    RunOptions ->
    [FilePath] ->
    [Text] ->
    Text ->
    IO [(Text, Text, Maybe Text, Text)]
queryPackageModules opts pkgDbs unitIds pkg = do
    let dbFlags = map ("--package-db=" ++) pkgDbs
        targetArgs = case matchPackageUnitId pkg unitIds of
            Just uid -> ["field", "--ipid", T.unpack uid, "exposed-modules,version"]
            Nothing -> ["field", T.unpack pkg, "exposed-modules,version"]
        boundMs = Just (maybe 10000 (min 10000) (roTimeoutMs opts))
    out <-
        runProcessBounded (proc "ghc-pkg" (dbFlags ++ targetArgs)) boundMs (Just 262144)
    case out of
        ProcessFinished ExitSuccess txt _ _ _ ->
            let firstRecord = fst (T.breakOn "\n---" txt)
                mods = parseGhcPkgModules firstRecord
                mVer = parseGhcPkgVersion firstRecord
             in if null mods
                    then pure (knownPackageModules pkg)
                    else pure [(m, pkg, mVer, "package") | m <- mods]
        _ -> pure (knownPackageModules pkg)

parseGhcPkgModules :: Text -> [Text]
parseGhcPkgModules txt =
    let exposedLines = takeExposedSection (T.lines txt)
     in nub
            [ tok
            | l <- exposedLines
            , let body = fromMaybe l (T.stripPrefix "exposed-modules:" (T.stripStart l))
            , tok <- T.words (T.replace "," " " body)
            , isValidModuleName tok
            ]
  where
    takeExposedSection [] = []
    takeExposedSection (l : ls)
        | "exposed-modules:" `T.isPrefixOf` T.stripStart l =
            l : takeWhile isContinuationOrBlank ls
        | otherwise = takeExposedSection ls
    isContinuationOrBlank l =
        T.null (T.strip l)
            || " " `T.isPrefixOf` l
            || "\t" `T.isPrefixOf` l

parseGhcPkgVersion :: Text -> Maybe Text
parseGhcPkgVersion txt =
    case [ T.strip r
         | l <- T.lines txt
         , Just r <- [T.stripPrefix "version:" (T.stripStart l)]
         ] of
        (v : _) | not (T.null v) -> Just v
        _ -> Nothing

knownPackageModules :: Text -> [(Text, Text, Maybe Text, Text)]
knownPackageModules pkg = case pkg of
    "text" ->
        [ ("Data.Text", "text", Nothing, "package")
        , ("Data.Text.IO", "text", Nothing, "package")
        , ("Data.Text.Encoding", "text", Nothing, "package")
        ]
    "containers" ->
        [ ("Data.Map.Strict", "containers", Nothing, "package")
        , ("Data.Set", "containers", Nothing, "package")
        , ("Data.IntMap.Strict", "containers", Nothing, "package")
        , ("Data.Sequence", "containers", Nothing, "package")
        ]
    "bytestring" ->
        [ ("Data.ByteString", "bytestring", Nothing, "package")
        , ("Data.ByteString.Lazy", "bytestring", Nothing, "package")
        ]
    "aeson" ->
        [ ("Data.Aeson", "aeson", Nothing, "package")
        ]
    "vector" ->
        [ ("Data.Vector", "vector", Nothing, "package")
        ]
    "filepath" ->
        [ ("System.FilePath", "filepath", Nothing, "package")
        ]
    "directory" ->
        [ ("System.Directory", "directory", Nothing, "package")
        ]
    _ -> []

moduleOrigin :: ResolvedEnv -> Text -> (Text, Maybe Text, Text)
moduleOrigin env modName =
    case [ (rlpName p, rlpVersion p, "local checkout")
         | p <- reLocalPkgs env
         , modName `elem` rlpExposedModules p
         ] of
        (hit : _) -> hit
        [] -> ("package", Nothing, "package")

{- | Parse GHCi @:browse! <Module>@ output into 'SymbolMatch' entries.
Joins indented continuation lines of multi-line type signatures.
-}
parseBrowseOutput :: Text -> Text -> Maybe Text -> Text -> Text -> [SymbolMatch]
parseBrowseOutput modName pkgName mVer origin raw =
    mapMaybe parseDecl (joinContinuations (T.lines raw))
  where
    joinContinuations [] = []
    joinContinuations (l : rest)
        | T.null (T.strip l) = joinContinuations rest
        | "--" `T.isPrefixOf` T.stripStart l = joinContinuations rest
        | otherwise =
            let (conts, rest') = span isContinuation rest
                joined = T.unwords (T.strip l : map T.strip conts)
             in joined : joinContinuations rest'

    isContinuation l =
        not (T.null l)
            && (" " `T.isPrefixOf` l || "\t" `T.isPrefixOf` l)
            && not ("--" `T.isPrefixOf` T.stripStart l)

    parseDecl line
        | any
            (`T.isPrefixOf` line)
            ["data ", "newtype ", "type ", "class ", "instance ", "pattern "] =
            case extractTypeDeclName line of
                Just nm ->
                    Just
                        SymbolMatch
                            { smQualifiedName = modName <> "." <> nm
                            , smName = nm
                            , smModule = modName
                            , smType = simplifyBrowseType line
                            , smPackage = pkgName
                            , smVersion = mVer
                            , smOrigin = origin
                            , smImport = suggestImportLine modName
                            , smDoc = Nothing
                            }
                Nothing -> Nothing
        | otherwise =
            case T.breakOn " :: " line of
                (lhs, rhs)
                    | not (T.null rhs) ->
                        let rawName = T.strip lhs
                            cleanName = stripQual rawName
                            ty = simplifyBrowseType (T.strip (T.drop 4 rhs))
                         in if T.null cleanName
                                then Nothing
                                else
                                    Just
                                        SymbolMatch
                                            { smQualifiedName = modName <> "." <> cleanName
                                            , smName = cleanName
                                            , smModule = modName
                                            , smType = ty
                                            , smPackage = pkgName
                                            , smVersion = mVer
                                            , smOrigin = origin
                                            , smImport = suggestImportLine modName
                                            , smDoc = Nothing
                                            }
                _ -> Nothing

    stripQual t
        | "(" `T.isPrefixOf` t && ")" `T.isSuffixOf` t =
            let inner = stripPkgPrefix (T.drop 1 (T.dropEnd 1 t))
             in "(" <> snd (splitQualified inner) <> ")"
        | otherwise = snd (splitQualified (stripPkgPrefix t))

    stripPkgPrefix t =
        case T.breakOn ":" t of
            (pre, rest)
                | not (T.null rest) && T.any isDigit pre ->
                    let after = T.drop 1 rest
                     in case T.breakOn ":" after of
                            (sub, rest2)
                                | not (T.null rest2) && not (T.null sub) && isLower (T.head sub) ->
                                    T.drop 1 rest2
                            _ -> after
            _ -> t

    extractTypeDeclName l = case T.words l of
        (_ : nm : _) -> Just (T.takeWhile (\c -> isAlphaNum c || c == '_' || c == '\'') nm)
        _ -> Nothing

{- | Filter @browse@ symbols by symbol name using one or more case-insensitive
grep-like extended regular expressions (@grep -iE@). Supports @.@, @*@, @+@,
@?@, @|@, @(...)@, @[a-z]@\/@[^...]@, @^@, @$@, and backslash escapes (@\\d@,
@\\w@, @\\s@, @\\.@, etc.). Matching against @smName@ (rather than full type
signatures) avoids false positives from constraint names such as
@NumericWidenOp@ matching @wide@.
-}
filterBrowseMatches :: [Text] -> [SymbolMatch] -> Either Text [SymbolMatch]
filterBrowseMatches rawPats syms = do
    let nonEmpty = filter (not . T.null . T.strip) rawPats
    compiled <- mapM compileBrowseRegex nonEmpty
    if null compiled
        then Right syms
        else Right (filter (\s -> any (`matchesSym` s) compiled) syms)
  where
    matchesSym re s =
        let nm = smName s
         in matchBrowseRegex re nm
                || case T.stripPrefix "(" nm >>= T.stripSuffix ")" of
                    Just op -> matchBrowseRegex re op
                    Nothing -> False

validateMatchPatterns :: [Text] -> Either Text ()
validateMatchPatterns rawPats =
    mapM_ compileBrowseRegex (filter (not . T.null . T.strip) rawPats)

data ReAst
    = ReEmpty
    | RePred (Char -> Bool)
    | ReAnchorStartAst
    | ReAnchorEndAst
    | ReSeq [ReAst]
    | ReAlt ReAst ReAst
    | ReStar ReAst
    | RePlus ReAst
    | ReOpt ReAst

data NfaState
    = NfaChar (Char -> Bool) Int
    | NfaSplit Int Int
    | NfaAnchorStart Int
    | NfaAnchorEnd Int
    | NfaMatch

data BrowseRegex = BrowseRegex Int [(Int, NfaState)]

compileBrowseRegex :: Text -> Either Text BrowseRegex
compileBrowseRegex raw = do
    let pat = T.unpack (T.strip raw)
    (ast, rest) <- parseAlt pat
    case rest of
        [] -> Right (buildNfa ast)
        (c : _) -> Left ("unexpected '" <> T.singleton c <> "' in pattern: " <> raw)
  where
    parseAlt s = do
        (lhs, rest) <- parseSeq s
        case rest of
            ('|' : more) -> do
                (rhs, rest') <- parseAlt more
                Right (ReAlt lhs rhs, rest')
            _ -> Right (lhs, rest)

    parseSeq = go []
      where
        go acc [] = Right (mkSeq (reverse acc), [])
        go acc rest@(c : _)
            | c == '|' || c == ')' = Right (mkSeq (reverse acc), rest)
            | otherwise = do
                (atom, rest1) <- parseQuant rest
                go (atom : acc) rest1

    mkSeq [] = ReEmpty
    mkSeq [x] = x
    mkSeq xs = ReSeq xs

    parseQuant s = do
        (atom, rest) <- parseAtom s
        applyQuants atom rest

    applyQuants atom ('*' : rest) = applyQuants (ReStar atom) rest
    applyQuants atom ('+' : rest) = applyQuants (RePlus atom) rest
    applyQuants atom ('?' : rest) = applyQuants (ReOpt atom) rest
    applyQuants atom rest = Right (atom, rest)

    parseAtom [] = Left "unexpected end of pattern"
    parseAtom ('^' : rest) = Right (ReAnchorStartAst, rest)
    parseAtom ('$' : rest) = Right (ReAnchorEndAst, rest)
    parseAtom ('.' : rest) = Right (RePred (const True), rest)
    parseAtom ('(' : rest) = do
        (inner, rest1) <- parseAlt rest
        case rest1 of
            (')' : rest2) -> Right (inner, rest2)
            _ -> Left "unclosed '('"
    parseAtom ('[' : rest) = parseCharClass rest
    parseAtom ('\\' : rest) = case rest of
        [] -> Left "trailing backslash"
        (c : rest') -> Right (RePred (escapePred c), rest')
    parseAtom (c : rest)
        | c `elem` ("*+?" :: String) =
            Left ("nothing to repeat before '" <> T.singleton c <> "'")
        | otherwise = Right (RePred (== toLower c), rest)

    escapePred 'd' = isDigit
    escapePred 'D' = not . isDigit
    escapePred 'w' = \c -> isAlphaNum c || c == '_'
    escapePred 'W' = \c -> not (isAlphaNum c || c == '_')
    escapePred 's' = \c -> c == ' ' || c == '\t' || c == '\n' || c == '\r'
    escapePred 'S' = \c -> not (c == ' ' || c == '\t' || c == '\n' || c == '\r')
    escapePred c = (== toLower c)

    parseCharClass s =
        let (neg, s1) = case s of
                ('^' : r) -> (True, r)
                _ -> (False, s)
            go _ _ [] = Left "unclosed '['"
            go False preds (']' : rest) =
                let p c = any ($ c) preds
                 in Right (RePred (if neg then not . p else p), rest)
            go _ preds ('\\' : c : rest) =
                go False (escapePred c : preds) rest
            go _ _ ['\\'] = Left "unclosed '['"
            go _ preds (c1 : '-' : c2 : rest)
                | c2 /= ']' =
                    let lo = min (toLower c1) (toLower c2)
                        hi = max (toLower c1) (toLower c2)
                     in go False ((\c -> c >= lo && c <= hi) : preds) rest
            go _ preds (c : rest) =
                go False ((== toLower c) : preds) rest
         in go True [] s1

    buildNfa ast =
        -- Wrap with an unanchored prefix loop so patterns behave like grep -iE
        -- while still honoring ^ and $ anchors inside the pattern.
        let (innerStart, next0, states0) = compileAst ast 0 1 []
            loopId = next0
            anyId = next0 + 1
            allStates =
                (0, NfaMatch)
                    : (loopId, NfaSplit innerStart anyId)
                    : (anyId, NfaChar (const True) loopId)
                    : states0
         in BrowseRegex loopId allStates

    compileAst ReEmpty target nextId st = (target, nextId, st)
    compileAst (RePred p) target nextId st =
        (nextId, nextId + 1, (nextId, NfaChar p target) : st)
    compileAst ReAnchorStartAst target nextId st =
        (nextId, nextId + 1, (nextId, NfaAnchorStart target) : st)
    compileAst ReAnchorEndAst target nextId st =
        (nextId, nextId + 1, (nextId, NfaAnchorEnd target) : st)
    compileAst (ReSeq []) target nextId st = (target, nextId, st)
    compileAst (ReSeq (x : xs)) target nextId st =
        let (tailStart, next1, st1) = compileAst (ReSeq xs) target nextId st
         in compileAst x tailStart next1 st1
    compileAst (ReAlt a b) target nextId st =
        let (sa, next1, st1) = compileAst a target nextId st
            (sb, next2, st2) = compileAst b target next1 st1
         in (next2, next2 + 1, (next2, NfaSplit sa sb) : st2)
    compileAst (ReOpt a) target nextId st =
        let (sa, next1, st1) = compileAst a target nextId st
         in (next1, next1 + 1, (next1, NfaSplit sa target) : st1)
    compileAst (ReStar a) target nextId st =
        let loopId = nextId
            (sa, next1, st1) = compileAst a loopId (nextId + 1) st
         in (loopId, next1, (loopId, NfaSplit sa target) : st1)
    compileAst (RePlus a) target nextId st =
        let loopId = nextId
            (sa, next1, st1) = compileAst a loopId (nextId + 1) st
         in (sa, next1, (loopId, NfaSplit sa target) : st1)

matchBrowseRegex :: BrowseRegex -> Text -> Bool
matchBrowseRegex (BrowseRegex startId states) rawTxt =
    let chars = T.unpack (T.toLower rawTxt)
        totalLen = length chars
        initial = epsClosure 0 totalLen [startId]
     in go 0 totalLen chars initial
  where
    go pos totalLen cs active
        | 0 `elem` active = True
        | otherwise = case cs of
            [] -> False
            (c : rest) ->
                let nextSeeds =
                        [ nxt
                        | sid <- active
                        , Just (NfaChar p nxt) <- [lookup sid states]
                        , p c
                        ]
                    nextActive = epsClosure (pos + 1) totalLen nextSeeds
                 in go (pos + 1) totalLen rest nextActive

    epsClosure pos totalLen = close []
      where
        close visited [] = visited
        close visited (sid : queue)
            | sid `elem` visited = close visited queue
            | otherwise =
                let visited' = sid : visited
                 in case lookup sid states of
                        Just (NfaSplit a b) -> close visited' (a : b : queue)
                        Just (NfaAnchorStart nxt) ->
                            if pos == 0
                                then close visited' (nxt : queue)
                                else close visited' queue
                        Just (NfaAnchorEnd nxt) ->
                            if pos == totalLen
                                then close visited' (nxt : queue)
                                else close visited' queue
                        _ -> close visited' queue

{- | Deterministically rank 'SymbolMatch'es against a query (symbol name,
intent words, or type signature).
-}
rankMatches :: Text -> [SymbolMatch] -> [SymbolMatch]
rankMatches rawQuery syms =
    let q = T.strip rawQuery
        scored =
            [ (sc, s)
            | s <- syms
            , let sc = scoreMatch q s
            , sc > 0
            ]
        ordered =
            sortBy
                ( comparing (Down . fst)
                    <> comparing (T.count "." . smModule . snd)
                    <> comparing (smQualifiedName . snd)
                    <> comparing (smModule . snd)
                )
                scored
     in map snd ordered

scoreMatch :: Text -> SymbolMatch -> Int
scoreMatch q s
    | T.null q = 0
    | isTypeQuery = scoreTypeQuery q s
    | otherwise = nameScore + modScore + docScore + typeTokenScore
  where
    qLower = T.toLower q
    nameLower = T.toLower (smName s)
    qualLower = T.toLower (smQualifiedName s)
    modLower = T.toLower (smModule s)
    tyLower = T.toLower (smType s)
    docLower = maybe "" T.toLower (smDoc s)
    qWords =
        filter
            (not . T.null)
            (T.words (T.map (\c -> if isAlphaNum c then toLower c else ' ') q))
    nameTokens = splitCamelTokens (smName s)
    modTokens = map T.toLower (T.splitOn "." (smModule s))

    isTypeQuery = "->" `T.isInfixOf` q || "::" `T.isInfixOf` q

    nameScore
        | smName s == q || smQualifiedName s == q = 1000
        | nameLower == qLower || qualLower == qLower = 900
        | qLower `T.isPrefixOf` nameLower = 600
        | qLower `T.isInfixOf` nameLower = 400
        | otherwise =
            sum [150 | w <- qWords, w `elem` nameTokens]
                + sum [80 | w <- qWords, w `T.isInfixOf` nameLower]

    modScore
        | qLower `T.isInfixOf` modLower = 180
        | otherwise =
            sum [90 | w <- qWords, w `elem` modTokens || w `T.isInfixOf` modLower]

    docScore = sum [60 | w <- qWords, w `T.isInfixOf` docLower]

    typeTokenScore = sum [30 | w <- qWords, w `T.isInfixOf` tyLower]

scoreTypeQuery :: Text -> SymbolMatch -> Int
scoreTypeQuery q s =
    let qClean = case T.breakOn "::" q of
            (_, "") -> q
            (_, r) -> T.drop 2 r
        qArrows = length (T.splitOn "->" qClean) - 1
        sArrows = length (T.splitOn "->" (smType s)) - 1
        qToks = nub (typeTokens qClean)
        sToks = nub (typeTokens (smType s))
        overlap = length [t | t <- qToks, t `elem` sToks]
     in if overlap == 0
            then 0
            else overlap * 100 + if qArrows == sArrows then 80 else 0

typeTokens :: Text -> [Text]
typeTokens t =
    filter
        (\w -> not (T.null w) && w `notElem` ["->", "=>", "::"])
        (T.words (T.map (\c -> if c `elem` ("()[]{}," :: String) then ' ' else c) t))

-- | Split camelCase / snake_case identifiers into lowercase tokens.
splitCamelTokens :: Text -> [Text]
splitCamelTokens = filter (not . T.null) . map T.toLower . go . T.unpack
  where
    go [] = []
    go (c : cs)
        | c == '_' || c == '-' || not (isAlphaNum c) = go cs
        | otherwise =
            let (tok, rest) = spanSameWord (c : cs)
             in T.pack tok : go rest

    spanSameWord [] = ([], [])
    spanSameWord [x] = ([x], [])
    spanSameWord (x : y : xs)
        | isLower x && isUpper y = ([x], y : xs)
        | not (isAlphaNum y) = ([x], xs)
        | otherwise =
            let (t, r) = spanSameWord (y : xs)
             in (x : t, r)

-- | Build a concise qualified import line, e.g. @import qualified Orchard.Batch as B@.
suggestImportLine :: Text -> Text
suggestImportLine modName =
    let parts = T.splitOn "." modName
        lastPart = case reverse parts of
            (p : _) -> p
            [] -> modName
        alias = case T.uncons lastPart of
            Just (c, _) -> T.singleton c
            Nothing -> "M"
     in "import qualified " <> modName <> " as " <> alias

-- | Scan local package source files for simple Haddock comments (@-- | ...@) preceding bindings.
loadLocalDocs :: [ResolvedLocalPkg] -> IO [(Text, Text)]
loadLocalDocs pkgs = concat <$> mapM loadPkg pkgs
  where
    loadPkg p = concat <$> mapM (loadMod p) (rlpExposedModules p)
    loadMod p modName = do
        let relPath = T.unpack (T.replace "." "/" modName) ++ ".hs"
            candidates = [rlpDir p </> sd </> relPath | sd <- rlpSourceDirs p]
        existing <- filterExisting candidates
        case existing of
            [] -> pure []
            (fp : _) -> do
                src <- TIO.readFile fp `catch` (\(_ :: IOException) -> pure "")
                pure (extractHaddockComments modName src)

    filterExisting [] = pure []
    filterExisting (f : fs) = do
        ex <- doesFileExist f
        if ex then pure [f] else filterExisting fs

extractHaddockComments :: Text -> Text -> [(Text, Text)]
extractHaddockComments modName src = go [] (T.lines src)
  where
    go _ [] = []
    go docAcc (l : ls)
        | Just d <- T.stripPrefix "-- |" (T.stripStart l) =
            go (docAcc ++ [T.strip d]) ls
        | not (null docAcc) && "--" `T.isPrefixOf` T.stripStart l =
            go (docAcc ++ [T.strip (T.drop 2 (T.stripStart l))]) ls
        | not (null docAcc) && T.null (T.strip l) =
            go docAcc ls
        | not (null docAcc) =
            let sym = T.takeWhile (\c -> isAlphaNum c || c == '_' || c == '\'') (T.stripStart l)
             in if T.null sym
                    then go [] ls
                    else (modName <> "." <> sym, T.unwords docAcc) : go [] ls
        | otherwise = go [] ls

attachDocs :: [(Text, Text)] -> [SymbolMatch] -> [SymbolMatch]
attachDocs docs =
    map (\s -> s{smDoc = lookup (smQualifiedName s) docs})

-- | Render a 'DiscoveryResult' concisely for human-readable terminal output.
renderDiscoveryText :: DiscoveryResult -> Text
renderDiscoveryText dr =
    case drKind dr of
        DiscoverType ->
            case drRawText dr of
                Just txt | not (T.null txt) -> txt <> "\n"
                _ -> renderErrorsAndMessage dr
        DiscoverInfo ->
            case drRawText dr of
                Just txt
                    | not (T.null txt) ->
                        let header = case drMatches dr of
                                (m : _) -> renderMatchHeader m
                                [] -> ""
                         in header <> txt <> "\n"
                _ -> renderErrorsAndMessage dr
        DiscoverBrowse ->
            case drMatches dr of
                [] -> renderErrorsAndMessage dr
                ms@(firstSym : _) ->
                    let header =
                            "Module    "
                                <> smModule firstSym
                                <> "\n"
                                <> renderMatchHeader firstSym
                                <> "\n"
                        isDeclLine t =
                            any (`T.isPrefixOf` t) ["data ", "newtype ", "type ", "class ", "pattern "]
                        renderRow m =
                            let sig =
                                    if isDeclLine (smType m)
                                        then smType m
                                        else smName m <> " :: " <> smType m
                             in sig <> maybe "" ("\n  -- " <>) (smDoc m)
                     in header <> T.unlines (map renderRow ms)
        DiscoverSearch ->
            if null (drMatches dr)
                then renderErrorsAndMessage dr
                else T.intercalate "\n" (map renderMatchBlock (drMatches dr))
  where
    hasRealPkg m =
        not
            (smPackage m == "package" && smOrigin m == "package" && isNothing (smVersion m))
    renderPkgLine m
        | hasRealPkg m =
            let verStr = maybe "" (" " <>) (smVersion m)
             in ["Package   " <> smPackage m <> verStr <> " (" <> smOrigin m <> ")"]
        | otherwise = []
    renderMatchHeader m =
        T.unlines (renderPkgLine m ++ ["Import    " <> smImport m])
    renderMatchBlock m =
        T.unlines $
            [smQualifiedName m <> " :: " <> smType m]
                ++ renderPkgLine m
                ++ ["Import    " <> smImport m]
                ++ maybe [] (\d -> ["Doc       " <> d]) (smDoc m)
    renderErrorsAndMessage r =
        T.concat (map renderDiagnosticText (drDiagnostics r))
            <> maybe "" (<> "\n") (drMessage r)

{- | Strip noisy GHCi @:browse!@ package-qualified prefixes such as
@dataframe-core-2.9.0.0:DataFrame.Internal.DataFrame.DataFrame@ down to
@DataFrame@, keeping everything else intact.
-}
simplifyBrowseType :: Text -> Text
simplifyBrowseType = T.pack . go . T.unpack
  where
    go [] = []
    go s@(c : cs)
        | isLower c || isDigit c =
            case parsePkgQualified s of
                Just (ident, rest) -> ident ++ go rest
                Nothing -> c : go cs
        | otherwise = c : go cs

    parsePkgQualified s = do
        let (pkgPart, afterPkg) = span (\ch -> isAlphaNum ch || ch == '-' || ch == '.' || ch == '_') s
        ':' : afterColon0 <- Just afterPkg
        let afterColon = case afterColon0 of
                (c0 : _)
                    | isLower c0 ->
                        let (_, afterSub) = span (\ch -> isAlphaNum ch || ch == '-' || ch == '_') afterColon0
                         in case afterSub of
                                ':' : restSub -> restSub
                                _ -> afterColon0
                _ -> afterColon0
        if hasVersionSegment pkgPart
            then do
                let (modAndIdent, rest) =
                        span (\ch -> isAlphaNum ch || ch == '.' || ch == '_' || ch == '\'') afterColon
                case reverse (splitDots modAndIdent) of
                    (ident : (m0 : _) : _)
                        | not (null ident) && isUpper m0 ->
                            Just (ident, rest)
                    _ -> Nothing
            else Nothing

    hasVersionSegment p =
        case break (== '-') p of
            (_, '-' : r) -> any isDigit r
            _ -> False

    splitDots [] = [""]
    splitDots ('.' : xs) = "" : splitDots xs
    splitDots (x : xs) = case splitDots xs of
        (w : ws) -> (x : w) : ws
        [] -> [[x]]

-- | Encode a 'DiscoveryResult' as versioned JSON (@schema_version: 1@).
encodeDiscoveryJson :: DiscoveryResult -> Text
encodeDiscoveryJson dr =
    encodeJson $
        jObject $
            [ ("schema_version", JInt 1)
            , ("command", JString (discoveryKindText (drKind dr)))
            , ("query", JString (drQuery dr))
            , ("status", JString (discoveryStatusText (drStatus dr)))
            , ("exit_code", JInt (drExitCode dr))
            ,
                ( "environment"
                , jObject [("packages", JArray (map encodePkg (drPackages dr)))]
                )
            , ("matches", JArray (map encodeMatch (drMatches dr)))
            , ("diagnostics", JArray (map encodeDiagnosticJson (drDiagnostics dr)))
            , ("duration_ms", JInt (drDurationMs dr))
            ]
                ++ maybe [] (\t -> [("result", JString t)]) (drRawText dr)
                ++ maybe [] (\m -> [("message", JString m)]) (drMessage dr)
  where
    encodePkg p =
        jObject $
            [ ("name", JString (peName p))
            , ("origin", JString (peOrigin p))
            ]
                ++ maybe [] (\v -> [("version", JString v)]) (peVersion p)
    encodeMatch m =
        jObject $
            [ ("qualified_name", JString (smQualifiedName m))
            , ("name", JString (smName m))
            , ("module", JString (smModule m))
            , ("type", JString (smType m))
            , ("package", JString (smPackage m))
            , ("origin", JString (smOrigin m))
            , ("import", JString (smImport m))
            ]
                ++ maybe [] (\v -> [("version", JString v)]) (smVersion m)
                ++ maybe [] (\d -> [("doc", JString d)]) (smDoc m)

discoveryProjectKey :: RunOptions -> FilePath
discoveryProjectKey opts =
    case roPackages opts of
        (p : _) -> p </> ".scripths-discovery.ghci"
        [] -> ".scripths-discovery.ghci"

{- | Collapse newlines into spaces so multi-line expressions passed to
@:type@ or @:info@ stay on a single GHCi command line and can never inject
extra GHCi statements.
-}
sanitizeSingleLineExpr :: Text -> Text
sanitizeSingleLineExpr = T.unwords . filter (not . T.null) . map T.strip . T.lines

{- | Split a qualified symbol into @(Just Module, bareName)@ only when the
leading dot-separated prefix is a valid Haskell module name. Correctly handles
operators containing dots such as @(.)@ (unqualified) and @Data.Bits..&.@
(module @Data.Bits@, operator @.&.@).
-}
splitQualified :: Text -> (Maybe Text, Text)
splitQualified raw =
    let t = T.strip raw
     in go "" t
  where
    go modAcc rest =
        case T.breakOn "." rest of
            (_, "") ->
                if T.null modAcc
                    then (Nothing, t0)
                    else (Just modAcc, rest)
            (seg, afterDot) ->
                let after = T.drop 1 afterDot
                    candidate = if T.null modAcc then seg else modAcc <> "." <> seg
                 in if isValidModuleName seg && not (T.null after)
                        then go candidate after
                        else
                            if T.null modAcc
                                then (Nothing, t0)
                                else (Just modAcc, rest)
    t0 = T.strip raw

extractQualifiedModules :: Text -> [Text]
extractQualifiedModules expr =
    nub
        [ T.dropEnd 1 pre
        | tok <-
            T.words
                (T.map (\c -> if isAlphaNum c || c == '.' || c == '_' then c else ' ') expr)
        , "." `T.isInfixOf` tok
        , let (pre, _) = T.breakOnEnd "." tok
        , not (T.null pre)
        , isUpper (T.head pre)
        ]

extractBetween :: Text -> Text -> Text -> Text
extractBetween startMark endMark txt =
    let afterStart = case T.breakOn startMark txt of
            (_, "") -> txt
            (_, rest) ->
                let r = T.drop (T.length startMark) rest
                 in fromMaybe r (T.stripPrefix "\n" r)
     in fst (T.breakOn endMark afterStart)

extractInfoType :: Text -> Text
extractInfoType txt =
    case [ T.strip (T.drop 4 rhs)
         | l <- T.lines txt
         , let (_, rhs) = T.breakOn " :: " l
         , not (T.null rhs)
         ] of
        (ty : _) -> ty
        [] ->
            fromMaybe "" (case T.lines txt of (l : _) -> Just (T.strip l); [] -> Nothing)

unavailableResult :: DiscoveryKind -> Text -> Int -> Text -> DiscoveryResult
unavailableResult kind query dur msg =
    DiscoveryResult
        { drKind = kind
        , drQuery = query
        , drStatus = DiscoveryUnavailable
        , drExitCode = 3
        , drPackages = []
        , drMatches = []
        , drRawText = Nothing
        , drDiagnostics = []
        , drMessage = Just msg
        , drDurationMs = dur
        }

elapsedMs :: (Integral a) => a -> IO Int
elapsedMs t0 = do
    t1 <- getMonotonicTimeNSec
    pure
        (fromIntegral ((fromIntegral t1 - fromIntegral t0 :: Integer) `div` 1000000))

ignoreIO :: IO () -> IO ()
ignoreIO act = act `catch` (\(_ :: IOException) -> pure ())
