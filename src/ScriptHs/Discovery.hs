{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | API discovery (@search@, @browse@, @info@, @type@) sharing the exact same
package resolution plan ("ScriptHs.Project.resolveEnv") and GHCi session
launcher ("ScriptHs.Session.runCabalOrWorkspaceGhci") as script execution.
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

import Data.Char (isAlphaNum, isUpper)
import Data.Either (fromRight)
import Data.List (nub)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (proc)

import ScriptHs.Compiled (isValidModuleName)
import ScriptHs.Diagnostic (
    Diagnostic (..),
    DiagnosticKind (..),
    isErrorDiagnostic,
    parseStderrDiagnostics,
 )
import ScriptHs.Discovery.Browse (
    SymbolMatch (..),
    attachDocs,
    filterBrowseMatches,
    loadLocalDocs,
    parseBrowseOutput,
    rankMatches,
    simplifyBrowseType,
    splitCamelTokens,
    splitQualified,
    suggestImportLine,
    validateMatchPatterns,
 )
import ScriptHs.Discovery.Render (
    DiscoveryKind (..),
    DiscoveryResult (..),
    DiscoveryStatus (..),
    encodeDiscoveryJson,
    renderDiscoveryText,
    unavailableResult,
 )
import ScriptHs.Parser (CabalMeta (..))
import ScriptHs.Paths (elapsedMs, makeRunNonce)
import ScriptHs.Process (ProcessOutcome (..), runProcessBounded)
import ScriptHs.Project (
    ResolvedEnv (..),
    ResolvedLocalPkg (..),
    RunOptions (..),
    resolveEnv,
    vlog,
 )
import ScriptHs.Repl (scripthsIO, scrubInternalNames)
import ScriptHs.Session (
    dropAfterMarker,
    emitDualMarker,
    extractBetween,
    runCabalOrWorkspaceGhci,
    splitStreamByMarkers,
 )
import ScriptHs.Workspace (
    matchPackageUnitId,
    parseGhcEnvironment,
    readCabalGhcEnvironment,
 )

-- | A module to index during @search@ or @browse@, with its package origin.
data ModuleTarget = ModuleTarget
    { mtModule :: Text
    , mtPackage :: Text
    , mtVersion :: Maybe Text
    , mtOrigin :: Text
    }
    deriving (Show, Eq)

-- | Search exported symbols by name, intent, or type signature.
searchApi :: RunOptions -> Int -> Text -> IO DiscoveryResult
searchApi opts limit query = do
    t0 <- getMonotonicTimeNSec
    envRes <- resolveEnv opts (discoveryProjectKey opts) mempty [] []
    case envRes of
        Left err ->
            elapsedMs t0 >>= \dur -> pure (unavailableResult DiscoverSearch query dur err)
        Right env -> do
            targetMods <- collectTargetModulesIO env opts
            vlog
                opts
                ("search indexing " <> T.pack (show (length targetMods)) <> " module(s)")
            if null targetMods
                then do
                    dur <- elapsedMs t0
                    pure $
                        DiscoveryResult
                            DiscoverSearch
                            query
                            DiscoveryNotFound
                            0
                            (rePackageEntries env)
                            []
                            Nothing
                            []
                            (Just ("No modules indexed for query: " <> query))
                            dur
                else do
                    res <- runGhciBrowse env opts targetMods
                    dur <- elapsedMs t0
                    case res of
                        Left (st, code, msg, diags) ->
                            pure $
                                DiscoveryResult
                                    DiscoverSearch
                                    query
                                    st
                                    code
                                    (rePackageEntries env)
                                    []
                                    Nothing
                                    diags
                                    (Just msg)
                                    dur
                        Right modOutputs -> do
                            localDocs <- loadLocalDocs (reLocalPkgs env)
                            let allSyms =
                                    concatMap
                                        ( \(mt, raw) ->
                                            attachDocs localDocs $
                                                parseBrowseOutput (mtModule mt) (mtPackage mt) (mtVersion mt) (mtOrigin mt) raw
                                        )
                                        modOutputs
                                ranked = take (max 1 limit) (rankMatches query allSyms)
                                (st, mMsg)
                                    | null ranked =
                                        (DiscoveryNotFound, Just ("No matching exports found for '" <> query <> "'."))
                                    | otherwise = (DiscoveryOk, Nothing)
                            pure $
                                DiscoveryResult
                                    DiscoverSearch
                                    query
                                    st
                                    0
                                    (rePackageEntries env)
                                    ranked
                                    Nothing
                                    []
                                    mMsg
                                    dur

-- | Browse all exports of a specific module.
browseModule :: RunOptions -> Text -> IO DiscoveryResult
browseModule opts = browseModuleFiltered opts []

-- | Browse exports of a module, optionally filtering by @--match@ regex patterns.
browseModuleFiltered :: RunOptions -> [Text] -> Text -> IO DiscoveryResult
browseModuleFiltered opts matchPats rawModName = do
    t0 <- getMonotonicTimeNSec
    let modName = T.strip rawModName
        failBad msg =
            elapsedMs t0 >>= \dur ->
                pure
                    ( DiscoveryResult
                        DiscoverBrowse
                        modName
                        DiscoveryFailed
                        2
                        []
                        []
                        Nothing
                        []
                        (Just msg)
                        dur
                    )
    case validateMatchPatterns matchPats of
        Left err -> failBad ("Invalid --match regex: " <> err)
        Right ()
            | not (isValidModuleName modName) ->
                failBad ("Invalid Haskell module name: " <> modName)
            | otherwise -> do
                envRes <- resolveEnv opts (discoveryProjectKey opts) mempty [] []
                case envRes of
                    Left err ->
                        elapsedMs t0 >>= \dur -> pure (unavailableResult DiscoverBrowse modName dur err)
                    Right env -> do
                        let target = moduleTarget env modName
                        res <- runGhciBrowse env opts [target]
                        dur <- elapsedMs t0
                        case res of
                            Left (st, code, msg, diags) ->
                                pure $
                                    DiscoveryResult
                                        DiscoverBrowse
                                        modName
                                        st
                                        code
                                        (rePackageEntries env)
                                        []
                                        Nothing
                                        diags
                                        (Just msg)
                                        dur
                            Right [(_, raw)] -> do
                                localDocs <- loadLocalDocs (reLocalPkgs env)
                                let allSyms =
                                        attachDocs localDocs $
                                            parseBrowseOutput
                                                modName
                                                (mtPackage target)
                                                (mtVersion target)
                                                (mtOrigin target)
                                                raw
                                    syms = fromRight [] (filterBrowseMatches matchPats allSyms)
                                    (st, mMsg)
                                        | null allSyms =
                                            ( DiscoveryNotFound
                                            , Just ("Module '" <> modName <> "' has no exports or could not be found.")
                                            )
                                        | null syms =
                                            ( DiscoveryNotFound
                                            , Just
                                                ("No exports in '" <> modName <> "' matched: " <> T.intercalate ", " matchPats)
                                            )
                                        | otherwise = (DiscoveryOk, Nothing)
                                pure $
                                    DiscoveryResult
                                        DiscoverBrowse
                                        modName
                                        st
                                        0
                                        (rePackageEntries env)
                                        syms
                                        Nothing
                                        []
                                        mMsg
                                        dur
                            Right _ ->
                                pure (unavailableResult DiscoverBrowse modName dur "unexpected browse output")

-- | Inspect a qualified or unqualified symbol with GHCi @:info@.
infoSymbol :: RunOptions -> Text -> IO DiscoveryResult
infoSymbol opts sym = do
    t0 <- getMonotonicTimeNSec
    let cleanSym = sanitizeSingleLineExpr sym
    envRes <- resolveEnv opts (discoveryProjectKey opts) mempty [] []
    case envRes of
        Left err ->
            elapsedMs t0 >>= \dur -> pure (unavailableResult DiscoverInfo cleanSym dur err)
        Right env -> do
            let (mMod, bareSym) = splitQualified cleanSym
                importLines = case mMod of
                    Just m -> ["import qualified " <> m]
                    Nothing -> ["import " <> m | p <- reLocalPkgs env, m <- rlpExposedModules p]
            runGhciSingleQuery
                env
                opts
                DiscoverInfo
                cleanSym
                importLines
                (":info " <> cleanSym)
                t0
                bareSym
                mMod

-- | Infer the type of an expression with GHCi @:type@.
typeExpr :: RunOptions -> Text -> IO DiscoveryResult
typeExpr opts expr = do
    t0 <- getMonotonicTimeNSec
    let cleanExpr = sanitizeSingleLineExpr expr
    envRes <- resolveEnv opts (discoveryProjectKey opts) mempty [] []
    case envRes of
        Left err ->
            elapsedMs t0 >>= \dur -> pure (unavailableResult DiscoverType cleanExpr dur err)
        Right env -> do
            let importLines =
                    nub $
                        ["import qualified " <> m | m <- extractQualifiedModules cleanExpr]
                            ++ ["import qualified " <> m | p <- reLocalPkgs env, m <- rlpExposedModules p]
            runGhciSingleQuery
                env
                opts
                DiscoverType
                cleanExpr
                importLines
                (":type " <> cleanExpr)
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
    nonce <- makeRunNonce (T.unpack query)
    let startMark = "---SCRIPTHS_DISC_START_" <> nonce <> "---"
        endMark = "---SCRIPTHS_DISC_END_" <> nonce <> "---"
        script =
            T.unlines ("import qualified System.IO as " <> scripthsIO : importLines)
                <> emitDualMarker startMark
                <> cmd
                <> "\n"
                <> emitDualMarker endMark
    (outcome, _) <-
        runCabalOrWorkspaceGhci
            env
            opts
            "discover"
            nonce
            (roMaxOutputBytes opts)
            Nothing
            (const script)
    dur <- elapsedMs t0
    case outcome of
        ProcessTimedOut{} ->
            pure $
                DiscoveryResult
                    kind
                    query
                    DiscoveryTimeout
                    124
                    (rePackageEntries env)
                    []
                    Nothing
                    []
                    (Just "discovery timed out")
                    dur
        ProcessFinished _ rawOut _ rawErr _
            | not (startMark `T.isInfixOf` rawOut && startMark `T.isInfixOf` rawErr) ->
                let combined = scrubInternalNames (if T.null (T.strip rawErr) then rawOut else rawErr)
                 in pure (unavailableResult kind query dur (T.strip combined))
            | otherwise ->
                let bodyOut = extractBetween startMark endMark rawOut
                    bodyErr = scrubInternalNames (extractBetween startMark endMark rawErr)
                    (diags, userErr) = parseStderrDiagnostics bodyErr
                    errDiags = filter isErrorDiagnostic diags
                    hasErr = not (null errDiags) || "Not in scope:" `T.isInfixOf` userErr
                    isNotFoundErr =
                        "Not in scope:" `T.isInfixOf` userErr
                            || (not (null errDiags) && all (\d -> diagKind d == NameError) errDiags)
                 in pure $
                        if hasErr
                            then
                                if kind == DiscoverInfo && isNotFoundErr
                                    then
                                        DiscoveryResult
                                            kind
                                            query
                                            DiscoveryNotFound
                                            0
                                            (rePackageEntries env)
                                            []
                                            Nothing
                                            diags
                                            ( Just
                                                ("Symbol '" <> query <> "' is not exported" <> maybe "" (" by " <>) mMod <> ".")
                                            )
                                            dur
                                    else
                                        DiscoveryResult
                                            kind
                                            query
                                            DiscoveryFailed
                                            1
                                            (rePackageEntries env)
                                            []
                                            Nothing
                                            diags
                                            ( if null diags && not (T.null (T.strip userErr))
                                                then Just (T.strip userErr)
                                                else Nothing
                                            )
                                            dur
                            else
                                let cleaned = T.strip (scrubInternalNames bodyOut)
                                    matchOpt = case (kind, mMod) of
                                        (DiscoverInfo, Just m) ->
                                            let mt = moduleTarget env m
                                             in [ SymbolMatch
                                                    (m <> "." <> bareSym)
                                                    bareSym
                                                    m
                                                    (extractInfoType cleaned)
                                                    (mtPackage mt)
                                                    (mtVersion mt)
                                                    (mtOrigin mt)
                                                    (suggestImportLine m)
                                                    Nothing
                                                ]
                                        _ -> []
                                 in DiscoveryResult
                                        kind
                                        query
                                        DiscoveryOk
                                        0
                                        (rePackageEntries env)
                                        matchOpt
                                        (Just cleaned)
                                        []
                                        Nothing
                                        dur

runGhciBrowse ::
    ResolvedEnv ->
    RunOptions ->
    [ModuleTarget] ->
    IO (Either (DiscoveryStatus, Int, Text, [Diagnostic]) [(ModuleTarget, Text)])
runGhciBrowse env opts mods = do
    nonce <- makeRunNonce (reProjectDir env)
    let startMark = "---SCRIPTHS_BROWSE_START_" <> nonce <> "---"
        endMark cid = "---SCRIPTHS_BROWSE_MOD_" <> nonce <> "_" <> cid <> "_END---"
        modIds = map mtModule mods
        browseCmds =
            T.unlines $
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
        script =
            T.unlines
                [ "import qualified System.IO as " <> scripthsIO
                , scripthsIO
                    <> ".hPutStrLn "
                    <> scripthsIO
                    <> ".stdout "
                    <> T.pack (show (T.unpack startMark))
                , scripthsIO <> ".hFlush " <> scripthsIO <> ".stdout"
                ]
                <> browseCmds
    (outcome, _) <-
        runCabalOrWorkspaceGhci
            env
            opts
            "browse"
            nonce
            (roMaxOutputBytes opts)
            Nothing
            (const script)
    pure $ case outcome of
        ProcessTimedOut{} -> Left (DiscoveryTimeout, 124, "discovery timed out", [])
        ProcessFinished _ rawOut _ rawErr _
            | not (startMark `T.isInfixOf` rawOut) ->
                let combined = scrubInternalNames (if T.null (T.strip rawErr) then rawOut else rawErr)
                    (diags, _) = parseStderrDiagnostics combined
                 in Left (DiscoveryUnavailable, 3, T.strip combined, diags)
            | otherwise ->
                let parts = splitStreamByMarkers endMark modIds (dropAfterMarker startMark rawOut)
                 in Right [(mt, txt) | (mt, (_, txt, _)) <- zip mods parts]

collectTargetModulesIO :: ResolvedEnv -> RunOptions -> IO [ModuleTarget]
collectTargetModulesIO env opts = do
    let localMods =
            [ ModuleTarget m (rlpName p) (rlpVersion p) "local checkout"
            | p <- reLocalPkgs env
            , m <- rlpExposedModules p
            ]
        localPkgNames = map rlpName (reLocalPkgs env)
        depNames =
            nub
                [ nm
                | d <- metaDeps (reMeta env)
                , let nm = T.takeWhile (\c -> isAlphaNum c || c == '-' || c == '_') (T.stripStart d)
                , not (T.null nm) && nm `notElem` localPkgNames
                ]
    extraDepMods <-
        if null depNames
            then pure []
            else do
                let boundMs = Just (maybe 30000 (min 30000) (roTimeoutMs opts))
                (pkgDbs, unitIds) <-
                    fromMaybe ([], [])
                        <$> readCabalGhcEnvironment (reProjectDir env) (roOffline opts) boundMs
                vlog
                    opts
                    ( "search package-dbs: "
                        <> T.pack (show (length pkgDbs))
                        <> ", units: "
                        <> T.pack (show (length unitIds))
                    )
                concat <$> mapM (queryPackageModules opts pkgDbs unitIds) depNames
    let baseDefaults =
            [ ModuleTarget m "base" Nothing "package"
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

queryPackageModules ::
    RunOptions -> [FilePath] -> [Text] -> Text -> IO [ModuleTarget]
queryPackageModules opts pkgDbs unitIds pkg = do
    let targetArgs = case matchPackageUnitId pkg unitIds of
            Just uid -> ["field", "--ipid", T.unpack uid, "exposed-modules,version"]
            Nothing -> ["field", T.unpack pkg, "exposed-modules,version"]
        boundMs = Just (maybe 10000 (min 10000) (roTimeoutMs opts))
    out <-
        runProcessBounded
            (proc "ghc-pkg" (map ("--package-db=" ++) pkgDbs ++ targetArgs))
            boundMs
            (Just 262144)
    case out of
        ProcessFinished ExitSuccess txt _ _ _ ->
            let firstRec = fst (T.breakOn "\n---" txt)
                mods = parseGhcPkgModules firstRec
                mVer = parseGhcPkgVersion firstRec
             in pure
                    ( if null mods
                        then knownPackageModules pkg
                        else [ModuleTarget m pkg mVer "package" | m <- mods]
                    )
        _ -> pure (knownPackageModules pkg)

parseGhcPkgModules :: Text -> [Text]
parseGhcPkgModules txt =
    nub
        [ tok
        | l <- takeExposedSection (T.lines txt)
        , let body = fromMaybe l (T.stripPrefix "exposed-modules:" (T.stripStart l))
        , tok <- T.words (T.replace "," " " body)
        , isValidModuleName tok
        ]
  where
    takeExposedSection [] = []
    takeExposedSection (l : ls)
        | "exposed-modules:" `T.isPrefixOf` T.stripStart l = l : takeWhile isCont ls
        | otherwise = takeExposedSection ls
    isCont l = T.null (T.strip l) || " " `T.isPrefixOf` l || "\t" `T.isPrefixOf` l

parseGhcPkgVersion :: Text -> Maybe Text
parseGhcPkgVersion txt = case [ T.strip r
                              | l <- T.lines txt
                              , Just r <- [T.stripPrefix "version:" (T.stripStart l)]
                              ] of
    (v : _) | not (T.null v) -> Just v
    _ -> Nothing

knownPackageModules :: Text -> [ModuleTarget]
knownPackageModules pkg = [ModuleTarget m pkg Nothing "package" | m <- mods]
  where
    mods = case pkg of
        "text" -> ["Data.Text", "Data.Text.IO", "Data.Text.Encoding"]
        "containers" -> ["Data.Map.Strict", "Data.Set", "Data.IntMap.Strict", "Data.Sequence"]
        "bytestring" -> ["Data.ByteString", "Data.ByteString.Lazy"]
        "aeson" -> ["Data.Aeson"]
        "vector" -> ["Data.Vector"]
        "filepath" -> ["System.FilePath"]
        "directory" -> ["System.Directory"]
        _ -> []

moduleTarget :: ResolvedEnv -> Text -> ModuleTarget
moduleTarget env modName =
    case [ ModuleTarget modName (rlpName p) (rlpVersion p) "local checkout"
         | p <- reLocalPkgs env
         , modName `elem` rlpExposedModules p
         ] of
        (hit : _) -> hit
        [] -> ModuleTarget modName "package" Nothing "package"

discoveryProjectKey :: RunOptions -> FilePath
discoveryProjectKey opts = case roPackages opts of
    (p : _) -> p </> ".scripths-discovery.ghci"
    [] -> ".scripths-discovery.ghci"

sanitizeSingleLineExpr :: Text -> Text
sanitizeSingleLineExpr = T.unwords . filter (not . T.null) . map T.strip . T.lines

extractQualifiedModules :: Text -> [Text]
extractQualifiedModules expr =
    nub
        [ T.dropEnd 1 pre
        | tok <-
            T.words
                (T.map (\c -> if isAlphaNum c || c == '.' || c == '_' then c else ' ') expr)
        , "." `T.isInfixOf` tok
        , let (pre, _) = T.breakOnEnd "." tok
        , not (T.null pre) && isUpper (T.head pre)
        ]

extractInfoType :: Text -> Text
extractInfoType txt =
    case [ T.strip (T.drop 4 rhs)
         | l <- T.lines txt
         , let (_, rhs) = T.breakOn " :: " l
         , not (T.null rhs)
         ] of
        (ty : _) -> ty
        [] -> case T.lines txt of (l : _) -> T.strip l; [] -> ""
