{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Reusable Cabal workspace @dist-newstyle/packagedb@ detection, ABI
staleness propagation, @GHC_ENVIRONMENT@ inspection, and build-dir locking.
-}
module ScriptHs.Workspace (
    PkgDbState (..),
    PkgDbInfo (..),
    WorkspacePkgFlag (..),
    isPkgPrefixOf,
    extraDepsMissingFromEnv,
    propagateDownstreamStaleness,
    workspaceLinkerErrorHint,
    parseGhcEnvironment,
    readCabalGhcEnvironment,
    matchPackageUnitId,
    findReusableWorkspace,
    cabalExecGhciArgs,
    cabalArgs,
    cabalArgsWith,
    cabalArgsWithBuildDir,
    acquireBuildDir,
) where

import Control.Exception (IOException, catch)
import Control.Monad (filterM, when)
import Data.Char (isDigit)
import qualified Data.Foldable as F
import Data.List (nub)
import Data.Maybe (isNothing)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Time.Clock (UTCTime, diffUTCTime, getCurrentTime)
import System.Directory (
    createDirectory,
    doesDirectoryExist,
    getModificationTime,
    listDirectory,
    removeDirectory,
    removeDirectoryRecursive,
 )
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, takeExtension, (</>))
import System.IO (hFlush, hIsTerminalDevice, stderr)
import System.Process (proc)

import ScriptHs.Parser (CabalMeta (..))
import ScriptHs.Paths (ignoreIO)
import ScriptHs.Process (
    ProcessOutcome (..),
    getGhcNumericVersion,
    runProcessBounded,
 )
import ScriptHs.Project (
    ResolvedEnv (..),
    ResolvedLocalPkg (..),
    RunOptions (..),
    depPkgName,
    extractCabalField,
    extractMultiLineField,
    findCabalFiles,
    vlog,
 )
import ScriptHs.Repl (replEvalExpr)

data PkgDbState
    = PkgFresh
    | PkgStale
    | PkgNotBuilt
    deriving (Show, Eq)

data PkgDbInfo = PkgDbInfo
    { pdiState :: PkgDbState
    , pdiBuiltTime :: Maybe UTCTime
    , pdiDepends :: [T.Text]
    , pdiUnitId :: Maybe T.Text
    }
    deriving (Show, Eq)

data WorkspacePkgFlag
    = ExposePackage T.Text
    | ExposePackageId T.Text
    deriving (Show, Eq)

{- | True when @tok@ is a package\/unit identifier for @pkg@ (e.g. @"dataframe"@
matches @"dataframe-3.12.0.0-inplace"@ but NOT @"dataframe-core-2.10.0.0"@).
-}
isPkgPrefixOf :: T.Text -> T.Text -> Bool
isPkgPrefixOf pkg tok =
    case T.stripPrefix (pkg <> "-") tok of
        Just rest -> case T.uncons rest of
            Just (c, _) -> isDigit c
            Nothing -> False
        Nothing -> False

-- | Find the first resolved unit ID matching a package name.
matchPackageUnitId :: T.Text -> [T.Text] -> Maybe T.Text
matchPackageUnitId pkg uids = case filter (isPkgPrefixOf pkg) uids of
    (u : _) -> Just u
    [] -> Nothing

-- | Parse @package-db@ and @package-id@ lines from a GHC environment file.
parseGhcEnvironment :: T.Text -> ([FilePath], [T.Text])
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

-- | Query @cabal exec@ for the active @GHC_ENVIRONMENT@ package DBs and unit IDs.
readCabalGhcEnvironment ::
    FilePath -> Bool -> Maybe Int -> IO (Maybe ([FilePath], [T.Text]))
readCabalGhcEnvironment projectDir offline mBoundMs = do
    let args =
            ["exec", "-v0", "--project-dir=" ++ projectDir]
                ++ ["--offline" | offline]
                ++ ["--", "sh", "-c", "cat \"$GHC_ENVIRONMENT\""]
    out <- runProcessBounded (proc "cabal" args) mBoundMs (Just 262144)
    case out of
        ProcessFinished ExitSuccess txt _ _ _ -> pure (Just (parseGhcEnvironment txt))
        _ -> pure Nothing

{- | Propagate staleness transitively across local workspace packages so an
upstream rebuild invalidates downstream packages in @packagedb@.
-}
propagateDownstreamStaleness :: [(T.Text, PkgDbInfo)] -> [(T.Text, PkgDbInfo)]
propagateDownstreamStaleness = go
  where
    go entries =
        let next = map (step entries) entries
         in if next == entries then entries else go next
    step entries (nm, info)
        | pdiState info /= PkgFresh = (nm, info)
        | any (depMakesStale info) entries = (nm, info{pdiState = PkgStale})
        | otherwise = (nm, info)
    depMakesStale info (depNm, depInfo) =
        any (isPkgPrefixOf depNm) (pdiDepends info)
            && ( pdiState depInfo /= PkgFresh
                    || case (pdiBuiltTime depInfo, pdiBuiltTime info) of
                        (Just depT, Just myT) -> depT > myT
                        _ -> False
               )

{- | Check whether an already-built Cabal workspace @dist-newstyle/packagedb@
can be reused directly via @cabal exec -- ghci@, incrementally rebuilding any
stale local packages first.
-}
findReusableWorkspace ::
    ResolvedEnv -> RunOptions -> IO (Maybe (FilePath, [WorkspacePkgFlag]))
findReusableWorkspace env opts
    | null (reLocalPkgs env)
        || not (null (metaSourceRepos (reMeta env)))
        || not (null (metaExtraLibDirs (reMeta env)))
        || not (null (metaExtraIncludeDirs (reMeta env)))
        || not (null (metaAllowNewer (reMeta env))) =
        pure Nothing
    | otherwise = case [p | p <- reLocalPkgs env, rlpHasMainLibrary p] of
        [] -> pure Nothing
        libPkgs@(firstPkg : _) -> do
            mWs <- locateWorkspacePackageDb (rlpDir firstPkg)
            case mWs of
                Nothing -> do
                    vlog opts ("workspace packagedb: none found above " <> T.pack (rlpDir firstPkg))
                    pure Nothing
                Just (wsRoot, pkgDbDir) ->
                    inspectWorkspace env opts wsRoot pkgDbDir libPkgs

inspectWorkspace ::
    ResolvedEnv ->
    RunOptions ->
    FilePath ->
    FilePath ->
    [ResolvedLocalPkg] ->
    IO (Maybe (FilePath, [WorkspacePkgFlag]))
inspectWorkspace env opts wsRoot pkgDbDir libPkgs = do
    vlog opts ("workspace packagedb: found " <> T.pack pkgDbDir)
    rawInfos <- mapM (\p -> (,) p <$> localPkgDbState pkgDbDir p) libPkgs
    let propagated = propagateDownstreamStaleness [(rlpName p, i) | (p, i) <- rawInfos]
        entries = [(p, info) | ((p, _), (_, info)) <- zip rawInfos propagated]
    mapM_
        ( \(p, i) -> vlog opts ("  package " <> rlpName p <> ": " <> T.pack (show (pdiState i)))
        )
        entries
    let builtEntries = [(p, i) | (p, i) <- entries, pdiState i /= PkgNotBuilt]
        stalePkgs = [p | (p, i) <- entries, pdiState i == PkgStale]
    if null builtEntries
        then
            vlog opts "workspace packagedb: no workspace library packages built yet"
                >> pure Nothing
        else do
            rebuildOk <- rebuildStaleIfNeeded opts wsRoot stalePkgs
            if not rebuildOk
                then do
                    vlog
                        opts
                        "workspace incremental build failed; falling back to throwaway cabal repl"
                    pure Nothing
                else buildWorkspaceFlags env opts wsRoot builtEntries

rebuildStaleIfNeeded :: RunOptions -> FilePath -> [ResolvedLocalPkg] -> IO Bool
rebuildStaleIfNeeded _ _ [] = pure True
rebuildStaleIfNeeded opts wsRoot stalePkgs = do
    let staleList = T.intercalate ", " (map rlpName stalePkgs)
    vlog opts ("rebuilding stale workspace packages: " <> staleList)
    isErrTty <- hIsTerminalDevice stderr
    when (isErrTty && not (roVerbose opts)) $ do
        TIO.hPutStrLn stderr ("scripths: rebuilding " <> staleList <> "...")
        hFlush stderr
    let args =
            ["build", "-v0", "--project-dir=" ++ wsRoot]
                ++ ["--offline" | roOffline opts]
                ++ map (T.unpack . rlpName) stalePkgs
    outcome <- runProcessBounded (proc "cabal" args) (roTimeoutMs opts) (Just 65536)
    case outcome of
        ProcessFinished ExitSuccess _ _ _ _ -> pure True
        _ -> pure False

buildWorkspaceFlags ::
    ResolvedEnv ->
    RunOptions ->
    FilePath ->
    [(ResolvedLocalPkg, PkgDbInfo)] ->
    IO (Maybe (FilePath, [WorkspacePkgFlag]))
buildWorkspaceFlags env opts wsRoot builtEntries = do
    let localNames = map (rlpName . fst) builtEntries
        localFlags =
            [ case pdiUnitId info of
                Just uid
                    | maybe True (\v -> (rlpName p <> "-" <> v) `T.isPrefixOf` uid) (rlpVersion p) ->
                        ExposePackageId uid
                _ -> ExposePackage (rlpName p <> maybe "" ("-" <>) (rlpVersion p))
            | (p, info) <- builtEntries
            ]
        extraDeps =
            nub
                [ depPkgName d
                | d <- metaDeps (reMeta env)
                , let nm = depPkgName d
                , not (T.null nm)
                , nm `notElem` ("base" : "directory" : localNames)
                ]
    mExtra <-
        if null extraDeps
            then pure (Just [])
            else do
                vlog opts ("checking extra deps in workspace: " <> T.intercalate ", " extraDeps)
                mMissing <- resolveExtraDepsInWorkspace wsRoot (roOffline opts) extraDeps
                when (isNothing mMissing) $
                    vlog
                        opts
                        "some extra deps missing from workspace packagedb; falling back to throwaway cabal repl"
                pure mMissing
    pure (fmap (\ex -> (wsRoot, nub (localFlags ++ map ExposePackage ex))) mExtra)

locateWorkspacePackageDb :: FilePath -> IO (Maybe (FilePath, FilePath))
locateWorkspacePackageDb startDir = getGhcNumericVersion >>= (`go` startDir)
  where
    go mVer dir = do
        let pkgDbRoot = dir </> "dist-newstyle" </> "packagedb"
        hasDb <- doesDirectoryExist pkgDbRoot
        if hasDb
            then case mVer of
                Just ver -> do
                    let exact = pkgDbRoot </> ("ghc-" ++ T.unpack ver)
                    ok <- doesDirectoryExist exact
                    if ok then pure (Just (dir, exact)) else ascend mVer dir
                Nothing -> do
                    entries <- listDirectory pkgDbRoot `catch` (\(_ :: IOException) -> pure [])
                    validDirs <-
                        filterM
                            doesDirectoryExist
                            [pkgDbRoot </> e | e <- entries, "ghc-" `isPrefixOfStr` e]
                    case validDirs of
                        (d : _) -> pure (Just (dir, d))
                        [] -> ascend mVer dir
            else ascend mVer dir
    ascend mVer dir =
        let parent = takeDirectory dir
         in if parent == dir then pure Nothing else go mVer parent
    isPrefixOfStr p s = take (length p) s == p

localPkgDbState :: FilePath -> ResolvedLocalPkg -> IO PkgDbInfo
localPkgDbState pkgDbDir pkg = do
    confs <- listDirectory pkgDbDir `catch` (\(_ :: IOException) -> pure [])
    let verPrefix = fmap (\v -> rlpName pkg <> "-" <> v) (rlpVersion pkg)
        isExact c = case verPrefix of
            Just vp -> case T.stripPrefix vp (T.pack c) of
                Just rest -> "-" `T.isPrefixOf` rest || rest == ".conf"
                Nothing -> False
            Nothing -> False
        exactMatches = [pkgDbDir </> c | c <- confs, takeExtension c == ".conf", isExact c]
        matching =
            if not (null exactMatches)
                then exactMatches
                else
                    [ pkgDbDir </> c
                    | c <- confs
                    , takeExtension c == ".conf"
                    , isPkgPrefixOf (rlpName pkg) (T.pack c)
                    ]
    case matching of
        [] -> pure (PkgDbInfo PkgNotBuilt Nothing [] Nothing)
        _ ->
            ( do
                confTimes <- mapM (\p -> (,) <$> getModificationTime p <*> pure p) matching
                case confTimes of
                    [] -> pure (PkgDbInfo PkgNotBuilt Nothing [] Nothing)
                    (firstConf : restConfs) -> do
                        let (confTime, confPath) =
                                F.foldl' (\a b -> if fst a >= fst b then a else b) firstConf restConfs
                        (builtTime, deps, mUnitId) <- readConfBuildInfo confPath confTime
                        srcTimes <- collectLocalSourceMtimes pkg
                        let st = if all (<= builtTime) srcTimes then PkgFresh else PkgStale
                        pure (PkgDbInfo st (Just builtTime) deps mUnitId)
            )
                `catch` (\(_ :: IOException) -> pure (PkgDbInfo PkgStale Nothing [] Nothing))

readConfBuildInfo :: FilePath -> UTCTime -> IO (UTCTime, [T.Text], Maybe T.Text)
readConfBuildInfo confPath fallbackTime = do
    ls <- T.lines <$> TIO.readFile confPath
    let libDirs = map T.unpack (extractMultiLineField "library-dirs" ls)
        deps = extractMultiLineField "depends" ls
        mUnitId = extractCabalField "id" ls
    artifactTimes <- concat <$> mapM findLibArtifacts libDirs
    pure (F.foldl' max fallbackTime artifactTimes, deps, mUnitId)
  where
    findLibArtifacts dir = do
        exists <- doesDirectoryExist dir
        if not exists
            then pure []
            else do
                es <- listDirectory dir `catch` (\(_ :: IOException) -> pure [])
                mapM
                    getModificationTime
                    [dir </> e | e <- es, takeExtension e `elem` [".a", ".so", ".dylib"]]

collectLocalSourceMtimes :: ResolvedLocalPkg -> IO [UTCTime]
collectLocalSourceMtimes pkg = do
    cabals <- findCabalFiles (rlpDir pkg)
    cabalTimes <- mapM (getModificationTime . (rlpDir pkg </>)) cabals
    hsTimes <- concat <$> mapM (walkHsMtimes . (rlpDir pkg </>)) (rlpSourceDirs pkg)
    pure (cabalTimes ++ hsTimes)
  where
    walkHsMtimes dir = do
        isDir <- doesDirectoryExist dir
        if not isDir
            then pure []
            else do
                entries <- listDirectory dir `catch` (\(_ :: IOException) -> pure [])
                concat <$> mapM (visit dir) entries
    visit dir e = do
        let p = dir </> e
        isDir <- doesDirectoryExist p
        if isDir
            then walkHsMtimes p
            else
                if takeExtension p `elem` [".hs", ".lhs", ".hsc"]
                    then (: []) <$> getModificationTime p
                    else pure []

-- | Return requested extra dependencies not already exposed in @GHC_ENVIRONMENT@.
extraDepsMissingFromEnv :: [T.Text] -> [T.Text] -> [T.Text]
extraDepsMissingFromEnv unitIds deps =
    [d | d <- deps, not (any (isPkgPrefixOf d) unitIds)]

resolveExtraDepsInWorkspace ::
    FilePath -> Bool -> [T.Text] -> IO (Maybe [T.Text])
resolveExtraDepsInWorkspace wsRoot offline deps = do
    mEnv <- readCabalGhcEnvironment wsRoot offline (Just 10000)
    case mEnv of
        Nothing -> pure Nothing
        Just (pkgDbs, unitIds) ->
            case extraDepsMissingFromEnv unitIds deps of
                [] -> pure (Just [])
                missing -> do
                    let pkgArgs =
                            map ("--package-db=" ++) pkgDbs
                                ++ ["list", "--simple-output"]
                                ++ map T.unpack missing
                    out <- runProcessBounded (proc "ghc-pkg" pkgArgs) (Just 5000) (Just 32768)
                    case out of
                        ProcessFinished ExitSuccess txt _ _ _ ->
                            let avail = T.words txt
                             in pure
                                    ( if all (\d -> any (isPkgPrefixOf d) avail) missing
                                        then Just missing
                                        else Nothing
                                    )
                        _ -> pure Nothing

cabalExecGhciArgs ::
    Bool ->
    Bool ->
    FilePath ->
    [WorkspacePkgFlag] ->
    CabalMeta ->
    FilePath ->
    [String]
cabalExecGhciArgs offline jsonDiag wsRoot pkgFlags meta ghciPath =
    ["exec", "-v0", "--project-dir=" ++ wsRoot]
        ++ ["--offline" | offline]
        ++ ["--", "ghci", "-v0", "-ignore-dot-ghci"]
        ++ concatMap renderPkgFlag pkgFlags
        ++ map (\e -> "-X" ++ T.unpack e) (nub ("OverloadedStrings" : metaExts meta))
        ++ map T.unpack (metaGhcOptions meta)
        ++ ["-fdiagnostics-as-json" | jsonDiag]
        ++ ["-ghci-script=" ++ ghciPath, "-e", T.unpack replEvalExpr]
  where
    renderPkgFlag (ExposePackage p) = ["-package", T.unpack p]
    renderPkgFlag (ExposePackageId uid) = ["-package-id", T.unpack uid]

cabalArgs :: FilePath -> FilePath -> [String]
cabalArgs projectDir ghciPath =
    [ "repl"
    , "exe:main"
    , "--project-dir=" ++ projectDir
    , "--repl-option=-ghci-script=" ++ ghciPath
    , "--repl-option=-e"
    , "--repl-option=" ++ T.unpack replEvalExpr
    ]

cabalArgsWith :: Bool -> Bool -> FilePath -> FilePath -> [String]
cabalArgsWith offline jsonDiag = cabalArgsWithBuildDir offline jsonDiag Nothing

cabalArgsWithBuildDir ::
    Bool -> Bool -> Maybe FilePath -> FilePath -> FilePath -> [String]
cabalArgsWithBuildDir offline jsonDiag mBuildDir projectDir ghciPath =
    ["repl", "exe:main", "--project-dir=" ++ projectDir]
        ++ maybe [] (\bd -> ["--builddir=" ++ bd]) mBuildDir
        ++ ["--offline" | offline]
        ++ ["--repl-option=-ignore-dot-ghci"]
        ++ ["--repl-option=-fdiagnostics-as-json" | jsonDiag]
        ++ [ "--repl-option=-ghci-script=" ++ ghciPath
           , "--repl-option=-e"
           , "--repl-option=" ++ T.unpack replEvalExpr
           ]

{- | Acquire exclusive use of the warm @dist-newstyle@ build dir via an atomic
lock directory (breaking stale locks >20 min), falling back to an isolated
@dist-<nonce>@ build dir for concurrent runs.
-}
acquireBuildDir :: FilePath -> T.Text -> IO (Maybe FilePath, IO ())
acquireBuildDir projectDir nonce = do
    let lockDir = projectDir </> ".scripths-run.lock"
    acquired0 <- tryLock lockDir
    acquired <-
        if acquired0
            then pure True
            else do
                stale <- isStaleLock lockDir
                if stale
                    then ignoreIO (removeDirectory lockDir) >> tryLock lockDir
                    else pure False
    if acquired
        then pure (Nothing, ignoreIO (removeDirectory lockDir))
        else do
            let isolated = projectDir </> ("dist-" ++ T.unpack nonce)
            pure (Just isolated, ignoreIO (removeDirectoryRecursive isolated))
  where
    tryLock dir =
        (createDirectory dir >> pure True) `catch` (\(_ :: IOException) -> pure False)
    isStaleLock dir =
        ( do
            mtime <- getModificationTime dir
            now <- getCurrentTime
            pure (diffUTCTime now mtime > 1200)
        )
            `catch` (\(_ :: IOException) -> pure False)

-- | Propose an actionable remedy when reusing a workspace hits a dynamic linker error.
workspaceLinkerErrorHint :: FilePath -> T.Text -> Maybe T.Text
workspaceLinkerErrorHint wsRoot errMsg
    | "undefined symbol:" `T.isInfixOf` errMsg
        || "cannot open shared object file" `T.isInfixOf` errMsg =
        Just
            ( "hint: stale or ABI-mismatched shared library in "
                <> T.pack wsRoot
                <> "/dist-newstyle; try removing the stale build/packagedb entry or running 'cabal clean' in "
                <> T.pack wsRoot
                <> " and rebuilding."
            )
    | otherwise = Nothing
