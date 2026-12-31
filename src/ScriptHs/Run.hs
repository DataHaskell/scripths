{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Assembling and running the throwaway cabal project scripths drives for a
script or notebook. The GHCi code injected into that project's repl lives in
"ScriptHs.Repl".
-}
module ScriptHs.Run (
    RunOptions (..),
    defaultRunOptions,
    runScript,
    runScriptCapture,
    executeScript,
    executeCells,

    -- * Shared environment resolution (used by "ScriptHs.Run" and "ScriptHs.Discovery")
    ResolvedLocalPkg (..),
    ResolvedEnv (..),
    resolveEnv,
    resolvePackageTarget,
    resolveProjectPackages,
    parseProjectPackagesField,
    readLocalPackageInfo,
    getScripthsHome,
    ghcSupportsJsonDiagnostics,
    acquireBuildDir,
    cabalArgsWithBuildDir,
    findReusableWorkspace,
    cabalExecGhciArgs,
    vlog,
    runProcessBounded,
    ProcessOutcome (..),

    -- * Internals exposed for testing
    PkgDbState (..),
    PkgDbInfo (..),
    WorkspacePkgFlag (..),
    isPkgPrefixOf,
    extraDepsMissingFromEnv,
    propagateDownstreamStaleness,
    workspaceLinkerErrorHint,
    cabalArgs,
    cabalArgsWith,
    deriveProjectName,
    renderCabalFile,
    renderCabalFileWithModules,
    renderCabalProject,
    scriptGhciBody,
    usesTemplateHaskell,
    writeFileAtomic,
    splitStreamByMarkers,
    applyUtf8ByteCap,
) where

import Control.Concurrent (
    forkIO,
    killThread,
    newEmptyMVar,
    putMVar,
    takeMVar,
    threadDelay,
 )
import Control.Exception (IOException, catch, finally, onException)
import Control.Monad (filterM, unless, when)
import Data.Bits (xor)
import Data.Char (isAlpha, isAlphaNum, isAscii, isDigit, isSpace, ord)
import qualified Data.Foldable as F
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (intercalate, nub)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Time.Clock (UTCTime, diffUTCTime, getCurrentTime)
import Data.Word (Word32, Word64)
import GHC.Clock (getMonotonicTimeNSec)
import Numeric (showHex)
import System.CPUTime (getCPUTime)
import System.Directory (
    canonicalizePath,
    createDirectory,
    createDirectoryIfMissing,
    doesDirectoryExist,
    doesFileExist,
    findExecutable,
    getCurrentDirectory,
    getHomeDirectory,
    getModificationTime,
    getTemporaryDirectory,
    listDirectory,
    makeAbsolute,
    removeDirectory,
    removeDirectoryRecursive,
    removeFile,
    renameFile,
 )
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..), exitFailure, exitWith)
import System.FilePath (
    dropTrailingPathSeparator,
    splitFileName,
    takeDirectory,
    takeExtension,
    takeFileName,
    (</>),
 )
import System.IO (
    Handle,
    hClose,
    hFlush,
    hIsEOF,
    hIsTerminalDevice,
    hSetEncoding,
    stderr,
    stdout,
    utf8,
 )
import System.IO.Unsafe (unsafePerformIO)
import System.Process (
    CreateProcess (create_group, cwd, std_err, std_out),
    StdStream (CreatePipe),
    createProcess,
    interruptProcessGroupOf,
    proc,
    readProcessWithExitCode,
    terminateProcess,
    waitForProcess,
 )
import System.Timeout (timeout)
import Text.Read (readMaybe)

import ScriptHs.Diagnostic (
    CellResult (..),
    CellStatus (..),
    PackageEntry (..),
    RunResult (..),
    RunStatus (..),
    isErrorDiagnostic,
    parseStderrDiagnostics,
    renderDiagnosticText,
 )
import ScriptHs.Import (
    ImportPolicy (..),
    ImportSpec,
    ResolvedModule (..),
    curlFetcher,
    defaultImportPolicy,
    extractImports,
    extractImportsNumbered,
    moduleToFilePath,
    renderImportError,
    resolveImports,
 )
import ScriptHs.Parser (
    CabalMeta (..),
    Line (..),
    ScriptFile (scriptLines, scriptMeta),
    SourceRepoPin (..),
    mergeMetas,
 )
import ScriptHs.Render (toGhciScript, toGhciScriptTagged)
import ScriptHs.Repl (
    autoPrintDirective,
    cdDirective,
    compileCdSetup,
    compileCdTo,
    replEvalExpr,
    scripthsIO,
    scrubInternalNames,
 )

-- | Options controlling how the throwaway cabal project is assembled and run.
data RunOptions = RunOptions
    { roPackages :: [FilePath]
    -- ^ Local package directories to add to @packages:@ (already absolute).
    , roExtraDeps :: [T.Text]
    -- ^ Extra dependencies from CLI @-d@ flags.
    , roEnclosingProject :: Bool
    {- ^ Auto-include the enclosing cabal project when a @build-depends@ names
    it (the zero-config default). Disabled by @--no-local-project@.
    -}
    , roImportPolicy :: ImportPolicy
    -- ^ Policy governing @:import@ directives (remote fetch, hash pinning, etc.).
    , roTimeoutMs :: Maybe Int
    -- ^ Optional wall-clock deadline in milliseconds (@--timeout@).
    , roMaxOutputBytes :: Maybe Int
    -- ^ Optional capture cap in bytes per stream (@--max-output@).
    , roOffline :: Bool
    -- ^ Pass @--offline@ to Cabal so missing dependencies are reported without fetching.
    , roStrict :: Bool
    -- ^ Fail the run whenever any cell produces an error diagnostic or exception.
    , roVerbose :: Bool
    -- ^ Print intermediate resolution, build, and execution steps to stderr.
    , roStreamStdout :: Bool
    -- ^ Stream user stdout live as it is produced (used by interactive text CLI).
    }
    deriving (Show, Eq)

-- | No explicit @--package@ dirs; enclosing-project auto-detection on.
defaultRunOptions :: RunOptions
defaultRunOptions =
    RunOptions
        { roPackages = []
        , roExtraDeps = []
        , roEnclosingProject = True
        , roImportPolicy = defaultImportPolicy
        , roTimeoutMs = Nothing
        , roMaxOutputBytes = Nothing
        , roOffline = False
        , roStrict = False
        , roVerbose = False
        , roStreamStdout = False
        }

-- | Metadata parsed from a local @.cabal@ file.
data ResolvedLocalPkg = ResolvedLocalPkg
    { rlpDir :: FilePath
    , rlpName :: T.Text
    , rlpVersion :: Maybe T.Text
    , rlpExposedModules :: [T.Text]
    , rlpSourceDirs :: [FilePath]
    , rlpHasMainLibrary :: Bool
    }
    deriving (Show, Eq)

-- | A resolved execution/discovery environment backed by a throwaway Cabal project.
data ResolvedEnv = ResolvedEnv
    { reUserCwd :: FilePath
    , reProjectDir :: FilePath
    , reLocalPkgs :: [ResolvedLocalPkg]
    , reMeta :: CabalMeta
    , reResolvedMods :: [ResolvedModule]
    , rePackageEntries :: [PackageEntry]
    }
    deriving (Show, Eq)

-- | Low-level outcome of running a subprocess with bounded capture and optional timeout.
data ProcessOutcome
    = -- | Exit code, stdout, stdoutTruncated, stderr, stderrTruncated
      ProcessFinished ExitCode T.Text Bool T.Text Bool
    | -- | Partial stdout, stdoutTruncated, partial stderr, stderrTruncated
      ProcessTimedOut T.Text Bool T.Text Bool
    deriving (Show, Eq)

{- | Run a @.ghci@\/@.hs@ script with reliable failure detection (R4).
Writes stdout to stdout and diagnostics/user stderr to stderr, exiting with
the appropriate status code (0 ok, 1 failure, 3 infra/protocol, 124 timeout).
-}
runScript :: RunOptions -> FilePath -> ScriptFile -> [(Int, Line)] -> IO ()
runScript opts scriptPath sf numbered = do
    res <- executeScript opts{roStreamStdout = True} scriptPath sf numbered
    mapM_ emitCellErrors (rrCells res)
    case rrError res of
        Just err -> TIO.hPutStrLn stderr ("scripths: " <> err)
        Nothing -> pure ()
    case rrExitCode res of
        0 -> pure ()
        c -> exitWith (ExitFailure c)
  where
    emitCellErrors c = do
        mapM_ (TIO.hPutStr stderr . renderDiagnosticText) (crDiagnostics c)
        unless (T.null (crStderr c)) (TIO.hPutStr stderr (crStderr c))

{- | Execute a standalone script and return a structured 'RunResult'.
Does not call 'exitWith' — the CLI decides process exit codes.
-}
executeScript ::
    RunOptions -> FilePath -> ScriptFile -> [(Int, Line)] -> IO RunResult
executeScript opts scriptPath sf numbered = do
    t0 <- getMonotonicTimeNSec
    case extractImportsNumbered numbered of
        Left err -> do
            dur <- elapsedMs t0
            pure (infraErrorResult dur err)
        Right (specs, numbered') ->
            executeCellsWithSpecs opts scriptPath (scriptMeta sf) specs [("1", numbered')]

{- | Execute a sequence of labelled cells in one fresh GHCi session and return
a structured 'RunResult' with per-cell stdout, stderr, diagnostics, and status.
-}
executeCells ::
    RunOptions ->
    FilePath ->
    CabalMeta ->
    [(T.Text, [(Int, Line)])] ->
    IO RunResult
executeCells opts scriptPath meta cells = do
    t0 <- getMonotonicTimeNSec
    case extractCellImports cells of
        Left err -> do
            dur <- elapsedMs t0
            pure (infraErrorResult dur err)
        Right (specs, cells') ->
            executeCellsWithSpecs opts scriptPath meta specs cells'

extractCellImports ::
    [(T.Text, [(Int, Line)])] ->
    Either T.Text ([ImportSpec], [(T.Text, [(Int, Line)])])
extractCellImports = go [] []
  where
    go specs acc [] = Right (concat (reverse specs), reverse acc)
    go specs acc ((cid, ls) : rest) =
        case extractImportsNumbered ls of
            Left err -> Left err
            Right (sp, ls') -> go (sp : specs) ((cid, ls') : acc) rest

executeCellsWithSpecs ::
    RunOptions ->
    FilePath ->
    CabalMeta ->
    [ImportSpec] ->
    [(T.Text, [(Int, Line)])] ->
    IO RunResult
executeCellsWithSpecs opts scriptPath meta0 importSpecs cells = do
    t0 <- getMonotonicTimeNSec
    let allLines = concatMap (map snd . snd) cells
        canFastPath =
            null importSpecs
                && null (roPackages opts)
                && null (roExtraDeps opts)
                && null (metaDeps meta0)
                && null (metaPackages meta0)
                && null (metaSourceRepos meta0)
                && null (metaExtraLibDirs meta0)
                && null (metaExtraIncludeDirs meta0)
                && not (usesTemplateHaskell meta0 allLines)
    if canFastPath
        then executeCellsDirectGhci t0 opts scriptPath meta0 cells
        else executeCellsViaCabal t0 opts scriptPath meta0 importSpecs allLines cells

{- | Fast path for scripts\/expressions that need no external or local Cabal
packages: invokes @ghci -v0 -ignore-dot-ghci@ directly (skipping @cabal repl@)
while preserving identical dual-stream markers, diagnostics, timeouts, and
per-cell truncation.
-}

-- | Print a timestamped diagnostic step to stderr when @--verbose@ is enabled.
vlog :: RunOptions -> T.Text -> IO ()
vlog opts msg =
    when (roVerbose opts) $
        TIO.hPutStrLn stderr ("[scripths] " <> msg)

executeCellsDirectGhci ::
    Word64 ->
    RunOptions ->
    FilePath ->
    CabalMeta ->
    [(T.Text, [(Int, Line)])] ->
    IO RunResult
executeCellsDirectGhci t0 opts scriptPath meta cells = do
    warnUnknownKeys (metaUnknownKeys meta)
    userCwd <- getCurrentDirectory
    scripthsHome <- getScripthsHome
    nonce <- makeRunNonce scriptPath
    let startMark = "---SCRIPTHS_START_" <> nonce <> "---"
        cellIds = map fst cells
        endMark cid = "---SCRIPTHS_CELL_" <> nonce <> "_" <> cid <> "_END---"
        renderedCells =
            T.concat
                [ scriptGhciBody scriptPath ls
                    <> "\n"
                    <> emitDualMarker (endMark cid)
                | (cid, ls) <- cells
                ]
        ghciContent =
            autoPrintDirective
                <> emitDualMarker startMark
                <> renderedCells
        ghciPath = scripthsHome </> ("fast-" <> T.unpack nonce <> ".ghci")
    TIO.writeFile ghciPath ghciContent
    jsonDiag <- ghcSupportsJsonDiagnostics
    let extFlags = map (\e -> "-X" ++ T.unpack e) (nub ("OverloadedStrings" : metaExts meta))
        ghcOpts = map T.unpack (metaGhcOptions meta)
        args =
            ["-v0", "-ignore-dot-ghci"]
                ++ extFlags
                ++ ghcOpts
                ++ ["-fdiagnostics-as-json" | jsonDiag]
                ++ ["-ghci-script=" ++ ghciPath, "-e", T.unpack replEvalExpr]
        cp =
            (proc "ghci" args)
                { cwd = Just userCwd
                , create_group = True
                }
        rawCap =
            fmap
                (\c -> max 1048576 (c * max 1 (length cells) * 4 + 65536))
                (roMaxOutputBytes opts)
    vlog opts "mode: direct ghci fast path (no external/local Cabal packages)"
    vlog opts ("running: ghci " <> T.unwords (map T.pack args))
    mStream <-
        makeLiveStdoutStreamer
            (roStreamStdout opts)
            False
            (roMaxOutputBytes opts)
            startMark
            endMark
            cellIds
    outcome <-
        runProcessBoundedWithStream cp (roTimeoutMs opts) rawCap mStream
            `finally` ignoreIO (removeFile ghciPath)
    dur <- elapsedMs t0
    vlog opts ("finished in " <> T.pack (show dur) <> "ms")
    let fakeEnv =
            ResolvedEnv
                { reUserCwd = userCwd
                , reProjectDir = scripthsHome
                , reLocalPkgs = []
                , reMeta = meta
                , reResolvedMods = []
                , rePackageEntries = []
                }
    pure
        ( assembleRunResult
            fakeEnv
            (roMaxOutputBytes opts)
            startMark
            endMark
            cellIds
            dur
            outcome
        )

executeCellsViaCabal ::
    Word64 ->
    RunOptions ->
    FilePath ->
    CabalMeta ->
    [ImportSpec] ->
    [Line] ->
    [(T.Text, [(Int, Line)])] ->
    IO RunResult
executeCellsViaCabal t0 opts scriptPath meta0 importSpecs allLines cells = do
    envRes <- resolveEnv opts scriptPath meta0 importSpecs allLines
    case envRes of
        Left err -> do
            dur <- elapsedMs t0
            pure (infraErrorResult dur err)
        Right env -> do
            nonce <- makeRunNonce (reProjectDir env)
            let startMark = "---SCRIPTHS_START_" <> nonce <> "---"
                cellIds = map fst cells
                endMark cid = "---SCRIPTHS_CELL_" <> nonce <> "_" <> cid <> "_END---"
                th = usesTemplateHaskell (reMeta env) allLines
                impRoot = reProjectDir env </> "scripths-imports"
                loadDirective
                    | null (reResolvedMods env) = ""
                    | otherwise =
                        ":load "
                            <> T.unwords
                                [ T.pack (show (impRoot </> moduleToFilePath (rmName m)))
                                | m <- reResolvedMods env
                                ]
                            <> "\n:module\n"
                renderedCells =
                    T.concat
                        [ scriptGhciBody scriptPath ls
                            <> "\n"
                            <> emitDualMarker (endMark cid)
                        | (cid, ls) <- cells
                        ]
                body
                    | th =
                        compileCdSetup
                            <> compileCdTo (reUserCwd env)
                            <> renderedCells
                            <> compileCdTo (reProjectDir env)
                    | otherwise = renderedCells
                ghciContentFor ws =
                    loadDirective
                        <> autoPrintDirective
                        <> (if ws then "" else cdDirective (reUserCwd env))
                        <> emitDualMarker startMark
                        <> body
                -- Per-run isolated .ghci script file (R7: safe for concurrent runs)
                ghciPath = reProjectDir env </> ("run-" <> T.unpack nonce <> ".ghci")
            jsonDiag <- ghcSupportsJsonDiagnostics
            mWorkspace <- findReusableWorkspace env opts
            TIO.writeFile
                ghciPath
                (ghciContentFor (case mWorkspace of Just _ -> True; Nothing -> False))
            let rawCap =
                    fmap
                        (\c -> max 1048576 (c * max 1 (length cells) * 4 + 65536))
                        (roMaxOutputBytes opts)
            isErrTty <- hIsTerminalDevice stderr
            mStream <-
                makeLiveStdoutStreamer
                    (roStreamStdout opts)
                    (isErrTty && roStreamStdout opts)
                    (roMaxOutputBytes opts)
                    startMark
                    endMark
                    cellIds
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
                        cp =
                            (proc "cabal" args)
                                { cwd = Just (reUserCwd env)
                                , create_group = True
                                }
                    vlog opts ("mode: reusing workspace packagedb at " <> T.pack wsRoot)
                    vlog opts ("running: cabal " <> T.unwords (map T.pack args))
                    runProcessBoundedWithStream cp (roTimeoutMs opts) rawCap mStream
                        `finally` ignoreIO (removeFile ghciPath)
                Nothing -> do
                    (mBuildDir, releaseBuildDir) <- acquireBuildDir (reProjectDir env) nonce
                    let verbosityFlag = if isErrTty && roStreamStdout opts then "-v1" else "-v0"
                        args =
                            verbosityFlag
                                : cabalArgsWithBuildDir
                                    (roOffline opts)
                                    jsonDiag
                                    mBuildDir
                                    (reProjectDir env)
                                    ghciPath
                        cp =
                            (proc "cabal" args)
                                { cwd = Just (reUserCwd env)
                                , create_group = True
                                }
                    vlog opts ("mode: throwaway cabal repl in " <> T.pack (reProjectDir env))
                    case mBuildDir of
                        Just bd -> vlog opts ("build lock busy; using isolated builddir " <> T.pack bd)
                        Nothing -> vlog opts "using shared warm dist-newstyle"
                    vlog opts ("running: cabal " <> T.unwords (map T.pack args))
                    mNoteTid <-
                        if isErrTty && not (roVerbose opts)
                            then do
                                let pkgList = T.intercalate ", " (nub (map depPkgName (metaDeps (reMeta env))))
                                    label = if T.null pkgList then "dependencies" else pkgList
                                tid <- forkIO $ do
                                    threadDelay 1000000
                                    TIO.hPutStrLn stderr ("scripths: resolving/building " <> label <> "...")
                                    hFlush stderr
                                pure (Just tid)
                            else pure Nothing
                    runProcessBoundedWithStream cp (roTimeoutMs opts) rawCap mStream
                        `finally` ( maybe (pure ()) killThread mNoteTid
                                        >> ignoreIO (removeFile ghciPath)
                                        >> releaseBuildDir
                                  )
            dur <- elapsedMs t0
            vlog opts ("finished in " <> T.pack (show dur) <> "ms")
            let res0 =
                    assembleRunResult
                        env
                        (roMaxOutputBytes opts)
                        startMark
                        endMark
                        cellIds
                        dur
                        outcome
                res = case (mWorkspace, rrError res0) of
                    (Just (wsRoot, _), Just errMsg)
                        | Just hint <- workspaceLinkerErrorHint wsRoot errMsg ->
                            res0{rrError = Just (errMsg <> "\n" <> hint)}
                    _ -> res0
            pure res

{- | Emit a marker to BOTH stdout and stderr (and flush both handles) so we can
align per-cell stdout and per-cell stderr independently.
-}
emitDualMarker :: T.Text -> T.Text
emitDualMarker marker =
    let lit = T.pack (show (T.unpack marker))
     in T.unlines
            [ scripthsIO <> ".hFlush " <> scripthsIO <> ".stdout"
            , scripthsIO <> ".hFlush " <> scripthsIO <> ".stderr"
            , scripthsIO <> ".hPutStrLn " <> scripthsIO <> ".stdout " <> lit
            , scripthsIO <> ".hPutStrLn " <> scripthsIO <> ".stderr " <> lit
            , scripthsIO <> ".hFlush " <> scripthsIO <> ".stdout"
            , scripthsIO <> ".hFlush " <> scripthsIO <> ".stderr"
            ]

assembleRunResult ::
    ResolvedEnv ->
    Maybe Int ->
    T.Text ->
    (T.Text -> T.Text) ->
    [T.Text] ->
    Int ->
    ProcessOutcome ->
    RunResult
assembleRunResult env mMaxBytes startMark endMark cellIds dur outcome =
    case outcome of
        ProcessTimedOut rawOut outTrunc rawErr errTrunc ->
            let hasStart = startMark `T.isInfixOf` rawOut && startMark `T.isInfixOf` rawErr
                (cells, _) =
                    splitCells
                        mMaxBytes
                        startMark
                        endMark
                        cellIds
                        rawOut
                        outTrunc
                        rawErr
                        errTrunc
                        True
                msg =
                    if hasStart
                        then "execution timed out while running script"
                        else "timed out while building dependencies (before script started)"
             in RunResult
                    { rrStatus = RunTimeout
                    , rrExitCode = 124
                    , rrPackages = rePackageEntries env
                    , rrCells = cells
                    , rrDurationMs = dur
                    , rrTruncated = outTrunc || errTrunc || any crTruncated cells
                    , rrError = Just msg
                    }
        ProcessFinished exitCode rawOut outTrunc rawErr errTrunc ->
            let hasStart = startMark `T.isInfixOf` rawOut && startMark `T.isInfixOf` rawErr
             in if not hasStart
                    then
                        -- Failed before GHCi started executing cells (cabal/dependency/build error)
                        let scrubbedErr = scrubInternalNames rawErr
                            scrubbedOut = scrubInternalNames rawOut
                            combined =
                                if T.null (T.strip scrubbedErr) then scrubbedOut else scrubbedErr
                            (diags, remErr) = parseStderrDiagnostics combined
                            hasCompileErr = any isErrorDiagnostic diags
                            isCabalInfra =
                                "Could not resolve dependencies" `T.isInfixOf` combined
                                    || "Error: [Cabal-" `T.isInfixOf` combined
                                    || "Errors encountered when parsing cabal file" `T.isInfixOf` combined
                                    || "unknown package" `T.isInfixOf` T.toLower combined
                                    || "--offline" `T.isInfixOf` combined
                            (st, code, errMsg)
                                | isCabalInfra || not hasCompileErr =
                                    if exitCode == ExitSuccess
                                        then
                                            ( RunInfraError
                                            , 3
                                            , Just "execution protocol error: lost start boundary"
                                            )
                                        else
                                            ( RunInfraError
                                            , 3
                                            , Just (T.strip combined)
                                            )
                                | otherwise =
                                    ( RunFailed
                                    , 1
                                    , if null diags && not (T.null (T.strip remErr))
                                        then Just (T.strip remErr)
                                        else Nothing
                                    )
                            cell0 =
                                CellResult
                                    { crId = fromMaybe "1" (listToMaybe cellIds)
                                    , crStatus = if st == RunInfraError then CellIncomplete else CellFailed
                                    , crStdout = ""
                                    , crStderr = if hasCompileErr then remErr else ""
                                    , crDiagnostics = diags
                                    , crTruncated = outTrunc || errTrunc
                                    }
                         in RunResult
                                { rrStatus = st
                                , rrExitCode = code
                                , rrPackages = rePackageEntries env
                                , rrCells = [cell0]
                                , rrDurationMs = dur
                                , rrTruncated = outTrunc || errTrunc
                                , rrError = errMsg
                                }
                    else
                        let (cells, lostBoundary) =
                                splitCells
                                    mMaxBytes
                                    startMark
                                    endMark
                                    cellIds
                                    rawOut
                                    outTrunc
                                    rawErr
                                    errTrunc
                                    False
                            anyFailed = any (\c -> crStatus c == CellFailed) cells
                            anyIncomplete = any (\c -> crStatus c == CellIncomplete) cells
                            anyTrunc = outTrunc || errTrunc || any crTruncated cells
                            (st, code, errMsg)
                                | lostBoundary && not anyTrunc =
                                    ( RunInfraError
                                    , 3
                                    , Just "execution protocol error: lost cell boundary"
                                    )
                                | anyFailed = (RunFailed, 1, Nothing)
                                | anyIncomplete && not anyTrunc =
                                    ( RunInfraError
                                    , 3
                                    , Just "execution protocol error: incomplete cell"
                                    )
                                | exitCode /= ExitSuccess =
                                    (RunFailed, 1, Nothing)
                                | otherwise = (RunOk, 0, Nothing)
                         in RunResult
                                { rrStatus = st
                                , rrExitCode = code
                                , rrPackages = rePackageEntries env
                                , rrCells = cells
                                , rrDurationMs = dur
                                , rrTruncated = anyTrunc
                                , rrError = errMsg
                                }

splitCells ::
    Maybe Int ->
    T.Text ->
    (T.Text -> T.Text) ->
    [T.Text] ->
    T.Text ->
    Bool ->
    T.Text ->
    Bool ->
    Bool ->
    ([CellResult], Bool)
splitCells mMaxBytes startMark endMark cellIds rawOut outTrunc rawErr errTrunc isTimedOut =
    let preErrDiags =
            filter isErrorDiagnostic . fst . parseStderrDiagnostics . scrubInternalNames $
                fst (T.breakOn startMark rawErr)
        outAfterStart = dropAfterMarker startMark rawOut
        errAfterStart = dropAfterMarker startMark rawErr
        outParts = splitStreamByMarkers endMark cellIds outAfterStart
        errParts = splitStreamByMarkers endMark cellIds errAfterStart
        paired = zip [0 :: Int ..] (zip outParts errParts)
        buildCell (idx, ((cid, cOut, outFound), (_, cErr, errFound))) =
            let scrubbedOut0 = (if outTrunc then stripPartialMarker else id) (scrubInternalNames cOut)
                scrubbedErr0 = (if errTrunc then stripPartialMarker else id) (scrubInternalNames cErr)
                (cellDiags, userErr0) = parseStderrDiagnostics scrubbedErr0
                diags = if idx == 0 then preErrDiags ++ cellDiags else cellDiags
                (cappedOut, cellOutTrunc) = applyUtf8ByteCap mMaxBytes scrubbedOut0
                (cappedErr, cellErrTrunc) = applyUtf8ByteCap mMaxBytes userErr0
                hasErr = any isErrorDiagnostic diags
                boundaryLost = not (outFound && errFound)
                rawStreamTrunc = (outTrunc && not outFound) || (errTrunc && not errFound)
                isTrunc = rawStreamTrunc || cellOutTrunc || cellErrTrunc
                status
                    | hasErr = CellFailed
                    | isTimedOut = CellIncomplete
                    | boundaryLost && not isTrunc = CellIncomplete
                    | otherwise = CellOk
             in ( CellResult
                    { crId = cid
                    , crStatus = status
                    , crStdout = cappedOut
                    , crStderr = cappedErr
                    , crDiagnostics = diags
                    , crTruncated = isTrunc
                    }
                , boundaryLost
                )
        results = map buildCell paired
     in (map fst results, any snd results)

-- | Truncate @Text@ to at most @cap@ UTF-8 bytes without splitting a code point.
applyUtf8ByteCap :: Maybe Int -> T.Text -> (T.Text, Bool)
applyUtf8ByteCap Nothing t = (t, False)
applyUtf8ByteCap (Just cap) t = go 0 0 t
  where
    go !chars !bytes rest = case T.uncons rest of
        Nothing -> (t, False)
        Just (c, rest') ->
            let !cBytes = utf8CharBytes c
             in if bytes + cBytes > cap
                    then (T.take chars t, True)
                    else go (chars + 1) (bytes + cBytes) rest'

utf8CharBytes :: Char -> Int
utf8CharBytes c
    | ord c <= 0x7F = 1
    | ord c <= 0x7FF = 2
    | ord c <= 0xFFFF = 3
    | otherwise = 4

utf8ByteLen :: T.Text -> Int
utf8ByteLen = T.foldl' (\acc c -> acc + utf8CharBytes c) 0

stripPartialMarker :: T.Text -> T.Text
stripPartialMarker t =
    let t1 = case T.breakOn "---SCRIPTHS_CELL_" t of
            (before, rest) | not (T.null rest) -> before
            _ -> t
     in case T.breakOn "---SCRIPTHS_START_" t1 of
            (before, rest) | not (T.null rest) -> before
            _ -> t1

dropAfterMarker :: T.Text -> T.Text -> T.Text
dropAfterMarker marker txt =
    case T.breakOn marker txt of
        (_, "") -> txt
        (_, after) ->
            let rest = T.drop (T.length marker) after
             in fromMaybe rest (T.stripPrefix "\n" rest)

{- | Split a captured stream by ordered cell end-markers.
Returns @(cellId, contentBeforeMarker, markerWasFound)@ for each cell.
-}
splitStreamByMarkers ::
    (T.Text -> T.Text) -> [T.Text] -> T.Text -> [(T.Text, T.Text, Bool)]
splitStreamByMarkers _ [] _ = []
splitStreamByMarkers mk (cid : rest) remaining =
    let marker = mk cid
        (before, after) = T.breakOn marker remaining
     in if T.null after
            then
                (cid, before, False)
                    : [(c, "", False) | c <- rest]
            else
                let afterMarker = T.drop (T.length marker) after
                    nextRem = fromMaybe afterMarker (T.stripPrefix "\n" afterMarker)
                 in (cid, before, True) : splitStreamByMarkers mk rest nextRem

infraErrorResult :: Int -> T.Text -> RunResult
infraErrorResult dur msg =
    RunResult
        { rrStatus = RunInfraError
        , rrExitCode = 3
        , rrPackages = []
        , rrCells = []
        , rrDurationMs = dur
        , rrTruncated = False
        , rrError = Just msg
        }

{- | Run a script for its captured output (notebooks). Kept for backwards
compatibility with existing callers.
-}
runScriptCapture :: RunOptions -> FilePath -> ScriptFile -> IO T.Text
runScriptCapture opts scriptPath sf =
    case extractImports (scriptLines sf) of
        Left err -> dieImport err
        Right (specs, ls') ->
            runWithCont captureGhc opts scriptPath sf specs (toGhciScript ls')

dieImport :: T.Text -> IO a
dieImport msg = TIO.hPutStrLn stderr ("scripths: " <> msg) >> exitFailure

runWithCont ::
    (FilePath -> FilePath -> FilePath -> IO a) ->
    RunOptions ->
    FilePath ->
    ScriptFile ->
    [ImportSpec] ->
    T.Text ->
    IO a
runWithCont cont opts scriptPath sf importSpecs renderedBody = do
    envRes <-
        resolveEnv opts scriptPath (scriptMeta sf) importSpecs (scriptLines sf)
    case envRes of
        Left err -> dieImport err
        Right env -> do
            nonce <- makeRunNonce (reProjectDir env)
            let th = usesTemplateHaskell (reMeta env) (scriptLines sf)
                body
                    | th =
                        compileCdSetup
                            <> compileCdTo (reUserCwd env)
                            <> renderedBody
                            <> compileCdTo (reProjectDir env)
                    | otherwise = renderedBody
                impRoot = reProjectDir env </> "scripths-imports"
                loadDirective
                    | null (reResolvedMods env) = ""
                    | otherwise =
                        ":load "
                            <> T.unwords
                                [ T.pack (show (impRoot </> moduleToFilePath (rmName m)))
                                | m <- reResolvedMods env
                                ]
                            <> "\n:module\n"
                ghciPath = reProjectDir env </> ("run-" <> T.unpack nonce <> ".ghci")
            TIO.writeFile
                ghciPath
                (loadDirective <> autoPrintDirective <> cdDirective (reUserCwd env) <> body)
            cont (reUserCwd env) (reProjectDir env) ghciPath
                `finally` ignoreIO (removeFile ghciPath)

{- | Shared environment & package resolution plan used by both execution
("ScriptHs.Run") and API discovery ("ScriptHs.Discovery") so lookup and
execution always agree on package versions, local checkouts, flags, and
extensions (R2).
-}

{- | Resolve scripths' state\/cache directory:
1. @SCRIPTHS_HOME@ environment variable (if set and non-empty),
2. @$XDG_CACHE_HOME/scripths@ (if set and non-empty),
3. @$HOME/.scripths@ (if writable),
4. @$TMPDIR/scripths@ fallback (for read-only container\/Nix\/CI environments).
-}
getScripthsHome :: IO FilePath
getScripthsHome = do
    mOverride <- lookupEnv "SCRIPTHS_HOME"
    case mOverride of
        Just d | not (null d) -> ensureWritableOrTmp d
        _ -> do
            mXdg <- lookupEnv "XDG_CACHE_HOME"
            case mXdg of
                Just d | not (null d) -> ensureWritableOrTmp (d </> "scripths")
                _ -> do
                    mHome <-
                        (Just <$> getHomeDirectory) `catch` (\(_ :: IOException) -> pure Nothing)
                    case mHome of
                        Just h -> ensureWritableOrTmp (h </> ".scripths")
                        Nothing -> fallbackTmp
  where
    ensureWritableOrTmp dir =
        (createDirectoryIfMissing True dir >> pure dir)
            `catch` (\(_ :: IOException) -> fallbackTmp)
    fallbackTmp = do
        tmp <- getTemporaryDirectory
        let d = tmp </> "scripths"
        createDirectoryIfMissing True d
        pure d

resolveEnv ::
    RunOptions ->
    FilePath ->
    CabalMeta ->
    [ImportSpec] ->
    [Line] ->
    IO (Either T.Text ResolvedEnv)
resolveEnv opts scriptPath meta0 importSpecs scriptCode = do
    scriptAbsPath <- makeAbsolute scriptPath
    userCwd <- getCurrentDirectory
    resolvedModsRes <-
        if null importSpecs
            then pure (Right [])
            else do
                res <-
                    resolveImports
                        (roImportPolicy opts)
                        curlFetcher
                        (takeDirectory scriptAbsPath)
                        importSpecs
                pure (either (Left . renderImportError) Right res)
    case resolvedModsRes of
        Left err -> pure (Left err)
        Right resolvedMods -> do
            let cliMeta = mempty{metaDeps = roExtraDeps opts}
                effectiveMeta = mergeMetas (meta0 : cliMeta : map rmMeta resolvedMods)
            warnUnknownKeys (metaUnknownKeys effectiveMeta)
            scripthsHome <- getScripthsHome
            enclosing <-
                if roEnclosingProject opts
                    then enclosingProjectFor scriptAbsPath (metaDeps effectiveMeta)
                    else pure []
            let scriptDir = takeDirectory scriptAbsPath
            metaPkgDirs <-
                mapM (makeAbsolute . (scriptDir </>) . T.unpack) (metaPackages effectiveMeta)
            let localPkgDirs = nub (roPackages opts ++ metaPkgDirs ++ enclosing)
                -- Key the project directory by both script path AND effective
                -- dependency/config fingerprint so parallel -e/stdin/discovery
                -- runs with different -d/--project flags never clobber <name>.cabal.
                cfgFingerprint =
                    show
                        ( localPkgDirs
                        , metaDeps effectiveMeta
                        , metaExts effectiveMeta
                        , metaGhcOptions effectiveMeta
                        , metaSourceRepos effectiveMeta
                        , metaAllowNewer effectiveMeta
                        , map rmHash resolvedMods
                        )
                name = deriveProjectName scriptAbsPath ++ "-c" ++ pathHash cfgFingerprint
                projectDir = scripthsHome </> name
            createDirectoryIfMissing True projectDir
            -- Validate explicitly requested local packages exist (never silently substitute Hackage)
            missingExplicit <- filterM (fmap not . doesDirectoryExist) localPkgDirs
            case missingExplicit of
                (bad : _) ->
                    pure (Left ("local package directory does not exist: " <> T.pack bad))
                [] -> do
                    localPkgs <- readLocalPackages localPkgDirs
                    let localNames = [rlpName p | p <- localPkgs, rlpHasMainLibrary p]
                        th = usesTemplateHaskell effectiveMeta scriptCode
                        extraDeps = localNames ++ ["template-haskell" | th]
                    writeManagedCabalProject
                        (projectDir </> "cabal.project")
                        ( renderCabalProject
                            localPkgDirs
                            (metaSourceRepos effectiveMeta)
                            (metaExtraLibDirs effectiveMeta)
                            (metaExtraIncludeDirs effectiveMeta)
                            (metaAllowNewer effectiveMeta)
                        )
                    let mainHsPath = projectDir </> "Main.hs"
                    writeFileIfChanged mainHsPath (syntheticMainHs [])
                    syncResolvedModules projectDir resolvedMods
                    writeFileIfChanged
                        (projectDir </> (name ++ ".cabal"))
                        (T.pack (renderCabalFileWithModules name extraDeps [] effectiveMeta))
                    let localEntries =
                            [ PackageEntry (rlpName p) (rlpVersion p) "local checkout"
                            | p <- localPkgs
                            ]
                        depEntries =
                            [ PackageEntry (depPkgName d) Nothing "package"
                            | d <- nub (metaDeps effectiveMeta)
                            , depPkgName d `notElem` localNames
                            ]
                    pure $
                        Right
                            ResolvedEnv
                                { reUserCwd = userCwd
                                , reProjectDir = projectDir
                                , reLocalPkgs = localPkgs
                                , reMeta = effectiveMeta
                                , reResolvedMods = resolvedMods
                                , rePackageEntries = localEntries ++ depEntries
                                }

readLocalPackages :: [FilePath] -> IO [ResolvedLocalPkg]
readLocalPackages = fmap concat . mapM readOne
  where
    readOne dir = do
        mPkg <- readLocalPackageInfo dir
        case mPkg of
            Just pkg -> pure [pkg]
            Nothing -> do
                TIO.hPutStrLn
                    stderr
                    ("scripths: warning: no .cabal package found in " <> T.pack dir)
                pure []

{- | Parse name, version, exposed-modules, and hs-source-dirs from a local
package directory's @.cabal@ file.
-}
readLocalPackageInfo :: FilePath -> IO (Maybe ResolvedLocalPkg)
readLocalPackageInfo dir = do
    cabals <- findCabalFiles dir
    case cabals of
        [] -> pure Nothing
        (cf : _) -> do
            contents <- TIO.readFile (dir </> cf)
            let ls = T.lines contents
                mName = extractCabalField "name" ls
                mVer = extractCabalField "version" ls
                libLines = extractMainLibraryLines ls
                hasMainLib = not (null libLines)
                exposed = extractExposedModules libLines
                srcDirs = extractSourceDirs libLines
            case mName of
                Nothing -> pure Nothing
                Just nm ->
                    pure $
                        Just
                            ResolvedLocalPkg
                                { rlpDir = dir
                                , rlpName = nm
                                , rlpVersion = mVer
                                , rlpExposedModules = exposed
                                , rlpSourceDirs = if null srcDirs then ["."] else srcDirs
                                , rlpHasMainLibrary = hasMainLib
                                }

-- | Extract lines belonging to the unnamed top-level @library@ stanza.
extractMainLibraryLines :: [T.Text] -> [T.Text]
extractMainLibraryLines = go
  where
    go [] = []
    go (l : rest)
        | isMainLibraryHeader l =
            let indent = T.length (T.takeWhile isSpace l)
                (body, _) = span (isStanzaBody indent) rest
             in body
        | otherwise = go rest

    isMainLibraryHeader l =
        let s = T.toLower (T.strip l)
         in s == "library"

    isStanzaBody baseIndent l =
        T.null (T.strip l)
            || "--" `T.isPrefixOf` T.stripStart l
            || T.length (T.takeWhile isSpace l) > baseIndent

extractCabalField :: T.Text -> [T.Text] -> Maybe T.Text
extractCabalField field ls =
    listToMaybe
        [ T.strip (T.drop 1 (T.dropWhile (/= ':') ln))
        | ln <- ls
        , (field <> ":") `T.isPrefixOf` T.toLower (T.stripStart ln)
        , not ("--" `T.isPrefixOf` T.stripStart ln)
        ]

extractExposedModules :: [T.Text] -> [T.Text]
extractExposedModules = extractMultiLineField "exposed-modules"

extractSourceDirs :: [T.Text] -> [FilePath]
extractSourceDirs = nub . map T.unpack . extractMultiLineField "hs-source-dirs"

extractMultiLineField :: T.Text -> [T.Text] -> [T.Text]
extractMultiLineField field = go
  where
    prefix = field <> ":"
    go [] = []
    go (l : ls)
        | prefix `T.isPrefixOf` T.toLower (T.stripStart l)
        , not ("--" `T.isPrefixOf` T.stripStart l) =
            let after = T.drop 1 (T.dropWhile (/= ':') l)
                indent = T.length (T.takeWhile isSpace l)
                (cont, rest) = span (isMoreIndented indent) ls
                allText = T.unlines (after : cont)
             in parseItemList allText ++ go rest
        | otherwise = go ls

    isMoreIndented baseIndent l =
        T.null (T.strip l)
            || ( T.length (T.takeWhile isSpace l) > baseIndent
                    && not ("--" `T.isPrefixOf` T.stripStart l)
               )

    parseItemList txt =
        [ tok
        | rawLine <- T.lines txt
        , let clean = fst (T.breakOn "--" rawLine)
        , part <- T.splitOn "," clean
        , tok <- T.words part
        , not (T.null tok)
        ]

{- | The GHCi body for a script: every cell wrapped with a @{\-# LINE n "path" #-\}@
pragma so GHC files diagnostics against the original source file and line.
-}
scriptGhciBody :: FilePath -> [(Int, Line)] -> T.Text
scriptGhciBody scriptPath = toGhciScriptTagged (T.pack scriptPath)

syntheticMainHs :: [T.Text] -> T.Text
syntheticMainHs modNames =
    T.unlines $
        [ "import qualified System.IO"
        , "import qualified Control.Applicative"
        ]
            ++ ["import qualified " <> m <> " ()" | m <- nub modNames]
            ++ [ "main :: System.IO.IO ()"
               , "main = Control.Applicative.pure ()"
               ]

{- | Write @content@ atomically to @path@ via a sibling temporary file + rename
so concurrent readers never observe a truncated file.
-}
writeFileAtomic :: FilePath -> T.Text -> IO ()
writeFileAtomic path content = do
    nonce <- makeRunNonce path
    let dir = takeDirectory path
        tmp = dir </> (".scripths-tmp-" <> T.unpack nonce)
    createDirectoryIfMissing True dir
    (TIO.writeFile tmp content >> renameFile tmp path)
        `onException` ignoreIO (removeFile tmp)

writeFileIfChanged :: FilePath -> T.Text -> IO ()
writeFileIfChanged path content = do
    exists <- doesFileExist path
    existing <- if exists then TIO.readFile path else pure ""
    when (existing /= content) (writeFileAtomic path content)

warnUnknownKeys :: [T.Text] -> IO ()
warnUnknownKeys keys =
    mapM_
        (\k -> TIO.hPutStrLn stderr ("scripths: warning: unknown '-- cabal:' key: " <> k))
        (nub keys)

deriveProjectName :: FilePath -> String
deriveProjectName path = stem ++ "-h" ++ pathHash path
  where
    sanitised =
        intercalate "-" . filter (any isAlpha) . splitDashes $
            trimDash (collapseDashes (map asciiAlnumOrDash path))
    splitDashes xs = case break (== '-') xs of
        (w, []) -> [w]
        (w, _ : rest) -> w : splitDashes rest
    stem = if null sanitised then "scripths-script" else sanitised
    asciiAlnumOrDash c = if isAscii c && isAlphaNum c then c else '-'
    collapseDashes ('-' : xs) = '-' : collapseDashes (dropWhile (== '-') xs)
    collapseDashes (x : xs) = x : collapseDashes xs
    collapseDashes [] = []
    trimDash = f . f where f = reverse . dropWhile (== '-')

pathHash :: String -> String
pathHash s = showHex (F.foldl' step 2166136261 s) ""
  where
    step :: Word32 -> Char -> Word32
    step h c = (h `xor` fromIntegral (ord c)) * 16777619

makeRunNonce :: String -> IO T.Text
makeRunNonce salt = do
    t1 <- getMonotonicTimeNSec
    t2 <- getCPUTime
    let seed = show t1 ++ ":" ++ show t2 ++ ":" ++ salt
    pure
        ( T.pack
            (pathHash seed ++ showHex (fromIntegral (t1 `mod` 0xFFFFFFFF) :: Word32) "")
        )

{- | Write all active @:import@ modules into @projectDir\/scripths-imports\/@ and
prune any stale @.hs@ files from earlier runs so removed imports can never
shadow Hackage modules on subsequent runs.
-}
syncResolvedModules :: FilePath -> [ResolvedModule] -> IO ()
syncResolvedModules projectDir mods = do
    let impRoot = projectDir </> "scripths-imports"
    if null mods
        then do
            exists <- doesDirectoryExist impRoot
            when exists (ignoreIO (removeDirectoryRecursive impRoot))
        else do
            createDirectoryIfMissing True impRoot
            let wanted = [impRoot </> moduleToFilePath (rmName m) | m <- mods]
            pruneStaleHsFiles impRoot wanted
            mapM_ (writeResolvedModule impRoot) mods

pruneStaleHsFiles :: FilePath -> [FilePath] -> IO ()
pruneStaleHsFiles dir wanted = do
    entries <- listDirectory dir `catch` (\(_ :: IOException) -> pure [])
    mapM_ (checkEntry . (dir </>)) entries
  where
    checkEntry p = do
        isDir <- doesDirectoryExist p
        if isDir
            then pruneStaleHsFiles p wanted
            else
                when (takeExtension p == ".hs" && p `notElem` wanted) (ignoreIO (removeFile p))

writeResolvedModule :: FilePath -> ResolvedModule -> IO ()
writeResolvedModule impRoot rm = do
    let modPath = impRoot </> moduleToFilePath (rmName rm)
    createDirectoryIfMissing True (takeDirectory modPath)
    writeFileIfChanged modPath (rmSource rm)

usesTemplateHaskell :: CabalMeta -> [Line] -> Bool
usesTemplateHaskell meta ls =
    any (T.isInfixOf "TemplateHaskell") (metaExts meta)
        || any ((== "template-haskell") . depPkgName) (metaDeps meta)
        || any isSpliceLine ls
  where
    isSpliceLine (HaskellLine t) =
        let s = T.stripStart t in "$(" `T.isPrefixOf` s || "_ = ();" `T.isPrefixOf` s
    isSpliceLine (Pragma t) = "TemplateHaskell" `T.isInfixOf` t
    isSpliceLine _ = False

managedSentinel :: T.Text
managedSentinel =
    "-- managed by scripths (regenerated each run; remove this line to hand-edit)"

renderCabalProject ::
    [FilePath] -> [SourceRepoPin] -> [T.Text] -> [T.Text] -> [T.Text] -> T.Text
renderCabalProject localPkgs repos libDirs incDirs allowNewer =
    T.unlines $
        [managedSentinel, "packages: ."]
            ++ map (\p -> "          " <> T.pack p) localPkgs
            ++ concatMap renderRepo repos
            ++ ["allow-newer: " <> T.intercalate ", " allowNewer | not (null allowNewer)]
            ++ packageStar
  where
    packageStar
        | null libDirs && null incDirs = []
        | otherwise =
            ["package *"]
                ++ ["    extra-lib-dirs: " <> T.intercalate ", " libDirs | not (null libDirs)]
                ++ [ "    extra-include-dirs: " <> T.intercalate ", " incDirs
                   | not (null incDirs)
                   ]
    renderRepo r =
        [ "source-repository-package"
        , "    type: git"
        , "    location: " <> srpLocation r
        , "    tag: " <> srpRef r
        ]
            ++ maybe [] (\s -> ["    subdir: " <> s]) (srpSubdir r)

writeManagedCabalProject :: FilePath -> T.Text -> IO ()
writeManagedCabalProject path content = do
    exists <- doesFileExist path
    managed <-
        if not exists
            then pure True
            else do
                existing <- TIO.readFile path
                pure (managedSentinel `T.isPrefixOf` existing || existing == "packages: .\n")
    when managed $ writeFileIfChanged path content

enclosingProjectFor :: FilePath -> [T.Text] -> IO [FilePath]
enclosingProjectFor scriptAbsPath deps = go (takeDirectory scriptAbsPath)
  where
    names = map depPkgName deps
    go dir = do
        mName <- packageNameInDir dir
        case mName of
            Just nm | nm `elem` names -> pure [dir]
            _ ->
                let parent = takeDirectory dir
                 in if parent == dir then pure [] else go parent

depPkgName :: T.Text -> T.Text
depPkgName = T.takeWhile (\c -> isAlphaNum c || c == '-' || c == '_') . T.stripStart

packageNameInDir :: FilePath -> IO (Maybe T.Text)
packageNameInDir dir = do
    cabals <- findCabalFiles dir
    case cabals of
        (cf : _) -> readCabalPackageName (dir </> cf)
        [] -> pure Nothing

findCabalFiles :: FilePath -> IO [FilePath]
findCabalFiles dir = do
    entries <- listDirectory dir
    filterM
        (doesFileExist . (dir </>))
        [e | e <- entries, takeExtension e == ".cabal"]

readCabalPackageName :: FilePath -> IO (Maybe T.Text)
readCabalPackageName path = do
    contents <- TIO.readFile path
    pure $
        listToMaybe
            [ T.strip (T.drop 1 (T.dropWhile (/= ':') ln))
            | ln <- T.lines contents
            , "name:" `T.isPrefixOf` T.toLower (T.stripStart ln)
            ]

renderCabalFile :: String -> [T.Text] -> CabalMeta -> String
renderCabalFile name extraLocalDeps = renderCabalFileWithModules name extraLocalDeps []

renderCabalFileWithModules ::
    String -> [T.Text] -> [T.Text] -> CabalMeta -> String
renderCabalFileWithModules name extraLocalDeps otherMods CabalMeta{metaDeps, metaExts, metaGhcOptions} =
    let deps = nub ("base" : "directory" : map T.unpack (metaDeps ++ extraLocalDeps))
        depsStr = intercalate ", " deps
        exts = nub ("OverloadedStrings" : map T.unpack metaExts)
        extsStr = intercalate ", " exts
        optsStr = unwords (map T.unpack metaGhcOptions)
        otherModsLine =
            [ "  other-modules:       " ++ intercalate ", " (map T.unpack (nub otherMods))
            | not (null otherMods)
            ]
        srcDirsLine
            | null otherMods = "  hs-source-dirs:      ."
            | otherwise = "  hs-source-dirs:      ., scripths-imports"
     in unlines $
            [ "cabal-version: 3.0"
            , "name:          " ++ name
            , "version:       0.1.0.0"
            , ""
            , "executable main"
            , "  main-is:             Main.hs"
            ]
                ++ otherModsLine
                ++ [ srcDirsLine
                   , "  default-language:    Haskell2010"
                   , "  build-depends:       " ++ depsStr
                   , "  default-extensions:  " ++ extsStr
                   , "  ghc-options:         " ++ optsStr
                   ]

cabalArgs :: FilePath -> FilePath -> [String]
cabalArgs projectDir ghciPath =
    [ "repl"
    , "exe:main"
    , "--project-dir=" ++ projectDir
    , "--repl-option=-ghci-script=" ++ ghciPath
    , "--repl-option=-e"
    , "--repl-option=" ++ T.unpack replEvalExpr
    ]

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

{- | True when @tok@ is a package/unit identifier for @pkg@ (e.g. @"dataframe"@
matches @"dataframe-3.12.0.0-inplace"@ but NOT @"dataframe-core-2.10.0.0"@).
-}
isPkgPrefixOf :: T.Text -> T.Text -> Bool
isPkgPrefixOf pkg tok =
    case T.stripPrefix (pkg <> "-") tok of
        Just rest -> case T.uncons rest of
            Just (c, _) -> isDigit c
            Nothing -> False
        Nothing -> False

{- | Propagate staleness transitively across local workspace packages: a
@PkgFresh@ package becomes @PkgStale@ if any local dependency it depends on is
non-fresh or has a newer built artifact timestamp (preventing GHCi dynamic
linker ABI mismatches when an upstream local package is rebuilt).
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
can be reused directly via @cabal exec -- ghci@.

In a multi-package @cabal.project@ workspace, some member packages may not be
built yet; as long as at least one library package is built in @packagedb@,
we reuse those built packages. If any built package has @.hs@/@.cabal@ edits
newer than its built library artifact, we run a fast incremental
@cabal build <stale-pkgs>@ inside the workspace (updating only the changed
modules in @dist-newstyle/@ without touching any @.cabal@ files) rather than
cold-rebuilding the entire workspace in @~/.scripths@.
-}
findReusableWorkspace ::
    ResolvedEnv -> RunOptions -> IO (Maybe (FilePath, [WorkspacePkgFlag]))
findReusableWorkspace env opts
    | null (reLocalPkgs env) = pure Nothing
    | not (null (metaSourceRepos (reMeta env))) = pure Nothing
    | not (null (metaExtraLibDirs (reMeta env))) = pure Nothing
    | not (null (metaExtraIncludeDirs (reMeta env))) = pure Nothing
    | not (null (metaAllowNewer (reMeta env))) = pure Nothing
    | otherwise = do
        let libPkgs = [p | p <- reLocalPkgs env, rlpHasMainLibrary p]
        case libPkgs of
            [] -> pure Nothing
            (firstPkg : _) -> do
                mWs <- locateWorkspacePackageDb (rlpDir firstPkg)
                case mWs of
                    Nothing -> do
                        vlog opts ("workspace packagedb: none found above " <> T.pack (rlpDir firstPkg))
                        pure Nothing
                    Just (wsRoot, pkgDbDir) -> do
                        vlog opts ("workspace packagedb: found " <> T.pack pkgDbDir)
                        rawInfos <- mapM (\p -> (,) p <$> localPkgDbState pkgDbDir p) libPkgs
                        let propagated =
                                propagateDownstreamStaleness
                                    [(rlpName p, info) | (p, info) <- rawInfos]
                            entries =
                                [ (p, info)
                                | ((p, _), (_, info)) <- zip rawInfos propagated
                                ]
                        mapM_
                            ( \(p, info) ->
                                vlog opts ("  package " <> rlpName p <> ": " <> T.pack (show (pdiState info)))
                            )
                            entries
                        let builtEntries = [(p, info) | (p, info) <- entries, pdiState info /= PkgNotBuilt]
                            stalePkgs = [p | (p, info) <- entries, pdiState info == PkgStale]
                        if null builtEntries
                            then do
                                vlog opts "workspace packagedb: no workspace library packages built yet"
                                pure Nothing
                            else do
                                rebuildOk <-
                                    if null stalePkgs
                                        then pure True
                                        else do
                                            let staleList = T.intercalate ", " (map rlpName stalePkgs)
                                            vlog opts ("rebuilding stale workspace packages: " <> staleList)
                                            isErrTty <- hIsTerminalDevice stderr
                                            when (isErrTty && not (roVerbose opts)) $ do
                                                TIO.hPutStrLn stderr ("scripths: rebuilding " <> staleList <> "...")
                                                hFlush stderr
                                            incrementalBuildStale wsRoot (roOffline opts) (roTimeoutMs opts) stalePkgs
                                if not rebuildOk
                                    then do
                                        vlog
                                            opts
                                            "workspace incremental build failed; falling back to throwaway cabal repl"
                                        pure Nothing
                                    else do
                                        let localNames = map (rlpName . fst) builtEntries
                                            localFlags =
                                                [ case pdiUnitId info of
                                                    Just uid
                                                        | maybe True (\v -> (rlpName p <> "-" <> v) `T.isPrefixOf` uid) (rlpVersion p) ->
                                                            ExposePackageId uid
                                                    _ ->
                                                        ExposePackage (rlpName p <> maybe "" ("-" <>) (rlpVersion p))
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
                                        mExtraToExpose <-
                                            if null extraDeps
                                                then pure (Just [])
                                                else do
                                                    vlog opts ("checking extra deps in workspace: " <> T.intercalate ", " extraDeps)
                                                    mMissing <- resolveExtraDepsInWorkspace wsRoot (roOffline opts) extraDeps
                                                    case mMissing of
                                                        Nothing ->
                                                            vlog
                                                                opts
                                                                "some extra deps missing from workspace packagedb; falling back to throwaway cabal repl"
                                                        Just _ -> pure ()
                                                    pure mMissing
                                        case mExtraToExpose of
                                            Just extraToExpose ->
                                                pure (Just (wsRoot, nub (localFlags ++ map ExposePackage extraToExpose)))
                                            Nothing -> pure Nothing

incrementalBuildStale ::
    FilePath -> Bool -> Maybe Int -> [ResolvedLocalPkg] -> IO Bool
incrementalBuildStale wsRoot offline mTimeoutMs stalePkgs = do
    let targets = map (T.unpack . rlpName) stalePkgs
        args =
            ["build", "-v0", "--project-dir=" ++ wsRoot]
                ++ ["--offline" | offline]
                ++ targets
    outcome <- runProcessBounded (proc "cabal" args) mTimeoutMs (Just 65536)
    case outcome of
        ProcessFinished ExitSuccess _ _ _ _ -> pure True
        _ -> pure False

locateWorkspacePackageDb :: FilePath -> IO (Maybe (FilePath, FilePath))
locateWorkspacePackageDb startDir = do
    mVer <- getGhcNumericVersion
    go mVer startDir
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
                    let ghcDirs = [pkgDbRoot </> e | e <- entries, "ghc-" `isPrefixOfStr` e]
                    validDirs <- filterM doesDirectoryExist ghcDirs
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
    let verPrefix = case rlpVersion pkg of
            Just v -> Just (rlpName pkg <> "-" <> v)
            Nothing -> Nothing
        isExact c = case verPrefix of
            Just vp ->
                case T.stripPrefix vp (T.pack c) of
                    Just rest -> "-" `T.isPrefixOf` rest || rest == ".conf"
                    Nothing -> False
            Nothing -> False
        exactMatches =
            [ pkgDbDir </> c
            | c <- confs
            , takeExtension c == ".conf"
            , isExact c
            ]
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
    txt <- TIO.readFile confPath
    let ls = T.lines txt
        libDirs = map T.unpack (extractMultiLineField "library-dirs" ls)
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
                let libs = [dir </> e | e <- es, takeExtension e `elem` [".a", ".so", ".dylib"]]
                mapM getModificationTime libs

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

{- | Return only those requested extra dependencies that are NOT already
exposed by @GHC_ENVIRONMENT@'s @package-id@ entries. Passing @-package <dep>@
for a dependency already exposed by @GHC_ENVIRONMENT@ causes GHC to also expose
the newest version of @<dep>@ from the Cabal store, leading to ambiguous module
errors (e.g. @time-1.12.2@ vs @time-1.14@).
-}
extraDepsMissingFromEnv :: [T.Text] -> [T.Text] -> [T.Text]
extraDepsMissingFromEnv unitIds deps =
    [d | d <- deps, not (any (isPkgPrefixOf d) unitIds)]

resolveExtraDepsInWorkspace ::
    FilePath -> Bool -> [T.Text] -> IO (Maybe [T.Text])
resolveExtraDepsInWorkspace wsRoot offline deps = do
    let envArgs =
            ["exec", "-v0", "--project-dir=" ++ wsRoot]
                ++ ["--offline" | offline]
                ++ ["--", "sh", "-c", "cat \"$GHC_ENVIRONMENT\""]
    envOut <- runProcessBounded (proc "cabal" envArgs) (Just 10000) (Just 262144)
    case envOut of
        ProcessFinished ExitSuccess envTxt _ _ _ ->
            let ls = map T.strip (T.lines envTxt)
                pkgDbs =
                    nub
                        [ T.unpack (T.strip r)
                        | l <- ls
                        , Just r <- [T.stripPrefix "package-db " l]
                        , not (T.null (T.strip r))
                        ]
                unitIds =
                    nub
                        [ T.strip r
                        | l <- ls
                        , Just r <- [T.stripPrefix "package-id " l]
                        , not (T.null (T.strip r))
                        ]
                missingFromEnv = extraDepsMissingFromEnv unitIds deps
             in if null missingFromEnv
                    then pure (Just [])
                    else do
                        let dbFlags = map ("--package-db=" ++) pkgDbs
                            pkgArgs = dbFlags ++ ["list", "--simple-output"] ++ map T.unpack missingFromEnv
                        out <- runProcessBounded (proc "ghc-pkg" pkgArgs) (Just 5000) (Just 32768)
                        case out of
                            ProcessFinished ExitSuccess txt _ _ _ ->
                                let avail = T.words txt
                                 in if all (\d -> any (isPkgPrefixOf d) avail) missingFromEnv
                                        then pure (Just missingFromEnv)
                                        else pure Nothing
                            _ -> pure Nothing
        _ -> pure Nothing

{- | Build @cabal exec -- ghci@ arguments that reuse a warm workspace
@dist-newstyle/packagedb@ directly without rebuilding local packages.
-}
cabalExecGhciArgs ::
    Bool ->
    Bool ->
    FilePath ->
    [WorkspacePkgFlag] ->
    CabalMeta ->
    FilePath ->
    [String]
cabalExecGhciArgs offline jsonDiag wsRoot pkgFlags meta ghciPath =
    [ "exec"
    , "-v0"
    , "--project-dir=" ++ wsRoot
    ]
        ++ ["--offline" | offline]
        ++ [ "--"
           , "ghci"
           , "-v0"
           , "-ignore-dot-ghci"
           ]
        ++ concatMap renderPkgFlag pkgFlags
        ++ map (\e -> "-X" ++ T.unpack e) (nub ("OverloadedStrings" : metaExts meta))
        ++ map T.unpack (metaGhcOptions meta)
        ++ ["-fdiagnostics-as-json" | jsonDiag]
        ++ [ "-ghci-script=" ++ ghciPath
           , "-e"
           , T.unpack replEvalExpr
           ]
  where
    renderPkgFlag (ExposePackage p) = ["-package", T.unpack p]
    renderPkgFlag (ExposePackageId uid) = ["-package-id", T.unpack uid]

cabalArgsWith :: Bool -> Bool -> FilePath -> FilePath -> [String]
cabalArgsWith offline jsonDiag = cabalArgsWithBuildDir offline jsonDiag Nothing

cabalArgsWithBuildDir ::
    Bool -> Bool -> Maybe FilePath -> FilePath -> FilePath -> [String]
cabalArgsWithBuildDir offline jsonDiag mBuildDir projectDir ghciPath =
    [ "repl"
    , "exe:main"
    , "--project-dir=" ++ projectDir
    ]
        ++ maybe [] (\bd -> ["--builddir=" ++ bd]) mBuildDir
        ++ ["--offline" | offline]
        ++ ["--repl-option=-ignore-dot-ghci"]
        ++ ["--repl-option=-fdiagnostics-as-json" | jsonDiag]
        ++ [ "--repl-option=-ghci-script=" ++ ghciPath
           , "--repl-option=-e"
           , "--repl-option=" ++ T.unpack replEvalExpr
           ]

{- | Acquire exclusive use of the warm @dist-newstyle@ build dir via an atomic
lock directory. Stale locks older than 20 minutes (e.g. left by SIGKILL\/OOM)
are automatically broken. If another process is actively running the same
project, falls back to an isolated per-run @dist-<nonce>@ build dir and cleans
it up afterward so parallel runs never race on @package.conf.inplace@ (R7).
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
        (createDirectory dir >> pure True)
            `catch` (\(_ :: IOException) -> pure False)
    isStaleLock dir =
        ( do
            mtime <- getModificationTime dir
            now <- getCurrentTime
            pure (diffUTCTime now mtime > 1200)
        )
            `catch` (\(_ :: IOException) -> pure False)

{-# NOINLINE ghcVersionCache #-}
ghcVersionCache :: IORef (Maybe (Maybe T.Text))
ghcVersionCache = unsafePerformIO (newIORef Nothing)

{- | Active GHC numeric version (e.g. @"9.10.3"@), memoized in-process and
cached on disk keyed by @ghc@ binary path + mtime.
-}
getGhcNumericVersion :: IO (Maybe T.Text)
getGhcNumericVersion = do
    cached <- readIORef ghcVersionCache
    case cached of
        Just mVer -> pure mVer
        Nothing -> do
            mVer <- checkDiskOrProbe
            writeIORef ghcVersionCache (Just mVer)
            pure mVer
  where
    checkDiskOrProbe = do
        mGhc <- findExecutable "ghc"
        case mGhc of
            Nothing -> pure Nothing
            Just ghcPath -> do
                mMtime <-
                    (Just . show <$> getModificationTime ghcPath)
                        `catch` (\(_ :: IOException) -> pure Nothing)
                scripthsHome <- getScripthsHome
                let cacheFile = scripthsHome </> "ghc-version.cache"
                    key = T.pack (ghcPath ++ "|" ++ fromMaybe "" mMtime)
                mDisk <- readCache cacheFile key
                case mDisk of
                    Just v -> pure (Just v)
                    Nothing -> do
                        mV <- probeGhc
                        case mV of
                            Just v -> ignoreIO (writeFileAtomic cacheFile (key <> "\n" <> v <> "\n"))
                            Nothing -> pure ()
                        pure mV

    readCache path key =
        ( do
            exists <- doesFileExist path
            if not exists
                then pure Nothing
                else do
                    txt <- TIO.readFile path
                    case T.lines txt of
                        (k : v : _) | k == key && not (T.null v) -> pure (Just v)
                        _ -> pure Nothing
        )
            `catch` (\(_ :: IOException) -> pure Nothing)

    probeGhc =
        ( do
            (code, out, _) <- readProcessWithExitCode "ghc" ["--numeric-version"] ""
            case code of
                ExitSuccess ->
                    let v = T.strip (T.pack out)
                     in pure (if T.null v then Nothing else Just v)
                ExitFailure _ -> pure Nothing
        )
            `catch` (\(_ :: IOException) -> pure Nothing)

-- | Check whether the active GHC is 9.10+ (supports @-fdiagnostics-as-json@).
ghcSupportsJsonDiagnostics :: IO Bool
ghcSupportsJsonDiagnostics = do
    mVer <- getGhcNumericVersion
    pure $ case mVer of
        Just v ->
            case map (readMaybe . takeWhile isDigit) (splitDots (T.unpack v)) of
                (Just maj : Just mn : _) -> maj > (9 :: Int) || (maj == 9 && mn >= (10 :: Int))
                _ -> False
        Nothing -> False
  where
    splitDots s = case break (== '.') s of
        (w, []) -> [w]
        (w, _ : rest) -> w : splitDots rest

{- | Build a live stdout chunk streamer that strips scripths framing markers
and flushes user output to 'stdout' as soon as it arrives. When @showProgress@
is enabled (interactive TTY stderr), concise Cabal build progress lines emitted
before @startMark@ are forwarded live to 'stderr' so cold builds never appear
frozen.
-}
makeLiveStdoutStreamer ::
    Bool ->
    Bool ->
    Maybe Int ->
    T.Text ->
    (T.Text -> T.Text) ->
    [T.Text] ->
    IO (Maybe (T.Text -> IO ()))
makeLiveStdoutStreamer False _ _ _ _ _ = pure Nothing
makeLiveStdoutStreamer True showProgress mMaxBytes startMark endMark cellIds = do
    bufRef <- newIORef ("" :: T.Text)
    startedRef <- newIORef False
    cellBytesRef <- newIORef (0 :: Int)
    let endMarks = map endMark cellIds
        emitUserOut rawTxt = do
            let cleaned = scrubInternalNames rawTxt
            case mMaxBytes of
                Nothing -> TIO.putStr cleaned >> hFlush stdout
                Just cap -> do
                    used <- readIORef cellBytesRef
                    let remCap = max 0 (cap - used)
                    when (remCap > 0) $ do
                        let (chunkToEmit, _) = applyUtf8ByteCap (Just remCap) cleaned
                        unless (T.null chunkToEmit) $ do
                            TIO.putStr chunkToEmit
                            hFlush stdout
                            writeIORef cellBytesRef (used + utf8ByteLen chunkToEmit)
        isCabalProgressLine ln =
            let s = T.stripStart ln
             in any
                    (`T.isPrefixOf` s)
                    [ "Resolving dependencies"
                    , "Downloading"
                    , "Starting "
                    , "Building "
                    , "Installing "
                    , "Completed "
                    ]
        processLine ln = do
            started <- readIORef startedRef
            if not started
                then case T.breakOn startMark ln of
                    (_, "") ->
                        when (showProgress && isCabalProgressLine ln) $ do
                            TIO.hPutStrLn stderr ("scripths: " <> T.strip ln)
                            hFlush stderr
                    (_, _) -> writeIORef startedRef True
                else case firstMatchingMarker endMarks ln of
                    Just (pre, _) -> do
                        unless (T.null pre) (emitUserOut pre)
                        writeIORef cellBytesRef 0
                    Nothing -> emitUserOut (ln <> "\n")
        onChunk chunk
            | T.null chunk = do
                remBuf <- readIORef bufRef
                unless (T.null remBuf) $ do
                    writeIORef bufRef ""
                    started <- readIORef startedRef
                    when started $
                        case firstMatchingMarker endMarks remBuf of
                            Just (pre, _) -> do
                                unless (T.null pre) (emitUserOut pre)
                                writeIORef cellBytesRef 0
                            Nothing ->
                                unless (startMark `T.isInfixOf` remBuf) (emitUserOut remBuf)
            | otherwise = do
                prev <- readIORef bufRef
                let combined = prev <> chunk
                    parts = T.splitOn "\n" combined
                case reverse parts of
                    [] -> pure ()
                    (incomplete : revComplete) -> do
                        writeIORef bufRef incomplete
                        mapM_ processLine (reverse revComplete)
    pure (Just onChunk)
  where
    firstMatchingMarker [] _ = Nothing
    firstMatchingMarker (m : ms) ln =
        case T.breakOn m ln of
            (_, "") -> firstMatchingMarker ms ln
            (pre, suf) -> Just (pre, suf)

{- | Run a subprocess with concurrent bounded pipe capture and optional timeout.
On timeout, kills the child process group so neither cabal nor GHCi is leaked.
-}
runProcessBounded ::
    CreateProcess ->
    Maybe Int ->
    Maybe Int ->
    IO ProcessOutcome
runProcessBounded cp mTimeoutMs mMaxBytes =
    runProcessBoundedWithStream cp mTimeoutMs mMaxBytes Nothing

runProcessBoundedWithStream ::
    CreateProcess ->
    Maybe Int ->
    Maybe Int ->
    Maybe (T.Text -> IO ()) ->
    IO ProcessOutcome
runProcessBoundedWithStream cp mTimeoutMs mMaxBytes mOnStdout = do
    (_, mOut, mErr, ph) <-
        createProcess
            cp
                { std_out = CreatePipe
                , std_err = CreatePipe
                , create_group = True
                }
    outVar <- newEmptyMVar
    errVar <- newEmptyMVar
    _ <- forkIO $ case mOut of
        Just h -> do
            hSetEncoding h utf8
            res <- readHandleBoundedWith mMaxBytes mOnStdout h
            ignoreIO (hClose h)
            putMVar outVar res
        Nothing -> putMVar outVar ("", False)
    _ <- forkIO $ case mErr of
        Just h -> do
            hSetEncoding h utf8
            res <- readHandleBoundedWith mMaxBytes Nothing h
            ignoreIO (hClose h)
            putMVar errVar res
        Nothing -> putMVar errVar ("", False)
    mCode <- case mTimeoutMs of
        Nothing -> Just <$> waitForProcess ph
        Just ms -> timeout (ms * 1000) (waitForProcess ph)
    case mCode of
        Just code -> do
            (outTxt, outTrunc) <- takeMVar outVar
            (errTxt, errTrunc) <- takeMVar errVar
            pure (ProcessFinished code outTxt outTrunc errTxt errTrunc)
        Nothing -> do
            ignoreIO (interruptProcessGroupOf ph)
            ignoreIO (terminateProcess ph)
            _ <- timeout 2000000 (waitForProcess ph)
            (outTxt, outTrunc) <- fromMaybe ("", True) <$> timeout 500000 (takeMVar outVar)
            (errTxt, errTrunc) <- fromMaybe ("", True) <$> timeout 500000 (takeMVar errVar)
            pure (ProcessTimedOut outTxt outTrunc errTxt errTrunc)

{- | Read a handle to EOF, keeping at most @mMaxBytes@ UTF-8 bytes (continuing
to drain any excess so the child process never deadlocks on a full pipe).
-}
readHandleBounded :: Maybe Int -> Handle -> IO (T.Text, Bool)
readHandleBounded mCap = readHandleBoundedWith mCap Nothing

readHandleBoundedWith ::
    Maybe Int -> Maybe (T.Text -> IO ()) -> Handle -> IO (T.Text, Bool)
readHandleBoundedWith mCap mOnChunk h = go [] 0 False
  where
    emit c = maybe (pure ()) (\f -> f c) mOnChunk
    go acc !byteLen truncated = do
        eof <- hIsEOF h `catch` (\(_ :: IOException) -> pure True)
        if eof
            then emit "" >> pure (T.concat (reverse acc), truncated)
            else do
                chunk <- TIO.hGetChunk h `catch` (\(_ :: IOException) -> pure "")
                if T.null chunk
                    then emit "" >> pure (T.concat (reverse acc), truncated)
                    else do
                        emit chunk
                        case mCap of
                            Nothing -> go (chunk : acc) (byteLen + utf8ByteLen chunk) False
                            Just cap
                                | truncated -> go acc byteLen True
                                | otherwise ->
                                    let !cBytes = utf8ByteLen chunk
                                     in if byteLen + cBytes <= cap
                                            then go (chunk : acc) (byteLen + cBytes) False
                                            else
                                                let (keep, _) = applyUtf8ByteCap (Just (max 0 (cap - byteLen))) chunk
                                                 in go (keep : acc) cap True

captureGhc :: FilePath -> FilePath -> FilePath -> IO T.Text
captureGhc userCwd projectDir ghciPath = do
    let args = "-v0" : cabalArgs projectDir ghciPath
    (_, mOut, mErr, ph) <-
        createProcess
            (proc "cabal" args)
                { cwd = Just userCwd
                , std_out = CreatePipe
                , std_err = CreatePipe
                }
    -- Read both pipes concurrently
    outVar <- newEmptyMVar
    errVar <- newEmptyMVar
    _ <- forkIO $ case mOut of
        Just h -> do
            hSetEncoding h utf8
            (t, _) <- readHandleBounded Nothing h
            ignoreIO (hClose h)
            putMVar outVar t
        Nothing -> putMVar outVar ""
    _ <- forkIO $ case mErr of
        Just h -> do
            hSetEncoding h utf8
            (t, _) <- readHandleBounded Nothing h
            ignoreIO (hClose h)
            putMVar errVar t
        Nothing -> putMVar errVar ""
    code <- waitForProcess ph
    out <- takeMVar outVar
    err <- takeMVar errVar
    case code of
        ExitSuccess -> pure (out <> err)
        ExitFailure _ -> do
            TIO.hPutStr stderr (scrubInternalNames (out <> err))
            exitWith code

elapsedMs :: (Integral a) => a -> IO Int
elapsedMs t0 = do
    t1 <- getMonotonicTimeNSec
    pure
        (fromIntegral ((fromIntegral t1 - fromIntegral t0 :: Integer) `div` 1000000))

ignoreIO :: IO () -> IO ()
ignoreIO act = act `catch` (\(_ :: IOException) -> pure ())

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

{- | Resolve a @--package@\/@--project@ path to one or more absolute package
root directories.

Accepts:
  * a @cabal.project@ (or @*.project@) file directly,
  * a @.cabal@ file directly,
  * a directory containing a @cabal.project@ (checked BEFORE root @.cabal@ so
    multi-package workspaces that also have a root @.cabal@ file include all
    member packages),
  * a single package directory containing a @.cabal@ file.
-}
resolvePackageTarget :: FilePath -> IO (Either String [FilePath])
resolvePackageTarget rawPath = do
    path <- makeAbsolute rawPath
    isFile <- doesFileExist path
    if isFile
        then do
            let fn = takeFileName path
            if fn == "cabal.project" || takeExtension fn == ".project"
                then do
                    projContents <- TIO.readFile path
                    let rootDir = takeDirectory path
                    memberDirs <- resolveProjectPackages rootDir projContents
                    if null memberDirs
                        then pure (Left ("--project: no local packages found in " ++ path))
                        else pure (Right memberDirs)
                else
                    if takeExtension fn == ".cabal"
                        then Right . (: []) <$> canonicalizePath (takeDirectory path)
                        else
                            pure
                                (Left ("--package/--project: not a directory or cabal.project file: " ++ path))
        else do
            isDir <- doesDirectoryExist path
            if not isDir
                then pure (Left ("--package/--project: not a directory: " ++ path))
                else do
                    let projFile = path </> "cabal.project"
                    hasProj <- doesFileExist projFile
                    if hasProj
                        then do
                            projContents <- TIO.readFile projFile
                            memberDirs <- resolveProjectPackages path projContents
                            if not (null memberDirs)
                                then pure (Right memberDirs)
                                else do
                                    hasRootCabal <- dirHasCabalFile path
                                    if hasRootCabal
                                        then Right . (: []) <$> canonicalizePath path
                                        else pure (Left ("--project: no local packages found in " ++ projFile))
                        else do
                            hasRootCabal <- dirHasCabalFile path
                            if hasRootCabal
                                then Right . (: []) <$> canonicalizePath path
                                else
                                    pure
                                        ( Left
                                            ( "--package/--project: no .cabal or cabal.project file in "
                                                ++ path
                                                ++ " (expected a package or workspace root)"
                                            )
                                        )

-- | Resolve all local package directories listed under @packages:@ in a @cabal.project@.
resolveProjectPackages :: FilePath -> T.Text -> IO [FilePath]
resolveProjectPackages rootDir contents = do
    let entries = parseProjectPackagesField (T.lines contents)
    nub . concat <$> mapM expandEntry entries
  where
    expandEntry rawPat
        | "http://" `T.isPrefixOf` rawPat || "https://" `T.isPrefixOf` rawPat = pure []
        | otherwise = do
            let pat0 = dropTrailingPathSeparator (T.unpack rawPat)
                -- Strip a trailing *.cabal or foo.cabal filename to get the directory pattern
                pat =
                    if takeExtension pat0 == ".cabal"
                        then
                            let d = dropTrailingPathSeparator (takeDirectory pat0)
                             in if null d then "." else d
                        else pat0
            if '*' `elem` pat
                then expandGlobDir rootDir pat
                else do
                    absDir0 <- makeAbsolute (rootDir </> pat)
                    ok <- dirHasCabalFile absDir0
                    if ok
                        then (: []) <$> canonicalizePath absDir0
                        else pure []

    expandGlobDir base pat = do
        let (parentRel, namePat) = splitFileName pat
            parentDir =
                if null parentRel || parentRel == "./"
                    then base
                    else base </> dropTrailingPathSeparator parentRel
        exists <- doesDirectoryExist parentDir
        if not exists
            then pure []
            else do
                children <- listDirectory parentDir
                let matched = filter (globMatch namePat) children
                dirs <- filterM doesDirectoryExist [parentDir </> c | c <- matched]
                cabalDirs <- filterM dirHasCabalFile dirs
                mapM canonicalizePath cabalDirs

    globMatch [] [] = True
    globMatch ('*' : ps) s = globMatch ps s || (not (null s) && globMatch ('*' : ps) (drop 1 s))
    globMatch (p : ps) (c : cs) = p == c && globMatch ps cs
    globMatch _ _ = False

dirHasCabalFile :: FilePath -> IO Bool
dirHasCabalFile d = do
    isDir <- doesDirectoryExist d
    if not isDir
        then pure False
        else do
            es <- listDirectory d
            not . null
                <$> filterM (doesFileExist . (d </>)) [e | e <- es, takeExtension e == ".cabal"]

parseProjectPackagesField :: [T.Text] -> [T.Text]
parseProjectPackagesField = go
  where
    go [] = []
    go (l : ls)
        | "packages:" `T.isPrefixOf` T.toLower (T.stripStart l)
        , not ("--" `T.isPrefixOf` T.stripStart l) =
            let after = T.drop 1 (T.dropWhile (/= ':') l)
                indent = T.length (T.takeWhile isSpace l)
                (cont, rest) = span (isMoreIndented indent) ls
                toks =
                    [ tok
                    | raw <- after : cont
                    , let clean = fst (T.breakOn "--" raw)
                    , part <- T.splitOn "," clean
                    , tok <- T.words part
                    , not (T.null tok)
                    ]
             in toks ++ go rest
        | otherwise = go ls
    isMoreIndented baseIndent l =
        T.null (T.strip l)
            || ( T.length (T.takeWhile isSpace l) > baseIndent
                    && not ("--" `T.isPrefixOf` T.stripStart l)
               )
