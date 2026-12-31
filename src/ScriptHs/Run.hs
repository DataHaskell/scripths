{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | High-level script and multi-cell execution entry points.
Low-level project resolution, workspace reuse, GHCi session launching, and
process management live in "ScriptHs.Project", "ScriptHs.Workspace",
"ScriptHs.Session", and "ScriptHs.Process" and are re-exported here for
compatibility.
-}
module ScriptHs.Run (
    RunOptions (..),
    defaultRunOptions,
    runScript,
    runScriptCapture,
    executeScript,
    executeCells,

    -- * Shared environment resolution (re-exported for compatibility)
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

import Control.Exception (finally)
import Control.Monad (unless)
import Data.List (nub)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory (getCurrentDirectory, removeFile)
import System.Exit (ExitCode (..), exitFailure, exitWith)
import System.FilePath ((</>))
import System.IO (hIsTerminalDevice, stderr)
import System.Process (CreateProcess (create_group, cwd), proc)

import ScriptHs.Diagnostic (
    CellResult (..),
    CellStatus (..),
    RunResult (..),
    RunStatus (..),
    isErrorDiagnostic,
    parseStderrDiagnostics,
    renderDiagnosticText,
 )
import ScriptHs.Import (
    ImportSpec,
    ResolvedModule (..),
    extractImports,
    extractImportsNumbered,
    moduleToFilePath,
 )
import ScriptHs.Parser (
    CabalMeta (..),
    Line (..),
    ScriptFile (scriptLines, scriptMeta),
 )
import ScriptHs.Paths (
    elapsedMs,
    getScripthsHome,
    ignoreIO,
    makeRunNonce,
    writeFileAtomic,
 )
import ScriptHs.Process (
    ProcessOutcome (..),
    applyUtf8ByteCap,
    ghcSupportsJsonDiagnostics,
    makeLiveStdoutStreamer,
    runProcessBounded,
    runProcessBoundedWithStream,
 )
import ScriptHs.Project (
    ResolvedEnv (..),
    ResolvedLocalPkg (..),
    RunOptions (..),
    defaultRunOptions,
    deriveProjectName,
    parseProjectPackagesField,
    readLocalPackageInfo,
    renderCabalFile,
    renderCabalFileWithModules,
    renderCabalProject,
    resolveEnv,
    resolvePackageTarget,
    resolveProjectPackages,
    usesTemplateHaskell,
    vlog,
    warnUnknownKeys,
 )
import ScriptHs.Render (toGhciScript, toGhciScriptTagged)
import ScriptHs.Repl (
    autoPrintDirective,
    cdDirective,
    compileCdSetup,
    compileCdTo,
    replEvalExpr,
    scrubInternalNames,
 )
import ScriptHs.Session (
    dropAfterMarker,
    emitDualMarker,
    runCabalOrWorkspaceGhci,
    splitStreamByMarkers,
    stripPartialMarker,
 )
import ScriptHs.Workspace (
    PkgDbInfo (..),
    PkgDbState (..),
    WorkspacePkgFlag (..),
    acquireBuildDir,
    cabalArgs,
    cabalArgsWith,
    cabalArgsWithBuildDir,
    cabalExecGhciArgs,
    extraDepsMissingFromEnv,
    findReusableWorkspace,
    isPkgPrefixOf,
    propagateDownstreamStaleness,
    workspaceLinkerErrorHint,
 )

{- | Run a @.ghci@\/@.hs@ script with reliable failure detection.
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
        Left err -> elapsedMs t0 >>= \dur -> pure (infraErrorResult dur err)
        Right (specs, numbered') ->
            executeCellsWithSpecs opts scriptPath (scriptMeta sf) specs [("1", numbered')]

{- | Execute a sequence of labelled cells in one fresh GHCi session and return
a structured 'RunResult' with per-cell stdout, stderr, diagnostics, and status.
-}
executeCells ::
    RunOptions -> FilePath -> CabalMeta -> [(T.Text, [(Int, Line)])] -> IO RunResult
executeCells opts scriptPath meta cells = do
    t0 <- getMonotonicTimeNSec
    case extractCellImports cells of
        Left err -> elapsedMs t0 >>= \dur -> pure (infraErrorResult dur err)
        Right (specs, cells') ->
            executeCellsWithSpecs opts scriptPath meta specs cells'

extractCellImports ::
    [(T.Text, [(Int, Line)])] ->
    Either T.Text ([ImportSpec], [(T.Text, [(Int, Line)])])
extractCellImports = go [] []
  where
    go specs acc [] = Right (concat (reverse specs), reverse acc)
    go specs acc ((cid, ls) : rest) = case extractImportsNumbered ls of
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
                [ scriptGhciBody scriptPath ls <> "\n" <> emitDualMarker (endMark cid)
                | (cid, ls) <- cells
                ]
        ghciPath = scripthsHome </> ("fast-" <> T.unpack nonce <> ".ghci")
    TIO.writeFile
        ghciPath
        (autoPrintDirective <> emitDualMarker startMark <> renderedCells)
    jsonDiag <- ghcSupportsJsonDiagnostics
    let extFlags = map (\e -> "-X" ++ T.unpack e) (nub ("OverloadedStrings" : metaExts meta))
        args =
            ["-v0", "-ignore-dot-ghci"]
                ++ extFlags
                ++ map T.unpack (metaGhcOptions meta)
                ++ ["-fdiagnostics-as-json" | jsonDiag]
                ++ ["-ghci-script=" ++ ghciPath, "-e", T.unpack replEvalExpr]
        cp = (proc "ghci" args){cwd = Just userCwd, create_group = True}
        rawCap = computeRawCap (roMaxOutputBytes opts) (length cells)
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
    let fakeEnv = ResolvedEnv userCwd scripthsHome [] meta [] []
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
        Left err -> elapsedMs t0 >>= \dur -> pure (infraErrorResult dur err)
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
                        [ scriptGhciBody scriptPath ls <> "\n" <> emitDualMarker (endMark cid)
                        | (cid, ls) <- cells
                        ]
                body
                    | th =
                        compileCdSetup
                            <> compileCdTo (reUserCwd env)
                            <> renderedCells
                            <> compileCdTo (reProjectDir env)
                    | otherwise = renderedCells
                mkScript isWs =
                    loadDirective
                        <> autoPrintDirective
                        <> (if isWs then "" else cdDirective (reUserCwd env))
                        <> emitDualMarker startMark
                        <> body
                rawCap = computeRawCap (roMaxOutputBytes opts) (length cells)
            isErrTty <- hIsTerminalDevice stderr
            mStream <-
                makeLiveStdoutStreamer
                    (roStreamStdout opts)
                    (isErrTty && roStreamStdout opts)
                    (roMaxOutputBytes opts)
                    startMark
                    endMark
                    cellIds
            (outcome, mWsRoot) <-
                runCabalOrWorkspaceGhci env opts "run" nonce rawCap mStream mkScript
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
            pure $ case (mWsRoot, rrError res0) of
                (Just wsRoot, Just errMsg)
                    | Just hint <- workspaceLinkerErrorHint wsRoot errMsg ->
                        res0{rrError = Just (errMsg <> "\n" <> hint)}
                _ -> res0

computeRawCap :: Maybe Int -> Int -> Maybe Int
computeRawCap mCap nCells = fmap (\c -> max 1048576 (c * max 1 nCells * 4 + 65536)) mCap

-- | The GHCi body for a script, tagging blocks with @{\-# LINE n "path" #-\}@.
scriptGhciBody :: FilePath -> [(Int, Line)] -> T.Text
scriptGhciBody scriptPath = toGhciScriptTagged (T.pack scriptPath)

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
                    RunTimeout
                    124
                    (rePackageEntries env)
                    cells
                    dur
                    (outTrunc || errTrunc || any crTruncated cells)
                    (Just msg)
        ProcessFinished exitCode rawOut outTrunc rawErr errTrunc ->
            let hasStart = startMark `T.isInfixOf` rawOut && startMark `T.isInfixOf` rawErr
             in if not hasStart
                    then
                        assemblePreStartFailure env cellIds dur exitCode rawOut outTrunc rawErr errTrunc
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
                                    (RunInfraError, 3, Just "execution protocol error: lost cell boundary")
                                | anyFailed = (RunFailed, 1, Nothing)
                                | anyIncomplete && not anyTrunc =
                                    (RunInfraError, 3, Just "execution protocol error: incomplete cell")
                                | exitCode /= ExitSuccess = (RunFailed, 1, Nothing)
                                | otherwise = (RunOk, 0, Nothing)
                         in RunResult st code (rePackageEntries env) cells dur anyTrunc errMsg

assemblePreStartFailure ::
    ResolvedEnv ->
    [T.Text] ->
    Int ->
    ExitCode ->
    T.Text ->
    Bool ->
    T.Text ->
    Bool ->
    RunResult
assemblePreStartFailure env cellIds dur exitCode rawOut outTrunc rawErr errTrunc =
    let scrubbedErr = scrubInternalNames rawErr
        scrubbedOut = scrubInternalNames rawOut
        combined = if T.null (T.strip scrubbedErr) then scrubbedOut else scrubbedErr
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
                    then (RunInfraError, 3, Just "execution protocol error: lost start boundary")
                    else (RunInfraError, 3, Just (T.strip combined))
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
            st
            code
            (rePackageEntries env)
            [cell0]
            dur
            (outTrunc || errTrunc)
            errMsg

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
        outParts = splitStreamByMarkers endMark cellIds (dropAfterMarker startMark rawOut)
        errParts = splitStreamByMarkers endMark cellIds (dropAfterMarker startMark rawErr)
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
             in (CellResult cid status cappedOut cappedErr diags isTrunc, boundaryLost)
        results = map buildCell paired
     in (map fst results, any snd results)

infraErrorResult :: Int -> T.Text -> RunResult
infraErrorResult dur msg = RunResult RunInfraError 3 [] [] dur False (Just msg)

-- | Run a script for its captured output (kept for backwards compatibility).
runScriptCapture :: RunOptions -> FilePath -> ScriptFile -> IO T.Text
runScriptCapture opts scriptPath sf =
    case extractImports (scriptLines sf) of
        Left err -> TIO.hPutStrLn stderr ("scripths: " <> err) >> exitFailure
        Right (specs, ls') -> do
            envRes <- resolveEnv opts scriptPath (scriptMeta sf) specs (scriptLines sf)
            case envRes of
                Left err -> TIO.hPutStrLn stderr ("scripths: " <> err) >> exitFailure
                Right env -> do
                    nonce <- makeRunNonce (reProjectDir env)
                    let renderedBody = toGhciScript ls'
                        th = usesTemplateHaskell (reMeta env) (scriptLines sf)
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
                    let cp =
                            (proc "cabal" ("-v0" : cabalArgs (reProjectDir env) ghciPath))
                                { cwd = Just (reUserCwd env)
                                }
                    outcome <-
                        runProcessBounded cp (roTimeoutMs opts) Nothing
                            `finally` ignoreIO (removeFile ghciPath)
                    case outcome of
                        ProcessFinished ExitSuccess out _ err _ -> pure (out <> err)
                        ProcessFinished code out _ err _ -> TIO.hPutStr stderr (scrubInternalNames (out <> err)) >> exitWith code
                        ProcessTimedOut out _ err _ ->
                            TIO.hPutStr stderr (scrubInternalNames (out <> err))
                                >> exitWith (ExitFailure 124)
