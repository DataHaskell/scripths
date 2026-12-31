{-# LANGUAGE OverloadedStrings #-}

{- | Unified GHCi session launcher and dual-stream marker framing shared by
script\/notebook execution ("ScriptHs.Run") and API discovery ("ScriptHs.Discovery").
-}
module ScriptHs.Session (
    emitDualMarker,
    dropAfterMarker,
    extractBetween,
    splitStreamByMarkers,
    stripPartialMarker,
    runCabalOrWorkspaceGhci,
) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Exception (finally)
import Data.List (nub)
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory (removeFile)
import System.FilePath ((</>))
import System.IO (hFlush, hIsTerminalDevice, stderr)
import System.Process (CreateProcess (create_group, cwd), proc)

import ScriptHs.Parser (CabalMeta (metaDeps))
import ScriptHs.Paths (ignoreIO)
import ScriptHs.Process (
    ProcessOutcome,
    ghcSupportsJsonDiagnostics,
    runProcessBoundedWithStream,
 )
import ScriptHs.Project (
    ResolvedEnv (..),
    RunOptions (..),
    depPkgName,
    vlog,
 )
import ScriptHs.Repl (scripthsIO)
import ScriptHs.Workspace (
    acquireBuildDir,
    cabalArgsWithBuildDir,
    cabalExecGhciArgs,
    findReusableWorkspace,
 )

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

dropAfterMarker :: T.Text -> T.Text -> T.Text
dropAfterMarker marker txt =
    case T.breakOn marker txt of
        (_, "") -> txt
        (_, after) ->
            let rest = T.drop (T.length marker) after
             in fromMaybe rest (T.stripPrefix "\n" rest)

extractBetween :: T.Text -> T.Text -> T.Text -> T.Text
extractBetween startMark endMark txt =
    fst (T.breakOn endMark (dropAfterMarker startMark txt))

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
            then (cid, before, False) : [(c, "", False) | c <- rest]
            else
                let afterMarker = T.drop (T.length marker) after
                    nextRem = fromMaybe afterMarker (T.stripPrefix "\n" afterMarker)
                 in (cid, before, True) : splitStreamByMarkers mk rest nextRem

stripPartialMarker :: T.Text -> T.Text
stripPartialMarker t =
    let t1 = case T.breakOn "---SCRIPTHS_CELL_" t of
            (before, rest) | not (T.null rest) -> before
            _ -> t
     in case T.breakOn "---SCRIPTHS_START_" t1 of
            (before, rest) | not (T.null rest) -> before
            _ -> t1

{- | Execute a GHCi script inside either a reusable workspace @packagedb@
(@cabal exec -- ghci@) or the throwaway @cabal repl@ project, returning the
'ProcessOutcome' and the reused workspace root (if any).
-}
runCabalOrWorkspaceGhci ::
    ResolvedEnv ->
    RunOptions ->
    T.Text ->
    T.Text ->
    Maybe Int ->
    Maybe (T.Text -> IO ()) ->
    (Bool -> T.Text) ->
    IO (ProcessOutcome, Maybe FilePath)
runCabalOrWorkspaceGhci env opts filePrefix nonce rawCap mStream mkScript = do
    let ghciPath =
            reProjectDir env </> (T.unpack filePrefix <> "-" <> T.unpack nonce <> ".ghci")
    jsonDiag <- ghcSupportsJsonDiagnostics
    mWorkspace <- findReusableWorkspace env opts
    TIO.writeFile ghciPath (mkScript (isJust mWorkspace))
    case mWorkspace of
        Just (wsRoot, pkgFlags) -> do
            let args =
                    cabalExecGhciArgs
                        (roOffline opts)
                        jsonDiag
                        wsRoot
                        pkgFlags
                        (reMeta env)
                        ghciPath
                cp = (proc "cabal" args){cwd = Just (reUserCwd env), create_group = True}
            vlog opts ("mode: reusing workspace packagedb at " <> T.pack wsRoot)
            vlog opts ("running: cabal " <> T.unwords (map T.pack args))
            outcome <-
                runProcessBoundedWithStream cp (roTimeoutMs opts) rawCap mStream
                    `finally` ignoreIO (removeFile ghciPath)
            pure (outcome, Just wsRoot)
        Nothing -> do
            (mBuildDir, releaseBuildDir) <- acquireBuildDir (reProjectDir env) nonce
            isErrTty <- hIsTerminalDevice stderr
            let verbosityFlag = if isErrTty && roStreamStdout opts then "-v1" else "-v0"
                args =
                    verbosityFlag
                        : cabalArgsWithBuildDir
                            (roOffline opts)
                            jsonDiag
                            mBuildDir
                            (reProjectDir env)
                            ghciPath
                cp = (proc "cabal" args){cwd = Just (reUserCwd env), create_group = True}
            vlog opts ("mode: throwaway cabal repl in " <> T.pack (reProjectDir env))
            case mBuildDir of
                Just bd -> vlog opts ("build lock busy; using isolated builddir " <> T.pack bd)
                Nothing -> vlog opts "using shared warm dist-newstyle"
            vlog opts ("running: cabal " <> T.unwords (map T.pack args))
            mNoteTid <-
                if isErrTty && roStreamStdout opts && not (roVerbose opts)
                    then do
                        let pkgList = T.intercalate ", " (nub (map depPkgName (metaDeps (reMeta env))))
                            label = if T.null pkgList then "dependencies" else pkgList
                        tid <- forkIO $ do
                            threadDelay 1000000
                            TIO.hPutStrLn stderr ("scripths: resolving/building " <> label <> "...")
                            hFlush stderr
                        pure (Just tid)
                    else pure Nothing
            outcome <-
                runProcessBoundedWithStream cp (roTimeoutMs opts) rawCap mStream
                    `finally` ( maybe (pure ()) killThread mNoteTid
                                    >> ignoreIO (removeFile ghciPath)
                                    >> releaseBuildDir
                              )
            pure (outcome, Nothing)
