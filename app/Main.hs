{-# LANGUAGE OverloadedStrings #-}

module Main where

import Control.Monad (unless, when)
import Data.List (nub)
import Data.Maybe (isJust)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory (
    doesFileExist,
    getCurrentDirectory,
 )
import System.Environment (getArgs, getProgName)
import System.Exit (ExitCode (..), exitSuccess, exitWith)
import System.FilePath (takeExtension, (</>))
import System.IO (hIsTerminalDevice, hPutStrLn, stderr, stdin)

import ScriptHs.CLI.Help (helpFor, helpForTopic, usage)
import ScriptHs.CLI.Types
import ScriptHs.Diagnostic (
    RunResult (..),
    RunStatus (..),
    encodeRunResultJson,
 )
import ScriptHs.Discovery (
    DiscoveryKind (..),
    DiscoveryResult (..),
    DiscoveryStatus (..),
    browseModuleFiltered,
    encodeDiscoveryJson,
    infoSymbol,
    renderDiscoveryText,
    searchApi,
    typeExpr,
 )
import ScriptHs.Import (ImportPolicy (..), defaultImportPolicy)
import ScriptHs.Markdown
import ScriptHs.Notebook (
    executeNotebook,
    runNotebookContents,
    stripBom,
    validatePortableNotebook,
 )
import ScriptHs.Parser (Line, ScriptFile, parseScriptNumbered)
import ScriptHs.Run (
    RunOptions (..),
    defaultRunOptions,
    executeScript,
    resolvePackageTarget,
    runScript,
    writeFileAtomic,
 )
import ScriptHs.Version (
    TagStyle (NotebookTag),
    newerVersionWarning,
    scripthsVersionText,
    stampVersion,
    tagStyleFor,
    tagVersion,
 )

main :: IO ()
main = do
    raw <- getArgs
    let wantJson = "--json" `elem` raw
    case parseArgs raw of
        Left err ->
            if wantJson
                then dieInvalidJson err
                else do
                    hPutStrLn stderr ("scripths: " ++ err)
                    hPutStrLn stderr "Run 'scripths --help' for usage."
                    exitWith (ExitFailure 2)
        Right a
            | argVersion a -> printVersion
            | argHelp a -> helpFor (argCommand a)
            | otherwise -> runCommand a

runCommand :: Args -> IO ()
runCommand a = case argCommand a of
    CmdSearch mQuery -> case mQuery of
        Nothing ->
            dieInvalidFor
                (argJson a)
                (Just (DiscoverSearch, ""))
                "search requires a query (try 'scripths search --help')"
        Just q -> do
            opts <- buildRunOptions (Just (DiscoverSearch, T.pack q)) a
            res <- searchApi opts (argLimit a) (T.pack q)
            emitDiscovery (argJson a) res
    CmdBrowse mMod -> case mMod of
        Nothing ->
            dieInvalidFor
                (argJson a)
                (Just (DiscoverBrowse, ""))
                "browse requires a module name (try 'scripths browse --help')"
        Just m -> do
            opts <- buildRunOptions (Just (DiscoverBrowse, T.pack m)) a
            res <- browseModuleFiltered opts (map T.pack (argMatch a)) (T.pack m)
            emitDiscovery (argJson a) res
    CmdInfo mSym -> case mSym of
        Nothing ->
            dieInvalidFor
                (argJson a)
                (Just (DiscoverInfo, ""))
                "info requires a symbol name (try 'scripths info --help')"
        Just sym -> do
            opts <- buildRunOptions (Just (DiscoverInfo, T.pack sym)) a
            res <- infoSymbol opts (T.pack sym)
            emitDiscovery (argJson a) res
    CmdType mExpr -> case mExpr of
        Nothing ->
            dieInvalidFor
                (argJson a)
                (Just (DiscoverType, ""))
                "type requires an expression (try 'scripths type --help')"
        Just expr -> do
            opts <- buildRunOptions (Just (DiscoverType, T.pack expr)) a
            res <- typeExpr opts (T.pack expr)
            emitDiscovery (argJson a) res
    CmdHelp mTopic -> helpForTopic mTopic
    CmdRun -> runExecution a

runExecution :: Args -> IO ()
runExecution a = do
    opts <- buildRunOptions Nothing a
    let mode = argRenderMode a
    case argEval a of
        exprs@(_ : _) -> do
            when (isJust (argScript a)) $
                dieInvalid (argJson a) "cannot combine -e/--eval with a script file"
            when (argInPlace a) $
                dieInvalid (argJson a) "--in-place cannot be combined with -e/--eval"
            cwd <- getCurrentDirectory
            let syntheticPath = cwd </> "<eval>"
                evalSource = T.intercalate "\n" (map (expandEvalImports . T.pack) exprs) <> "\n"
                (sf, numbered) = parseScriptNumbered evalSource
            runScriptWithMode (argJson a) opts syntheticPath sf numbered
        [] -> case argScript a of
            Just "-" -> runStdin a opts
            Just "/dev/stdin" -> runStdin a opts
            Nothing -> do
                isTty <- hIsTerminalDevice stdin
                if isTty
                    then usage
                    else runStdin a opts
            Just path -> do
                exists <- doesFileExist path
                unless exists $
                    dieInvalid (argJson a) (path ++ ": No such file or directory")
                outPath <- resolveOutput a path
                contents <- TIO.readFile path
                unless (argJson a) (warnIfNewer path contents)
                dispatch (argJson a) mode opts path contents outPath

runStdin :: Args -> RunOptions -> IO ()
runStdin a opts = do
    when (argInPlace a) $
        dieInvalid (argJson a) "--in-place cannot be used with stdin input"
    contents <- TIO.getContents
    cwd <- getCurrentDirectory
    let syntheticPath = cwd </> "<stdin>"
        (sf, numbered) = parseScriptNumbered contents
    runScriptWithMode (argJson a) opts syntheticPath sf numbered

runScriptWithMode ::
    Bool -> RunOptions -> FilePath -> ScriptFile -> [(Int, Line)] -> IO ()
runScriptWithMode asJson opts path sf numbered
    | asJson = do
        res <- executeScript opts path sf numbered
        TIO.putStrLn (encodeRunResultJson res)
        exitForCode (rrExitCode res)
    | otherwise = runScript opts path sf numbered

buildRunOptions :: Maybe (DiscoveryKind, T.Text) -> Args -> IO RunOptions
buildRunOptions mDisc a = do
    pkgs <-
        nub . concat <$> mapM (resolvePackageDir (argJson a) mDisc) (argPackages a)
    let importPolicy =
            defaultImportPolicy
                { ipAllowRemote = not (argNoRemoteImports a)
                , ipRequirePin = argFrozen a
                , ipOffline = argOffline a
                , ipRefresh = argRefreshImports a
                }
    pure
        defaultRunOptions
            { roPackages = pkgs
            , roExtraDeps = map T.pack (argDeps a)
            , roEnclosingProject = not (argNoLocalProject a)
            , roImportPolicy = importPolicy
            , roTimeoutMs = argTimeoutMs a
            , roMaxOutputBytes = argMaxOutputBytes a
            , roOffline = argOffline a
            , roStrict = argStrict a || argJson a
            , roVerbose = argVerbose a
            }

emitDiscovery :: Bool -> DiscoveryResult -> IO ()
emitDiscovery asJson res = do
    if asJson
        then TIO.putStrLn (encodeDiscoveryJson res)
        else
            if drExitCode res == 0
                then TIO.putStr (renderDiscoveryText res)
                else TIO.hPutStr stderr (renderDiscoveryText res)
    exitForCode (drExitCode res)

{- | Resolve the output destination, honouring @--in-place@: write back over the
notebook itself. In-place is only meaningful for notebooks (the @.ghci@\/@.hs@
path streams to stdout) and conflicts with an explicit @-o@.
-}
resolveOutput :: Args -> FilePath -> IO (Maybe FilePath)
resolveOutput a path
    | argInPlace a && isJust (argOutput a) =
        dieInvalid (argJson a) "--in-place cannot be combined with -o/--output"
    | argInPlace a && argRenderMode a == RenderDocument =
        dieInvalid
            (argJson a)
            "--in-place cannot be combined with --mode=document (would delete source code blocks)"
    | argInPlace a =
        if isNotebook path
            then pure (Just path)
            else dieInvalid (argJson a) "--in-place only applies to .md/.markdown notebooks"
    | otherwise = pure (argOutput a)

isNotebook :: FilePath -> Bool
isNotebook path = takeExtension path `elem` [".md", ".markdown"]

{- | In @-e@ expressions, users often write @import qualified DataFrame as D; D.empty@
on one line. GHCi rejects @;@ after an @import@ declaration, so split leading
@import ...;@ segments into separate lines while leaving other semicolons intact.
-}
expandEvalImports :: T.Text -> T.Text
expandEvalImports = T.intercalate "\n" . go . T.stripStart
  where
    go t
        | "import " `T.isPrefixOf` t || "import\t" `T.isPrefixOf` t =
            case T.breakOn ";" t of
                (imp, rest)
                    | not (T.null rest) ->
                        T.stripEnd imp : go (T.stripStart (T.drop 1 rest))
                _ -> [t]
        | otherwise = [t]

dispatch ::
    Bool ->
    RenderMode ->
    RunOptions ->
    FilePath ->
    T.Text ->
    Maybe FilePath ->
    IO ()
dispatch asJson mode opts path contents outputPath =
    case takeExtension path of
        ".md" -> dispatchNotebook asJson mode opts path contents outputPath
        ".markdown" -> dispatchNotebook asJson mode opts path contents outputPath
        _ -> do
            let (sf, numbered) = parseScriptNumbered contents
            runScriptWithMode asJson opts path sf numbered

dispatchNotebook ::
    Bool ->
    RenderMode ->
    RunOptions ->
    FilePath ->
    T.Text ->
    Maybe FilePath ->
    IO ()
dispatchNotebook asJson mode opts path rawContents outputPath
    | asJson = do
        let contents = stripBom rawContents
        case validatePortableNotebook contents of
            Left reasons ->
                dieInvalidJson
                    ("unsupported replay feature: " ++ T.unpack (T.intercalate "; " reasons))
            Right () -> do
                (res, outputMd) <- executeNotebook mode opts path contents
                when (rrExitCode res == 0) $
                    case outputPath of
                        Nothing -> pure ()
                        Just out -> writeFileAtomic out (stampVersion NotebookTag outputMd)
                TIO.putStrLn (encodeRunResultJson res)
                exitForCode (rrExitCode res)
    | otherwise = runNotebookContents mode opts path rawContents outputPath

{- | Resolve a @--package@\/@--project@ dir or @cabal.project@ file to one or
more absolute package root directories.
-}
resolvePackageDir ::
    Bool -> Maybe (DiscoveryKind, T.Text) -> FilePath -> IO [FilePath]
resolvePackageDir asJson mDisc dir = do
    res <- resolvePackageTarget dir
    case res of
        Left err -> dieInvalidFor asJson mDisc err
        Right dirs -> pure dirs

exitForCode :: Int -> IO ()
exitForCode 0 = pure ()
exitForCode c = exitWith (ExitFailure c)

dieInvalid :: Bool -> String -> IO a
dieInvalid asJson = dieInvalidFor asJson Nothing

dieInvalidFor :: Bool -> Maybe (DiscoveryKind, T.Text) -> String -> IO a
dieInvalidFor True (Just (kind, query)) msg = do
    let res =
            DiscoveryResult
                { drKind = kind
                , drQuery = query
                , drStatus = DiscoveryFailed
                , drExitCode = 2
                , drPackages = []
                , drMatches = []
                , drRawText = Nothing
                , drDiagnostics = []
                , drMessage = Just (T.pack msg)
                , drDurationMs = 0
                }
    TIO.putStrLn (encodeDiscoveryJson res)
    exitWith (ExitFailure 2)
dieInvalidFor True Nothing msg = dieInvalidJson msg
dieInvalidFor False _ msg = hPutStrLn stderr ("scripths: " ++ msg) >> exitWith (ExitFailure 2)

dieInvalidJson :: String -> IO a
dieInvalidJson msg = do
    let res =
            RunResult
                { rrStatus = RunInfraError
                , rrExitCode = 2
                , rrPackages = []
                , rrCells = []
                , rrDurationMs = 0
                , rrTruncated = False
                , rrError = Just (T.pack msg)
                }
    TIO.putStrLn (encodeRunResultJson res)
    exitWith (ExitFailure 2)

-- | Print @\<prog\> \<version\>@ to stdout, exit success.
printVersion :: IO ()
printVersion = do
    prog <- getProgName
    putStrLn (prog ++ " " ++ T.unpack scripthsVersionText)
    exitSuccess

warnIfNewer :: FilePath -> T.Text -> IO ()
warnIfNewer path contents =
    case tagVersion (tagStyleFor path) contents >>= newerVersionWarning of
        Just w -> hPutStrLn stderr ("scripths: warning: " ++ T.unpack w)
        Nothing -> pure ()
