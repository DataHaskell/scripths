{-# LANGUAGE OverloadedStrings #-}

module ScriptHs.Notebook (
    IndexedSegments,
    IndexedBlocks,
    runNotebook,
    runNotebookContents,
    processNotebook,
    executeNotebook,
    validatePortableNotebook,
    stripBom,
    executeCodeCells,
    makeNonce,
    scrubCellOutput,
    addOutputToSegments,
    mkIndexedCodeSegments,
    parseBlocks,
    generatedMarkedScript,
    markerStatement,
    splitByMarkers,
    mkMarker,
    isHaskell,
    isPython,
    fenceLanguage,
) where

import Control.Monad (when)
import Data.Bifunctor (Bifunctor (second))
import Data.Bits (xor)
import Data.Char (ord)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Word (Word32)
import Numeric (showHex)
import System.CPUTime (getCPUTime)
import System.Exit (ExitCode (..), exitWith)
import System.IO (stderr)

import ScriptHs.Diagnostic (
    CellResult (..),
    RunResult (..),
    RunStatus (..),
    renderDiagnosticText,
 )
import ScriptHs.Markdown (
    CodeOutput (..),
    MimeType (..),
    RenderOptions,
    Segment (..),
    parseMarkdown,
    reassembleWith,
 )
import ScriptHs.Parser (
    CabalMeta (..),
    Line (..),
    ScriptFile (..),
    mergeMetas,
    parseScript,
    parseScriptNumbered,
 )
import ScriptHs.Render (lineText)
import ScriptHs.Repl (scripthsIO, scrubInternalNames)
import ScriptHs.Run (
    RunOptions (..),
    executeCells,
    runScriptCapture,
    writeFileAtomic,
 )
import ScriptHs.Version (TagStyle (NotebookTag), stampVersion)

type IndexedSegments = [(Int, Segment)]
type IndexedBlocks = [(Int, [Line])]

{- | Run a notebook. Output streamed to stdout is left as-is so pipelines stay
clean; output written to a file (@-o@ or @--in-place@) is stamped with the
current scripths version tag at the top and written atomically so an
interrupted or failed write preserves the original bytes (R6).
-}
runNotebook ::
    RenderOptions -> RunOptions -> FilePath -> Maybe FilePath -> IO ()
runNotebook renderOpts opts path outputPath = do
    rawContents <- TIO.readFile path
    runNotebookContents renderOpts opts path rawContents outputPath

-- | Like 'runNotebook', using already-read notebook contents (avoids re-reading non-seekable inputs).
runNotebookContents ::
    RenderOptions -> RunOptions -> FilePath -> Text -> Maybe FilePath -> IO ()
runNotebookContents renderOpts opts path rawContents outputPath = do
    let contents = stripBom rawContents
    when (roStrict opts) $
        case validatePortableNotebook contents of
            Left reasons -> do
                mapM_
                    (\r -> TIO.hPutStrLn stderr ("scripths: unsupported replay feature: " <> r))
                    reasons
                exitWith (ExitFailure 2)
            Right () -> pure ()
    (res, outputMd) <- executeNotebook renderOpts opts path contents
    if roStrict opts && rrExitCode res /= 0
        then do
            mapM_
                (mapM_ (TIO.hPutStr stderr . renderDiagnosticText) . crDiagnostics)
                (rrCells res)
            case rrError res of
                Just err -> TIO.hPutStrLn stderr ("scripths: " <> err)
                Nothing -> pure ()
            exitWith (ExitFailure (rrExitCode res))
        else case outputPath of
            Nothing -> TIO.putStr outputMd
            Just output -> writeFileAtomic output (stampVersion NotebookTag outputMd)

{- | Validate that a Markdown document does not depend on unavailable features
(widgets, executable Python cells, native @-- compile@ cells, or reactive
scheduling) before strict portable replay (R6). Ordinary illustrative code
fences (e.g. @\`\`\`python@, @\`\`\`sh@, @\`\`\`json@) remain inert and pass.
-}
validatePortableNotebook :: Text -> Either [Text] ()
validatePortableNotebook contents =
    let segs = parseMarkdown contents
        proseIssues = concatMap checkProse [t | Prose t <- segs]
        blockIssues = concatMap checkBlock [(lang, code) | CodeBlock lang code _ <- segs]
        allIssues = proseIssues ++ blockIssues
     in if null allIssues then Right () else Left allIssues
  where
    checkProse t =
        [ "reactive scheduling marker"
        | "<!-- sabela:reactive" `T.isInfixOf` t
            || "<!-- scripths:reactive" `T.isInfixOf` t
        ]
            ++ [ "interactive widget marker"
               | "<!-- sabela:widget" `T.isInfixOf` t || "<!-- scripths:widget" `T.isInfixOf` t
               ]
    checkBlock (lang, code)
        | isHaskell lang =
            [ "reactive directive (-- reactive:)"
            | any (T.isPrefixOf "-- reactive:" . T.stripStart) (T.lines code)
            ]
        | isExecutablePython lang =
            ["executable Python cell (" <> T.strip lang <> ")"]
        | otherwise = []

isExecutablePython :: Text -> Bool
isExecutablePython lang =
    let low = T.toLower (T.strip lang)
     in isPython lang && (":exec" `T.isInfixOf` low || ":run" `T.isInfixOf` low)

-- | Drop a leading UTF-8 BOM so it never sits in front of the version tag.
stripBom :: Text -> Text
stripBom t = fromMaybe t (T.stripPrefix "\65279" t)

{- | Execute a notebook via the unified structured execution engine, returning
both the structured 'RunResult' and the reassembled Markdown document.
-}
executeNotebook ::
    RenderOptions -> RunOptions -> FilePath -> Text -> IO (RunResult, Text)
executeNotebook renderOpts opts notebookPath contents = do
    let indexedSegments = zip [0 ..] (parseMarkdown contents)
        hsBlocks =
            [ (i, parseScriptNumbered code)
            | (i, CodeBlock lang code _) <- indexedSegments
            , isHaskell lang
            ]
    if null hsBlocks
        then
            let emptyRes =
                    RunResult
                        { rrStatus = RunOk
                        , rrExitCode = 0
                        , rrPackages = []
                        , rrCells = []
                        , rrDurationMs = 0
                        , rrTruncated = False
                        , rrError = Nothing
                        }
             in pure (emptyRes, contents)
        else do
            let meta = mergeMetas [scriptMeta sf | (_, (sf, _)) <- hsBlocks]
                cells =
                    [ (T.pack (show i), numbered)
                    | (i, (_, numbered)) <- hsBlocks
                    ]
            res <- executeCells opts notebookPath meta cells
            let outputs =
                    [ (i, renderCellForMarkdown cr)
                    | ((i, _), cr) <- zip hsBlocks (rrCells res)
                    ]
                blocksWithOutput = addOutputToSegments outputs indexedSegments
            pure (res, reassembleWith renderOpts blocksWithOutput)

renderCellForMarkdown :: CellResult -> Text
renderCellForMarkdown cr =
    let diagText = T.concat (map renderDiagnosticText (crDiagnostics cr))
        parts =
            filter
                (not . T.null)
                [T.strip (crStdout cr), T.strip diagText, T.strip (crStderr cr)]
     in T.intercalate "\n" parts

processNotebook ::
    RenderOptions -> RunOptions -> FilePath -> Text -> IO Text
processNotebook renderOpts opts notebookPath contents =
    snd <$> executeNotebook renderOpts opts notebookPath contents

executeCodeCells ::
    RenderOptions ->
    RunOptions ->
    FilePath ->
    CabalMeta ->
    IndexedSegments ->
    IndexedBlocks ->
    IO Text
executeCodeCells renderOpts opts notebookPath meta allSegments codeBlocks = do
    let ghciScript0 = generatedMarkedScript "" codeBlocks
    nonce <- makeNonce ghciScript0
    let ghciScript = generatedMarkedScript nonce codeBlocks
        sf =
            ScriptFile{scriptMeta = meta, scriptCompile = Nothing, scriptLines = ghciScript}
    rawOutput <- runScriptCapture opts notebookPath sf
    let indices = map fst codeBlocks
        outputs =
            map
                (fmap (scrubCellOutput nonce indices))
                (splitByMarkers nonce rawOutput indices)
        blocksWithOutput = addOutputToSegments outputs allSegments
    pure $ reassembleWith renderOpts blocksWithOutput

{- | A per-run hex nonce woven into every cell-end marker so a cell's own output
cannot spoof a marker and misattribute another cell's output. Mixes the process
CPU time with a hash of the cell text.
-}
makeNonce :: [Line] -> IO Text
makeNonce ls = do
    t <- getCPUTime
    let seed = T.pack (show t) <> T.concat (map lineText ls)
    pure (T.pack (showHex (fnv1a seed) ""))

fnv1a :: Text -> Word32
fnv1a = T.foldl' (\h c -> (h `xor` fromIntegral (ord c)) * 16777619) 2166136261

scrubCellOutput :: Text -> [Int] -> Text -> Text
scrubCellOutput nonce indices =
    scrubInternalNames . stripMarkers
  where
    stripMarkers t = foldr (\i acc -> T.replace (mkMarker nonce i) "" acc) t indices

addOutputToSegments ::
    [(Int, Text)] -> IndexedSegments -> [Segment]
addOutputToSegments outputs = map addOutput
  where
    addOutput :: (Int, Segment) -> Segment
    addOutput (i, CodeBlock lang code _) =
        CodeBlock lang code (fmap (CodeOutput MimePlain) (lookup i outputs))
    addOutput (_, seg) = seg

mkIndexedCodeSegments :: IndexedSegments -> IndexedSegments
mkIndexedCodeSegments segments = [(i, c) | (i, c@(CodeBlock lang _ _)) <- segments, isHaskell lang]

parseBlocks :: IndexedSegments -> (CabalMeta, IndexedBlocks)
parseBlocks blocks = (metas, map (second scriptLines) sfs)
  where
    sfs =
        [(i, parseScript code) | (i, CodeBlock lang code _) <- blocks, isHaskell lang]
    metas = mergeMetas (map (scriptMeta . snd) sfs)

generatedMarkedScript :: Text -> IndexedBlocks -> [Line]
generatedMarkedScript nonce = concatMap renderWithMarker
  where
    renderWithMarker :: (Int, [Line]) -> [Line]
    renderWithMarker (idx, ls) =
        ls
            ++ [ Blank
               , HaskellLine (markerStatement (mkMarker nonce idx))
               , Blank
               ]

markerStatement :: Text -> Text
markerStatement marker =
    scripthsIO <> ".putStrLn " <> T.pack (show (T.unpack marker))

splitByMarkers :: Text -> Text -> [Int] -> [(Int, Text)]
splitByMarkers _ _ [] = []
splitByMarkers nonce remaining (idx : rest) =
    let marker = mkMarker nonce idx
        (before, after) = T.breakOn marker remaining
     in if T.null after
            then [(idx, T.strip before)]
            else
                (idx, T.strip before)
                    : splitByMarkers nonce (T.drop (T.length marker) after) rest

mkMarker :: Text -> Int -> Text
mkMarker nonce n =
    "---SCRIPTHS_BLOCK_" <> nonce <> "_" <> T.pack (show n) <> "_END---"

isHaskell :: Text -> Bool
isHaskell lang = fenceLanguage lang `elem` ["haskell", "hs"]

isPython :: Text -> Bool
isPython lang = fenceLanguage lang `elem` ["python", "py"]

fenceLanguage :: Text -> Text
fenceLanguage lang =
    let stripped = T.strip lang
        inner = case T.stripPrefix "{" stripped of
            Just s -> T.takeWhile (/= '}') s
            Nothing -> stripped
        token = case T.words inner of
            (t : _) -> t
            [] -> ""
        base = T.takeWhile (/= ':') (T.dropWhile (== '.') token)
     in T.toLower base
