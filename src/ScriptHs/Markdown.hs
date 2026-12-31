module ScriptHs.Markdown (
    Segment (..),
    parseMarkdown,
    reassemble,
    reassembleWith,
    MimeType (..),
    CodeOutput (..),
    RenderMode (..),
    parseRenderMode,
    defaultRenderMode,
    fenceLanguage,
    isHaskell,
    isPython,
) where

import Data.Text (Text)
import qualified Data.Text as T

{- | Render-time presentation mode for Markdown notebooks; kept out of the
parsed 'CodeOutput' content model and consumed only by 'reassembleWith'.
-}
data RenderMode
    = -- | Keep code fences and quote output in @> @ blockquotes (default).
      RenderNotebook
    | -- | Keep code fences and emit raw unquoted output.
      RenderRaw
    | -- | Replace code fences with raw unquoted output (for generated documents).
      RenderDocument
    deriving (Eq, Ord, Show)

parseRenderMode :: String -> Maybe RenderMode
parseRenderMode "notebook" = Just RenderNotebook
parseRenderMode "raw" = Just RenderRaw
parseRenderMode "document" = Just RenderDocument
parseRenderMode _ = Nothing

defaultRenderMode :: RenderMode
defaultRenderMode = RenderNotebook

data MimeType
    = MimeHtml
    | MimeMarkdown
    | MimeSvg
    | MimeLatex
    | MimeJson
    | MimeImage Text -- image type
    | MimePlain
    deriving (Show, Eq)

data CodeOutput = CodeOutput MimeType Text deriving (Show, Eq)

data Segment
    = Prose Text
    | CodeBlock Text Text (Maybe CodeOutput) -- Language, Code, Output
    deriving (Show, Eq)

parseMarkdown :: Text -> [Segment]
parseMarkdown = parseMarkdown' [] . T.lines

parseMarkdown' :: [Text] -> [Text] -> [Segment]
parseMarkdown' acc [] = [Prose prose | not (isBlank prose)]
  where
    prose = T.unlines (reverse acc)
parseMarkdown' acc (line : rest) = case fenceLang line of
    Nothing -> parseMarkdown' (line : acc) rest
    Just lang ->
        let
            prose = T.unlines (reverse acc)
            (codeLines, rest') = fmap (drop 1) (break ((== fence) . T.strip) rest)
            (output, rest'') = case dropWhile ((== "") . T.strip) rest' of
                (x : xs)
                    | isMimeMarkerLine x ->
                        let (body, afterOutput) = extractOutput x xs
                         in (Just (CodeOutput (mimeFromTag x) body), afterOutput)
                _ -> (Nothing, rest')
            segments =
                [Prose prose | not (isBlank prose)]
                    ++ [CodeBlock lang (T.unlines codeLines) output]
         in
            segments ++ parseMarkdown' [] rest''

{- | A prose run that is empty or only whitespace carries no cell content;
the blank line(s) between two code fences parse to such a run and must not
become a spurious prose segment.
-}
isBlank :: Text -> Bool
isBlank = T.null . T.strip

fence :: Text
fence = "```"

{- | The language tag of a code-fence /opener/, or 'Nothing' if the line is not
one. Only /exactly/ three backticks followed by a language tag open a block:
an untagged fence has no language to execute under and stays prose, and four
or more backticks are not a fence at all.
-}
fenceLang :: Text -> Maybe Text
fenceLang line = do
    rest <- T.stripPrefix fence line
    let tag = T.strip rest
    if "`" `T.isPrefixOf` rest || T.null tag then Nothing else Just tag

{- | The HTML-comment marker that tags a code block's rendered output with its
MIME type. We render the @scripths:mime@ form; for backward compatibility we
still recognise the legacy @sabela:mime@ marker when re-parsing older notebooks.
-}
mimeMarker :: Text
mimeMarker = "<!-- scripths:mime "

{- | Does this line open a rendered-output block? Matches either marker
spelling, quoted (@> @) or raw.
-}
isMimeMarkerLine :: Text -> Bool
isMimeMarkerLine x =
    T.isPrefixOf "<!-- scripths:mime" bare || T.isPrefixOf "<!-- sabela:mime" bare
  where
    bare = if T.isPrefixOf "> " x then T.drop 2 x else x

{- | Closing marker that terminates a raw output block so it re-parses; quoted
blocks self-delimit via their @> @ prefix and need no terminator.
-}
endMarker :: Text
endMarker = "<!-- /scripths:mime -->"

isEndMarkerLine :: Text -> Bool
isEndMarkerLine l = T.strip l == endMarker

{- | Collect an output block's body and the lines after it: a quoted block
runs while lines keep the @> @ prefix; a raw block runs to 'endMarker'.
-}
extractOutput :: Text -> [Text] -> (Text, [Text])
extractOutput marker xs
    | T.isPrefixOf "> " marker =
        let (body, after) = span (T.isPrefixOf "> ") xs
         in (T.unlines (map (T.drop (T.length "> ")) body), after)
    | otherwise =
        let (body, after) = break isEndMarkerLine xs
         in (T.unlines body, drop 1 after)

fenceCodeSegment :: Text -> Text -> Text
fenceCodeSegment lang output
    | T.null (T.strip output) = ""
    | otherwise = T.unlines ["", fence <> lang, T.stripEnd output, fence, ""]

-- | 'reassembleWith' under 'defaultRenderMode'; the back-compatible default.
reassemble :: [Segment] -> Text
reassemble = reassembleWith defaultRenderMode

{- | Render segments back to markdown idempotently (a @--in-place@ re-run is a
fixed point): seam blank runs collapse to one and leading/trailing blanks are
trimmed. Output re-parses under every mode — 'RenderRaw' and 'RenderDocument'
are bounded by a closing 'endMarker', and 'RenderDocument' leaves no fence so a
re-run is a no-op.
-}
reassembleWith :: RenderMode -> [Segment] -> Text
reassembleWith mode = finalize . foldr (joinSeam . renderSegment mode) ""
  where
    joinSeam "" acc = acc
    joinSeam piece "" = piece
    joinSeam piece acc =
        T.dropWhileEnd (== '\n') piece
            <> T.replicate (min 2 (trailingNL piece + leadingNL acc)) "\n"
            <> T.dropWhile (== '\n') acc
    trailingNL = T.length . T.takeWhileEnd (== '\n')
    leadingNL = T.length . T.takeWhile (== '\n')
    finalize t =
        let stripped = T.dropWhileEnd (== '\n') (T.dropWhile (== '\n') t)
         in if T.null stripped then "" else stripped <> "\n"

renderSegment :: RenderMode -> Segment -> Text
renderSegment _ (Prose t) = t
renderSegment _ (CodeBlock lang code Nothing) = fenceCodeSegment lang code
renderSegment mode (CodeBlock lang code (Just output)) = case mode of
    RenderNotebook -> fenceCodeSegment lang code <> renderOutput True output
    RenderRaw -> fenceCodeSegment lang code <> renderOutput False output
    RenderDocument -> renderOutput False output

renderOutput :: Bool -> CodeOutput -> Text
renderOutput quoted (CodeOutput mimeType t)
    | quoted = T.unlines (map quote (marker : body)) <> "\n"
    | otherwise = T.unlines (marker : body ++ [endMarker]) <> "\n"
  where
    marker = mimeMarker <> mimeIndicator mimeType <> " -->"
    body = reverse $ dropWhile T.null $ reverse (T.lines t)
    quote l = if T.null l then "> " else "> " <> l

mimeIndicator :: MimeType -> Text
mimeIndicator m = case m of
    MimeHtml -> "text/html"
    MimeMarkdown -> "text/markdown"
    MimeSvg -> "image/svg+xml"
    MimeLatex -> "text/latex"
    MimeJson -> "application/json"
    MimeImage t -> t <> ";base64"
    MimePlain -> "text/plain"

mimeFromTag :: Text -> MimeType
mimeFromTag t
    | T.isInfixOf "text/html" t = MimeHtml
    | T.isInfixOf "text/markdown" t = MimeMarkdown
    | T.isInfixOf "image/svg+xml" t = MimeSvg
    | T.isInfixOf "text/latex" t = MimeLatex
    | T.isInfixOf "application/json" t = MimeJson
    | T.isInfixOf "base64" t =
        -- The part after "mime " up to the ";base64", regardless of marker name.
        MimeImage (T.strip (T.takeWhile (/= ';') (snd (T.breakOnEnd "mime " t))))
    | otherwise = MimePlain

-- | Extract the normalized language token from a Markdown fence info string.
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

isHaskell :: Text -> Bool
isHaskell lang = fenceLanguage lang `elem` ["haskell", "hs"]

isPython :: Text -> Bool
isPython lang = fenceLanguage lang `elem` ["python", "py"]
