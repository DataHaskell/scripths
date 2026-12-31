{-# LANGUAGE OverloadedStrings #-}

{- | Structured diagnostics parser for GHC @-fdiagnostics-as-json@, GHC text
diagnostics (GHC < 9.10 fallback), GHCi command errors, and runtime exceptions.
Re-exports all result types and JSON\/text renderers from
"ScriptHs.Diagnostic.Types".
-}
module ScriptHs.Diagnostic (
    module ScriptHs.Diagnostic.Types,
    parseStderrDiagnostics,
    parseGhcJsonDiagnostic,
    classifyDiagnostic,
    extractSuggestions,
) where

import Data.Char (isDigit)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Text.Read (readMaybe)

import ScriptHs.Diagnostic.Types
import ScriptHs.Json (
    jAsArray,
    jAsInt,
    jAsText,
    jLookup,
    parseJsonLine,
 )

-- | Parsed header of a GHC text-format diagnostic line.
data GhcTextHeader = GhcTextHeader
    { gthFile :: Maybe Text
    , gthLine :: Maybe Int
    , gthColumn :: Maybe Int
    , gthIsWarning :: Bool
    , gthCode :: Maybe Text
    , gthFirstMessage :: Text
    }

{- | Split a cell's raw stderr into structured 'Diagnostic's and remaining
user-written stderr text. Ordinary user stderr lines never produce diagnostics.
-}
parseStderrDiagnostics :: Text -> ([Diagnostic], Text)
parseStderrDiagnostics raw =
    let (diags, userLines) = go (T.lines raw)
     in (diags, T.unlines userLines)
  where
    go [] = ([], [])
    go (l : rest)
        | Just diag <- parseGhcJsonDiagnostic l =
            let (ds, us) = go rest in (diag : ds, us)
        | Just msg <- T.stripPrefix "*** Exception: " l =
            let (stackLines, rest') = span isCallStackLine rest
                fullMsg = T.intercalate "\n" (msg : stackLines)
                (mFile, mLine) = extractCallStackLoc stackLines
                diag = Diagnostic RuntimeError Nothing mFile mLine Nothing fullMsg []
                (ds, us) = go rest'
             in (diag : ds, us)
        | "unknown command ':" `T.isPrefixOf` l =
            let rest' = case rest of
                    (h : rs) | "use :? for help" `T.isPrefixOf` T.stripStart h -> rs
                    rs -> rs
                diag = Diagnostic ParseError Nothing Nothing Nothing Nothing l []
                (ds, us) = go rest'
             in (diag : ds, us)
        | Just hdr <- parseGhcTextHeader l =
            let (bodyLines, rest') = span isDiagContinuation rest
                allLines =
                    [gthFirstMessage hdr | not (T.null (gthFirstMessage hdr))]
                        ++ map T.strip bodyLines
                msgText = T.intercalate "\n" (filter (not . isCaretLine) allLines)
                sugs = concatMap extractSuggestions allLines
                kind =
                    if gthIsWarning hdr then Warning else classifyDiagnostic (gthCode hdr) msgText
                diag =
                    Diagnostic
                        kind
                        (gthCode hdr)
                        (gthFile hdr)
                        (gthLine hdr)
                        (gthColumn hdr)
                        msgText
                        sugs
                (ds, us) = go rest'
             in (diag : ds, us)
        | otherwise =
            let (ds, us) = go rest in (ds, l : us)

isCallStackLine :: Text -> Bool
isCallStackLine l =
    "CallStack" `T.isPrefixOf` l
        || "  " `T.isPrefixOf` l
        || "HasCallStack backtrace" `T.isPrefixOf` l

extractCallStackLoc :: [Text] -> (Maybe Text, Maybe Int)
extractCallStackLoc [] = (Nothing, Nothing)
extractCallStackLoc (l : rest) = case T.breakOn "called at " l of
    (_, after)
        | not (T.null after) ->
            let locPart = T.takeWhile (/= ' ') (T.drop (T.length "called at ") after)
             in case T.splitOn ":" locPart of
                    (f : ln : _) | Just n <- readMaybe (T.unpack ln) -> (Just f, Just n)
                    _ -> extractCallStackLoc rest
    _ -> extractCallStackLoc rest

isDiagContinuation :: Text -> Bool
isDiagContinuation l =
    T.null l || " " `T.isPrefixOf` l || "|" `T.isPrefixOf` T.stripStart l

isCaretLine :: Text -> Bool
isCaretLine l =
    let s = T.strip l
     in "|" `T.isPrefixOf` s
            || (not (T.null s) && T.all (\c -> c == '^' || c == '~' || c == ' ') s)

-- | Parse a single GHC @-fdiagnostics-as-json@ line into a 'Diagnostic'.
parseGhcJsonDiagnostic :: Text -> Maybe Diagnostic
parseGhcJsonDiagnostic line = do
    let s = T.strip line
    if not ("{" `T.isPrefixOf` s && "\"severity\"" `T.isInfixOf` s)
        then Nothing
        else do
            val <- parseJsonLine s
            sev <- jLookup "severity" val >>= jAsText
            msgVals <- jLookup "message" val >>= jAsArray
            let msgLines = mapMaybe jAsText msgVals
                msgText = T.intercalate "\n" msgLines
                hintLines = mapMaybe jAsText (fromMaybe [] (jLookup "hints" val >>= jAsArray))
                mCode = fmap (\n -> "GHC-" <> T.pack (show n)) (jLookup "code" val >>= jAsInt)
                (mFile, mLine, mCol) = case jLookup "span" val of
                    Just sp ->
                        let st = jLookup "start" sp
                         in ( jLookup "file" sp >>= jAsText
                            , st >>= jLookup "line" >>= jAsInt
                            , st >>= jLookup "column" >>= jAsInt
                            )
                    Nothing -> (Nothing, Nothing, Nothing)
                kind =
                    if T.toLower sev == "warning" then Warning else classifyDiagnostic mCode msgText
                sugs = concatMap extractSuggestions (hintLines ++ msgLines)
            Just (Diagnostic kind mCode mFile mLine mCol msgText sugs)

parseGhcTextHeader :: Text -> Maybe GhcTextHeader
parseGhcTextHeader line = case breakSeverity line of
    Nothing -> Nothing
    Just (locPart, isWarn, rest) ->
        let (mFile, mLine, mCol) = parseLocation locPart
            (mCode, msg) = extractGhcCode (T.stripStart rest)
         in Just (GhcTextHeader mFile mLine mCol isWarn mCode msg)
  where
    breakSeverity l = case T.breakOn ": error:" l of
        (pre, suf) | not (T.null suf) && looksLikeLocation pre -> Just (pre, False, T.drop 8 suf)
        _ -> case T.breakOn ": warning:" l of
            (pre, suf) | not (T.null suf) && looksLikeLocation pre -> Just (pre, True, T.drop 10 suf)
            _ -> Nothing

    looksLikeLocation pre
        | T.strip pre == "<no location info>" = True
        | isParenSpanLoc pre = True
        | otherwise =
            let parts = T.splitOn ":" pre
             in length parts >= 3
                    && all (T.all (\c -> isDigit c || c == '-')) (take 2 (reverse parts))

    isParenSpanLoc pre = case reverse (T.splitOn ":" pre) of
        (spanPart : _ : _) ->
            "(" `T.isPrefixOf` spanPart
                && ")" `T.isSuffixOf` spanPart
                && "," `T.isInfixOf` spanPart
        _ -> False

    parseLocation pre
        | T.strip pre == "<no location info>" = (Nothing, Nothing, Nothing)
        | isParenSpanLoc pre = case reverse (T.splitOn ":" pre) of
            (spanPart : fileParts) ->
                let f = T.intercalate ":" (reverse fileParts)
                    inner = T.drop 1 (T.takeWhile (/= ')') spanPart)
                    (ln, col) = case T.splitOn "," inner of
                        (lTxt : cTxt : _) ->
                            ( readMaybe (T.unpack (T.takeWhile isDigit lTxt))
                            , readMaybe (T.unpack (T.takeWhile isDigit cTxt))
                            )
                        _ -> (Nothing, Nothing)
                 in (if T.null f then Nothing else Just f, ln, col)
            _ -> (Nothing, Nothing, Nothing)
        | otherwise = case reverse (T.splitOn ":" pre) of
            (colTxt : lineTxt : fileParts) ->
                let f = T.intercalate ":" (reverse fileParts)
                    ln = readMaybe (T.unpack (T.takeWhile isDigit lineTxt))
                    col = readMaybe (T.unpack (T.takeWhile isDigit colTxt))
                 in (if T.null f then Nothing else Just f, ln, col)
            _ -> (Nothing, Nothing, Nothing)

    extractGhcCode t = case T.stripPrefix "[GHC-" t of
        Just r ->
            let (digits, rest') = T.span isDigit r
             in case T.stripPrefix "]" rest' of
                    Just after -> (Just ("GHC-" <> digits), T.stripStart after)
                    Nothing -> (Nothing, t)
        Nothing -> (Nothing, t)

-- | Classify a GHC error diagnostic into a structured 'DiagnosticKind'.
classifyDiagnostic :: Maybe Text -> Text -> DiagnosticKind
classifyDiagnostic mCode msg
    | mCode `elem` map Just ["GHC-88464", "GHC-76037", "GHC-61689"] = NameError
    | mCode `elem` map Just ["GHC-83865", "GHC-39999", "GHC-25897", "GHC-18872"] =
        TypeError
    | mCode `elem` map Just ["GHC-58481", "GHC-40798"] = ParseError
    | mCode `elem` map Just ["GHC-87110", "GHC-61948"] = ImportError
    | "Variable not in scope" `T.isInfixOf` msg = NameError
    | "Not in scope" `T.isInfixOf` msg = NameError
    | "Data constructor not in scope" `T.isInfixOf` msg = NameError
    | "Couldn't match" `T.isInfixOf` msg = TypeError
    | "No instance for" `T.isInfixOf` msg = TypeError
    | "parse error" `T.isInfixOf` T.toLower msg = ParseError
    | "Could not find module" `T.isInfixOf` msg = ImportError
    | "Could not load module" `T.isInfixOf` msg = ImportError
    | otherwise = OtherError

-- | Extract identifier suggestions from GHC hint lines.
extractSuggestions :: Text -> [Text]
extractSuggestions line
    | any (`T.isInfixOf` line) ["Perhaps use ", "Perhaps you meant ", "Did you mean "] =
        let quoted = extractQuotedTokens line
         in if null quoted then [T.strip line] else quoted
    | otherwise = []
  where
    extractQuotedTokens = go
    go s = case findOpenQuote s of
        Nothing -> []
        Just rest ->
            let (tok, after) = T.break isCloseQuote rest
             in if T.null tok then [] else tok : go (T.drop 1 after)
    findOpenQuote s =
        let (_, r) = T.break (\c -> c == '`' || c == '\8216') s
         in if T.null r then Nothing else Just (T.drop 1 r)
    isCloseQuote c = c == '\'' || c == '\8217'
