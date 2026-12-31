{-# LANGUAGE OverloadedStrings #-}

{- | Structured diagnostics and execution result types shared by "ScriptHs.Run",
"ScriptHs.Notebook", the text CLI, and the versioned JSON renderer.

Design invariants (R4, R5):

  * A failed statement ALWAYS produces an error diagnostic (failing its cell
    and the overall run), even if a later statement prints @DONE@.
  * Ordinary user output containing words like @"error"@ on stdout or stderr
    never triggers a failure diagnostic.
  * Native GHC diagnostic codes, source locations, and compiler-grounded
    suggestions are preserved separately from the message text.
-}
module ScriptHs.Diagnostic (
    DiagnosticKind (..),
    diagnosticKindText,
    Diagnostic (..),
    isErrorDiagnostic,
    CellStatus (..),
    cellStatusText,
    CellResult (..),
    PackageEntry (..),
    RunStatus (..),
    runStatusText,
    RunResult (..),
    parseStderrDiagnostics,
    parseGhcJsonDiagnostic,
    classifyDiagnostic,
    extractSuggestions,
    renderDiagnosticText,
    encodeRunResultJson,
    encodeDiagnosticJson,
) where

import Data.Char (isDigit)
import Data.Maybe (catMaybes, fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Text.Read (readMaybe)

import ScriptHs.Json (
    JValue (..),
    encodeJson,
    jAsArray,
    jAsInt,
    jAsText,
    jLookup,
    jObject,
    parseJsonLine,
 )

-- | Machine-readable category for a diagnostic.
data DiagnosticKind
    = NameError
    | TypeError
    | ParseError
    | ImportError
    | RuntimeError
    | Warning
    | ProtocolError
    | DependencyError
    | OtherError
    deriving (Show, Eq)

diagnosticKindText :: DiagnosticKind -> Text
diagnosticKindText NameError = "name_error"
diagnosticKindText TypeError = "type_error"
diagnosticKindText ParseError = "parse_error"
diagnosticKindText ImportError = "import_error"
diagnosticKindText RuntimeError = "runtime_error"
diagnosticKindText Warning = "warning"
diagnosticKindText ProtocolError = "protocol_error"
diagnosticKindText DependencyError = "dependency_error"
diagnosticKindText OtherError = "other_error"

-- | A single structured compiler, runtime, or protocol diagnostic.
data Diagnostic = Diagnostic
    { diagKind :: DiagnosticKind
    , diagCode :: Maybe Text
    -- ^ Native GHC diagnostic code, e.g. @GHC-88464@.
    , diagFile :: Maybe Text
    , diagLine :: Maybe Int
    , diagColumn :: Maybe Int
    , diagMessage :: Text
    , diagSuggestions :: [Text]
    }
    deriving (Show, Eq)

isErrorDiagnostic :: Diagnostic -> Bool
isErrorDiagnostic d = diagKind d /= Warning

-- | Outcome of a single executed cell or statement block.
data CellStatus
    = CellOk
    | CellFailed
    | CellSkipped
    | CellIncomplete
    deriving (Show, Eq)

cellStatusText :: CellStatus -> Text
cellStatusText CellOk = "ok"
cellStatusText CellFailed = "failed"
cellStatusText CellSkipped = "skipped"
cellStatusText CellIncomplete = "incomplete"

-- | Captured outcome of a single cell.
data CellResult = CellResult
    { crId :: Text
    , crStatus :: CellStatus
    , crStdout :: Text
    , crStderr :: Text
    , crDiagnostics :: [Diagnostic]
    , crTruncated :: Bool
    }
    deriving (Show, Eq)

-- | Resolved package entry reported in the JSON environment block.
data PackageEntry = PackageEntry
    { peName :: Text
    , peVersion :: Maybe Text
    , peOrigin :: Text
    }
    deriving (Show, Eq)

-- | Overall run outcome.
data RunStatus
    = RunOk
    | RunFailed
    | RunTimeout
    | RunInfraError
    deriving (Show, Eq)

runStatusText :: RunStatus -> Text
runStatusText RunOk = "ok"
runStatusText RunFailed = "failed"
runStatusText RunTimeout = "timeout"
runStatusText RunInfraError = "error"

-- | Complete structured execution result returned by library execution functions.
data RunResult = RunResult
    { rrStatus :: RunStatus
    , rrExitCode :: Int
    , rrPackages :: [PackageEntry]
    , rrCells :: [CellResult]
    , rrDurationMs :: Int
    , rrTruncated :: Bool
    , rrError :: Maybe Text
    }
    deriving (Show, Eq)

{- | Split a cell's raw stderr into structured 'Diagnostic's and remaining
user-written stderr text.

Recognises:
  1. GHC @-fdiagnostics-as-json@ single-line JSON objects.
  2. GHCi runtime exceptions (@*** Exception: ...@ plus following @CallStack@).
  3. GHCi command errors (@unknown command ':...'@, @Can't find file ...@).
  4. Standard GHC text diagnostics (@file:line:col: error:@ / @warning:@),
     as fallback for GHC versions prior to 9.10.

Ordinary user stderr lines (e.g. @hPutStrLn stderr "error"@) are left in
@userStderr@ and never produce diagnostics.
-}
parseStderrDiagnostics :: Text -> ([Diagnostic], Text)
parseStderrDiagnostics raw =
    let (diags, userLines) = go (T.lines raw)
     in (diags, T.unlines userLines)
  where
    go [] = ([], [])
    go (l : rest)
        -- 1. GHC JSON diagnostic line
        | Just diag <- parseGhcJsonDiagnostic l =
            let (ds, us) = go rest
             in (diag : ds, us)
        -- 2. GHCi uncaught runtime exception
        | Just msg <- T.stripPrefix "*** Exception: " l =
            let (stackLines, rest') = span isCallStackLine rest
                fullMsg = T.intercalate "\n" (msg : stackLines)
                (mFile, mLine) = extractCallStackLoc stackLines
                diag =
                    Diagnostic
                        { diagKind = RuntimeError
                        , diagCode = Nothing
                        , diagFile = mFile
                        , diagLine = mLine
                        , diagColumn = Nothing
                        , diagMessage = fullMsg
                        , diagSuggestions = []
                        }
                (ds, us) = go rest'
             in (diag : ds, us)
        -- 3. GHCi unknown command / file error
        | "unknown command ':" `T.isPrefixOf` l =
            let rest' = case rest of
                    (h : rs) | "use :? for help" `T.isPrefixOf` T.stripStart h -> rs
                    rs -> rs
                diag =
                    Diagnostic
                        { diagKind = ParseError
                        , diagCode = Nothing
                        , diagFile = Nothing
                        , diagLine = Nothing
                        , diagColumn = Nothing
                        , diagMessage = l
                        , diagSuggestions = []
                        }
                (ds, us) = go rest'
             in (diag : ds, us)
        -- 4. Standard GHC text diagnostic header (fallback for GHC < 9.10)
        | Just (mFile, mLine, mCol, isWarn, mCode, firstMsg) <- parseGhcTextHeader l =
            let (bodyLines, rest') = span isDiagContinuation rest
                allLines = [firstMsg | not (T.null firstMsg)] ++ map T.strip bodyLines
                msgText = T.intercalate "\n" (filter (not . isCaretLine) allLines)
                sugs = concatMap extractSuggestions allLines
                kind =
                    if isWarn
                        then Warning
                        else classifyDiagnostic mCode msgText
                diag =
                    Diagnostic
                        { diagKind = kind
                        , diagCode = mCode
                        , diagFile = mFile
                        , diagLine = mLine
                        , diagColumn = mCol
                        , diagMessage = msgText
                        , diagSuggestions = sugs
                        }
                (ds, us) = go rest'
             in (diag : ds, us)
        -- 5. User stderr line (never treated as an error!)
        | otherwise =
            let (ds, us) = go rest
             in (ds, l : us)

isCallStackLine :: Text -> Bool
isCallStackLine l =
    "CallStack" `T.isPrefixOf` l
        || "  " `T.isPrefixOf` l
        || "HasCallStack backtrace" `T.isPrefixOf` l

extractCallStackLoc :: [Text] -> (Maybe Text, Maybe Int)
extractCallStackLoc [] = (Nothing, Nothing)
extractCallStackLoc (l : rest) =
    case T.breakOn "called at " l of
        (_, after)
            | not (T.null after) ->
                let locPart = T.takeWhile (/= ' ') (T.drop (T.length "called at ") after)
                 in case T.splitOn ":" locPart of
                        (f : ln : _)
                            | Just n <- readMaybe (T.unpack ln) ->
                                (Just f, Just n)
                        _ -> extractCallStackLoc rest
        _ -> extractCallStackLoc rest

isDiagContinuation :: Text -> Bool
isDiagContinuation l =
    T.null l
        || " " `T.isPrefixOf` l
        || "|" `T.isPrefixOf` T.stripStart l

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
                hintVals = fromMaybe [] (jLookup "hints" val >>= jAsArray)
                hintLines = mapMaybe jAsText hintVals
                mCode =
                    fmap (\n -> "GHC-" <> T.pack (show n)) (jLookup "code" val >>= jAsInt)
                (mFile, mLine, mCol) = case jLookup "span" val of
                    Just sp ->
                        let f = jLookup "file" sp >>= jAsText
                            st = jLookup "start" sp
                            ln = st >>= jLookup "line" >>= jAsInt
                            col = st >>= jLookup "column" >>= jAsInt
                         in (f, ln, col)
                    Nothing -> (Nothing, Nothing, Nothing)
                isWarn = T.toLower sev == "warning"
                kind =
                    if isWarn
                        then Warning
                        else classifyDiagnostic mCode msgText
                sugs = concatMap extractSuggestions (hintLines ++ msgLines)
            Just
                Diagnostic
                    { diagKind = kind
                    , diagCode = mCode
                    , diagFile = mFile
                    , diagLine = mLine
                    , diagColumn = mCol
                    , diagMessage = msgText
                    , diagSuggestions = sugs
                    }

{- | Parse a standard GHC text diagnostic header line, including:
  * @file:line:col: error: [GHC-12345] ...@
  * @file:(line1,col1)-(line2,col2): error: ...@ (multi-line spans)
  * @<no location info>: error: ...@
-}
parseGhcTextHeader ::
    Text -> Maybe (Maybe Text, Maybe Int, Maybe Int, Bool, Maybe Text, Text)
parseGhcTextHeader line =
    case breakSeverity line of
        Nothing -> Nothing
        Just (locPart, isWarn, rest) ->
            let (mFile, mLine, mCol) = parseLocation locPart
                (mCode, msg) = extractGhcCode (T.stripStart rest)
             in Just (mFile, mLine, mCol, isWarn, mCode, msg)
  where
    breakSeverity l =
        case T.breakOn ": error:" l of
            (pre, suf)
                | not (T.null suf) && looksLikeLocation pre ->
                    Just (pre, False, T.drop (T.length ": error:") suf)
            _ -> case T.breakOn ": warning:" l of
                (pre, suf)
                    | not (T.null suf) && looksLikeLocation pre ->
                        Just (pre, True, T.drop (T.length ": warning:") suf)
                _ -> Nothing

    looksLikeLocation pre
        | T.strip pre == "<no location info>" = True
        | isParenSpanLoc pre = True
        | otherwise =
            let parts = T.splitOn ":" pre
             in length parts >= 3
                    && all (T.all (\c -> isDigit c || c == '-')) (take 2 (reverse parts))

    isParenSpanLoc pre =
        case reverse (T.splitOn ":" pre) of
            (spanPart : _ : _) ->
                "(" `T.isPrefixOf` spanPart
                    && ")" `T.isSuffixOf` spanPart
                    && "," `T.isInfixOf` spanPart
            _ -> False

    parseLocation pre
        | T.strip pre == "<no location info>" = (Nothing, Nothing, Nothing)
        | isParenSpanLoc pre =
            case reverse (T.splitOn ":" pre) of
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
        | otherwise =
            case reverse (T.splitOn ":" pre) of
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

{- | Extract identifier suggestions from GHC hint lines such as
@Perhaps use `squares' (line 1)@ or @Perhaps you meant ‘squares’ (line 1)@.
-}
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
             in if T.null tok
                    then []
                    else tok : go (T.drop 1 after)
    findOpenQuote s =
        let (_, r) = T.break (\c -> c == '`' || c == '\8216') s
         in if T.null r then Nothing else Just (T.drop 1 r)
    isCloseQuote c = c == '\'' || c == '\8217'

-- | Render a 'Diagnostic' concisely for human-readable stderr output.
renderDiagnosticText :: Diagnostic -> Text
renderDiagnosticText d =
    let loc = case (diagFile d, diagLine d) of
            (Just f, Just ln) ->
                f
                    <> ":"
                    <> T.pack (show ln)
                    <> maybe "" (\c -> ":" <> T.pack (show c)) (diagColumn d)
                    <> ": "
            (Just f, Nothing) -> f <> ": "
            _ -> ""
        sev = if diagKind d == Warning then "warning" else "error"
        code = maybe "" (\c -> " [" <> c <> "]") (diagCode d)
        header = loc <> sev <> code <> ":"
        sugs =
            [ "  suggestion: " <> s
            | s <- diagSuggestions d
            ]
     in T.unlines (header : map ("  " <>) (T.lines (diagMessage d)) ++ sugs)

-- | Encode a 'RunResult' as versioned JSON (@schema_version: 1@).
encodeRunResultJson :: RunResult -> Text
encodeRunResultJson rr =
    encodeJson $
        jObject $
            [ ("schema_version", JInt 1)
            , ("status", JString (runStatusText (rrStatus rr)))
            , ("exit_code", JInt (rrExitCode rr))
            ,
                ( "environment"
                , jObject
                    [
                        ( "packages"
                        , JArray (map encodePkg (rrPackages rr))
                        )
                    ]
                )
            , ("cells", JArray (map encodeCell (rrCells rr)))
            , ("duration_ms", JInt (rrDurationMs rr))
            ]
                ++ [("truncated", JBool True) | rrTruncated rr]
                ++ maybe [] (\e -> [("error", JString e)]) (rrError rr)
  where
    encodePkg p =
        jObject $
            [ ("name", JString (peName p))
            , ("origin", JString (peOrigin p))
            ]
                ++ maybe [] (\v -> [("version", JString v)]) (peVersion p)
    encodeCell c =
        jObject
            [ ("id", JString (crId c))
            , ("status", JString (cellStatusText (crStatus c)))
            , ("stdout", JString (crStdout c))
            , ("stderr", JString (crStderr c))
            , ("diagnostics", JArray (map encodeDiagnosticJson (crDiagnostics c)))
            , ("truncated", JBool (crTruncated c))
            ]

-- | Encode a single 'Diagnostic' to a 'JValue'.
encodeDiagnosticJson :: Diagnostic -> JValue
encodeDiagnosticJson d =
    jObject $
        catMaybes
            [ Just ("kind", JString (diagnosticKindText (diagKind d)))
            , fmap (\c -> ("code", JString c)) (diagCode d)
            , fmap (\f -> ("file", JString f)) (diagFile d)
            , fmap (\l -> ("line", JInt l)) (diagLine d)
            , fmap (\c -> ("column", JInt c)) (diagColumn d)
            , Just ("message", JString (diagMessage d))
            , Just ("suggestions", JArray (map JString (diagSuggestions d)))
            ]
