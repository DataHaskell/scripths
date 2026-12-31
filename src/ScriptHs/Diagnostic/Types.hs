{-# LANGUAGE OverloadedStrings #-}

{- | Core structured diagnostic and execution result types, human-readable
rendering, and versioned JSON encoding shared across execution, notebooks,
and discovery.
-}
module ScriptHs.Diagnostic.Types (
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
    renderDiagnosticText,
    encodeRunResultJson,
    encodeDiagnosticJson,
    encodePackageEntryJson,
) where

import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T

import ScriptHs.Json (JValue (..), encodeJson, jObject)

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
        sugs = ["  suggestion: " <> s | s <- diagSuggestions d]
     in T.unlines (header : map ("  " <>) (T.lines (diagMessage d)) ++ sugs)

-- | Encode a 'PackageEntry' to a 'JValue'.
encodePackageEntryJson :: PackageEntry -> JValue
encodePackageEntryJson p =
    jObject $
        [ ("name", JString (peName p))
        , ("origin", JString (peOrigin p))
        ]
            ++ maybe [] (\v -> [("version", JString v)]) (peVersion p)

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
                , jObject [("packages", JArray (map encodePackageEntryJson (rrPackages rr)))]
                )
            , ("cells", JArray (map encodeCell (rrCells rr)))
            , ("duration_ms", JInt (rrDurationMs rr))
            ]
                ++ [("truncated", JBool True) | rrTruncated rr]
                ++ maybe [] (\e -> [("error", JString e)]) (rrError rr)
  where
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
