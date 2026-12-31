{-# LANGUAGE OverloadedStrings #-}

{- | Discovery result types and terminal\/JSON renderers for @search@, @browse@,
@info@, and @type@.
-}
module ScriptHs.Discovery.Render (
    DiscoveryKind (..),
    DiscoveryStatus (..),
    DiscoveryResult (..),
    unavailableResult,
    renderDiscoveryText,
    encodeDiscoveryJson,
) where

import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as T

import ScriptHs.Diagnostic.Types (
    Diagnostic,
    PackageEntry,
    encodeDiagnosticJson,
    encodePackageEntryJson,
    renderDiagnosticText,
 )
import ScriptHs.Discovery.Browse (SymbolMatch (..))
import ScriptHs.Json (JValue (..), encodeJson, jObject)

-- | Which discovery operation was requested.
data DiscoveryKind
    = DiscoverSearch
    | DiscoverBrowse
    | DiscoverInfo
    | DiscoverType
    deriving (Show, Eq)

discoveryKindText :: DiscoveryKind -> Text
discoveryKindText DiscoverSearch = "search"
discoveryKindText DiscoverBrowse = "browse"
discoveryKindText DiscoverInfo = "info"
discoveryKindText DiscoverType = "type"

-- | Outcome of a discovery request, distinguishing absence from unavailability.
data DiscoveryStatus
    = DiscoveryOk
    | DiscoveryNotFound
    | DiscoveryFailed
    | DiscoveryUnavailable
    | DiscoveryTimeout
    deriving (Show, Eq)

discoveryStatusText :: DiscoveryStatus -> Text
discoveryStatusText DiscoveryOk = "ok"
discoveryStatusText DiscoveryNotFound = "not_found"
discoveryStatusText DiscoveryFailed = "failed"
discoveryStatusText DiscoveryUnavailable = "unavailable"
discoveryStatusText DiscoveryTimeout = "timeout"

-- | Structured result returned by all discovery functions.
data DiscoveryResult = DiscoveryResult
    { drKind :: DiscoveryKind
    , drQuery :: Text
    , drStatus :: DiscoveryStatus
    , drExitCode :: Int
    , drPackages :: [PackageEntry]
    , drMatches :: [SymbolMatch]
    , drRawText :: Maybe Text
    , drDiagnostics :: [Diagnostic]
    , drMessage :: Maybe Text
    , drDurationMs :: Int
    }
    deriving (Show, Eq)

unavailableResult :: DiscoveryKind -> Text -> Int -> Text -> DiscoveryResult
unavailableResult kind query dur msg =
    DiscoveryResult
        kind
        query
        DiscoveryUnavailable
        3
        []
        []
        Nothing
        []
        (Just msg)
        dur

-- | Render a 'DiscoveryResult' concisely for human-readable terminal output.
renderDiscoveryText :: DiscoveryResult -> Text
renderDiscoveryText dr = case drKind dr of
    DiscoverType -> case drRawText dr of
        Just txt | not (T.null txt) -> txt <> "\n"
        _ -> renderErrorsAndMessage dr
    DiscoverInfo -> case drRawText dr of
        Just txt
            | not (T.null txt) ->
                let header = case drMatches dr of (m : _) -> renderMatchHeader m; [] -> ""
                 in header <> txt <> "\n"
        _ -> renderErrorsAndMessage dr
    DiscoverBrowse -> case drMatches dr of
        [] -> renderErrorsAndMessage dr
        ms@(firstSym : _) ->
            let header =
                    "Module    " <> smModule firstSym <> "\n" <> renderMatchHeader firstSym <> "\n"
                isDeclLine t = any (`T.isPrefixOf` t) ["data ", "newtype ", "type ", "class ", "pattern "]
                renderRow m =
                    let sig = if isDeclLine (smType m) then smType m else smName m <> " :: " <> smType m
                     in sig <> maybe "" ("\n  -- " <>) (smDoc m)
             in header <> T.unlines (map renderRow ms)
    DiscoverSearch ->
        if null (drMatches dr)
            then renderErrorsAndMessage dr
            else T.intercalate "\n" (map renderMatchBlock (drMatches dr))
  where
    hasRealPkg m =
        not
            (smPackage m == "package" && smOrigin m == "package" && isNothing (smVersion m))
    renderPkgLine m
        | hasRealPkg m =
            [ "Package   "
                <> smPackage m
                <> maybe "" (" " <>) (smVersion m)
                <> " ("
                <> smOrigin m
                <> ")"
            ]
        | otherwise = []
    renderMatchHeader m = T.unlines (renderPkgLine m ++ ["Import    " <> smImport m])
    renderMatchBlock m =
        T.unlines $
            [smQualifiedName m <> " :: " <> smType m]
                ++ renderPkgLine m
                ++ ["Import    " <> smImport m]
                ++ maybe [] (\d -> ["Doc       " <> d]) (smDoc m)
    renderErrorsAndMessage r =
        T.concat (map renderDiagnosticText (drDiagnostics r))
            <> maybe "" (<> "\n") (drMessage r)

-- | Encode a 'DiscoveryResult' as versioned JSON (@schema_version: 1@).
encodeDiscoveryJson :: DiscoveryResult -> Text
encodeDiscoveryJson dr =
    encodeJson $
        jObject $
            [ ("schema_version", JInt 1)
            , ("command", JString (discoveryKindText (drKind dr)))
            , ("query", JString (drQuery dr))
            , ("status", JString (discoveryStatusText (drStatus dr)))
            , ("exit_code", JInt (drExitCode dr))
            ,
                ( "environment"
                , jObject [("packages", JArray (map encodePackageEntryJson (drPackages dr)))]
                )
            , ("matches", JArray (map encodeMatch (drMatches dr)))
            , ("diagnostics", JArray (map encodeDiagnosticJson (drDiagnostics dr)))
            , ("duration_ms", JInt (drDurationMs dr))
            ]
                ++ maybe [] (\t -> [("result", JString t)]) (drRawText dr)
                ++ maybe [] (\m -> [("message", JString m)]) (drMessage dr)
  where
    encodeMatch m =
        jObject $
            [ ("qualified_name", JString (smQualifiedName m))
            , ("name", JString (smName m))
            , ("module", JString (smModule m))
            , ("type", JString (smType m))
            , ("package", JString (smPackage m))
            , ("origin", JString (smOrigin m))
            , ("import", JString (smImport m))
            ]
                ++ maybe [] (\v -> [("version", JString v)]) (smVersion m)
                ++ maybe [] (\d -> [("doc", JString d)]) (smDoc m)
