{-# LANGUAGE OverloadedStrings #-}

{- | Minimal, zero-dependency JSON encoder and small parser used for scripths'
versioned machine-readable output (@--json@) and for parsing GHC's
@-fdiagnostics-as-json@ output.
-}
module ScriptHs.Json (
    JValue (..),
    encodeJson,
    parseJsonLine,
    jObject,
    jLookup,
    jAsText,
    jAsInt,
    jAsArray,
    jAsObject,
) where

import Data.Char (chr, digitToInt, isDigit, isHexDigit, isSpace, ord)
import Data.Text (Text)
import qualified Data.Text as T
import Numeric (showHex)

-- | Minimal JSON AST.
data JValue
    = JNull
    | JBool Bool
    | JInt Int
    | JString Text
    | JArray [JValue]
    | JObject [(Text, JValue)]
    deriving (Show, Eq)

-- | Helper for constructing a JSON object.
jObject :: [(Text, JValue)] -> JValue
jObject = JObject

-- | Encode a 'JValue' as compact, valid UTF-8 JSON 'Text'.
encodeJson :: JValue -> Text
encodeJson JNull = "null"
encodeJson (JBool True) = "true"
encodeJson (JBool False) = "false"
encodeJson (JInt n) = T.pack (show n)
encodeJson (JString s) = "\"" <> escapeJsonString s <> "\""
encodeJson (JArray xs) = "[" <> T.intercalate "," (map encodeJson xs) <> "]"
encodeJson (JObject kvs) =
    "{"
        <> T.intercalate
            ","
            [ "\"" <> escapeJsonString k <> "\":" <> encodeJson v
            | (k, v) <- kvs
            ]
        <> "}"

escapeJsonString :: Text -> Text
escapeJsonString = T.concatMap escapeChar
  where
    escapeChar '"' = "\\\""
    escapeChar '\\' = "\\\\"
    escapeChar '\b' = "\\b"
    escapeChar '\f' = "\\f"
    escapeChar '\n' = "\\n"
    escapeChar '\r' = "\\r"
    escapeChar '\t' = "\\t"
    escapeChar c
        | ord c < 0x20 =
            let h = showHex (ord c) ""
                padded = replicate (4 - length h) '0' ++ h
             in "\\u" <> T.pack padded
        | otherwise = T.singleton c

-- | Lookup a key in a 'JObject'.
jLookup :: Text -> JValue -> Maybe JValue
jLookup k (JObject kvs) = lookup k kvs
jLookup _ _ = Nothing

jAsText :: JValue -> Maybe Text
jAsText (JString t) = Just t
jAsText _ = Nothing

jAsInt :: JValue -> Maybe Int
jAsInt (JInt n) = Just n
jAsInt _ = Nothing

jAsArray :: JValue -> Maybe [JValue]
jAsArray (JArray xs) = Just xs
jAsArray _ = Nothing

jAsObject :: JValue -> Maybe [(Text, JValue)]
jAsObject (JObject kvs) = Just kvs
jAsObject _ = Nothing

-- | Parse a single JSON value from 'Text' (consuming any surrounding whitespace).
parseJsonLine :: Text -> Maybe JValue
parseJsonLine input = case parseVal (T.strip input) of
    Just (val, rest) | T.null (T.strip rest) -> Just val
    _ -> Nothing

parseVal :: Text -> Maybe (JValue, Text)
parseVal t0 =
    let t = T.dropWhile isSpace t0
     in case T.uncons t of
            Nothing -> Nothing
            Just ('"', rest) -> do
                (s, rest') <- parseString rest
                Just (JString s, rest')
            Just ('{', rest) -> parseObj (T.dropWhile isSpace rest)
            Just ('[', rest) -> parseArr (T.dropWhile isSpace rest)
            Just ('t', _) -> do
                rest <- T.stripPrefix "true" t
                Just (JBool True, rest)
            Just ('f', _) -> do
                rest <- T.stripPrefix "false" t
                Just (JBool False, rest)
            Just ('n', _) -> do
                rest <- T.stripPrefix "null" t
                Just (JNull, rest)
            Just (c, _)
                | c == '-' || isDigit c -> parseNumber t
            _ -> Nothing

parseNumber :: Text -> Maybe (JValue, Text)
parseNumber t =
    let (neg, t1) = case T.stripPrefix "-" t of
            Just r -> (True, r)
            Nothing -> (False, t)
        (digits, t2) = T.span isDigit t1
        -- Skip optional fractional/exponent part (not needed for GHC spans/codes)
        (_, t3) =
            T.span
                (\c -> c == '.' || c == 'e' || c == 'E' || c == '+' || c == '-' || isDigit c)
                t2
     in if T.null digits
            then Nothing
            else
                let n = T.foldl' (\acc d -> acc * 10 + digitToInt d) 0 digits
                 in Just (JInt (if neg then negate n else n), t3)

parseString :: Text -> Maybe (Text, Text)
parseString = go []
  where
    go acc t = case T.uncons t of
        Nothing -> Nothing
        Just ('"', rest) -> Just (T.pack (reverse acc), rest)
        Just ('\\', rest) -> case T.uncons rest of
            Nothing -> Nothing
            Just ('"', r) -> go ('"' : acc) r
            Just ('\\', r) -> go ('\\' : acc) r
            Just ('/', r) -> go ('/' : acc) r
            Just ('b', r) -> go ('\b' : acc) r
            Just ('f', r) -> go ('\f' : acc) r
            Just ('n', r) -> go ('\n' : acc) r
            Just ('r', r) -> go ('\r' : acc) r
            Just ('t', r) -> go ('\t' : acc) r
            Just ('u', r) ->
                let hex = T.take 4 r
                    r' = T.drop 4 r
                 in if T.length hex == 4 && T.all isHexDigit hex
                        then
                            let cp = T.foldl' (\n c -> n * 16 + digitToInt c) 0 hex
                             in go (chr cp : acc) r'
                        else Nothing
            Just (c, r) -> go (c : acc) r
        Just (c, rest) -> go (c : acc) rest

parseArr :: Text -> Maybe (JValue, Text)
parseArr t = case T.uncons t of
    Just (']', rest) -> Just (JArray [], rest)
    _ -> go [] t
  where
    go acc cur = do
        (v, rest) <- parseVal cur
        let rest' = T.dropWhile isSpace rest
        case T.uncons rest' of
            Just (',', afterComma) -> go (v : acc) afterComma
            Just (']', afterEnd) -> Just (JArray (reverse (v : acc)), afterEnd)
            _ -> Nothing

parseObj :: Text -> Maybe (JValue, Text)
parseObj t = case T.uncons t of
    Just ('}', rest) -> Just (JObject [], rest)
    _ -> go [] t
  where
    go acc cur = do
        let cur' = T.dropWhile isSpace cur
        afterQuote <- T.stripPrefix "\"" cur'
        (key, afterKey) <- parseString afterQuote
        afterColon <- T.stripPrefix ":" (T.dropWhile isSpace afterKey)
        (val, rest) <- parseVal afterColon
        let rest' = T.dropWhile isSpace rest
        case T.uncons rest' of
            Just (',', afterComma) -> go ((key, val) : acc) afterComma
            Just ('}', afterEnd) -> Just (JObject (reverse ((key, val) : acc)), afterEnd)
            _ -> Nothing
