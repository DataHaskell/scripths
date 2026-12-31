module ScriptHs.CLI.Types (
    Command (..),
    Args (..),
    emptyArgs,
    parseArgs,
    parseDurationMs,
    parseByteSize,
) where

import Data.Char (isDigit, toLower)
import Data.List (isPrefixOf)
import Data.Maybe (isNothing)
import Text.Read (readMaybe)

import ScriptHs.Markdown

-- | Top-level CLI command mode.
data Command
    = CmdRun
    | CmdSearch (Maybe String)
    | CmdBrowse (Maybe String)
    | CmdInfo (Maybe String)
    | CmdType (Maybe String)
    | CmdHelp (Maybe String)
    deriving (Show, Eq)

-- | Parsed command-line options.
data Args = Args
    { argCommand :: Command
    , argScript :: Maybe FilePath
    , argEval :: [String]
    , argOutput :: Maybe FilePath
    , argPackages :: [FilePath]
    , argDeps :: [String]
    , argNoLocalProject :: Bool
    , argInPlace :: Bool
    , argHelp :: Bool
    , argVersion :: Bool
    , argCodeStyle :: CodeStyle
    , argOutputStyle :: OutputStyle
    , argFrozen :: Bool
    , argOffline :: Bool
    , argRefreshImports :: Bool
    , argNoRemoteImports :: Bool
    , argJson :: Bool
    , argStrict :: Bool
    , argTimeoutMs :: Maybe Int
    , argMaxOutputBytes :: Maybe Int
    , argLimit :: Int
    , argMatch :: [String]
    , argVerbose :: Bool
    }
    deriving (Show, Eq)

emptyArgs :: Args
emptyArgs =
    Args
        { argCommand = CmdRun
        , argScript = Nothing
        , argEval = []
        , argOutput = Nothing
        , argPackages = []
        , argDeps = []
        , argNoLocalProject = False
        , argInPlace = False
        , argHelp = False
        , argVersion = False
        , argCodeStyle = DisplayCode
        , argOutputStyle = OutputQuoted
        , argFrozen = False
        , argOffline = False
        , argRefreshImports = False
        , argNoRemoteImports = False
        , argJson = False
        , argStrict = False
        , argTimeoutMs = Nothing
        , argMaxOutputBytes = Nothing
        , argLimit = 5
        , argMatch = []
        , argVerbose = False
        }

{- | Parse CLI arguments for both script/notebook execution and discovery
subcommands (@search@, @browse@, @info@, @type@).

Global flags may appear either before or after the subcommand (e.g.
@scripths --json search foo@). @--@ terminates flag parsing so queries or
expressions beginning with @-@ (e.g. @scripths type -- "-1 + 2"@) are treated
as positional arguments; inside discovery subcommands, tokens starting with @-@
that are not known flags (such as @"-1 + 2"@) are also accepted as the query.
-}
parseArgs :: [String] -> Either String Args
parseArgs = go False emptyArgs
  where
    go _ a [] = Right a
    go True a (tok : rest) = assignPositional True a tok rest
    go False a ("--" : rest) = go True a rest
    go False a ("-o" : f : rest) = go False a{argOutput = Just f} rest
    go False _ ["-o"] = Left "-o requires a filename"
    go False a (tok : rest)
        | tok == "-e" || tok == "--eval" = case rest of
            (expr : rest') -> go False a{argEval = argEval a ++ [expr]} rest'
            [] -> Left (tok ++ " requires an expression")
        | Just expr <- stripFlag "--eval=" tok =
            go False a{argEval = argEval a ++ [expr]} rest
        | tok == "-d" || tok == "--dep" = case rest of
            (dep : rest') -> go False a{argDeps = argDeps a ++ [dep]} rest'
            [] -> Left (tok ++ " requires a package name")
        | Just dep <- stripFlag "--dep=" tok =
            go False a{argDeps = argDeps a ++ [dep]} rest
        | tok == "-p" || tok == "--package" || tok == "--project" = case rest of
            (d : rest') -> go False a{argPackages = argPackages a ++ [d]} rest'
            [] -> Left (tok ++ " requires a directory")
        | Just f <- stripFlag "--output=" tok = go False a{argOutput = Just f} rest
        | Just d <- stripFlag "--package=" tok =
            go False a{argPackages = argPackages a ++ [d]} rest
        | Just d <- stripFlag "--project=" tok =
            go False a{argPackages = argPackages a ++ [d]} rest
        | tok == "--timeout" = case rest of
            (t : rest') -> case parseDurationMs t of
                Just ms -> go False a{argTimeoutMs = Just ms} rest'
                Nothing -> Left ("invalid --timeout duration: " ++ t)
            [] -> Left "--timeout requires a duration (e.g. 30s, 500ms)"
        | Just t <- stripFlag "--timeout=" tok = case parseDurationMs t of
            Just ms -> go False a{argTimeoutMs = Just ms} rest
            Nothing -> Left ("invalid --timeout duration: " ++ t)
        | tok == "--max-output" = case rest of
            (s : rest') -> case parseByteSize s of
                Just n -> go False a{argMaxOutputBytes = Just n} rest'
                Nothing -> Left ("invalid --max-output size: " ++ s)
            [] -> Left "--max-output requires a size (e.g. 16KB, 1MB)"
        | Just s <- stripFlag "--max-output=" tok = case parseByteSize s of
            Just n -> go False a{argMaxOutputBytes = Just n} rest
            Nothing -> Left ("invalid --max-output size: " ++ s)
        | tok == "--limit" = case rest of
            (nStr : rest') -> case readMaybe nStr of
                Just n | n > 0 -> go False a{argLimit = n} rest'
                _ -> Left ("invalid --limit value: " ++ nStr)
            [] -> Left "--limit requires a positive integer"
        | Just nStr <- stripFlag "--limit=" tok = case readMaybe nStr of
            Just n | n > 0 -> go False a{argLimit = n} rest
            _ -> Left ("invalid --limit value: " ++ nStr)
        | tok == "-m" || tok == "--match" = case rest of
            (pat : rest') -> go False a{argMatch = argMatch a ++ [pat]} rest'
            [] -> Left (tok ++ " requires a pattern")
        | Just pat <- stripFlag "--match=" tok =
            go False a{argMatch = argMatch a ++ [pat]} rest
        | tok == "--json" = go False a{argJson = True} rest
        | tok == "--strict" = go False a{argStrict = True} rest
        | tok == "--verbose" = go False a{argVerbose = True} rest
        | tok == "--no-local-project" = go False a{argNoLocalProject = True} rest
        | tok == "--frozen" = go False a{argFrozen = True} rest
        | tok == "--offline" = go False a{argOffline = True} rest
        | tok == "--refresh-imports" = go False a{argRefreshImports = True} rest
        | tok == "--no-remote-imports" = go False a{argNoRemoteImports = True} rest
        | tok == "-i" || tok == "--in-place" = go False a{argInPlace = True} rest
        | tok == "-h" || tok == "--help" = go False a{argHelp = True} rest
        | tok == "-v" || tok == "--version" = go False a{argVersion = True} rest
        | tok == "--code-style" = case rest of
            (d : rest') -> case parseCodeStyle d of
                Just codeStyle -> go False a{argCodeStyle = codeStyle} rest'
                Nothing -> Left ("Could not parse code style: " ++ d)
            [] -> Left (tok ++ " requires a code style")
        | Just d <- stripFlag "--code-style=" tok = case parseCodeStyle d of
            Just codeStyle -> go False a{argCodeStyle = codeStyle} rest
            Nothing -> Left ("Could not parse code style: " ++ d)
        | tok == "--output-style" = case rest of
            (d : rest') -> case parseOutputStyle d of
                Just outStyle -> go False a{argOutputStyle = outStyle} rest'
                Nothing -> Left ("Could not parse output style: " ++ d)
            [] -> Left (tok ++ " requires an output style")
        | Just d <- stripFlag "--output-style=" tok = case parseOutputStyle d of
            Just outStyle -> go False a{argOutputStyle = outStyle} rest
            Nothing -> Left ("Could not parse output style: " ++ d)
        | tok == "-" = assignPositional False a "-" rest
        | "-" `isPrefixOf` tok =
            if needsDiscoveryQuery a && not ("--" `isPrefixOf` tok)
                then assignPositional False a tok rest
                else Left ("unknown flag: " ++ tok)
        | otherwise = assignPositional False a tok rest

    needsDiscoveryQuery a = case argCommand a of
        CmdSearch Nothing -> True
        CmdBrowse Nothing -> True
        CmdInfo Nothing -> True
        CmdType Nothing -> True
        _ -> False

    assignPositional afterSep a tok rest = case argCommand a of
        CmdRun
            | not afterSep && isNothing (argScript a) && null (argEval a) && tok == "search" ->
                go afterSep a{argCommand = CmdSearch Nothing} rest
            | not afterSep && isNothing (argScript a) && null (argEval a) && tok == "browse" ->
                go afterSep a{argCommand = CmdBrowse Nothing} rest
            | not afterSep && isNothing (argScript a) && null (argEval a) && tok == "info" ->
                go afterSep a{argCommand = CmdInfo Nothing} rest
            | not afterSep && isNothing (argScript a) && null (argEval a) && tok == "type" ->
                go afterSep a{argCommand = CmdType Nothing} rest
            | not afterSep && isNothing (argScript a) && null (argEval a) && tok == "help" ->
                go afterSep a{argCommand = CmdHelp Nothing} rest
            | otherwise -> case argScript a of
                Nothing -> go afterSep a{argScript = Just tok} rest
                Just firstArg -> Left (unexpectedSecondArg firstArg tok)
        CmdSearch Nothing -> go afterSep a{argCommand = CmdSearch (Just tok)} rest
        CmdBrowse Nothing -> go afterSep a{argCommand = CmdBrowse (Just tok)} rest
        CmdInfo Nothing -> go afterSep a{argCommand = CmdInfo (Just tok)} rest
        CmdType Nothing -> go afterSep a{argCommand = CmdType (Just tok)} rest
        CmdHelp Nothing -> go afterSep a{argCommand = CmdHelp (Just tok)} rest
        _ -> Left ("unexpected extra argument: " ++ tok)

    unexpectedSecondArg firstArg secondArg =
        case closestSubcommand firstArg of
            Just suggestion ->
                "unknown command '" ++ firstArg ++ "' (did you mean '" ++ suggestion ++ "'?)"
            Nothing
                | '.' `notElem` firstArg && '/' `notElem` firstArg ->
                    "unknown command '"
                        ++ firstArg
                        ++ "' (available commands: search, browse, info, type, help)"
                | otherwise ->
                    "unexpected extra argument: " ++ secondArg

    closestSubcommand s =
        case [cmd | cmd <- ["search", "browse", "info", "type", "help"], editDist s cmd <= 2] of
            (best : _) -> Just best
            [] -> Nothing

    editDist [] ys = length ys
    editDist xs [] = length xs
    editDist (x : xs) (y : ys)
        | x == y = editDist xs ys
        | otherwise =
            1 + minimum [editDist xs (y : ys), editDist (x : xs) ys, editDist xs ys]

    stripFlag p s = if p `isPrefixOf` s then Just (drop (length p) s) else Nothing

-- | Parse a duration string such as @500ms@, @30s@, @2m@, or bare seconds (@10@).
parseDurationMs :: String -> Maybe Int
parseDurationMs s =
    let (numStr, unitRaw) = span isDigit s
        unit = map toLower unitRaw
     in case readMaybe numStr of
            Just n | n > 0 -> case unit of
                "ms" -> Just n
                "s" -> Just (n * 1000)
                "" -> Just (n * 1000)
                "m" -> Just (n * 60 * 1000)
                _ -> Nothing
            _ -> Nothing

-- | Parse a byte size such as @4096@, @4096B@, @16KB@, @2MB@.
parseByteSize :: String -> Maybe Int
parseByteSize s =
    let (numStr, unitRaw) = span isDigit s
        unit = map toLower unitRaw
     in case readMaybe numStr of
            Just n | n > 0 -> case unit of
                "" -> Just n
                "b" -> Just n
                "k" -> Just (n * 1024)
                "kb" -> Just (n * 1024)
                "kib" -> Just (n * 1024)
                "m" -> Just (n * 1024 * 1024)
                "mb" -> Just (n * 1024 * 1024)
                "mib" -> Just (n * 1024 * 1024)
                _ -> Nothing
            _ -> Nothing
