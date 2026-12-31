-- | CLI help text and topic dispatch for the @scripths@ executable.
module ScriptHs.CLI.Help (
    helpFor,
    helpForTopic,
    usage,
    helpText,
) where

import System.Environment (getProgName)
import System.Exit (ExitCode (..), exitSuccess, exitWith)
import System.IO (hPutStrLn, stderr)

import ScriptHs.CLI.Types (Command (..))

helpFor :: Command -> IO ()
helpFor CmdRun = getProgName >>= putStr . helpText >> exitSuccess
helpFor (CmdSearch _) = putStr searchHelpText >> exitSuccess
helpFor (CmdBrowse _) = putStr browseHelpText >> exitSuccess
helpFor (CmdInfo _) = putStr infoHelpText >> exitSuccess
helpFor (CmdType _) = putStr typeHelpText >> exitSuccess
helpFor (CmdHelp mTopic) = helpForTopic mTopic

helpForTopic :: Maybe String -> IO ()
helpForTopic Nothing = getProgName >>= putStr . helpText >> exitSuccess
helpForTopic (Just topic) = case topic of
    "search" -> putStr searchHelpText >> exitSuccess
    "browse" -> putStr browseHelpText >> exitSuccess
    "info" -> putStr infoHelpText >> exitSuccess
    "type" -> putStr typeHelpText >> exitSuccess
    "directives" -> putStr directivesHelpText >> exitSuccess
    "imports" -> putStr directivesHelpText >> exitSuccess
    "notebooks" -> putStr notebooksHelpText >> exitSuccess
    _ -> do
        hPutStrLn
            stderr
            ( "scripths: unknown help topic '"
                ++ topic
                ++ "' (topics: search, browse, info, type, directives, notebooks)"
            )
        exitWith (ExitFailure 2)

usage :: IO ()
usage = getProgName >>= hPutStrLn stderr . helpText >> exitWith (ExitFailure 2)

helpText :: String -> String
helpText prog =
    unlines
        [ "Usage: " ++ prog ++ " [OPTIONS] [<script> | - | -e EXPR ...]"
        , "       " ++ prog ++ " <search|browse|info|type|help> [QUERY] [OPTIONS]"
        , ""
        , "Run GHCi scripts (files, stdin, or Markdown notebooks) and inspect package APIs."
        , "Everything runs at the top level (no 'main' or 'module Main'); use <<'EOF' for multi-line."
        , ""
        , "Commands (run '"
            ++ prog
            ++ " <cmd> --help' or '"
            ++ prog
            ++ " help <topic>' for examples):"
        , "  search <QUERY>       search exported symbols by name, intent, or type"
        , "  browse <MODULE>      list all exports of a module (compact 1-line signatures)"
        , "  info   <SYMBOL>      inspect a symbol's type, definition, and instances"
        , "  type   <EXPR>        infer the type of an expression"
        , "  help   [TOPIC]       detailed help (topics: search, browse, info, type, directives, notebooks)"
        , ""
        , "Quick examples:"
        , "  " ++ prog ++ " -d text <<'EOF'            # multi-line (preferred over -e)"
        , "  import qualified Data.Text as T"
        , "  T.length (T.pack \"hi\")"
        , "  EOF"
        , "  " ++ prog ++ " -e 'sum [1..100]'          # one-liner"
        , "  " ++ prog ++ " search 'valueCounts' -d dataframe"
        , "  " ++ prog ++ " --json --timeout 30s solve.ghci"
        , ""
        , "Core options:"
        , "  -e, --eval EXPR            evaluate a one-liner (use <<'EOF' for multi-line)"
        , "  -d, --dep PKG              add Cabal dependency (repeatable)"
        , "  -p, --package, --project P add local package dir or cabal.project (repeatable)"
        , "  --json / --strict          JSON output (schema_version: 1) / fail on any cell error"
        , "  --timeout DUR              abort after DUR (e.g. 30s, 500ms, 2m)"
        , "  --max-output SIZE          cap output per stream (e.g. 16KB, 1MB)"
        , "  --offline / --verbose      disable network fetches / log resolution & build steps"
        , "  --no-local-project         do not auto-include enclosing cabal project"
        , "  -o FILE / -i, --in-place   notebook output / atomic in-place refresh (see: help notebooks)"
        , "  -h, --help / -v, --version show help / version"
        , ""
        , "Exit codes: 0 ok | 1 compile/runtime | 2 bad args | 3 toolchain/import | 124 timeout"
        ]

searchHelpText :: String
searchHelpText =
    unlines
        [ "Usage: scripths search <QUERY> [-d PKG] [-p DIR] [--limit N] [--json]"
        , ""
        , "Search exported symbols by name, intent words, or type signature."
        , "Returns up to 5 ranked hits by default (override with --limit N)."
        , ""
        , "Examples:"
        , "  scripths search 'valueCounts' -d dataframe"
        , "  scripths search 'Expr a -> DataFrame -> [(a, Int)]' -d dataframe"
        , "  scripths search 'batch' -p ./orchard --limit 10"
        ]

browseHelpText :: String
browseHelpText =
    unlines
        [ "Usage: scripths browse <MODULE> [-m|--match REGEX] [-d PKG] [-p DIR] [--json]"
        , ""
        , "List symbols exported by MODULE with compact 1-line type signatures"
        , "and a ready-to-use qualified import line."
        , ""
        , "Options:"
        , "  -m, --match REGEX    filter exports by symbol name using a case-insensitive"
        , "                       grep-like regex (., *, +, ?, |, (), [], ^, $; repeatable;"
        , "                       keeps headers, full signatures, and docs)"
        , ""
        , "Examples:"
        , "  scripths browse DataFrame -d dataframe"
        , "  scripths browse DataFrame -p ../dataframe --match '^(fold|unnest|explode|derive)'"
        , "  scripths browse DataFrame -p ../dataframe -m '(un)?group'"
        , "  scripths browse Orchard.Batch -p ./orchard --json"
        ]

infoHelpText :: String
infoHelpText =
    unlines
        [ "Usage: scripths info <SYMBOL> [-d PKG] [-p DIR] [--json]"
        , ""
        , "Inspect a symbol's type, data/class definition, instances, and package origin."
        , "Prefer this over writing throwaway :i scripts."
        , ""
        , "Examples:"
        , "  scripths info DataFrame.valueCounts -d dataframe"
        , "  scripths info DataFrame.Internal.Grouping.Partition.GroupedDataFrame -p ../dataframe"
        ]

typeHelpText :: String
typeHelpText =
    unlines
        [ "Usage: scripths type <EXPR> [-d PKG] [-p DIR] [--json]"
        , ""
        , "Infer the type of a Haskell expression in the active environment."
        , "Prefer this over writing throwaway :t scripts. Use '--' before expressions starting with '-'."
        , ""
        , "Examples:"
        , "  scripths type 'DataFrame.valueCounts' -d dataframe"
        , "  scripths type 'Orchard.Batch.packAll [1,2,3 :: Int]' -p ./orchard"
        , "  scripths type -- '-1 + 2'"
        ]

directivesHelpText :: String
directivesHelpText =
    unlines
        [ "In-script directives:"
        , ""
        , "Cabal metadata (lines beginning '-- cabal:'):"
        , "  -- cabal: build-depends: pkg1, pkg2"
        , "  -- cabal: default-extensions: OverloadedStrings, LambdaCase"
        , "  -- cabal: ghc-options: -Wall"
        , "  -- cabal: packages: ../sibling-pkg"
        , "  -- cabal: source-repository-package: <git-url> <ref> [subdir]"
        , "  -- cabal: allow-newer: pkg:dep"
        , ""
        , "Static module imports:"
        , "  :import <path-or-url>[#<Fragment>] as <Mod> [sha256:<64-hex>]"
        , "  - Relative paths resolve against the script's directory (or CWD for stdin/-e)."
        , "  - Remote import policy flags: --frozen | --refresh-imports | --no-remote-imports"
        ]

notebooksHelpText :: String
notebooksHelpText =
    unlines
        [ "Markdown notebook options:"
        , "  -o FILE, --output=FILE         write rendered notebook output to FILE"
        , "  -i, --in-place                 rewrite the Markdown notebook in place (atomic)"
        , "  --mode=notebook|raw|document   Markdown render mode (default: notebook)"
        , "  --strict                       fail on any cell error; reject non-portable features"
        , ""
        , "Example:"
        , "  scripths -i report.md"
        ]
