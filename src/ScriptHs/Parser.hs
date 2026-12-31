{-# LANGUAGE OverloadedStrings #-}

{- | Parsing for @.ghci@ scripts understood by ScriptHs.

A script is a sequence of lines, optionally preceded by cabal metadata
directives that declare dependencies, language extensions, and GHC options.

Example script:

@
-- cabal: build-depends: containers
-- cabal: default-extensions: OverloadedStrings
import qualified Data.Map as M

M.fromList (zip [1..10] [2,4..])
@
-}
module ScriptHs.Parser (
    ScriptFile (..),
    CabalMeta (..),
    CompileDirective (..),
    SourceRepoPin (..),
    Line (..),
    parseScript,
    parseScriptNumbered,
    mergeMetas,
) where

import Data.Maybe
import Data.Text (Text)
import qualified Data.Text as T

import ScriptHs.Version (TagStyle (ScriptTag), parseTagLine)

{- | A fully parsed script, consisting of aggregated cabal metadata and an
ordered list of code lines.
-}
data ScriptFile = ScriptFile
    { scriptMeta :: CabalMeta
    -- ^ Aggregated metadata from all @-- cabal:@ directives in the script.
    , scriptCompile :: Maybe CompileDirective
    -- ^ The first @-- compile@ directive in the script, if any.
    , scriptLines :: [Line]
    -- ^ The code lines of the script, in order, with metadata lines removed.
    }
    deriving (Show, Eq)

{- | A @-- compile@ directive marking a script (notebook cell) as compiled:
its declarations are destined for a generated module rather than the GHCi
prompt. @-- compile: Some.Module@ names the target module explicitly.
-}
data CompileDirective
    = CompileDefault
    | CompileNamed Text
    deriving (Show, Eq)

{- | Cabal metadata extracted from @-- cabal:@ directives.

Multiple directives of the same kind are merged:

@
-- cabal: build-depends: text
-- cabal: build-depends: containers
@

produces @CabalMeta { metaDeps = [\"text\", \"containers\"], ... }@.
-}
data CabalMeta = CabalMeta
    { metaDeps :: [Text]
    -- ^ Packages from @build-depends@ directives.
    , metaExts :: [Text]
    -- ^ Extensions from @default-extensions@ directives.
    , metaGhcOptions :: [Text]
    -- ^ Flags from @ghc-options@ directives.
    , metaExtraLibDirs :: [Text]
    -- ^ Native library search paths from @extra-lib-dirs@ directives.
    , metaExtraIncludeDirs :: [Text]
    -- ^ C header search paths from @extra-include-dirs@ directives.
    , metaPackages :: [Text]
    {- ^ Extra local package dirs from @packages@ directives, resolved relative
    to the script file (lets a notebook depend on a second, non-enclosing local
    package, e.g. @-- cabal: packages: ../sibling@).
    -}
    , metaSourceRepos :: [SourceRepoPin]
    -- ^ Pinned git packages from @source-repository-package@ directives.
    , metaAllowNewer :: [Text]
    -- ^ Upper-bound relaxations from @allow-newer@ directives (e.g. @pkg:dep@ or @all@).
    , metaUnknownKeys :: [Text]
    -- ^ Unrecognised @-- cabal:@ directive keys (surfaced as warnings).
    }
    deriving (Show, Eq)

instance Semigroup CabalMeta where
    a <> b =
        CabalMeta
            { metaDeps = metaDeps a <> metaDeps b
            , metaExts = metaExts a <> metaExts b
            , metaGhcOptions = metaGhcOptions a <> metaGhcOptions b
            , metaExtraLibDirs = metaExtraLibDirs a <> metaExtraLibDirs b
            , metaExtraIncludeDirs = metaExtraIncludeDirs a <> metaExtraIncludeDirs b
            , metaPackages = metaPackages a <> metaPackages b
            , metaSourceRepos = metaSourceRepos a <> metaSourceRepos b
            , metaAllowNewer = metaAllowNewer a <> metaAllowNewer b
            , metaUnknownKeys = metaUnknownKeys a <> metaUnknownKeys b
            }

instance Monoid CabalMeta where
    mempty = CabalMeta [] [] [] [] [] [] [] [] []

{- | A git @source-repository-package@ pin, declared with

@
-- cabal: source-repository-package: <location> <ref> [subdir]
@

so documentation can build against a pinned, pushed commit/tag (reproducible
and commit-safe, unlike a local working-tree path).
-}
data SourceRepoPin = SourceRepoPin
    { srpLocation :: Text
    -- ^ Repository location (e.g. a git URL).
    , srpRef :: Text
    -- ^ Commit hash or tag (becomes cabal's @tag:@).
    , srpSubdir :: Maybe Text
    -- ^ Optional subdirectory within the repository.
    }
    deriving (Show, Eq)

-- | A single logical line from the script body.
data Line
    = -- | An empty or whitespace-only line.
      Blank
    | -- | A GHCi directive, e.g. @:set -XOverloadedStrings@ or a @:{@ \/ @:}@ block.
      GhciCommand Text
    | -- | A GHC language pragma, e.g. @{\-# LANGUAGE OverloadedStrings #-\}@.
      Pragma Text
    | -- | A Haskell import declaration, e.g. @import Data.Text (Text)@.
      Import Text
    | -- | Any other Haskell source line.
      HaskellLine Text
    deriving (Show, Eq)

{- | Parse a ScriptHs script from 'Text'.

Returns a 'ScriptFile' on success, or a human-readable error message on
failure.

Example:

>>> parseScript "-- cabal: build-depends: text\nimport Data.Text (Text)\n"
ScriptFile {scriptMeta = CabalMeta {metaDeps = ["text"], metaExts = [], metaGhcOptions = [], metaExtraLibDirs = [], metaExtraIncludeDirs = [], metaPackages = [], metaSourceRepos = [], metaUnknownKeys = []}, scriptLines = [Import "import Data.Text (Text)"]}

>>> parseScript ""
ScriptFile {scriptMeta = CabalMeta {metaDeps = [], metaExts = [], metaGhcOptions = [], metaExtraLibDirs = [], metaExtraIncludeDirs = [], metaPackages = [], metaSourceRepos = [], metaUnknownKeys = []}, scriptLines = []}
-}
parseScript :: Text -> ScriptFile
parseScript = fst . parseScriptNumbered

{- | Like 'parseScript', but also returns the code lines paired with their
1-based line numbers in the original input (directive lines are removed from
the stream but the numbering of the survivors is preserved). Used to emit
@{\-# LINE #-\}@ pragmas that point back at the original source.
-}
parseScriptNumbered :: Text -> (ScriptFile, [(Int, Line)])
parseScriptNumbered input =
    let numberedRaw = zip [1 ..] (T.lines input)
        afterTag = flattenTopLevelLets (dropLeadingVersionTag (dropLeadingShebang numberedRaw))
        parsed = [(i, parseLine t) | (i, t) <- afterTag]
        metas = [m | (_, RawCabalMeta m) <- parsed]
        compileDir = case [d | (_, RawCompile d) <- parsed] of
            (d : _) -> Just d
            [] -> Nothing
        code = [(i, c) | (i, RawCode c) <- parsed]
        sf =
            ScriptFile
                { scriptMeta = mergeMetas metas
                , scriptCompile = compileDir
                , scriptLines = map snd code
                }
     in (sf, code)

{- | Drop a leading @#!@ shebang line (on line 1) so executable scripts with
@#!/usr/bin/env scripths@ run cleanly while preserving original line numbers.
-}
dropLeadingShebang :: [(Int, Text)] -> [(Int, Text)]
dropLeadingShebang ((_, l) : rest) | "#!" `T.isPrefixOf` T.stripStart l = rest
dropLeadingShebang ls = ls

{- | Drop a leading scripths version tag (the first non-blank line, when it is
one) so it is not emitted into the repl. Recognised via the single parser in
"ScriptHs.Version" — so an arbitrary @-- scripths:@ comment elsewhere in the body
is left untouched, and the recognizer cannot drift from the one used to read the
tag.
-}
dropLeadingVersionTag :: [(Int, Text)] -> [(Int, Text)]
dropLeadingVersionTag ls = case span (isBlank . snd) ls of
    (blanks, (_, tag) : rest) | isJust (parseTagLine ScriptTag tag) -> blanks ++ rest
    _ -> ls
  where
    isBlank = T.null . T.strip

data RawLine
    = RawCabalMeta CabalMeta
    | RawCompile CompileDirective
    | RawCode Line

-- | Field-wise concatenation of every directive's contribution.
mergeMetas :: [CabalMeta] -> CabalMeta
mergeMetas = mconcat

parseLine :: Text -> RawLine
parseLine line
    | Just meta <- parseCabalMeta line = RawCabalMeta meta
    | Just dir <- parseCompileDirective line = RawCompile dir
    | otherwise = RawCode (parseCodeLine line)

{- | Recognize a @-- compile@ \/ @-- compile: Some.Module@ directive line.
A comment merely starting with the word (e.g. @-- compiled fast@) is not a
directive; the name is taken verbatim (validation happens downstream).
-}
parseCompileDirective :: Text -> Maybe CompileDirective
parseCompileDirective line = do
    rest <- T.stripPrefix "--" (T.stripStart line)
    after <- T.stripPrefix "compile" (T.stripStart rest)
    let a = T.strip after
    if T.null a
        then Just CompileDefault
        else CompileNamed . T.strip <$> T.stripPrefix ":" a

parseCabalMeta :: Text -> Maybe CabalMeta
parseCabalMeta line = do
    rest <- T.stripPrefix "-- cabal:" line
    let rest' = T.stripStart rest
    case T.break (== ':') rest' of
        (key, colonAndValue) | not (T.null colonAndValue) -> do
            let value = T.stripStart (T.drop 1 colonAndValue)
                items = map T.strip (T.splitOn "," value)
            pure $ case T.strip key of
                "build-depends" -> emptyCabal{metaDeps = items}
                "default-extensions" -> emptyCabal{metaExts = items}
                "ghc-options" -> emptyCabal{metaGhcOptions = items}
                "extra-lib-dirs" -> emptyCabal{metaExtraLibDirs = items}
                "extra-include-dirs" -> emptyCabal{metaExtraIncludeDirs = items}
                "packages" -> emptyCabal{metaPackages = items}
                "source-repository-package" ->
                    emptyCabal{metaSourceRepos = maybeToList (parseSourceRepo value)}
                "allow-newer" -> emptyCabal{metaAllowNewer = items}
                other -> emptyCabal{metaUnknownKeys = [other]}
        _ -> Nothing
  where
    emptyCabal = mempty :: CabalMeta

{- | Parse a @source-repository-package@ value: whitespace-separated
@\<location\> \<ref\> [subdir]@ (not comma-separated like the other directives).
-}
parseSourceRepo :: Text -> Maybe SourceRepoPin
parseSourceRepo value = case T.words value of
    (loc : ref : rest) ->
        Just
            SourceRepoPin
                { srpLocation = loc
                , srpRef = ref
                , srpSubdir = case rest of
                    (sub : _) -> Just sub
                    [] -> Nothing
                }
    _ -> Nothing

parseCodeLine :: Text -> Line
parseCodeLine line
    | isBlankLine line = Blank
    | Just cmd <- parseGhciCommand line = GhciCommand cmd
    | Just pragma <- parsePragma line = Pragma pragma
    | Just imp <- parseImport line = Import imp
    | otherwise = HaskellLine (rewriteSplice line)

{- | Turn top-level @let@ statements into plain declarations, so they merge
with neighbouring declarations in GHCi and become top-level declarations in a
compiled module.

A single-line @let x = 1@ becomes @x = 1@. A layout block

@
let a, b :: Int
    a = 1
    b = 2
@

has its @let@ removed and every line of the block shifted left by the layout
column (the column of the first binding), so bindings land at column 0 and
deeper continuation lines keep their relative indentation — preserving layout
semantics. A @let … in …@ expression (on one line, or with an @in@ line after
the block) and an indented @let@ (inside @do@\/@where@) are left untouched.
Line counts are preserved (a bare @let@ lead becomes a blank line).
-}
flattenTopLevelLets :: [(Int, Text)] -> [(Int, Text)]
flattenTopLevelLets [] = []
flattenTopLevelLets ((i, t) : rest)
    | Just body <- letBody t
    , not (" in " `T.isInfixOf` body)
    , Just col <- layoutColumn body rest
    , (block, rest') <- spanLayoutBlock col rest
    , not (startsWithIn rest')
    , not (any (containsInKeyword . snd) block) =
        (i, T.stripStart body)
            : [(j, dedent col l) | (j, l) <- block]
            ++ flattenTopLevelLets rest'
    | otherwise = (i, t) : flattenTopLevelLets rest
  where
    containsInKeyword l =
        let s = T.stripStart l
         in case T.words s of
                ("in" : _) -> True
                _ -> " in " `T.isInfixOf` l || " in" `T.isSuffixOf` T.stripEnd l
    letBody l
        | l == "let" = Just ""
        | otherwise = T.stripPrefix "let " l
    -- The binding column: after @let@ on the lead line, or (for a bare
    -- @let@) the indentation of the next non-blank line.
    layoutColumn body ls
        | not (T.null (T.strip body)) =
            Just (4 + T.length (T.takeWhile (== ' ') body))
        | otherwise = case dropWhile (isBlankLine . snd) ls of
            ((_, l) : _) | n <- leadingSpaces l, n > 0 -> Just n
            _ -> Nothing
    dedent col l
        | isBlankLine l = l
        | otherwise = T.drop col l
    startsWithIn ls = case dropWhile (isBlankLine . snd) ls of
        ((_, l) : _) -> case T.words l of
            ("in" : _) -> True
            _ -> False
        [] -> False

{- | The lines belonging to a layout block at column @col@: each indented by at
least @col@ spaces, with interior (but not trailing) blank lines.
-}
spanLayoutBlock :: Int -> [(Int, Text)] -> ([(Int, Text)], [(Int, Text)])
spanLayoutBlock col ls =
    let (blanks, afterBlanks) = span (isBlankLine . snd) ls
     in case afterBlanks of
            (x@(_, l) : more)
                | leadingSpaces l >= col ->
                    let (block, rest) = spanLayoutBlock col more
                     in (blanks ++ x : block, rest)
            _ -> ([], ls)

leadingSpaces :: Text -> Int
leadingSpaces = T.length . T.takeWhile (== ' ')

isBlankLine :: Text -> Bool
isBlankLine = T.null . T.strip

parseGhciCommand :: Text -> Maybe Text
parseGhciCommand line =
    let stripped = T.stripStart line
     in case T.uncons stripped of
            Just (':', rest) -> Just (":" <> rest)
            _ -> Nothing

parsePragma :: Text -> Maybe Text
parsePragma line =
    if "{-#" `T.isPrefixOf` line
        then Just line
        else Nothing

parseImport :: Text -> Maybe Text
parseImport line =
    case T.stripPrefix "import" line of
        Just rest
            | not (T.null rest) && (T.head rest == ' ' || T.head rest == '\t') ->
                Just line
        _ -> Nothing

-- https://discourse.haskell.org/t/injecting-variables-into-a-ghci-session/12558/2?u=mchav
rewriteSplice :: Text -> Text
rewriteSplice line =
    case T.stripPrefix "$(" line >>= T.stripSuffix ")" of
        Just inner -> "_ = (); " <> T.strip inner
        Nothing -> line
