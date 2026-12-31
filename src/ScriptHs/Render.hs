{-# LANGUAGE OverloadedStrings #-}

{- | Rendering 'ScriptHs.Parser.Line' sequences into GHCi-compatible scripts.

GHCi imposes constraints that raw Haskell source does not: multi-line
definitions must be wrapped in @:{@ \/ @:}@ blocks, and each
expression-statement or monadic bind (@<-@) must be a separate GHCi
statement. 'toGhciScript' groups input lines into logical units
(a lead non-indented line plus its indented continuations), classifies
each unit, then assembles blocks accordingly.
-}
module ScriptHs.Render (
    toGhciScript,
    toGhciScriptTagged,
    numberedPieces,
    linePragma,

    -- * Module rendering (notebook → standalone Haskell)
    ModuleParts (..),
    TrailKind (..),
    TrailingResolver,
    toModule,
    actionExprs,
    renderModuleText,
    renderCabalScriptHeader,
    renderCabalScript,
    LhsBlock (..),
    renderLiterate,

    -- * Reusable line classification (for downstream tooling)
    Kind (..),
    Piece (..),
    toPieces,
    mergePieces,
    lineText,
    unRewriteSplice,

    -- * Shared rendering helpers
    dedup,
    languagePragma,

    -- * Internals exposed for testing
    bindStatementBody,
) where

import Control.Applicative ((<|>))
import Data.Bifunctor (first, second)
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.List (intercalate)
import Data.Maybe
import Data.Text (Text)
import qualified Data.Text as T
import ScriptHs.Lex (isSymbolChar, maskNested, stripLineComment)
import ScriptHs.Parser (CabalMeta (..), Line (..), SourceRepoPin (..))

data Block
    = SingleLine Line
    | MultiLine [Line]
    deriving (Show, Eq)

{- | Render a list of 'Line's as a GHCi script.

Classification rules:

* A run of @--@ comment lines forms a 'KComment' unit that attaches
  forward to the next non-comment unit.
* A type signature, value binding, or clause-head-with-guards forms a
  'KDeclaration' unit; declarations separated by at most a single blank
  line and\/or comment lines merge into a single @:{ … :}@ block (a
  double blank line splits).
* A monadic bind (@<-@ on the lead line) forms a 'KIOBind' unit; each
  such unit is its own block.
* A Template Haskell splice (@$(…)@ or the rewritten @_ = (); …@ form)
  forms a 'KTHSplice' unit; each is its own block.
* Anything else is a 'KAction' (expression-statement, @do@-block, etc.);
  each action unit becomes its own block.
-}
toGhciScript :: [Line] -> Text
toGhciScript = T.unlines . concatMap renderBlock . piecesToBlocks . toPieces

{- | Like 'toGhciScript', but prefixes every @:{ … :}@ block with a
@{\-# LINE n "tag" #-\}@ pragma carrying the unit's original source line, so GHC
diagnostics (especially @-fdiagnostics-as-json@) come back cell-relative and
filed under @tag@ — regardless of any preamble the caller prepends to the
session input. Directives, imports, pragmas and blank lines stay bare: a LINE
pragma cannot attach to them at the GHCi prompt.
-}
toGhciScriptTagged :: Text -> [(Int, Line)] -> Text
toGhciScriptTagged tag =
    T.unlines . concatMap (renderBlockTagged tag) . numberedBlocks

-- | The statement-level classification of a logical unit of lines.
data Kind
    = KComment
    | KDeclaration
    | KAction
    | KIOBind
    | KTHSplice
    deriving (Show, Eq)

-- | One element of a parsed line stream: a classified unit or a bare line.
data Piece
    = PBlank
    | PGhciCommand Text
    | PPragma Text
    | PImport Text
    | PUnit Kind [Line]
    deriving (Show)

-- | Group lines into logical units (lead + continuations) and classify each.
toPieces :: [Line] -> [Piece]
toPieces [] = []
toPieces (Blank : rest) = PBlank : toPieces rest
toPieces (GhciCommand t : rest) = PGhciCommand t : toPieces rest
toPieces (Pragma t : rest) = PPragma t : toPieces rest
toPieces (Import t : rest) =
    let (cont, rest') = takeContinuations rest
     in case cont of
            [] -> PImport t : toPieces rest'
            _ -> PImport (T.intercalate "\n" (t : map lineText cont)) : toPieces rest'
toPieces (HaskellLine t : rest)
    | isCommentText t =
        let (more, rest') = spanComments rest
            unit = HaskellLine t : more
         in PUnit KComment unit : toPieces rest'
    | otherwise =
        let (cont, rest') = takeContinuations rest
            unit = HaskellLine t : cont
            k = classify t (map lineText cont)
         in PUnit k unit : toPieces rest'

spanComments :: [Line] -> ([Line], [Line])
spanComments (HaskellLine t : rest)
    | isCommentText t =
        let (more, rest') = spanComments rest
         in (HaskellLine t : more, rest')
spanComments xs = ([], xs)

{- | Take indented continuations after a lead, absorbing interior blank
lines only when followed by more indented non-blank content. Trailing
blanks are left behind so they can serve as unit separators (which is
what makes the "double blank still breaks" case work).
-}
takeContinuations :: [Line] -> ([Line], [Line])
takeContinuations [] = ([], [])
takeContinuations xs@(l : rest)
    | isIndentedNonBlank l =
        let (more, rest') = takeContinuations rest
         in (l : more, rest')
    | isBlankLine l =
        let (blanks, afterBlanks) = span isBlankLine xs
         in case afterBlanks of
                (x : _)
                    | isIndentedNonBlank x ->
                        let (more, rest') = takeContinuations afterBlanks
                         in (blanks ++ more, rest')
                _ -> ([], xs)
    | otherwise = ([], xs)

isIndentedNonBlank :: Line -> Bool
isIndentedNonBlank (HaskellLine t) = T.isPrefixOf " " t || T.isPrefixOf "\t" t
isIndentedNonBlank _ = False

isBlankLine :: Line -> Bool
isBlankLine Blank = True
isBlankLine _ = False

-- | The 'Kind' of a unit, from its lead line and continuation lines.
classify :: Text -> [Text] -> Kind
classify leadText contTexts
    | isTHSplice leadText = KTHSplice
    | isDeclaration leadText contTexts = KDeclaration
    | isIOBindLead leadText = KIOBind
    | otherwise = KAction

isTHSplice :: Text -> Bool
isTHSplice t =
    let s = T.stripStart t
     in "$(" `T.isPrefixOf` s || "_ = ();" `T.isPrefixOf` s

{- | A statement binds monadically when @<-@ separates a pattern from an
expression at the STATEMENT level. Defined through 'bindStatementBody' so the
classifier and the body extraction can never disagree about which arrow binds.
-}
isIOBindLead :: Text -> Bool
isIOBindLead = isJust . bindStatementBody

{- | The expression a monadic bind runs, with its pattern dropped: the text
after the statement-level @<-@, or 'Nothing' when the line binds nothing. An
arrow nested inside brackets belongs to a list comprehension or an inline
@do@, one inside a literal or comment is text, and one extended by symbol
characters (@<->@) is an operator; none binds a name.
-}
bindStatementBody :: Text -> Maybe Text
bindStatementBody t = body <$> findArrow 0
  where
    stripped = stripLineComment t
    masked = maskNested stripped
    body i = T.strip (T.drop (i + 2) stripped)
    findArrow i = case T.breakOn "<-" (T.drop i masked) of
        (_, "") -> Nothing
        (pre, _) ->
            let j = i + T.length pre
             in if standaloneArrow j then Just j else findArrow (j + 2)
    standaloneArrow j = not (symbolAt (j - 1)) && not (symbolAt (j + 2))
    symbolAt k =
        k >= 0 && k < T.length masked && isSymbolChar (T.index masked k)

isDeclaration :: Text -> [Text] -> Bool
isDeclaration leadText contTexts =
    startsWithDeclKeyword leadText
        || isTypeSig leadText
        || isMultiLineTypeSig leadText contTexts
        || isValueBinding leadText
        || isClauseHead leadText && any contHasBinding contTexts

isMultiLineTypeSig :: Text -> [Text] -> Bool
isMultiLineTypeSig leadText contTexts =
    case (afterSigVars leadText, dropWhile (T.null . T.strip) contTexts) of
        (Just rest, firstCont : _)
            | T.null (T.strip rest) && "::" `T.isPrefixOf` T.stripStart firstCont -> True
        _ -> False

startsWithDeclKeyword :: Text -> Bool
startsWithDeclKeyword t =
    any
        (`T.isPrefixOf` T.stripStart t)
        [ "data "
        , "newtype "
        , "type "
        , "class "
        , "instance "
        , "default "
        , "infix "
        , "infixl "
        , "infixr "
        , "foreign "
        , "pattern "
        , "deriving "
        ]

{- | A type signature: one or more comma-separated variables (identifiers or
parenthesised operators) followed by @::@, e.g. @f :: Int@, @a, b :: Int@ or
@(<+>), plus :: Int -> Int -> Int@.
-}
isTypeSig :: Text -> Bool
isTypeSig t = case afterSigVars t of
    Just rest -> "::" `T.isPrefixOf` T.stripStart rest
    Nothing -> False

-- | Parse a comma-separated list of signature variables; return what follows.
afterSigVars :: Text -> Maybe Text
afterSigVars t = afterSigVar t >>= more
  where
    more rest = case T.uncons (T.stripStart rest) of
        Just (',', r) -> afterSigVar r >>= more
        _ -> Just rest

-- | A single signature variable: a lowercase identifier or @(op)@.
afterSigVar :: Text -> Maybe Text
afterSigVar t = afterLeadIdent t <|> afterParenOp t

afterParenOp :: Text -> Maybe Text
afterParenOp t = do
    r <- T.stripPrefix "(" (T.stripStart t)
    let (op, r') = T.span isSymbolChar (T.stripStart r)
    if T.null op then Nothing else T.stripPrefix ")" (T.stripStart r')

isValueBinding :: Text -> Bool
isValueBinding t = maybe False hasTopLevelEquals (afterSigVar t)

{- | A line like @isPrime n@ — identifier + args, no @=@ / @::@ / @<-@ on
this line. Only counts as a declaration when accompanied by indented
continuations that supply the RHS (guards, a @where@ clause, etc.).
-}
isClauseHead :: Text -> Bool
isClauseHead t = case afterLeadIdent t of
    Just rest ->
        let rest' = T.stripEnd (T.stripStart rest)
         in not (T.null rest')
                && not (hasTopLevelEquals rest)
                && not ("::" `T.isInfixOf` rest)
                && not ("<-" `T.isInfixOf` rest)
    Nothing -> False

contHasBinding :: Text -> Bool
contHasBinding t =
    let s = T.stripStart t
     in "| " `T.isPrefixOf` s && hasTopLevelEquals s
            || hasTopLevelEquals t
            || "where" `T.isPrefixOf` s

{- | Parse a leading lowercase identifier. Returns the text that follows
it (with any leading whitespace) or 'Nothing' if the stripped line does
not begin with a lowercase identifier, or begins with a Haskell keyword.
-}
afterLeadIdent :: Text -> Maybe Text
afterLeadIdent t =
    let s = T.stripStart t
     in case T.uncons s of
            Just (c, _)
                | isIdentStart c ->
                    let (ident, rest) = T.span isIdentCont s
                     in if T.null ident || isHaskellKeyword ident
                            then Nothing
                            else Just rest
            _ -> Nothing

isIdentStart :: Char -> Bool
isIdentStart c = c == '_' || isAsciiLower c

isIdentCont :: Char -> Bool
isIdentCont c =
    isIdentStart c
        || isAsciiUpper c
        || isDigit c
        || c == '\''

isHaskellKeyword :: Text -> Bool
isHaskellKeyword t =
    t
        `elem` [ "do"
               , "let"
               , "in"
               , "if"
               , "then"
               , "else"
               , "case"
               , "of"
               , "where"
               , "data"
               , "newtype"
               , "type"
               , "class"
               , "instance"
               , "module"
               , "import"
               , "default"
               , "deriving"
               , "infix"
               , "infixl"
               , "infixr"
               ]

{- | A standalone @=@ at bracket depth 0 outside literals and comments — the
discriminator between a value binding and an expression whose nested text
happens to contain an @=@ (a labelled print, a record update's field
assignment, a trailing comment).
-}
hasTopLevelEquals :: Text -> Bool
hasTopLevelEquals t =
    " = " `T.isInfixOf` masked || " =" `T.isSuffixOf` T.stripEnd masked
  where
    masked = maskNested (stripLineComment t)

isCommentText :: Text -> Bool
isCommentText t = "--" `T.isPrefixOf` T.stripStart t

{- | Normalize a piece stream: attach each comment unit forward onto the
following non-comment unit, and merge declarations separated by at most a
single blank line and\/or comment lines into a single unit. Shared by
'toGhciScript' (block wrapping) and 'toModule' (bucketing) so both see
identical grouping. Defined through 'mergeNumberedPieces' so the two can
never diverge.
-}
mergePieces :: [Piece] -> [Piece]
mergePieces = map snd . mergeNumberedPieces . zip [0 ..]

{- | The declaration unit continuing the current one across at most a single
blank line and\/or comment runs; the gap lines are kept in the merged unit so
line counts (and any LINE pragma) stay true.
-}
declContinuation :: [(Int, Piece)] -> Maybe ([Line], [(Int, Piece)])
declContinuation = go False
  where
    go _ ((_, PUnit KDeclaration l) : r) = Just (l, r)
    go False ((_, PBlank) : r) = first (Blank :) <$> go True r
    go _ ((_, PUnit KComment lc) : r) = first (lc ++) <$> go False r
    go _ _ = Nothing

piecesToBlocks :: [Piece] -> [Block]
piecesToBlocks = map pieceToBlock . mergePieces

pieceToBlock :: Piece -> Block
pieceToBlock PBlank = SingleLine Blank
pieceToBlock (PGhciCommand t) = SingleLine (GhciCommand t)
pieceToBlock (PPragma t) = SingleLine (Pragma t)
pieceToBlock (PImport t) = SingleLine (Import t)
pieceToBlock (PUnit _ [l]) = SingleLine l
pieceToBlock (PUnit _ ls) = MultiLine ls

{- | Pair each piece from 'toPieces' with the original line number of its first
line. Relies on 'toPieces' being line-count preserving: every piece consumes
exactly the lines it embeds. Shared by the tagged GHCi renderer and the
compiled-module renderer so both file diagnostics the same way.
-}
numberedPieces :: [(Int, Line)] -> [(Int, Piece)]
numberedPieces nls = go nls (toPieces (map snd nls))
  where
    go _ [] = []
    go rest (p : ps) = case rest of
        ((i, _) : _) -> (i, p) : go (drop (pieceLen p) rest) ps
        [] -> []
    pieceLen (PUnit _ ls) = length ls
    pieceLen (PImport t) = max 1 (length (T.lines t))
    pieceLen _ = 1

{- | The one merge implementation, carrying each piece's first source line; a
merge keeps the earliest line so a tagged block points at where the unit began.
-}
mergeNumberedPieces :: [(Int, Piece)] -> [(Int, Piece)]
mergeNumberedPieces ((i, PUnit KComment l1) : (_, PUnit k l2) : rest)
    | k /= KComment = mergeNumberedPieces ((i, PUnit k (l1 ++ l2)) : rest)
mergeNumberedPieces ((i, PUnit KDeclaration l1) : rest)
    | Just (l2, rest') <- declContinuation rest =
        mergeNumberedPieces ((i, PUnit KDeclaration (l1 ++ l2)) : rest')
mergeNumberedPieces (p : rest) = p : mergeNumberedPieces rest
mergeNumberedPieces [] = []

numberedBlocks :: [(Int, Line)] -> [(Int, Block)]
numberedBlocks =
    map (second pieceToBlock) . mergeNumberedPieces . numberedPieces

renderBlock :: Block -> [Text]
renderBlock (SingleLine Blank) = [""]
renderBlock (SingleLine (GhciCommand t)) = [t]
renderBlock (SingleLine (Pragma t)) = renderPragmaForGhci t
renderBlock (SingleLine (Import t)) =
    case T.lines t of
        [_] -> [t]
        ls -> wrapMulti ls
renderBlock (SingleLine (HaskellLine t)) = wrapMulti [t]
renderBlock (MultiLine ls) = wrapMulti (map lineText ls)

{- | Translate file-header pragmas for the GHCi prompt:
  * @{\-# LANGUAGE Ext1, Ext2 #-\}@ -> @:set -XExt1 -XExt2@
  * @{\-# OPTIONS_GHC ... #-\}@ -> omitted (file-header pragmas are syntax errors at the GHCi prompt)
  * other pragmas pass through unchanged.
-}
renderPragmaForGhci :: Text -> [Text]
renderPragmaForGhci t =
    case T.stripPrefix "{-#" (T.strip t) >>= T.stripSuffix "#-}" . T.strip of
        Nothing -> [t]
        Just inner ->
            let s = T.strip inner
             in case T.stripPrefix "LANGUAGE" s of
                    Just rest
                        | not (T.null rest) && T.head rest `elem` (" \t" :: String) ->
                            let exts =
                                    [ ext
                                    | part <- T.splitOn "," rest
                                    , ext <- T.words part
                                    , not (T.null ext)
                                    ]
                             in [":set " <> T.unwords (map ("-X" <>) exts) | not (null exts)]
                    _ ->
                        [t | not ("OPTIONS_GHC" `T.isPrefixOf` s)]

wrapMulti :: [Text] -> [Text]
wrapMulti ls = [":{"] ++ ls ++ [":}"]

{- | Render a block as 'renderBlock' does, but prefix the @:{ … :}@ body with a
@{\-# LINE i "tag" #-\}@ pragma. Bare blocks (directives, imports, pragmas,
blanks) carry no pragma — it could not attach to them at the prompt.
-}
renderBlockTagged :: Text -> (Int, Block) -> [Text]
renderBlockTagged _ (_, SingleLine Blank) = [""]
renderBlockTagged _ (_, SingleLine (GhciCommand t)) = [t]
renderBlockTagged _ (_, SingleLine (Pragma t)) = renderPragmaForGhci t
renderBlockTagged _ (_, SingleLine (Import t)) =
    case T.lines t of
        [_] -> [t]
        ls -> wrapMulti ls
renderBlockTagged tag (i, SingleLine (HaskellLine t)) = wrapTagged tag i [t]
renderBlockTagged tag (i, MultiLine ls) = wrapTagged tag i (map lineText ls)

wrapTagged :: Text -> Int -> [Text] -> [Text]
wrapTagged tag i ls = ":{" : linePragma i tag : ls ++ [":}"]

-- | A @{\-# LINE n "tag" #-\}@ pragma routing diagnostics back to source.
linePragma :: Int -> Text -> Text
linePragma n tag = "{-# LINE " <> T.pack (show n) <> " \"" <> tag <> "\" #-}"

-- | A line's raw text (empty for 'Blank').
lineText :: Line -> Text
lineText Blank = ""
lineText (GhciCommand t) = t
lineText (Pragma t) = t
lineText (Import t) = t
lineText (HaskellLine t) = t

{- | The four buckets a sequence of notebook 'Line's sorts into when
assembling a compilable module: language pragmas and imports (hoisted to the
top), top-level declarations (order-independent), and statements destined for
a generated @main@ do-block (which must preserve document order).
-}
data ModuleParts = ModuleParts
    { mpPragmas :: [Text]
    , mpImports :: [Text]
    , mpDecls :: [Text]
    , mpMain :: [Text]
    }
    deriving (Show, Eq)

instance Semigroup ModuleParts where
    a <> b =
        ModuleParts
            { mpPragmas = mpPragmas a <> mpPragmas b
            , mpImports = mpImports a <> mpImports b
            , mpDecls = mpDecls a <> mpDecls b
            , mpMain = mpMain a <> mpMain b
            }

instance Monoid ModuleParts where
    mempty = ModuleParts [] [] [] []

{- | How a trailing bare expression (a 'KAction' unit) should be emitted in
the generated @main@. A GHCi cell that ends in a bare expression auto-prints
it; a compiled @main@ cannot, so the caller resolves each expression's intent
(typically by querying a live session) and 'toModule' emits accordingly.
-}
data TrailKind
    = -- | @IO ()@: emit the expression verbatim as a statement.
      TrailIOUnit
    | -- | @IO a@, @a@ showable and @/= ()@: emit @print =<< (e)@.
      TrailIOShow
    | -- | pure and showable: emit @print (e)@ (the GHCi auto-print case).
      TrailPure
    | -- | undeterminable or not printable: emit commented out.
      TrailUnknown
    deriving (Show, Eq)

-- | Decide how a trailing expression (rendered to 'Text') should be emitted.
type TrailingResolver = Text -> TrailKind

{- | Every trailing-action expression in a line sequence, in order, exactly as
'toModule' presents them to a 'TrailingResolver'. Lets a caller pre-resolve
each expression (e.g. via @:type@ against a live session) and build a pure
resolver before calling 'toModule'.
-}
actionExprs :: [Line] -> [Text]
actionExprs = concatMap fromPiece . mergePieces . toPieces
  where
    fromPiece (PUnit KAction ls) = [actionBody ls]
    fromPiece _ = []

{- | Sort a sequence of notebook 'Line's into 'ModuleParts'. Imports and
language pragmas are hoisted; @:set -XExt@ becomes a @LANGUAGE@ pragma; other
GHCi directives and @:{@\/@:}@ delimiters are dropped; declarations and TH
splices become top-level decls; monadic binds and trailing expressions become
@main@ statements (the latter shaped by the 'TrailingResolver').
-}
toModule :: TrailingResolver -> [Line] -> ModuleParts
toModule resolve = foldMap fromPiece . mergePieces . toPieces
  where
    fromPiece PBlank = mempty
    fromPiece (PGhciCommand t) = ghciToParts t
    fromPiece (PPragma t) = mempty{mpPragmas = [t]}
    fromPiece (PImport t) = mempty{mpImports = [t]}
    fromPiece (PUnit KComment ls) = mempty{mpDecls = [renderLines ls]}
    fromPiece (PUnit KDeclaration ls) = mempty{mpDecls = [renderLines ls]}
    fromPiece (PUnit KTHSplice ls) = mempty{mpDecls = [unRewriteSplice (renderLines ls)]}
    fromPiece (PUnit KIOBind ls) = mempty{mpMain = [renderLines ls]}
    fromPiece (PUnit KAction ls) =
        let (comments, body) = spanCommentLines ls
            expr = renderLines body
            stmt = case resolve expr of
                TrailIOUnit -> expr
                TrailIOShow -> wrapApplied "print =<<" expr
                TrailPure -> wrapApplied "print" expr
                TrailUnknown -> commentOut expr
         in mempty{mpMain = map lineText comments ++ [stmt]}

{- | A GHCi directive's contribution to a module: @:set -XExt@ becomes a
pragma; @:{@\/@:}@ and everything else is dropped.
-}
ghciToParts :: Text -> ModuleParts
ghciToParts t
    | s == ":{" || s == ":}" = mempty
    | otherwise = mempty{mpPragmas = map languagePragma (setExtensions s)}
  where
    s = T.strip t

-- | Extensions named by a @:set -XExt@ \/ @:seti -XExt@ directive.
setExtensions :: Text -> [Text]
setExtensions t = case T.words t of
    (cmd : rest)
        | cmd `elem` [":set", ":seti"] ->
            [ext | w <- rest, Just ext <- [T.stripPrefix "-X" w]]
    _ -> []

languagePragma :: Text -> Text
languagePragma ext = "{-# LANGUAGE " <> ext <> " #-}"

-- | Reverse the parser's GHCi TH hack (@$(x)@ -> @_ = (); x@) for a module.
unRewriteSplice :: Text -> Text
unRewriteSplice t
    | "\n" `T.isInfixOf` t = t
    | Just inner <- T.stripPrefix "_ = (); " (T.stripStart t) = "$(" <> inner <> ")"
    | otherwise = t

-- | @prefix (expr)@, wrapping multi-line expressions onto their own lines.
wrapApplied :: Text -> Text -> Text
wrapApplied prefix expr
    | "\n" `T.isInfixOf` expr =
        prefix <> " (\n" <> indentText "    " expr <> "\n    )"
    | otherwise = prefix <> " (" <> expr <> ")"

commentOut :: Text -> Text
commentOut expr =
    T.intercalate "\n" $
        "-- [sabela:export] could not resolve this trailing expression's type;"
            : "-- left commented out — wire it into main as needed:"
            : map ("-- " <>) (T.lines expr)

actionBody :: [Line] -> Text
actionBody = renderLines . snd . spanCommentLines

spanCommentLines :: [Line] -> ([Line], [Line])
spanCommentLines = span isCommentLine

isCommentLine :: Line -> Bool
isCommentLine (HaskellLine t) = isCommentText t
isCommentLine _ = False

renderLines :: [Line] -> Text
renderLines = T.intercalate "\n" . map lineText

indentText :: Text -> Text -> Text
indentText pad = T.intercalate "\n" . map (pad <>) . T.lines

-- | Deduplicate while preserving first-occurrence order (no @containers@ dep).
dedup :: [Text] -> [Text]
dedup = go []
  where
    go _ [] = []
    go seen (x : xs)
        | x `elem` seen = go seen xs
        | otherwise = x : go (x : seen) xs

{- | Assemble 'ModuleParts' into module source: deduped pragmas, an optional
@module … where@ header, deduped imports, declarations (blank-separated), and
a generated @main@ (@pure ()@ when there are no statements).
-}
renderModuleText :: Maybe Text -> ModuleParts -> Text
renderModuleText mModName mp =
    T.unlines . intercalate [""] . filter (not . null) $
        [ dedup (mpPragmas mp)
        , maybe [] (\n -> ["module " <> n <> " where"]) mModName
        , dedup (mpImports mp)
        , joinBlocks (mpDecls mp)
        , mainLines
        ]
  where
    mainLines =
        ("main :: IO ()" :) $
            case mpMain mp of
                [] -> ["main = pure ()"]
                stmts -> "main = do" : concatMap (map ("    " <>) . T.lines) stmts

-- | Flatten multi-line chunks into lines, separated by a single blank line.
joinBlocks :: [Text] -> [Text]
joinBlocks = intercalate [""] . map T.lines

{- | A single-file cabal-script header (@{\- cabal: … -\}@) rendered from
'CabalMeta'. @base@ is always present and @-Wno-unused-imports@ is added since
the exporter over-includes imports to keep dependency slices self-contained.
-}
renderCabalScriptHeader :: CabalMeta -> Text
renderCabalScriptHeader meta =
    T.unlines $
        ["{- cabal:", "build-depends: " <> commaList (dedup ("base" : metaDeps meta))]
            ++ ["default-extensions: " <> commaList exts' | not (null exts')]
            ++ ["ghc-options: " <> T.unwords opts']
            ++ ["extra-lib-dirs: " <> commaList libDirs | not (null libDirs)]
            ++ ["extra-include-dirs: " <> commaList incDirs | not (null incDirs)]
            ++ map renderRepo (metaSourceRepos meta)
            ++ ["-}"]
            ++ projectBlock
  where
    exts' = dedup (metaExts meta)
    opts' = dedup (metaGhcOptions meta ++ ["-Wno-unused-imports"])
    libDirs = dedup (metaExtraLibDirs meta)
    incDirs = dedup (metaExtraIncludeDirs meta)
    allowNewer = dedup (metaAllowNewer meta)
    projectBlock
        | null allowNewer = []
        | otherwise =
            [ "{- project:"
            , "allow-newer: " <> commaList allowNewer
            , "-}"
            ]
    commaList = T.intercalate ", "
    renderRepo r =
        T.unwords $
            "source-repository-package:"
                : srpLocation r
                : srpRef r
                : maybeToList (srpSubdir r)

-- | A runnable single-file cabal script: a @{\- cabal: -\}@ header over a module.
renderCabalScript :: CabalMeta -> ModuleParts -> Text
renderCabalScript meta mp =
    renderCabalScriptHeader meta <> "\n" <> renderModuleText (Just "Main") mp

-- | One block of a literate-Haskell document: prose, or Bird-style code.
data LhsBlock
    = LhsProse Text
    | LhsCode [Text]
    deriving (Show, Eq)

{- | Render literate Haskell, Bird-style (@>@-prefixed code). Blocks are
separated by a blank line, satisfying the rule that a code block must be
preceded and followed by a blank line.
-}
renderLiterate :: [LhsBlock] -> Text
renderLiterate = T.intercalate "\n\n" . map render
  where
    render (LhsProse t) = T.intercalate "\n" (map escapeProse (T.lines t))
    render (LhsCode ls) = T.intercalate "\n" (map bird ls)
    bird l = if T.null l then ">" else "> " <> l
    -- A prose line starting with @>@ would be read as code, and one starting
    -- with @#@ as a CPP line directive; indent both by a space to keep them
    -- prose. (GHC's literate preprocessor is sensitive to column 0.)
    escapeProse l
        | T.isPrefixOf ">" l || T.isPrefixOf "#" l = " " <> l
        | otherwise = l
