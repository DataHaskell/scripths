{-# LANGUAGE OverloadedStrings #-}

{- | Import policy enforcement, structured import errors, and Markdown/script
chunk extraction for @:import@ directives.
-}
module ScriptHs.Import.Policy (
    ImportPolicy (..),
    defaultImportPolicy,
    ImportError (..),
    renderImportError,
    stripLocalMeta,
    checkPolicy,
    stripModuleHeader,
    filterCompilableLines,
) where

import Control.Monad (unless, when)
import Data.Text (Text)
import qualified Data.Text as T

import ScriptHs.Compiled (CellChunk (..), CompileIssue (..), isValidModuleName)
import ScriptHs.Lex (maskLiterals, stripLineComment)
import ScriptHs.Parser (CabalMeta (..), Line (..))
import ScriptHs.Render (Kind (..), Piece (..), lineText, numberedPieces)

-- | Controls what imported modules are allowed to do.
data ImportPolicy = ImportPolicy
    { ipAllowRemote :: Bool
    , ipRequirePin :: Bool
    , ipOffline :: Bool
    , ipRefresh :: Bool
    , ipAllowTH :: Bool
    , ipAllowFFI :: Bool
    , ipAllowCabalMeta :: Bool
    , ipStripLocalPaths :: Bool
    , ipForbiddenImports :: [Text]
    }
    deriving (Show, Eq)

-- | Permissive default for normal scripts and notebooks.
defaultImportPolicy :: ImportPolicy
defaultImportPolicy =
    ImportPolicy
        { ipAllowRemote = True
        , ipRequirePin = False
        , ipOffline = False
        , ipRefresh = False
        , ipAllowTH = True
        , ipAllowFFI = True
        , ipAllowCabalMeta = True
        , ipStripLocalPaths = True
        , ipForbiddenImports = []
        }

-- | Structured error returned when resolving or compiling an @:import@.
data ImportError
    = ImportSyntaxError Text
    | ImportNotFound Text
    | ImportFetchError Text Text
    | ImportHashMismatch
        { ihmOrigin :: Text
        , ihmExpected :: Text
        , ihmActual :: Text
        }
    | ImportCycle [Text]
    | ImportModuleConflict Text Text Text
    | ImportPolicyViolation Text Text
    | ImportCompileError Text [CompileIssue]
    | ImportFragmentNotFound Text Text
    deriving (Show, Eq)

renderImportError :: ImportError -> Text
renderImportError err = case err of
    ImportSyntaxError msg -> "invalid :import directive: " <> msg
    ImportNotFound p -> "imported file not found: " <> p
    ImportFetchError url msg -> "failed to fetch " <> url <> ": " <> msg
    ImportHashMismatch origin expected actual ->
        "sha256 mismatch for "
            <> origin
            <> "\n  expected: sha256:"
            <> expected
            <> "\n  actual:   sha256:"
            <> actual
    ImportCycle cyc ->
        "cyclic :import detected: " <> T.intercalate " -> " cyc
    ImportModuleConflict modName src1 src2 ->
        "module name conflict for "
            <> modName
            <> ": imported from both "
            <> src1
            <> " and "
            <> src2
    ImportPolicyViolation origin reason ->
        "import policy rejected " <> origin <> ": " <> reason
    ImportCompileError origin issues ->
        "imported module "
            <> origin
            <> " is not compilable:\n"
            <> T.unlines
                [ "  line " <> T.pack (show (ciLine i)) <> ": " <> ciReason i
                | i <- issues
                ]
    ImportFragmentNotFound origin frag ->
        "no '-- compile: " <> frag <> "' section found in " <> origin

stripLocalMeta :: CabalMeta -> CabalMeta
stripLocalMeta m =
    m
        { metaPackages = []
        , metaExtraLibDirs = []
        , metaExtraIncludeDirs = []
        , metaGhcOptions = []
        }

{- | Keep only lines belonging to module-compilable pieces (skips demo actions\/IO
binds) and drop trailing dangling comments.
-}
filterCompilableLines :: [(Int, Line)] -> [(Int, Line)]
filterCompilableLines nls =
    dropTrailingComments $
        concat
            [ case p of
                PBlank -> [(i, Blank)]
                PPragma t -> [(i, Pragma t)]
                PImport t -> zip [i ..] (map Import (T.lines t))
                PGhciCommand t | isSetExt t -> [(i, GhciCommand t)]
                PUnit k u
                    | k `elem` [KComment, KDeclaration, KTHSplice] ->
                        zip [i ..] u
                _ -> []
            | (i, p) <- numberedPieces nls
            ]
  where
    dropTrailingComments = reverse . dropWhile (isBlankOrCommentLine . snd) . reverse
    isBlankOrCommentLine Blank = True
    isBlankOrCommentLine (HaskellLine t) = "--" `T.isPrefixOf` T.stripStart t
    isBlankOrCommentLine _ = False
    isSetExt t = case T.words (T.strip t) of
        (cmd : rest)
            | cmd `elem` [":set", ":seti"] ->
                not (null rest) && all ("-X" `T.isPrefixOf`) rest
        _ -> False

{- | Drop a leading @module Foo (...) where@ header if present so we can wrap
the body under @impAs@, replacing header lines with 'Blank' to preserve line
numbers.
-}
stripModuleHeader :: [(Int, Line)] -> [(Int, Line)]
stripModuleHeader [] = []
stripModuleHeader (x@(_, Blank) : rest) = x : stripModuleHeader rest
stripModuleHeader (x@(_, Pragma _) : rest) = x : stripModuleHeader rest
stripModuleHeader (x@(_, HaskellLine t) : rest)
    | "--" `T.isPrefixOf` T.stripStart t = x : stripModuleHeader rest
    | isModuleStart t =
        if hasWhereWord t
            then (fst x, Blank) : rest
            else (fst x, Blank) : dropUntilWhere rest
    | otherwise = x : rest
  where
    isModuleStart l = "module " `T.isPrefixOf` T.stripStart l
    hasWhereWord l =
        let clean = fst (T.breakOn "--" l)
         in "where" `elem` T.words clean
    dropUntilWhere [] = []
    dropUntilWhere ((j, l) : xs) =
        let txt = case l of
                HaskellLine s -> s
                _ -> ""
         in if hasWhereWord txt
                then (j, Blank) : xs
                else (j, Blank) : dropUntilWhere xs
stripModuleHeader xs = xs

checkPolicy ::
    ImportPolicy -> Text -> CabalMeta -> [CellChunk] -> Either ImportError ()
checkPolicy policy origin meta chunks = do
    unless (ipAllowCabalMeta policy || meta == mempty) $
        Left (ImportPolicyViolation origin "contains '-- cabal:' metadata")
    unless (ipAllowTH policy) $ do
        when (any isTHFlag (metaExts meta ++ metaGhcOptions meta)) $
            Left (ImportPolicyViolation origin "TemplateHaskell is forbidden")
        when (any chunkHasTH chunks) $
            Left (ImportPolicyViolation origin "TemplateHaskell is forbidden")
    unless (ipAllowFFI policy) $ do
        when (any isFFIFlag (metaExts meta ++ metaGhcOptions meta)) $
            Left (ImportPolicyViolation origin "ForeignFunctionInterface is forbidden")
        when (any chunkHasFFI chunks) $
            Left (ImportPolicyViolation origin "ForeignFunctionInterface is forbidden")
    case concatMap (chunkForbiddenImports (ipForbiddenImports policy)) chunks of
        (bad : _) -> Left (ImportPolicyViolation origin ("forbidden import: " <> bad))
        [] -> Right ()
  where
    isTHFlag t = "TemplateHaskell" `T.isInfixOf` t || "QuasiQuotes" `T.isInfixOf` t
    isFFIFlag t = "ForeignFunctionInterface" `T.isInfixOf` t || "CApiFFI" `T.isInfixOf` t

    chunkHasTH c = any hasTHPiece (numberedPieces (ccLines c))
    hasTHPiece (_, PPragma t) = isTHFlag t
    hasTHPiece (_, PGhciCommand t) = isTHFlag t
    hasTHPiece (_, PUnit KTHSplice _) = True
    hasTHPiece (_, PUnit _ ls) =
        any (T.isInfixOf "$(" . stripLineComment . maskLiterals . lineText) ls
    hasTHPiece _ = False

    chunkHasFFI c = any hasFFIPiece (numberedPieces (ccLines c))
    hasFFIPiece (_, PPragma t) = isFFIFlag t
    hasFFIPiece (_, PGhciCommand t) = isFFIFlag t
    hasFFIPiece (_, PUnit _ ls) = any (isForeignLine . lineText) ls
    hasFFIPiece _ = False
    isForeignLine t =
        let s = T.stripStart t
         in "foreign import" `T.isPrefixOf` s || "foreign export" `T.isPrefixOf` s

    chunkForbiddenImports forbidden c =
        [ modName
        | (_, PImport imp) <- numberedPieces (ccLines c)
        , Just modName <- [extractImportedModuleName imp]
        , modName `elem` forbidden
        ]

    extractImportedModuleName imp =
        let cleaned = T.intercalate " " (map stripLineComment (T.lines imp))
         in case T.words cleaned of
                ("import" : rest) -> findModName rest
                _ -> Nothing
      where
        findModName ("qualified" : xs) = findModName xs
        findModName ("safe" : xs) = findModName xs
        findModName (t : xs)
            | "\"" `T.isPrefixOf` t = findModName xs
            | otherwise =
                let modTok = T.takeWhile (\ch -> ch /= '(' && ch /= ',') t
                 in if isValidModuleName modTok then Just modTok else Nothing
        findModName [] = Nothing
