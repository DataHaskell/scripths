{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Parsing GHCi @:browse!@ output, simplifying package-qualified types,
filtering exports with regex patterns, ranking search matches, and attaching
Haddock docstrings from local package source files.
-}
module ScriptHs.Discovery.Browse (
    SymbolMatch (..),
    parseBrowseOutput,
    filterBrowseMatches,
    validateMatchPatterns,
    simplifyBrowseType,
    rankMatches,
    suggestImportLine,
    splitCamelTokens,
    splitQualified,
    loadLocalDocs,
    attachDocs,
) where

import Control.Exception (IOException, catch)
import Data.Char (isAlphaNum, isDigit, isLower, isUpper, toLower)
import Data.List (nub, sortBy)
import Data.Maybe (mapMaybe)
import Data.Ord (Down (..), comparing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory (doesFileExist)
import System.FilePath ((</>))

import ScriptHs.Compiled (isValidModuleName)
import ScriptHs.Internal.Regex (compileBrowseRegex, matchBrowseRegex)
import ScriptHs.Project (ResolvedLocalPkg (..))

-- | A single exported symbol discovered from an active package or module.
data SymbolMatch = SymbolMatch
    { smQualifiedName :: Text
    , smName :: Text
    , smModule :: Text
    , smType :: Text
    , smPackage :: Text
    , smVersion :: Maybe Text
    , smOrigin :: Text
    , smImport :: Text
    , smDoc :: Maybe Text
    }
    deriving (Show, Eq)

-- | Parse GHCi @:browse! <Module>@ output into 'SymbolMatch' entries.
parseBrowseOutput :: Text -> Text -> Maybe Text -> Text -> Text -> [SymbolMatch]
parseBrowseOutput modName pkgName mVer origin raw =
    mapMaybe parseDecl (joinContinuations (T.lines raw))
  where
    joinContinuations [] = []
    joinContinuations (l : rest)
        | T.null (T.strip l) || "--" `T.isPrefixOf` T.stripStart l =
            joinContinuations rest
        | otherwise =
            let (conts, rest') = span isContinuation rest
             in T.unwords (T.strip l : map T.strip conts) : joinContinuations rest'

    isContinuation l =
        not (T.null l)
            && (" " `T.isPrefixOf` l || "\t" `T.isPrefixOf` l)
            && not ("--" `T.isPrefixOf` T.stripStart l)

    mkMatch nm ty =
        SymbolMatch
            (modName <> "." <> nm)
            nm
            modName
            ty
            pkgName
            mVer
            origin
            (suggestImportLine modName)
            Nothing

    parseDecl line
        | any
            (`T.isPrefixOf` line)
            ["data ", "newtype ", "type ", "class ", "instance ", "pattern "] =
            fmap (`mkMatch` simplifyBrowseType line) (extractTypeDeclName line)
        | otherwise = case T.breakOn " :: " line of
            (lhs, rhs)
                | not (T.null rhs) ->
                    let cleanName = stripQual (T.strip lhs)
                        ty = simplifyBrowseType (T.strip (T.drop 4 rhs))
                     in if T.null cleanName then Nothing else Just (mkMatch cleanName ty)
            _ -> Nothing

    stripQual t
        | "(" `T.isPrefixOf` t && ")" `T.isSuffixOf` t =
            "(" <> snd (splitQualified (stripPkgPrefix (T.drop 1 (T.dropEnd 1 t)))) <> ")"
        | otherwise = snd (splitQualified (stripPkgPrefix t))

    stripPkgPrefix t = case T.breakOn ":" t of
        (pre, rest)
            | not (T.null rest) && T.any isDigit pre ->
                let after = T.drop 1 rest
                 in case T.breakOn ":" after of
                        (sub, rest2)
                            | not (T.null rest2) && not (T.null sub) && isLower (T.head sub) ->
                                T.drop 1 rest2
                        _ -> after
        _ -> t

    extractTypeDeclName l = case T.words l of
        (_ : nm : _) -> Just (T.takeWhile (\c -> isAlphaNum c || c == '_' || c == '\'') nm)
        _ -> Nothing

-- | Filter @browse@ symbols by symbol name using case-insensitive extended regexes.
filterBrowseMatches :: [Text] -> [SymbolMatch] -> Either Text [SymbolMatch]
filterBrowseMatches rawPats syms = do
    compiled <- mapM compileBrowseRegex (filter (not . T.null . T.strip) rawPats)
    if null compiled
        then Right syms
        else Right (filter (\s -> any (`matchesSym` s) compiled) syms)
  where
    matchesSym re s =
        let nm = smName s
         in matchBrowseRegex re nm
                || maybe False (matchBrowseRegex re) (T.stripPrefix "(" nm >>= T.stripSuffix ")")

validateMatchPatterns :: [Text] -> Either Text ()
validateMatchPatterns = mapM_ compileBrowseRegex . filter (not . T.null . T.strip)

-- | Deterministically rank 'SymbolMatch'es against a name, intent, or type query.
rankMatches :: Text -> [SymbolMatch] -> [SymbolMatch]
rankMatches rawQuery syms =
    let q = T.strip rawQuery
        scored = [(sc, s) | s <- syms, let sc = scoreMatch q s, sc > 0]
     in map snd $
            sortBy
                ( comparing (Down . fst)
                    <> comparing (T.count "." . smModule . snd)
                    <> comparing (smQualifiedName . snd)
                    <> comparing (smModule . snd)
                )
                scored

scoreMatch :: Text -> SymbolMatch -> Int
scoreMatch q s
    | T.null q = 0
    | "->" `T.isInfixOf` q || "::" `T.isInfixOf` q = scoreTypeQuery q s
    | otherwise = nameScore + modScore + docScore + typeTokenScore
  where
    qLower = T.toLower q
    nameLower = T.toLower (smName s)
    qualLower = T.toLower (smQualifiedName s)
    modLower = T.toLower (smModule s)
    tyLower = T.toLower (smType s)
    docLower = maybe "" T.toLower (smDoc s)
    qWords =
        filter
            (not . T.null)
            (T.words (T.map (\c -> if isAlphaNum c then toLower c else ' ') q))
    nameTokens = splitCamelTokens (smName s)
    modTokens = map T.toLower (T.splitOn "." (smModule s))

    nameScore
        | smName s == q || smQualifiedName s == q = 1000
        | nameLower == qLower || qualLower == qLower = 900
        | qLower `T.isPrefixOf` nameLower = 600
        | qLower `T.isInfixOf` nameLower = 400
        | otherwise =
            sum [150 | w <- qWords, w `elem` nameTokens]
                + sum [80 | w <- qWords, w `T.isInfixOf` nameLower]

    modScore
        | qLower `T.isInfixOf` modLower = 180
        | otherwise =
            sum [90 | w <- qWords, w `elem` modTokens || w `T.isInfixOf` modLower]

    docScore = sum [60 | w <- qWords, w `T.isInfixOf` docLower]
    typeTokenScore = sum [30 | w <- qWords, w `T.isInfixOf` tyLower]

scoreTypeQuery :: Text -> SymbolMatch -> Int
scoreTypeQuery q s =
    let qClean = case T.breakOn "::" q of (_, "") -> q; (_, r) -> T.drop 2 r
        qArrows = length (T.splitOn "->" qClean) - 1
        sArrows = length (T.splitOn "->" (smType s)) - 1
        qToks = nub (typeTokens qClean)
        sToks = nub (typeTokens (smType s))
        overlap = length [t | t <- qToks, t `elem` sToks]
     in if overlap == 0 then 0 else overlap * 100 + if qArrows == sArrows then 80 else 0
  where
    typeTokens t =
        filter
            (\w -> not (T.null w) && w `notElem` ["->", "=>", "::"])
            (T.words (T.map (\c -> if c `elem` ("()[]{}," :: String) then ' ' else c) t))

-- | Split camelCase / snake_case identifiers into lowercase tokens.
splitCamelTokens :: Text -> [Text]
splitCamelTokens = filter (not . T.null) . map T.toLower . go . T.unpack
  where
    go [] = []
    go (c : cs)
        | c == '_' || c == '-' || not (isAlphaNum c) = go cs
        | otherwise = let (tok, rest) = spanSameWord (c : cs) in T.pack tok : go rest
    spanSameWord [] = ([], [])
    spanSameWord [x] = ([x], [])
    spanSameWord (x : y : xs)
        | isLower x && isUpper y = ([x], y : xs)
        | not (isAlphaNum y) = ([x], xs)
        | otherwise = let (t, r) = spanSameWord (y : xs) in (x : t, r)

-- | Build a concise qualified import line, e.g. @import qualified Orchard.Batch as B@.
suggestImportLine :: Text -> Text
suggestImportLine modName =
    let lastPart = case reverse (T.splitOn "." modName) of (p : _) -> p; [] -> modName
        alias = maybe "M" (T.singleton . fst) (T.uncons lastPart)
     in "import qualified " <> modName <> " as " <> alias

-- | Split a qualified symbol into @(Just Module, bareName)@ safely (including dotted operators).
splitQualified :: Text -> (Maybe Text, Text)
splitQualified raw = go "" t0
  where
    t0 = T.strip raw
    go modAcc rest = case T.breakOn "." rest of
        (_, "") -> if T.null modAcc then (Nothing, t0) else (Just modAcc, rest)
        (seg, afterDot) ->
            let after = T.drop 1 afterDot
                candidate = if T.null modAcc then seg else modAcc <> "." <> seg
             in if isValidModuleName seg && not (T.null after)
                    then go candidate after
                    else if T.null modAcc then (Nothing, t0) else (Just modAcc, rest)

-- | Strip noisy GHCi @:browse!@ package-qualified type prefixes down to bare names.
simplifyBrowseType :: Text -> Text
simplifyBrowseType = T.pack . go . T.unpack
  where
    go [] = []
    go s@(c : cs)
        | isLower c || isDigit c = case parsePkgQualified s of
            Just (ident, rest) -> ident ++ go rest
            Nothing -> c : go cs
        | otherwise = c : go cs
    parsePkgQualified s = do
        let (pkgPart, afterPkg) = span (\ch -> isAlphaNum ch || ch == '-' || ch == '.' || ch == '_') s
        ':' : afterColon0 <- Just afterPkg
        let afterColon = case afterColon0 of
                (c0 : _)
                    | isLower c0 ->
                        let (_, afterSub) = span (\ch -> isAlphaNum ch || ch == '-' || ch == '_') afterColon0
                         in case afterSub of (':' : restSub) -> restSub; _ -> afterColon0
                _ -> afterColon0
        if hasVersionSegment pkgPart
            then do
                let (modAndIdent, rest) =
                        span (\ch -> isAlphaNum ch || ch == '.' || ch == '_' || ch == '\'') afterColon
                case reverse (splitDots modAndIdent) of
                    (ident : (m0 : _) : _) | not (null ident) && isUpper m0 -> Just (ident, rest)
                    _ -> Nothing
            else Nothing
    hasVersionSegment p = case break (== '-') p of (_, '-' : r) -> any isDigit r; _ -> False
    splitDots [] = [""]
    splitDots ('.' : xs) = "" : splitDots xs
    splitDots (x : xs) = case splitDots xs of (w : ws) -> (x : w) : ws; [] -> [[x]]

-- | Scan local package source files for simple Haddock comments (@-- | ...@).
loadLocalDocs :: [ResolvedLocalPkg] -> IO [(Text, Text)]
loadLocalDocs = fmap concat . mapM loadPkg
  where
    loadPkg p = concat <$> mapM (loadMod p) (rlpExposedModules p)
    loadMod p modName = do
        let relPath = T.unpack (T.replace "." "/" modName) ++ ".hs"
        existing <- firstExisting [rlpDir p </> sd </> relPath | sd <- rlpSourceDirs p]
        case existing of
            Nothing -> pure []
            Just fp -> do
                src <- TIO.readFile fp `catch` (\(_ :: IOException) -> pure "")
                pure (extractHaddockComments modName src)
    firstExisting [] = pure Nothing
    firstExisting (f : fs) = do
        ex <- doesFileExist f
        if ex then pure (Just f) else firstExisting fs

extractHaddockComments :: Text -> Text -> [(Text, Text)]
extractHaddockComments modName src = go [] (T.lines src)
  where
    go _ [] = []
    go docAcc (l : ls)
        | Just d <- T.stripPrefix "-- |" (T.stripStart l) =
            go (docAcc ++ [T.strip d]) ls
        | not (null docAcc) && "--" `T.isPrefixOf` T.stripStart l =
            go (docAcc ++ [T.strip (T.drop 2 (T.stripStart l))]) ls
        | not (null docAcc) && T.null (T.strip l) = go docAcc ls
        | not (null docAcc) =
            let sym = T.takeWhile (\c -> isAlphaNum c || c == '_' || c == '\'') (T.stripStart l)
             in if T.null sym
                    then go [] ls
                    else (modName <> "." <> sym, T.unwords docAcc) : go [] ls
        | otherwise = go [] ls

attachDocs :: [(Text, Text)] -> [SymbolMatch] -> [SymbolMatch]
attachDocs docs = map (\s -> s{smDoc = lookup (smQualifiedName s) docs})
