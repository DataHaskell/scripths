{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Static module imports (@:import <path-or-url>[#Fragment] as Mod [sha256:<hex>]@)
for scripts and Markdown notebooks.

Imported files are parsed, checked against an 'ImportPolicy', rendered as real
Haskell modules via "ScriptHs.Compiled", and their @-- cabal:@ metadata is merged
into the importing script's throwaway Cabal project.
-}
module ScriptHs.Import (
    ImportSource (..),
    ImportSpec (..),
    ImportPolicy (..),
    defaultImportPolicy,
    ImportError (..),
    renderImportError,
    ResolvedModule (..),
    Fetcher,
    curlFetcher,
    parseImportDirective,
    extractImports,
    extractImportsNumbered,
    resolveImports,
    resolveImportsWithCache,
    extractMarkdownChunks,
    sha256Hex,
    moduleToFilePath,
) where

import Control.Monad (when)
import Data.Char (isHexDigit, toLower)
import qualified Data.Foldable as F
import Data.List (nub)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory (
    canonicalizePath,
    createDirectoryIfMissing,
    doesFileExist,
    getCurrentDirectory,
    makeAbsolute,
 )
import System.Exit (ExitCode (..))
import System.FilePath (
    isRelative,
    normalise,
    takeDirectory,
    takeExtension,
    (</>),
 )
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)

import ScriptHs.Compiled (
    CellChunk (..),
    checkCompilable,
    isValidModuleName,
    renderCompiledModule,
 )
import ScriptHs.Import.Policy (
    ImportError (..),
    ImportPolicy (..),
    checkPolicy,
    defaultImportPolicy,
    filterCompilableLines,
    renderImportError,
    stripLocalMeta,
    stripModuleHeader,
 )
import ScriptHs.Internal.Sha256 (sha256Hex)
import ScriptHs.Markdown (Segment (..), isHaskell, parseMarkdown)
import ScriptHs.Parser (
    CabalMeta (..),
    CompileDirective (..),
    Line (..),
    ScriptFile (..),
    mergeMetas,
    parseScriptNumbered,
 )
import ScriptHs.Paths (getImportCacheDir, writeFileAtomic)

-- | Where an imported module comes from.
data ImportSource
    = ImportLocal FilePath (Maybe Text)
    | ImportRemote Text (Maybe Text)
    deriving (Show, Eq)

-- | A parsed @:import <source> as <Mod> [sha256:<hex>]@ directive.
data ImportSpec = ImportSpec
    { impSource :: ImportSource
    , impAs :: Text
    , impHash :: Maybe Text
    }
    deriving (Show, Eq)

-- | A resolved, compiled-module-ready import.
data ResolvedModule = ResolvedModule
    { rmName :: Text
    , rmSource :: Text
    , rmMeta :: CabalMeta
    , rmHash :: Text
    , rmOrigin :: Text
    }
    deriving (Show, Eq)

-- | A fetched local or remote source file before module extraction.
data LoadedSource = LoadedSource
    { lsOrigin :: Text
    , lsIsRemote :: Bool
    , lsNextBase :: Either FilePath Text
    , lsFragment :: Maybe Text
    , lsRawText :: Text
    , lsDigest :: Text
    }

-- | Fetch remote URL contents as UTF-8 'Text'.
type Fetcher = Text -> IO (Either Text Text)

-- | Default remote fetcher using @curl -fsSL@ with bounded connect/total timeouts.
curlFetcher :: Fetcher
curlFetcher url = do
    (code, out, err) <-
        readProcessWithExitCode
            "curl"
            ["-fsSL", "--connect-timeout", "15", "--max-time", "60", T.unpack url]
            ""
    case code of
        ExitSuccess -> pure (Right (T.pack out))
        ExitFailure c ->
            let detail = if null err then "exit code " ++ show c else err
             in pure (Left (T.pack detail))

{- | Parse a @:import@ directive line. Returns 'Nothing' for non-@:import@ lines,
@Just (Left err)@ for malformed directives, and @Just (Right spec)@ for valid ones.
-}
parseImportDirective :: Text -> Maybe (Either Text ImportSpec)
parseImportDirective line =
    let stripped = T.strip line
     in if stripped == ":import"
            then
                Just (Left "expected ':import <path-or-url> as <ModuleName> [sha256:<hex>]'")
            else case T.stripPrefix ":import " stripped of
                Nothing -> Nothing
                Just rest -> Just (parseImportArgs (T.words rest))

parseImportArgs :: [Text] -> Either Text ImportSpec
parseImportArgs toks = case toks of
    [target, "as", modName] -> buildSpec target modName Nothing
    [target, "as", modName, hashTok] -> parseSha256Token hashTok >>= buildSpec target modName . Just
    _ -> Left "expected ':import <path-or-url> as <ModuleName> [sha256:<hex>]'"
  where
    buildSpec target modName mHash
        | not (isValidModuleName modName) = Left ("invalid module name: " <> modName)
        | T.null baseTarget = Left "empty import path or URL"
        | otherwise =
            Right
                ImportSpec
                    { impSource =
                        if isRemoteUrl baseTarget
                            then ImportRemote baseTarget mFrag
                            else ImportLocal (T.unpack baseTarget) mFrag
                    , impAs = modName
                    , impHash = mHash
                    }
      where
        (baseTarget, mFrag) = splitFragment target

splitFragment :: Text -> (Text, Maybe Text)
splitFragment t = case T.breakOn "#" t of
    (base, rest)
        | T.null rest -> (base, Nothing)
        | otherwise ->
            let frag = T.drop 1 rest
             in if T.null frag then (base, Nothing) else (base, Just frag)

isRemoteUrl :: Text -> Bool
isRemoteUrl t = "https://" `T.isPrefixOf` t || "http://" `T.isPrefixOf` t

parseSha256Token :: Text -> Either Text Text
parseSha256Token tok = case T.stripPrefix "sha256:" tok of
    Nothing -> Left ("expected sha256:<hex>, got: " <> tok)
    Just hex
        | T.length hex == 64 && T.all isHexDigit hex -> Right (T.map toLower hex)
        | otherwise -> Left ("invalid sha256 digest (expected 64 hex chars): " <> tok)

-- | Extract @:import@ directives, replacing each with @import qualified <Mod>@.
extractImports :: [Line] -> Either Text ([ImportSpec], [Line])
extractImports ls = do
    (specs, numbered) <- extractImportsNumbered (zip [1 ..] ls)
    pure (specs, map snd numbered)

-- | Line-number-preserving version of 'extractImports'.
extractImportsNumbered ::
    [(Int, Line)] -> Either Text ([ImportSpec], [(Int, Line)])
extractImportsNumbered = go [] []
  where
    go specs acc [] = Right (reverse specs, reverse acc)
    go specs acc ((i, GhciCommand cmd) : rest) = case parseImportDirective cmd of
        Nothing -> go specs ((i, GhciCommand cmd) : acc) rest
        Just (Left err) -> Left ("line " <> T.pack (show i) <> ": " <> err)
        Just (Right spec) ->
            go (spec : specs) ((i, Import ("import qualified " <> impAs spec)) : acc) rest
    go specs acc (x : rest) = go specs (x : acc) rest

-- | Convert a module name like @Data.Foo@ to @Data\/Foo.hs@.
moduleToFilePath :: Text -> FilePath
moduleToFilePath modName = case map T.unpack (T.splitOn "." modName) of
    [] -> ".hs"
    (p : ps) -> F.foldl' (</>) p ps ++ ".hs"

resolveImports ::
    ImportPolicy ->
    Fetcher ->
    FilePath ->
    [ImportSpec] ->
    IO (Either ImportError [ResolvedModule])
resolveImports policy fetcher baseDir specs = do
    cacheBase <- getImportCacheDir
    resolveImportsWithCache cacheBase policy fetcher baseDir specs

-- | Like 'resolveImports', with an explicit cache directory (for tests).
resolveImportsWithCache ::
    FilePath ->
    ImportPolicy ->
    Fetcher ->
    FilePath ->
    [ImportSpec] ->
    IO (Either ImportError [ResolvedModule])
resolveImportsWithCache cacheDir policy fetcher baseDir specs =
    fmap (fmap reverse) (go [] [] (Left baseDir) specs)
  where
    go _ acc _ [] = pure (Right acc)
    go stack acc base (spec : rest) = do
        res <- resolveOne stack acc base spec
        case res of
            Left err -> pure (Left err)
            Right acc' -> go stack acc' base rest

    resolveOne stack acc base spec = do
        srcRes <- loadSource cacheDir policy fetcher base spec
        case srcRes of
            Left err -> pure (Left err)
            Right src -> do
                let key = lsOrigin src <> maybe "" ("#" <>) (lsFragment src)
                if key `elem` stack
                    then pure (Left (ImportCycle (reverse (key : stack))))
                    else case findModule (impAs spec) acc of
                        Just existing
                            | rmOrigin existing == key && rmHash existing == lsDigest src ->
                                pure (Right acc)
                            | otherwise ->
                                pure (Left (ImportModuleConflict (impAs spec) (rmOrigin existing) key))
                        Nothing -> resolveLoaded stack acc spec key src

    resolveLoaded stack acc spec key src = do
        extracted <- extractModuleContent src
        case extracted of
            Left err -> pure (Left err)
            Right (rawMeta, nestedSpecs, chunks) -> do
                let effectiveMeta =
                        if lsIsRemote src && ipStripLocalPaths policy
                            then stripLocalMeta rawMeta
                            else rawMeta
                case checkPolicy policy (lsOrigin src) effectiveMeta chunks of
                    Left err -> pure (Left err)
                    Right () -> do
                        nestedRes <- go (key : stack) acc (lsNextBase src) nestedSpecs
                        case nestedRes of
                            Left err -> pure (Left err)
                            Right acc' -> do
                                let exts = nub ("OverloadedStrings" : metaExts effectiveMeta)
                                    rendered = renderCompiledModule (impAs spec) exts [] chunks
                                    rm = ResolvedModule (impAs spec) rendered effectiveMeta (lsDigest src) key
                                pure (Right (rm : acc'))

    findModule name = F.foldl' (\m r -> if rmName r == name then Just r else m) Nothing

loadSource ::
    FilePath ->
    ImportPolicy ->
    Fetcher ->
    Either FilePath Text ->
    ImportSpec ->
    IO (Either ImportError LoadedSource)
loadSource cacheDir policy fetcher base spec = case impSource spec of
    ImportLocal relPath mFrag -> case base of
        Left dir -> loadLocalFile dir relPath mFrag (impHash spec)
        Right baseUrl ->
            loadRemote
                cacheDir
                policy
                fetcher
                (resolveRelativeUrl baseUrl (T.pack relPath))
                mFrag
                (impHash spec)
    ImportRemote url mFrag -> loadRemote cacheDir policy fetcher url mFrag (impHash spec)

loadLocalFile ::
    FilePath ->
    FilePath ->
    Maybe Text ->
    Maybe Text ->
    IO (Either ImportError LoadedSource)
loadLocalFile dir relPath mFrag mHash = do
    absPath0 <- makeAbsolute (dir </> relPath)
    exists <- doesFileExist absPath0
    if not exists
        then do
            absDir <- makeAbsolute dir
            cwd <- getCurrentDirectory
            let hint
                    | isRelative relPath && normalise absDir /= normalise cwd =
                        " (note: relative :import paths resolve against the script's directory "
                            <> T.pack absDir
                            <> ", not the current working directory)"
                    | otherwise = ""
            pure (Left (ImportNotFound (T.pack absPath0 <> hint)))
        else do
            absPath <- canonicalizePath absPath0
            raw <- TIO.readFile absPath
            let digest = sha256Hex raw
            pure $ case verifyHash (T.pack absPath) mHash digest of
                Left err -> Left err
                Right () ->
                    Right
                        ( LoadedSource
                            (T.pack absPath)
                            False
                            (Left (takeDirectory absPath))
                            mFrag
                            raw
                            digest
                        )

loadRemote ::
    FilePath ->
    ImportPolicy ->
    Fetcher ->
    Text ->
    Maybe Text ->
    Maybe Text ->
    IO (Either ImportError LoadedSource)
loadRemote cacheDir policy fetcher url mFrag mHash
    | not (ipAllowRemote policy) =
        pure (Left (ImportPolicyViolation url "remote imports are disabled"))
    | ipRequirePin policy && isNothing mHash =
        pure
            ( Left
                (ImportPolicyViolation url "remote import requires a sha256: pin (--frozen)")
            )
    | otherwise = case mHash of
        Just expectedHex -> loadPinnedRemote cacheDir policy fetcher url mFrag expectedHex
        Nothing
            | ipOffline policy ->
                pure
                    ( Left
                        (ImportFetchError url "offline mode: unpinned remote import requires network")
                    )
            | otherwise -> do
                hPutStrLn
                    stderr
                    ( "scripths: warning: unpinned remote import "
                        ++ T.unpack url
                        ++ " (pin with sha256:<hex> for reproducibility)"
                    )
                fetched <- fetcher url
                pure $ case fetched of
                    Left err -> Left (ImportFetchError url err)
                    Right raw ->
                        Right (LoadedSource url True (Right (urlBase url)) mFrag raw (sha256Hex raw))

loadPinnedRemote ::
    FilePath ->
    ImportPolicy ->
    Fetcher ->
    Text ->
    Maybe Text ->
    Text ->
    IO (Either ImportError LoadedSource)
loadPinnedRemote cacheDir policy fetcher url mFrag expectedHex = do
    let shaDir = cacheDir </> "sha256"
        cachePath = shaDir </> T.unpack expectedHex
    cached <- doesFileExist cachePath
    if cached && not (ipRefresh policy)
        then do
            raw <- TIO.readFile cachePath
            let digest = sha256Hex raw
            pure $ case verifyHash url (Just expectedHex) digest of
                Left err -> Left err
                Right () -> Right (LoadedSource url True (Right (urlBase url)) mFrag raw digest)
        else
            if ipOffline policy
                then
                    pure (Left (ImportFetchError url "offline mode: pinned import not in cache"))
                else do
                    fetched <- fetcher url
                    case fetched of
                        Left err -> pure (Left (ImportFetchError url err))
                        Right raw -> do
                            let digest = sha256Hex raw
                            case verifyHash url (Just expectedHex) digest of
                                Left err -> pure (Left err)
                                Right () -> do
                                    createDirectoryIfMissing True shaDir
                                    writeFileAtomic cachePath raw
                                    pure (Right (LoadedSource url True (Right (urlBase url)) mFrag raw digest))

verifyHash :: Text -> Maybe Text -> Text -> Either ImportError ()
verifyHash _ Nothing _ = Right ()
verifyHash origin (Just expected) actual
    | expected == actual = Right ()
    | otherwise = Left (ImportHashMismatch origin expected actual)

urlBase :: Text -> Text
urlBase url =
    let withoutQuery = fst (T.breakOn "?" (fst (T.breakOn "#" url)))
        (prefix, _) = T.breakOnEnd "/" withoutQuery
     in if T.null prefix then withoutQuery <> "/" else prefix

resolveRelativeUrl :: Text -> Text -> Text
resolveRelativeUrl baseUrl rel
    | isRemoteUrl rel = rel
    | "/" `T.isPrefixOf` rel = urlOrigin baseUrl <> rel
    | otherwise =
        let origin = urlOrigin baseUrl
            basePath = T.drop (T.length origin) (urlBase baseUrl)
            baseSegs = filter (not . T.null) (T.splitOn "/" basePath)
            merged = normalizeSegs (baseSegs ++ T.splitOn "/" rel)
         in origin <> "/" <> T.intercalate "/" merged
  where
    urlOrigin u = case T.breakOn "://" u of
        (scheme, rest)
            | not (T.null rest) -> scheme <> "://" <> T.takeWhile (/= '/') (T.drop 3 rest)
        _ -> ""
    normalizeSegs = reverse . F.foldl' step []
    step acc "." = acc
    step acc "" = acc
    step (_ : xs) ".." = xs
    step [] ".." = []
    step acc seg = seg : acc

extractModuleContent ::
    LoadedSource -> IO (Either ImportError (CabalMeta, [ImportSpec], [CellChunk]))
extractModuleContent src
    | isMarkdownPath (lsOrigin src) =
        case extractMarkdownChunks (lsOrigin src) (lsFragment src) (lsRawText src) of
            Left err -> pure (Left err)
            Right (meta, nestedSpecs, chunks) -> do
                meta' <- absolutizeMetaPackages (lsIsRemote src) (lsNextBase src) meta
                pure (Right (meta', nestedSpecs, chunks))
    | otherwise = case lsFragment src of
        Just frag -> pure (Left (ImportFragmentNotFound (lsOrigin src) frag))
        Nothing -> do
            let (sf, numbered0) = parseScriptNumbered (lsRawText src)
                numbered1 = stripModuleHeader numbered0
            case extractImportsNumbered numbered1 of
                Left err -> pure (Left (ImportSyntaxError (lsOrigin src <> ": " <> err)))
                Right (nestedSpecs, numbered2) -> case checkCompilable numbered2 of
                    issues@(_ : _) -> pure (Left (ImportCompileError (lsOrigin src) issues))
                    [] -> do
                        meta' <-
                            absolutizeMetaPackages (lsIsRemote src) (lsNextBase src) (scriptMeta sf)
                        pure (Right (meta', nestedSpecs, [CellChunk (lsOrigin src) numbered2]))

isMarkdownPath :: Text -> Bool
isMarkdownPath p = map toLower (takeExtension (T.unpack p)) `elem` [".md", ".markdown"]

extractMarkdownChunks ::
    Text ->
    Maybe Text ->
    Text ->
    Either ImportError (CabalMeta, [ImportSpec], [CellChunk])
extractMarkdownChunks origin mFrag rawText = do
    let segs = parseMarkdown rawText
        hsBlocks =
            [ (idx, parseScriptNumbered code)
            | (idx, CodeBlock lang code _) <- zip [(1 :: Int) ..] segs
            , isHaskell lang
            ]
        hasAnyCompile = any (isJust . scriptCompile . fst . snd) hsBlocks
        selected = case mFrag of
            Just frag ->
                [b | b@(_, (sf, _)) <- hsBlocks, scriptCompile sf == Just (CompileNamed frag)]
            Nothing
                | hasAnyCompile -> [b | b@(_, (sf, _)) <- hsBlocks, isJust (scriptCompile sf)]
                | otherwise -> hsBlocks
        metaOnlyBlocks = [scriptMeta sf | (_, (sf, ls)) <- hsBlocks, all (isBlankOrComment . snd) ls]
    when (isJust mFrag && null selected) $
        Left (ImportFragmentNotFound origin (fromMaybe "" mFrag))
    let metas = mergeMetas (metaOnlyBlocks ++ [scriptMeta sf | (_, (sf, _)) <- selected])
    results <- mapM (processBlock (isJust mFrag || hasAnyCompile)) selected
    pure (metas, concatMap fst results, map snd results)
  where
    processBlock strictCompilable (idx, (_, numbered0)) = do
        (specs, numbered2) <-
            either
                (Left . ImportSyntaxError)
                Right
                (extractImportsNumbered (stripModuleHeader numbered0))
        let numbered3 = if strictCompilable then numbered2 else filterCompilableLines numbered2
        when strictCompilable $ case checkCompilable numbered3 of
            issues@(_ : _) -> Left (ImportCompileError origin issues)
            [] -> Right ()
        pure (specs, CellChunk (origin <> "#cell-" <> T.pack (show idx)) numbered3)
    isBlankOrComment Blank = True
    isBlankOrComment (HaskellLine t) = "--" `T.isPrefixOf` T.stripStart t
    isBlankOrComment _ = False

absolutizeMetaPackages ::
    Bool -> Either FilePath Text -> CabalMeta -> IO CabalMeta
absolutizeMetaPackages True _ meta = pure meta
absolutizeMetaPackages False (Left dir) meta = do
    absPkgs <-
        mapM (fmap T.pack . makeAbsolute . (dir </>) . T.unpack) (metaPackages meta)
    pure meta{metaPackages = absPkgs}
absolutizeMetaPackages False (Right _) meta = pure meta
