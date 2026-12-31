{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Static module imports (@:import <path-or-url>[#Fragment] as Mod [sha256:<hex>]@)
for scripts and Markdown notebooks.

Imported files are parsed, checked against an 'ImportPolicy', rendered as real
Haskell modules via "ScriptHs.Compiled", and their @-- cabal:@ metadata is merged
into the importing script's throwaway Cabal project. Remote imports can be pinned
to a @sha256:@ content hash and cached under @~\/.scripths\/cache\/sha256\/@.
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

import Control.Exception (IOException, catch, onException)
import Control.Monad (unless, when)
import Data.Bits (Bits (..))
import Data.Char (isHexDigit, ord, toLower)
import qualified Data.Foldable as F
import Data.List (nub)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Word (Word32, Word64, Word8)
import GHC.Clock (getMonotonicTimeNSec)
import Numeric (showHex)
import System.CPUTime (getCPUTime)
import System.Directory (
    canonicalizePath,
    createDirectoryIfMissing,
    doesFileExist,
    getCurrentDirectory,
    getHomeDirectory,
    getTemporaryDirectory,
    makeAbsolute,
    removeFile,
    renameFile,
 )
import System.Environment (lookupEnv)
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
    CompileIssue (..),
    checkCompilable,
    isValidModuleName,
    renderCompiledModule,
 )
import ScriptHs.Lex (maskLiterals, stripLineComment)
import ScriptHs.Markdown (Segment (..), parseMarkdown)
import ScriptHs.Parser (
    CabalMeta (..),
    CompileDirective (..),
    Line (..),
    ScriptFile (..),
    mergeMetas,
    parseScriptNumbered,
 )
import ScriptHs.Render (Kind (..), Piece (..), lineText, numberedPieces)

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
    -- ^ Expected lowercase 64-char SHA-256 hex digest, if pinned.
    }
    deriving (Show, Eq)

-- | Controls what imported modules are allowed to do.
data ImportPolicy = ImportPolicy
    { ipAllowRemote :: Bool
    -- ^ Allow @http:\/\/@ \/ @https:\/\/@ imports.
    , ipRequirePin :: Bool
    -- ^ Require @sha256:@ pins on all remote imports (@--frozen@).
    , ipOffline :: Bool
    -- ^ Never hit the network; pinned remote imports must already be cached.
    , ipRefresh :: Bool
    -- ^ Ignore the cache and re-fetch remote imports.
    , ipAllowTH :: Bool
    -- ^ Allow Template Haskell in imported modules.
    , ipAllowFFI :: Bool
    -- ^ Allow ForeignFunctionInterface in imported modules.
    , ipAllowCabalMeta :: Bool
    -- ^ Allow @-- cabal:@ metadata in imported modules.
    , ipStripLocalPaths :: Bool
    -- ^ Strip local filesystem paths (@packages:@, @extra-lib-dirs:@, etc.) from remote imports.
    , ipForbiddenImports :: [Text]
    -- ^ Module names that imported code may not import (e.g. @System.IO.Unsafe@).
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

-- | A resolved, compiled-module-ready import.
data ResolvedModule = ResolvedModule
    { rmName :: Text
    , rmSource :: Text
    , rmMeta :: CabalMeta
    , rmHash :: Text
    , rmOrigin :: Text
    }
    deriving (Show, Eq)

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

{- | Parse a @:import@ directive line. Returns 'Nothing' for lines that do not
begin with @:import@, @Just (Left err)@ for malformed @:import@ lines, and
@Just (Right spec)@ for valid ones.

Grammar:

@
:import <path-or-url>[#<Fragment>] as <ModuleName> [sha256:<64-hex-chars>]
@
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
    [target, "as", modName, hashTok] -> do
        h <- parseSha256Token hashTok
        buildSpec target modName (Just h)
    _ ->
        Left "expected ':import <path-or-url> as <ModuleName> [sha256:<hex>]'"
  where
    buildSpec target modName mHash
        | not (isValidModuleName modName) =
            Left ("invalid module name: " <> modName)
        | T.null baseTarget =
            Left "empty import path or URL"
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

{- | Extract all @:import@ directives from a line stream, replacing each one with
@import qualified <Mod>@ so the script body can reference it directly.
-}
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
    go specs acc ((i, GhciCommand cmd) : rest) =
        case parseImportDirective cmd of
            Nothing -> go specs ((i, GhciCommand cmd) : acc) rest
            Just (Left err) -> Left ("line " <> T.pack (show i) <> ": " <> err)
            Just (Right spec) ->
                go (spec : specs) ((i, Import ("import qualified " <> impAs spec)) : acc) rest
    go specs acc (x : rest) = go specs (x : acc) rest

-- | Convert a module name like @Data.Foo@ to @Data\/Foo.hs@ (platform-native separator).
moduleToFilePath :: Text -> FilePath
moduleToFilePath modName =
    case map T.unpack (T.splitOn "." modName) of
        [] -> ".hs"
        (p : ps) -> F.foldl' (</>) p ps ++ ".hs"

{- | Resolve a list of 'ImportSpec's relative to @baseDir@, using
@SCRIPTHS_HOME\/cache@, @$XDG_CACHE_HOME\/scripths\/cache@, @~\/.scripths\/cache@,
or @$TMPDIR\/scripths\/cache@ for pinned remote imports.
-}
resolveImports ::
    ImportPolicy ->
    Fetcher ->
    FilePath ->
    [ImportSpec] ->
    IO (Either ImportError [ResolvedModule])
resolveImports policy fetcher baseDir specs = do
    cacheBase <- getImportCacheDir
    resolveImportsWithCache cacheBase policy fetcher baseDir specs

getImportCacheDir :: IO FilePath
getImportCacheDir = do
    mOverride <- lookupEnv "SCRIPTHS_HOME"
    case mOverride of
        Just d | not (null d) -> ensureWritableOrTmp (d </> "cache")
        _ -> do
            mXdg <- lookupEnv "XDG_CACHE_HOME"
            case mXdg of
                Just d | not (null d) -> ensureWritableOrTmp (d </> "scripths" </> "cache")
                _ -> do
                    mHome <-
                        (Just <$> getHomeDirectory) `catch` (\(_ :: IOException) -> pure Nothing)
                    case mHome of
                        Just h -> ensureWritableOrTmp (h </> ".scripths" </> "cache")
                        Nothing -> fallbackTmp
  where
    ensureWritableOrTmp dir =
        (createDirectoryIfMissing True dir >> pure dir)
            `catch` (\(_ :: IOException) -> fallbackTmp)
    fallbackTmp = do
        tmp <- getTemporaryDirectory
        let d = tmp </> "scripths" </> "cache"
        createDirectoryIfMissing True d
        pure d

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
    -- Either local directory or remote URL base
    go ::
        [Text] ->
        [ResolvedModule] ->
        Either FilePath Text ->
        [ImportSpec] ->
        IO (Either ImportError [ResolvedModule])
    go _ acc _ [] = pure (Right acc)
    go stack acc base (spec : rest) = do
        res <- resolveOne stack acc base spec
        case res of
            Left err -> pure (Left err)
            Right acc' -> go stack acc' base rest

    resolveOne ::
        [Text] ->
        [ResolvedModule] ->
        Either FilePath Text ->
        ImportSpec ->
        IO (Either ImportError [ResolvedModule])
    resolveOne stack acc base spec = do
        srcRes <- loadSource cacheDir policy fetcher base spec
        case srcRes of
            Left err -> pure (Left err)
            Right (origin, isRemote, nextBase, mFrag, rawText, digest) -> do
                let key = origin <> maybe "" ("#" <>) mFrag
                if key `elem` stack
                    then pure (Left (ImportCycle (reverse (key : stack))))
                    else case findModule (impAs spec) acc of
                        Just existing
                            | rmOrigin existing == key && rmHash existing == digest ->
                                pure (Right acc)
                            | otherwise ->
                                pure (Left (ImportModuleConflict (impAs spec) (rmOrigin existing) key))
                        Nothing -> do
                            extracted <- extractModuleContent origin isRemote nextBase mFrag rawText
                            case extracted of
                                Left err -> pure (Left err)
                                Right (rawMeta, nestedSpecs, chunks) -> do
                                    let effectiveMeta =
                                            if isRemote && ipStripLocalPaths policy
                                                then stripLocalMeta rawMeta
                                                else rawMeta
                                    case checkPolicy policy origin effectiveMeta chunks of
                                        Left err -> pure (Left err)
                                        Right () -> do
                                            nestedRes <- go (key : stack) acc nextBase nestedSpecs
                                            case nestedRes of
                                                Left err -> pure (Left err)
                                                Right acc' -> do
                                                    let exts = nub ("OverloadedStrings" : metaExts effectiveMeta)
                                                        rendered =
                                                            renderCompiledModule
                                                                (impAs spec)
                                                                exts
                                                                []
                                                                chunks
                                                        rm =
                                                            ResolvedModule
                                                                { rmName = impAs spec
                                                                , rmSource = rendered
                                                                , rmMeta = effectiveMeta
                                                                , rmHash = digest
                                                                , rmOrigin = key
                                                                }
                                                    pure (Right (rm : acc'))

    findModule name = F.foldl' (\m r -> if rmName r == name then Just r else m) Nothing

stripLocalMeta :: CabalMeta -> CabalMeta
stripLocalMeta m =
    m
        { metaPackages = []
        , metaExtraLibDirs = []
        , metaExtraIncludeDirs = []
        , metaGhcOptions = []
        }

loadSource ::
    FilePath ->
    ImportPolicy ->
    Fetcher ->
    Either FilePath Text ->
    ImportSpec ->
    IO
        (Either ImportError (Text, Bool, Either FilePath Text, Maybe Text, Text, Text))
loadSource cacheDir policy fetcher base spec = case impSource spec of
    ImportLocal relPath mFrag -> case base of
        Left dir -> do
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
                    case verifyHash (T.pack absPath) (impHash spec) digest of
                        Left err -> pure (Left err)
                        Right () ->
                            pure
                                (Right (T.pack absPath, False, Left (takeDirectory absPath), mFrag, raw, digest))
        Right baseUrl ->
            let resolvedUrl = resolveRelativeUrl baseUrl (T.pack relPath)
             in loadRemote cacheDir policy fetcher resolvedUrl mFrag (impHash spec)
    ImportRemote url mFrag ->
        loadRemote cacheDir policy fetcher url mFrag (impHash spec)

loadRemote ::
    FilePath ->
    ImportPolicy ->
    Fetcher ->
    Text ->
    Maybe Text ->
    Maybe Text ->
    IO
        (Either ImportError (Text, Bool, Either FilePath Text, Maybe Text, Text, Text))
loadRemote cacheDir policy fetcher url mFrag mHash
    | not (ipAllowRemote policy) =
        pure (Left (ImportPolicyViolation url "remote imports are disabled"))
    | ipRequirePin policy && isNothing mHash =
        pure
            ( Left
                (ImportPolicyViolation url "remote import requires a sha256: pin (--frozen)")
            )
    | otherwise = case mHash of
        Just expectedHex -> do
            let shaDir = cacheDir </> "sha256"
                cachePath = shaDir </> T.unpack expectedHex
            cached <- doesFileExist cachePath
            if cached && not (ipRefresh policy)
                then do
                    raw <- TIO.readFile cachePath
                    let digest = sha256Hex raw
                    case verifyHash url (Just expectedHex) digest of
                        Left err -> pure (Left err)
                        Right () ->
                            pure (Right (url, True, Right (urlBase url), mFrag, raw, digest))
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
                                            writeCacheAtomic cachePath raw
                                            pure (Right (url, True, Right (urlBase url), mFrag, raw, digest))
        Nothing ->
            if ipOffline policy
                then
                    pure
                        ( Left
                            (ImportFetchError url "offline mode: unpinned remote import requires network")
                        )
                else do
                    hPutStrLn
                        stderr
                        ( "scripths: warning: unpinned remote import "
                            ++ T.unpack url
                            ++ " (pin with sha256:<hex> for reproducibility)"
                        )
                    fetched <- fetcher url
                    case fetched of
                        Left err -> pure (Left (ImportFetchError url err))
                        Right raw -> do
                            let digest = sha256Hex raw
                            pure (Right (url, True, Right (urlBase url), mFrag, raw, digest))

verifyHash :: Text -> Maybe Text -> Text -> Either ImportError ()
verifyHash _ Nothing _ = Right ()
verifyHash origin (Just expected) actual
    | expected == actual = Right ()
    | otherwise = Left (ImportHashMismatch origin expected actual)

writeCacheAtomic :: FilePath -> Text -> IO ()
writeCacheAtomic path content = do
    t1 <- getMonotonicTimeNSec
    t2 <- getCPUTime
    let tmp = path ++ ".tmp-" ++ show t1 ++ "-" ++ show t2
    (TIO.writeFile tmp content >> renameFile tmp path)
        `onException` (removeFile tmp `catch` (\(_ :: IOException) -> pure ()))

urlBase :: Text -> Text
urlBase url =
    let withoutQuery = fst (T.breakOn "?" (fst (T.breakOn "#" url)))
        (prefix, _) = T.breakOnEnd "/" withoutQuery
     in if T.null prefix then withoutQuery <> "/" else prefix

resolveRelativeUrl :: Text -> Text -> Text
resolveRelativeUrl baseUrl rel
    | "https://" `T.isPrefixOf` rel || "http://" `T.isPrefixOf` rel = rel
    | "/" `T.isPrefixOf` rel = urlOrigin baseUrl <> rel
    | otherwise =
        let origin = urlOrigin baseUrl
            basePath = T.drop (T.length origin) (urlBase baseUrl)
            baseSegs = filter (not . T.null) (T.splitOn "/" basePath)
            relSegs = T.splitOn "/" rel
            merged = normalizeSegs (baseSegs ++ relSegs)
         in origin <> "/" <> T.intercalate "/" merged
  where
    urlOrigin u =
        case T.breakOn "://" u of
            (scheme, rest)
                | not (T.null rest) ->
                    let afterScheme = T.drop 3 rest
                        host = T.takeWhile (/= '/') afterScheme
                     in scheme <> "://" <> host
            _ -> ""
    normalizeSegs = reverse . F.foldl' step []
    step acc "." = acc
    step acc "" = acc
    step (_ : xs) ".." = xs
    step [] ".." = []
    step acc seg = seg : acc

extractModuleContent ::
    Text ->
    Bool ->
    Either FilePath Text ->
    Maybe Text ->
    Text ->
    IO (Either ImportError (CabalMeta, [ImportSpec], [CellChunk]))
extractModuleContent origin isRemote nextBase mFrag rawText
    | isMarkdownPath origin =
        case extractMarkdownChunks origin mFrag rawText of
            Left err -> pure (Left err)
            Right (meta, nestedSpecs, chunks) -> do
                meta' <- absolutizeMetaPackages isRemote nextBase meta
                pure (Right (meta', nestedSpecs, chunks))
    | otherwise =
        case mFrag of
            Just frag -> pure (Left (ImportFragmentNotFound origin frag))
            Nothing -> do
                let (sf, numbered0) = parseScriptNumbered rawText
                    numbered1 = stripModuleHeader numbered0
                case extractImportsNumbered numbered1 of
                    Left err -> pure (Left (ImportSyntaxError (origin <> ": " <> err)))
                    Right (nestedSpecs, numbered2) ->
                        case checkCompilable numbered2 of
                            issues@(_ : _) -> pure (Left (ImportCompileError origin issues))
                            [] -> do
                                meta' <- absolutizeMetaPackages isRemote nextBase (scriptMeta sf)
                                pure (Right (meta', nestedSpecs, [CellChunk origin numbered2]))

isMarkdownPath :: Text -> Bool
isMarkdownPath p =
    let ext = map toLower (takeExtension (T.unpack p))
     in ext `elem` [".md", ".markdown"]

{- | Extract module chunks from a Markdown notebook. If a @#Fragment@ is given,
only cells marked @-- compile: <Fragment>@ are included; otherwise all
@-- compile@ cells (or, if none exist, all declaration/import/pragma units,
skipping demo action cells) are included.
-}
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
            , isHaskellFence lang
            ]
        hasAnyCompile = any (isJust . scriptCompile . fst . snd) hsBlocks
        selected = case mFrag of
            Just frag ->
                [ b
                | b@(_, (sf, _)) <- hsBlocks
                , scriptCompile sf == Just (CompileNamed frag)
                ]
            Nothing
                | hasAnyCompile ->
                    [ b
                    | b@(_, (sf, _)) <- hsBlocks
                    , isJust (scriptCompile sf)
                    ]
                | otherwise -> hsBlocks
        metaOnlyBlocks =
            [ scriptMeta sf
            | (_, (sf, ls)) <- hsBlocks
            , all (isBlankOrComment . snd) ls
            ]
    when (isJust mFrag && null selected) $
        Left (ImportFragmentNotFound origin (fromMaybe "" mFrag))
    let metas = mergeMetas (metaOnlyBlocks ++ [scriptMeta sf | (_, (sf, _)) <- selected])
    results <- mapM (processBlock (isJust mFrag || hasAnyCompile)) selected
    let allSpecs = concatMap fst results
        allChunks = map snd results
    pure (metas, allSpecs, allChunks)
  where
    processBlock strictCompilable (idx, (_, numbered0)) = do
        let numbered1 = stripModuleHeader numbered0
        (specs, numbered2) <-
            either (Left . ImportSyntaxError) Right (extractImportsNumbered numbered1)
        let numbered3 =
                if strictCompilable
                    then numbered2
                    else filterCompilableLines numbered2
        when strictCompilable $
            case checkCompilable numbered3 of
                issues@(_ : _) -> Left (ImportCompileError origin issues)
                [] -> Right ()
        let tag = origin <> "#cell-" <> T.pack (show idx)
        pure (specs, CellChunk tag numbered3)

    isBlankOrComment Blank = True
    isBlankOrComment (HaskellLine t) = "--" `T.isPrefixOf` T.stripStart t
    isBlankOrComment _ = False

isHaskellFence :: Text -> Bool
isHaskellFence lang =
    let stripped = T.strip lang
        inner = case T.stripPrefix "{" stripped of
            Just s -> T.takeWhile (/= '}') s
            Nothing -> stripped
        token = case T.words inner of
            (t : _) -> t
            [] -> ""
        base = T.toLower (T.takeWhile (/= ':') (T.dropWhile (== '.') token))
     in base `elem` ["haskell", "hs"]

{- | Keep only lines belonging to module-compilable pieces (skips demo actions/IO binds),
and drop trailing dangling comments (e.g. Haddock comments whose target was skipped).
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

{- | Drop a single-line or multi-line @module Foo (...) where@ header if present
so we can wrap the body under @impAs@, replacing header lines with 'Blank' to
preserve line numbers.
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

absolutizeMetaPackages ::
    Bool -> Either FilePath Text -> CabalMeta -> IO CabalMeta
absolutizeMetaPackages True _ meta = pure meta
absolutizeMetaPackages False (Left dir) meta = do
    absPkgs <-
        mapM (fmap T.pack . makeAbsolute . (dir </>) . T.unpack) (metaPackages meta)
    pure meta{metaPackages = absPkgs}
absolutizeMetaPackages False (Right _) meta = pure meta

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
        (bad : _) ->
            Left (ImportPolicyViolation origin ("forbidden import: " <> bad))
        [] -> Right ()
  where
    isTHFlag t =
        "TemplateHaskell" `T.isInfixOf` t
            || "QuasiQuotes" `T.isInfixOf` t
    isFFIFlag t =
        "ForeignFunctionInterface" `T.isInfixOf` t
            || "CApiFFI" `T.isInfixOf` t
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

--------------------------------------------------------------------------------
-- Pure-Haskell SHA-256 (FIPS 180-4) over UTF-8 bytes
--------------------------------------------------------------------------------

-- | Lowercase 64-character SHA-256 hex digest of UTF-8 encoded 'Text'.
sha256Hex :: Text -> Text
sha256Hex = T.pack . concatMap showWord32Hex . sha256Words . encodeUtf8Bytes

encodeUtf8Bytes :: Text -> [Word8]
encodeUtf8Bytes = concatMap charToUtf8 . T.unpack
  where
    charToUtf8 c
        | cp <= 0x7F = [fromIntegral cp]
        | cp <= 0x7FF =
            [ fromIntegral (0xC0 .|. (cp `shiftR` 6))
            , fromIntegral (0x80 .|. (cp .&. 0x3F))
            ]
        | cp <= 0xFFFF =
            [ fromIntegral (0xE0 .|. (cp `shiftR` 12))
            , fromIntegral (0x80 .|. ((cp `shiftR` 6) .&. 0x3F))
            , fromIntegral (0x80 .|. (cp .&. 0x3F))
            ]
        | otherwise =
            [ fromIntegral (0xF0 .|. (cp `shiftR` 18))
            , fromIntegral (0x80 .|. ((cp `shiftR` 12) .&. 0x3F))
            , fromIntegral (0x80 .|. ((cp `shiftR` 6) .&. 0x3F))
            , fromIntegral (0x80 .|. (cp .&. 0x3F))
            ]
      where
        cp = ord c

data ShaState
    = ShaState !Word32 !Word32 !Word32 !Word32 !Word32 !Word32 !Word32 !Word32

sha256Words :: [Word8] -> [Word32]
sha256Words msg =
    let padded = padMessage msg
        blocks = chunksOf 64 padded
        ShaState h0 h1 h2 h3 h4 h5 h6 h7 = F.foldl' compressBlock initShaState blocks
     in [h0, h1, h2, h3, h4, h5, h6, h7]

initShaState :: ShaState
initShaState =
    ShaState
        0x6a09e667
        0xbb67ae85
        0x3c6ef372
        0xa54ff53a
        0x510e527f
        0x9b05688c
        0x1f83d9ab
        0x5be0cd19

padMessage :: [Word8] -> [Word8]
padMessage msg =
    let len = fromIntegral (length msg) :: Word64
        bitLen = len * 8
        remLen = fromIntegral ((len + 1) `mod` 64) :: Int
        zeroPad = if remLen <= 56 then 56 - remLen else 120 - remLen
        lenBytes =
            [ fromIntegral ((bitLen `shiftR` s) .&. 0xFF)
            | s <- [56, 48, 40, 32, 24, 16, 8, 0]
            ]
     in msg ++ [0x80] ++ replicate zeroPad 0 ++ lenBytes

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs = let (a, b) = splitAt n xs in a : chunksOf n b

sha256K :: [Word32]
sha256K =
    [ 0x428a2f98
    , 0x71374491
    , 0xb5c0fbcf
    , 0xe9b5dba5
    , 0x3956c25b
    , 0x59f111f1
    , 0x923f82a4
    , 0xab1c5ed5
    , 0xd807aa98
    , 0x12835b01
    , 0x243185be
    , 0x550c7dc3
    , 0x72be5d74
    , 0x80deb1fe
    , 0x9bdc06a7
    , 0xc19bf174
    , 0xe49b69c1
    , 0xefbe4786
    , 0x0fc19dc6
    , 0x240ca1cc
    , 0x2de92c6f
    , 0x4a7484aa
    , 0x5cb0a9dc
    , 0x76f988da
    , 0x983e5152
    , 0xa831c66d
    , 0xb00327c8
    , 0xbf597fc7
    , 0xc6e00bf3
    , 0xd5a79147
    , 0x06ca6351
    , 0x14292967
    , 0x27b70a85
    , 0x2e1b2138
    , 0x4d2c6dfc
    , 0x53380d13
    , 0x650a7354
    , 0x766a0abb
    , 0x81c2c92e
    , 0x92722c85
    , 0xa2bfe8a1
    , 0xa81a664b
    , 0xc24b8b70
    , 0xc76c51a3
    , 0xd192e819
    , 0xd6990624
    , 0xf40e3585
    , 0x106aa070
    , 0x19a4c116
    , 0x1e376c08
    , 0x2748774c
    , 0x34b0bcb5
    , 0x391c0cb3
    , 0x4ed8aa4a
    , 0x5b9cca4f
    , 0x682e6ff3
    , 0x748f82ee
    , 0x78a5636f
    , 0x84c87814
    , 0x8cc70208
    , 0x90befffa
    , 0xa4506ceb
    , 0xbef9a3f7
    , 0xc67178f2
    ]

compressBlock :: ShaState -> [Word8] -> ShaState
compressBlock (ShaState !a0 !b0 !c0 !d0 !e0 !f0 !g0 !h0) block =
    let w0 = map toWord32 (chunksOf 4 block)
        ws = expandSchedule w0
        ShaState !a1 !b1 !c1 !d1 !e1 !f1 !g1 !h1 =
            F.foldl' step (ShaState a0 b0 c0 d0 e0 f0 g0 h0) (zip sha256K ws)
     in ShaState
            (a0 + a1)
            (b0 + b1)
            (c0 + c1)
            (d0 + d1)
            (e0 + e1)
            (f0 + f1)
            (g0 + g1)
            (h0 + h1)
  where
    toWord32 [b0', b1', b2', b3'] =
        (fromIntegral b0' `shiftL` 24)
            .|. (fromIntegral b1' `shiftL` 16)
            .|. (fromIntegral b2' `shiftL` 8)
            .|. fromIntegral b3'
    toWord32 _ = 0

    expandSchedule :: [Word32] -> [Word32]
    expandSchedule w16 =
        let ws = w16 ++ zipWith4 nextW ws (drop 1 ws) (drop 9 ws) (drop 14 ws)
         in take 64 ws

    zipWith4 f (x : xs) (y : ys) (z : zs) (w : ws) = f x y z w : zipWith4 f xs ys zs ws
    zipWith4 _ _ _ _ _ = []

    nextW :: Word32 -> Word32 -> Word32 -> Word32 -> Word32
    nextW !w16 !w15 !w7 !w2 =
        let !s0 = rotateR w15 7 `xor` rotateR w15 18 `xor` shiftR w15 3
            !s1 = rotateR w2 17 `xor` rotateR w2 19 `xor` shiftR w2 10
         in w16 + s0 + w7 + s1

    step (ShaState !a !b !c !d !e !f !g !h) (!k, !w) =
        let !s1 = rotateR e 6 `xor` rotateR e 11 `xor` rotateR e 25
            !ch = (e .&. f) `xor` (complement e .&. g)
            !temp1 = h + s1 + ch + k + w
            !s0 = rotateR a 2 `xor` rotateR a 13 `xor` rotateR a 22
            !maj = (a .&. b) `xor` (a .&. c) `xor` (b .&. c)
            !temp2 = s0 + maj
         in ShaState (temp1 + temp2) a b c (d + temp1) e f g

showWord32Hex :: Word32 -> String
showWord32Hex w =
    let s = showHex w ""
     in replicate (8 - length s) '0' ++ s
