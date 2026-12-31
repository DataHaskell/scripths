{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Cabal project & package resolution shared by execution ("ScriptHs.Run")
and API discovery ("ScriptHs.Discovery"): parses local @.cabal@ and
@cabal.project@ files, merges @:import@ metadata, and synthesizes the
throwaway Cabal project directory.
-}
module ScriptHs.Project (
    RunOptions (..),
    defaultRunOptions,
    vlog,
    ResolvedLocalPkg (..),
    ResolvedEnv (..),
    resolveEnv,
    resolvePackageTarget,
    resolveProjectPackages,
    parseProjectPackagesField,
    readLocalPackageInfo,
    extractCabalField,
    extractMultiLineField,
    depPkgName,
    findCabalFiles,
    deriveProjectName,
    renderCabalFile,
    renderCabalFileWithModules,
    renderCabalProject,
    usesTemplateHaskell,
    warnUnknownKeys,
) where

import Control.Exception (IOException, catch)
import Control.Monad (filterM, when)
import Data.Char (isAlpha, isAlphaNum, isAscii, isSpace)
import Data.List (intercalate, nub)
import Data.Maybe (listToMaybe)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory (
    canonicalizePath,
    createDirectoryIfMissing,
    doesDirectoryExist,
    doesFileExist,
    getCurrentDirectory,
    listDirectory,
    makeAbsolute,
    removeDirectoryRecursive,
    removeFile,
 )
import System.FilePath (
    dropTrailingPathSeparator,
    splitFileName,
    takeDirectory,
    takeExtension,
    takeFileName,
    (</>),
 )
import System.IO (stderr)

import ScriptHs.Diagnostic (PackageEntry (..))
import ScriptHs.Import (
    ImportPolicy (..),
    ImportSpec,
    ResolvedModule (..),
    curlFetcher,
    defaultImportPolicy,
    moduleToFilePath,
    renderImportError,
    resolveImports,
 )
import ScriptHs.Parser (
    CabalMeta (..),
    Line (..),
    SourceRepoPin (..),
    mergeMetas,
 )
import ScriptHs.Paths (
    getScripthsHome,
    ignoreIO,
    pathHash,
    writeFileIfChanged,
 )

-- | Options controlling how the throwaway cabal project is assembled and run.
data RunOptions = RunOptions
    { roPackages :: [FilePath]
    , roExtraDeps :: [T.Text]
    , roEnclosingProject :: Bool
    , roImportPolicy :: ImportPolicy
    , roTimeoutMs :: Maybe Int
    , roMaxOutputBytes :: Maybe Int
    , roOffline :: Bool
    , roStrict :: Bool
    , roVerbose :: Bool
    , roStreamStdout :: Bool
    }
    deriving (Show, Eq)

-- | No explicit @--package@ dirs; enclosing-project auto-detection on.
defaultRunOptions :: RunOptions
defaultRunOptions =
    RunOptions
        { roPackages = []
        , roExtraDeps = []
        , roEnclosingProject = True
        , roImportPolicy = defaultImportPolicy
        , roTimeoutMs = Nothing
        , roMaxOutputBytes = Nothing
        , roOffline = False
        , roStrict = False
        , roVerbose = False
        , roStreamStdout = False
        }

-- | Print a diagnostic step to stderr when @--verbose@ is enabled.
vlog :: RunOptions -> T.Text -> IO ()
vlog opts msg =
    when (roVerbose opts) $
        TIO.hPutStrLn stderr ("[scripths] " <> msg)

-- | Metadata parsed from a local @.cabal@ file.
data ResolvedLocalPkg = ResolvedLocalPkg
    { rlpDir :: FilePath
    , rlpName :: T.Text
    , rlpVersion :: Maybe T.Text
    , rlpExposedModules :: [T.Text]
    , rlpSourceDirs :: [FilePath]
    , rlpHasMainLibrary :: Bool
    }
    deriving (Show, Eq)

-- | A resolved execution/discovery environment backed by a throwaway Cabal project.
data ResolvedEnv = ResolvedEnv
    { reUserCwd :: FilePath
    , reProjectDir :: FilePath
    , reLocalPkgs :: [ResolvedLocalPkg]
    , reMeta :: CabalMeta
    , reResolvedMods :: [ResolvedModule]
    , rePackageEntries :: [PackageEntry]
    }
    deriving (Show, Eq)

resolveEnv ::
    RunOptions ->
    FilePath ->
    CabalMeta ->
    [ImportSpec] ->
    [Line] ->
    IO (Either T.Text ResolvedEnv)
resolveEnv opts scriptPath meta0 importSpecs scriptCode = do
    scriptAbsPath <- makeAbsolute scriptPath
    userCwd <- getCurrentDirectory
    resolvedModsRes <-
        if null importSpecs
            then pure (Right [])
            else do
                res <-
                    resolveImports
                        (roImportPolicy opts)
                        curlFetcher
                        (takeDirectory scriptAbsPath)
                        importSpecs
                pure (either (Left . renderImportError) Right res)
    case resolvedModsRes of
        Left err -> pure (Left err)
        Right resolvedMods -> do
            let cliMeta = mempty{metaDeps = roExtraDeps opts}
                effectiveMeta = mergeMetas (meta0 : cliMeta : map rmMeta resolvedMods)
            warnUnknownKeys (metaUnknownKeys effectiveMeta)
            scripthsHome <- getScripthsHome
            enclosing <-
                if roEnclosingProject opts
                    then enclosingProjectFor scriptAbsPath (metaDeps effectiveMeta)
                    else pure []
            let scriptDir = takeDirectory scriptAbsPath
            metaPkgDirs <-
                mapM (makeAbsolute . (scriptDir </>) . T.unpack) (metaPackages effectiveMeta)
            let localPkgDirs = nub (roPackages opts ++ metaPkgDirs ++ enclosing)
                cfgFingerprint =
                    show
                        ( localPkgDirs
                        , metaDeps effectiveMeta
                        , metaExts effectiveMeta
                        , metaGhcOptions effectiveMeta
                        , metaSourceRepos effectiveMeta
                        , metaAllowNewer effectiveMeta
                        , map rmHash resolvedMods
                        )
                name = deriveProjectName scriptAbsPath ++ "-c" ++ pathHash cfgFingerprint
                projectDir = scripthsHome </> name
            createDirectoryIfMissing True projectDir
            missingExplicit <- filterM (fmap not . doesDirectoryExist) localPkgDirs
            case missingExplicit of
                (bad : _) ->
                    pure (Left ("local package directory does not exist: " <> T.pack bad))
                [] -> do
                    localPkgs <- readLocalPackages localPkgDirs
                    let localNames = [rlpName p | p <- localPkgs, rlpHasMainLibrary p]
                        th = usesTemplateHaskell effectiveMeta scriptCode
                        extraDeps = localNames ++ ["template-haskell" | th]
                    writeManagedCabalProject
                        (projectDir </> "cabal.project")
                        ( renderCabalProject
                            localPkgDirs
                            (metaSourceRepos effectiveMeta)
                            (metaExtraLibDirs effectiveMeta)
                            (metaExtraIncludeDirs effectiveMeta)
                            (metaAllowNewer effectiveMeta)
                        )
                    writeFileIfChanged (projectDir </> "Main.hs") (syntheticMainHs [])
                    syncResolvedModules projectDir resolvedMods
                    writeFileIfChanged
                        (projectDir </> (name ++ ".cabal"))
                        (T.pack (renderCabalFileWithModules name extraDeps [] effectiveMeta))
                    let localEntries =
                            [ PackageEntry (rlpName p) (rlpVersion p) "local checkout"
                            | p <- localPkgs
                            ]
                        depEntries =
                            [ PackageEntry (depPkgName d) Nothing "package"
                            | d <- nub (metaDeps effectiveMeta)
                            , depPkgName d `notElem` localNames
                            ]
                    pure $
                        Right
                            ResolvedEnv
                                { reUserCwd = userCwd
                                , reProjectDir = projectDir
                                , reLocalPkgs = localPkgs
                                , reMeta = effectiveMeta
                                , reResolvedMods = resolvedMods
                                , rePackageEntries = localEntries ++ depEntries
                                }

readLocalPackages :: [FilePath] -> IO [ResolvedLocalPkg]
readLocalPackages = fmap concat . mapM readOne
  where
    readOne dir = do
        mPkg <- readLocalPackageInfo dir
        case mPkg of
            Just pkg -> pure [pkg]
            Nothing -> do
                TIO.hPutStrLn
                    stderr
                    ("scripths: warning: no .cabal package found in " <> T.pack dir)
                pure []

{- | Parse name, version, exposed-modules, and hs-source-dirs from a local
package directory's @.cabal@ file.
-}
readLocalPackageInfo :: FilePath -> IO (Maybe ResolvedLocalPkg)
readLocalPackageInfo dir = do
    cabals <- findCabalFiles dir
    case cabals of
        [] -> pure Nothing
        (cf : _) -> do
            contents <- TIO.readFile (dir </> cf)
            let ls = T.lines contents
                mName = extractCabalField "name" ls
                mVer = extractCabalField "version" ls
                libLines = extractMainLibraryLines ls
                hasMainLib = not (null libLines)
                exposed = extractMultiLineField "exposed-modules" libLines
                srcDirs = nub (map T.unpack (extractMultiLineField "hs-source-dirs" libLines))
            pure $
                fmap
                    ( \nm ->
                        ResolvedLocalPkg
                            { rlpDir = dir
                            , rlpName = nm
                            , rlpVersion = mVer
                            , rlpExposedModules = exposed
                            , rlpSourceDirs = if null srcDirs then ["."] else srcDirs
                            , rlpHasMainLibrary = hasMainLib
                            }
                    )
                    mName

extractMainLibraryLines :: [T.Text] -> [T.Text]
extractMainLibraryLines = go
  where
    go [] = []
    go (l : rest)
        | T.toLower (T.strip l) == "library" =
            let indent = T.length (T.takeWhile isSpace l)
                (body, _) = span (isStanzaBody indent) rest
             in body
        | otherwise = go rest
    isStanzaBody baseIndent l =
        T.null (T.strip l)
            || "--" `T.isPrefixOf` T.stripStart l
            || T.length (T.takeWhile isSpace l) > baseIndent

extractCabalField :: T.Text -> [T.Text] -> Maybe T.Text
extractCabalField field ls =
    listToMaybe
        [ T.strip (T.drop 1 (T.dropWhile (/= ':') ln))
        | ln <- ls
        , (field <> ":") `T.isPrefixOf` T.toLower (T.stripStart ln)
        , not ("--" `T.isPrefixOf` T.stripStart ln)
        ]

extractMultiLineField :: T.Text -> [T.Text] -> [T.Text]
extractMultiLineField field = go
  where
    prefix = field <> ":"
    go [] = []
    go (l : ls)
        | prefix `T.isPrefixOf` T.toLower (T.stripStart l)
        , not ("--" `T.isPrefixOf` T.stripStart l) =
            let after = T.drop 1 (T.dropWhile (/= ':') l)
                indent = T.length (T.takeWhile isSpace l)
                (cont, rest) = span (isMoreIndented indent) ls
                allText = T.unlines (after : cont)
             in parseItemList allText ++ go rest
        | otherwise = go ls
    isMoreIndented baseIndent l =
        T.null (T.strip l)
            || ( T.length (T.takeWhile isSpace l) > baseIndent
                    && not ("--" `T.isPrefixOf` T.stripStart l)
               )
    parseItemList txt =
        [ tok
        | rawLine <- T.lines txt
        , let clean = fst (T.breakOn "--" rawLine)
        , part <- T.splitOn "," clean
        , tok <- T.words part
        , not (T.null tok)
        ]

parseProjectPackagesField :: [T.Text] -> [T.Text]
parseProjectPackagesField = extractMultiLineField "packages"

syntheticMainHs :: [T.Text] -> T.Text
syntheticMainHs modNames =
    T.unlines $
        [ "import qualified System.IO"
        , "import qualified Control.Applicative"
        ]
            ++ ["import qualified " <> m <> " ()" | m <- nub modNames]
            ++ [ "main :: System.IO.IO ()"
               , "main = Control.Applicative.pure ()"
               ]

warnUnknownKeys :: [T.Text] -> IO ()
warnUnknownKeys keys =
    mapM_
        (\k -> TIO.hPutStrLn stderr ("scripths: warning: unknown '-- cabal:' key: " <> k))
        (nub keys)

deriveProjectName :: FilePath -> String
deriveProjectName path = stem ++ "-h" ++ pathHash path
  where
    sanitised =
        intercalate "-" . filter (any isAlpha) . splitDashes $
            trimDash (collapseDashes (map asciiAlnumOrDash path))
    splitDashes xs = case break (== '-') xs of
        (w, []) -> [w]
        (w, _ : rest) -> w : splitDashes rest
    stem = if null sanitised then "scripths-script" else sanitised
    asciiAlnumOrDash c = if isAscii c && isAlphaNum c then c else '-'
    collapseDashes ('-' : xs) = '-' : collapseDashes (dropWhile (== '-') xs)
    collapseDashes (x : xs) = x : collapseDashes xs
    collapseDashes [] = []
    trimDash = f . f where f = reverse . dropWhile (== '-')

syncResolvedModules :: FilePath -> [ResolvedModule] -> IO ()
syncResolvedModules projectDir mods = do
    let impRoot = projectDir </> "scripths-imports"
    if null mods
        then do
            exists <- doesDirectoryExist impRoot
            when exists (ignoreIO (removeDirectoryRecursive impRoot))
        else do
            createDirectoryIfMissing True impRoot
            let wanted = [impRoot </> moduleToFilePath (rmName m) | m <- mods]
            pruneStaleHsFiles impRoot wanted
            mapM_ (writeResolvedModule impRoot) mods
  where
    pruneStaleHsFiles dir wanted = do
        entries <- listDirectory dir `catch` (\(_ :: IOException) -> pure [])
        mapM_ (checkEntry wanted . (dir </>)) entries
    checkEntry wanted p = do
        isDir <- doesDirectoryExist p
        if isDir
            then pruneStaleHsFiles p wanted
            else
                when (takeExtension p == ".hs" && p `notElem` wanted) (ignoreIO (removeFile p))
    writeResolvedModule impRoot rm = do
        let modPath = impRoot </> moduleToFilePath (rmName rm)
        createDirectoryIfMissing True (takeDirectory modPath)
        writeFileIfChanged modPath (rmSource rm)

usesTemplateHaskell :: CabalMeta -> [Line] -> Bool
usesTemplateHaskell meta ls =
    any (T.isInfixOf "TemplateHaskell") (metaExts meta)
        || any ((== "template-haskell") . depPkgName) (metaDeps meta)
        || any isSpliceLine ls
  where
    isSpliceLine (HaskellLine t) =
        let s = T.stripStart t in "$(" `T.isPrefixOf` s || "_ = ();" `T.isPrefixOf` s
    isSpliceLine (Pragma t) = "TemplateHaskell" `T.isInfixOf` t
    isSpliceLine _ = False

managedSentinel :: T.Text
managedSentinel =
    "-- managed by scripths (regenerated each run; remove this line to hand-edit)"

renderCabalProject ::
    [FilePath] -> [SourceRepoPin] -> [T.Text] -> [T.Text] -> [T.Text] -> T.Text
renderCabalProject localPkgs repos libDirs incDirs allowNewer =
    T.unlines $
        [managedSentinel, "packages: ."]
            ++ map (\p -> "          " <> T.pack p) localPkgs
            ++ concatMap renderRepo repos
            ++ ["allow-newer: " <> T.intercalate ", " allowNewer | not (null allowNewer)]
            ++ packageStar
  where
    packageStar
        | null libDirs && null incDirs = []
        | otherwise =
            ["package *"]
                ++ ["    extra-lib-dirs: " <> T.intercalate ", " libDirs | not (null libDirs)]
                ++ [ "    extra-include-dirs: " <> T.intercalate ", " incDirs
                   | not (null incDirs)
                   ]
    renderRepo r =
        [ "source-repository-package"
        , "    type: git"
        , "    location: " <> srpLocation r
        , "    tag: " <> srpRef r
        ]
            ++ maybe [] (\s -> ["    subdir: " <> s]) (srpSubdir r)

writeManagedCabalProject :: FilePath -> T.Text -> IO ()
writeManagedCabalProject path content = do
    exists <- doesFileExist path
    managed <-
        if not exists
            then pure True
            else do
                existing <- TIO.readFile path
                pure (managedSentinel `T.isPrefixOf` existing || existing == "packages: .\n")
    when managed $ writeFileIfChanged path content

enclosingProjectFor :: FilePath -> [T.Text] -> IO [FilePath]
enclosingProjectFor scriptAbsPath deps = go (takeDirectory scriptAbsPath)
  where
    names = map depPkgName deps
    go dir = do
        cabals <- findCabalFiles dir `catch` (\(_ :: IOException) -> pure [])
        mName <- case cabals of
            (cf : _) -> extractCabalField "name" . T.lines <$> TIO.readFile (dir </> cf)
            [] -> pure Nothing
        case mName of
            Just nm | nm `elem` names -> pure [dir]
            _ ->
                let parent = takeDirectory dir
                 in if parent == dir then pure [] else go parent

depPkgName :: T.Text -> T.Text
depPkgName = T.takeWhile (\c -> isAlphaNum c || c == '-' || c == '_') . T.stripStart

findCabalFiles :: FilePath -> IO [FilePath]
findCabalFiles dir = do
    entries <- listDirectory dir
    filterM
        (doesFileExist . (dir </>))
        [e | e <- entries, takeExtension e == ".cabal"]

renderCabalFile :: String -> [T.Text] -> CabalMeta -> String
renderCabalFile name extraLocalDeps = renderCabalFileWithModules name extraLocalDeps []

renderCabalFileWithModules ::
    String -> [T.Text] -> [T.Text] -> CabalMeta -> String
renderCabalFileWithModules name extraLocalDeps otherMods CabalMeta{metaDeps, metaExts, metaGhcOptions} =
    let deps = nub ("base" : "directory" : map T.unpack (metaDeps ++ extraLocalDeps))
        exts = nub ("OverloadedStrings" : map T.unpack metaExts)
        otherModsLine =
            [ "  other-modules:       " ++ intercalate ", " (map T.unpack (nub otherMods))
            | not (null otherMods)
            ]
        srcDirsLine
            | null otherMods = "  hs-source-dirs:      ."
            | otherwise = "  hs-source-dirs:      ., scripths-imports"
     in unlines $
            [ "cabal-version: 3.0"
            , "name:          " ++ name
            , "version:       0.1.0.0"
            , ""
            , "executable main"
            , "  main-is:             Main.hs"
            ]
                ++ otherModsLine
                ++ [ srcDirsLine
                   , "  default-language:    Haskell2010"
                   , "  build-depends:       " ++ intercalate ", " deps
                   , "  default-extensions:  " ++ intercalate ", " exts
                   , "  ghc-options:         " ++ unwords (map T.unpack metaGhcOptions)
                   ]

{- | Resolve a @--package@\/@--project@ path to one or more absolute package
root directories (accepts @cabal.project@, @.cabal@, workspace dir, or pkg dir).
-}
resolvePackageTarget :: FilePath -> IO (Either String [FilePath])
resolvePackageTarget rawPath = do
    path <- makeAbsolute rawPath
    isFile <- doesFileExist path
    if isFile
        then resolveFile path
        else do
            isDir <- doesDirectoryExist path
            if not isDir
                then pure (Left ("--package/--project: not a directory: " ++ path))
                else resolveDir path
  where
    resolveFile path
        | takeFileName path == "cabal.project" || takeExtension path == ".project" = do
            memberDirs <- resolveProjectPackages (takeDirectory path) =<< TIO.readFile path
            if null memberDirs
                then pure (Left ("--project: no local packages found in " ++ path))
                else pure (Right memberDirs)
        | takeExtension path == ".cabal" =
            Right . (: []) <$> canonicalizePath (takeDirectory path)
        | otherwise =
            pure
                (Left ("--package/--project: not a directory or cabal.project file: " ++ path))
    resolveDir path = do
        let projFile = path </> "cabal.project"
        hasProj <- doesFileExist projFile
        if hasProj
            then do
                memberDirs <- resolveProjectPackages path =<< TIO.readFile projFile
                if not (null memberDirs)
                    then pure (Right memberDirs)
                    else
                        fallbackRootCabal path ("--project: no local packages found in " ++ projFile)
            else
                fallbackRootCabal
                    path
                    ( "--package/--project: no .cabal or cabal.project file in "
                        ++ path
                        ++ " (expected a package or workspace root)"
                    )
    fallbackRootCabal path errMsg = do
        hasRoot <- dirHasCabalFile path
        if hasRoot then Right . (: []) <$> canonicalizePath path else pure (Left errMsg)

-- | Resolve all local package directories listed under @packages:@ in a @cabal.project@.
resolveProjectPackages :: FilePath -> T.Text -> IO [FilePath]
resolveProjectPackages rootDir contents =
    nub . concat <$> mapM expandEntry (parseProjectPackagesField (T.lines contents))
  where
    expandEntry rawPat
        | "http://" `T.isPrefixOf` rawPat || "https://" `T.isPrefixOf` rawPat = pure []
        | otherwise = do
            let pat0 = dropTrailingPathSeparator (T.unpack rawPat)
                pat =
                    if takeExtension pat0 == ".cabal"
                        then
                            let d = dropTrailingPathSeparator (takeDirectory pat0)
                             in if null d then "." else d
                        else pat0
            if '*' `elem` pat
                then expandGlobDir rootDir pat
                else do
                    absDir0 <- makeAbsolute (rootDir </> pat)
                    ok <- dirHasCabalFile absDir0
                    if ok then (: []) <$> canonicalizePath absDir0 else pure []

    expandGlobDir base pat = do
        let (parentRel, namePat) = splitFileName pat
            parentDir =
                if null parentRel || parentRel == "./"
                    then base
                    else base </> dropTrailingPathSeparator parentRel
        exists <- doesDirectoryExist parentDir
        if not exists
            then pure []
            else do
                children <- listDirectory parentDir
                dirs <-
                    filterM
                        doesDirectoryExist
                        [parentDir </> c | c <- filter (globMatch namePat) children]
                cabalDirs <- filterM dirHasCabalFile dirs
                mapM canonicalizePath cabalDirs

    globMatch [] [] = True
    globMatch ('*' : ps) s = globMatch ps s || (not (null s) && globMatch ('*' : ps) (drop 1 s))
    globMatch (p : ps) (c : cs) = p == c && globMatch ps cs
    globMatch _ _ = False

dirHasCabalFile :: FilePath -> IO Bool
dirHasCabalFile d = do
    isDir <- doesDirectoryExist d
    if not isDir then pure False else not . null <$> findCabalFiles d
