{-# LANGUAGE OverloadedStrings #-}

module Test.Import (importTests) where

import Control.Exception (finally)
import Data.IORef (modifyIORef', newIORef, readIORef)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory (
    createDirectoryIfMissing,
    getTemporaryDirectory,
    removeDirectoryRecursive,
 )
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import ScriptHs.Compiled (CellChunk (ccLines))
import ScriptHs.Import (
    Fetcher,
    ImportError (..),
    ImportPolicy (..),
    ImportSource (..),
    ImportSpec (..),
    ResolvedModule (..),
    defaultImportPolicy,
    extractImports,
    extractMarkdownChunks,
    moduleToFilePath,
    parseImportDirective,
    resolveImportsWithCache,
    sha256Hex,
 )
import ScriptHs.Parser (CabalMeta (..), Line (..))

importTests :: TestTree
importTests =
    testGroup
        "Import"
        [ sha256Tests
        , parseDirectiveTests
        , extractImportsTests
        , markdownExtractTests
        , resolveTests
        ]

sha256Tests :: TestTree
sha256Tests =
    testGroup
        "sha256Hex"
        [ testCase "empty string (NIST vector)" $
            sha256Hex ""
                @?= "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
        , testCase "abc (NIST vector)" $
            sha256Hex "abc"
                @?= "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
        , testCase "multi-block 448-bit message (NIST vector)" $
            sha256Hex "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq"
                @?= "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1"
        ]

parseDirectiveTests :: TestTree
parseDirectiveTests =
    testGroup
        "parseImportDirective"
        [ testCase "ignores unrelated ghci commands" $ do
            parseImportDirective ":set -XLambdaCase" @?= Nothing
            parseImportDirective ":info Maybe" @?= Nothing
        , testCase "local file without hash" $
            parseImportDirective ":import ./helper.hs as Helper"
                @?= Just (Right (ImportSpec (ImportLocal "./helper.hs" Nothing) "Helper" Nothing))
        , testCase "remote markdown with fragment and sha256 pin" $ do
            let h = "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
            parseImportDirective
                (":import https://example.com/charts.md#Scatter as Scatter sha256:" <> h)
                @?= Just
                    ( Right
                        ( ImportSpec
                            (ImportRemote "https://example.com/charts.md" (Just "Scatter"))
                            "Scatter"
                            (Just h)
                        )
                    )
        , testCase "dotted module name" $
            parseImportDirective ":import ./a.hs as Data.Helper"
                @?= Just (Right (ImportSpec (ImportLocal "./a.hs" Nothing) "Data.Helper" Nothing))
        , testCase "rejects lowercase module name" $
            case parseImportDirective ":import ./a.hs as helper" of
                Just (Left _) -> pure ()
                other -> assertFailure ("expected Left, got: " ++ show other)
        , testCase "rejects malformed sha256 pin" $
            case parseImportDirective ":import https://x/a.hs as A sha256:deadbeef" of
                Just (Left _) -> pure ()
                other -> assertFailure ("expected Left, got: " ++ show other)
        , testCase "moduleToFilePath converts dots to slashes" $
            moduleToFilePath "Foo.Bar.Baz" @?= "Foo/Bar/Baz.hs"
        ]

extractImportsTests :: TestTree
extractImportsTests =
    testGroup
        "extractImports"
        [ testCase "replaces :import with import qualified <Mod>" $ do
            let ls =
                    [ GhciCommand ":import ./test.ghci as T"
                    , GhciCommand ":import ./sol.hs as Sol"
                    , HaskellLine "T.runTest Sol.solve"
                    ]
            case extractImports ls of
                Left err -> assertFailure (T.unpack err)
                Right (specs, ls') -> do
                    map impAs specs @?= ["T", "Sol"]
                    ls'
                        @?= [ Import "import qualified T"
                            , Import "import qualified Sol"
                            , HaskellLine "T.runTest Sol.solve"
                            ]
        ]

markdownExtractTests :: TestTree
markdownExtractTests =
    testGroup
        "extractMarkdownChunks"
        [ testCase "extracts only -- compile: <Fragment> cells" $ do
            let md =
                    T.unlines
                        [ "# Demo"
                        , "```haskell"
                        , "-- cabal: build-depends: text"
                        , "-- compile: Scatter"
                        , "scatter :: Int -> Int"
                        , "scatter x = x + 1"
                        , "```"
                        , "```haskell"
                        , "-- Demo cell that should be skipped"
                        , "putStrLn \"hi\""
                        , "```"
                        ]
            case extractMarkdownChunks "charts.md" (Just "Scatter") md of
                Left err -> assertFailure (show err)
                Right (meta, _, chunks) -> do
                    metaDeps meta @?= ["text"]
                    length chunks @?= 1
        , testCase "without fragment and without -- compile, filters out demo actions" $ do
            let md =
                    T.unlines
                        [ "```haskell"
                        , "helper :: Int -> Int"
                        , "helper x = x * 2"
                        , "```"
                        , "```haskell"
                        , "putStrLn \"demo\""
                        , "```"
                        ]
            case extractMarkdownChunks "nb.md" Nothing md of
                Left err -> assertFailure (show err)
                Right (_, _, chunks) -> do
                    let allLines = concatMap (map snd . ccLines) chunks
                    assertBool "keeps helper" (HaskellLine "helper x = x * 2" `elem` allLines)
                    assertBool
                        "drops demo action"
                        (HaskellLine "putStrLn \"demo\"" `notElem` allLines)
        , testCase "missing fragment returns ImportFragmentNotFound" $ do
            let md = "```haskell\nx = 1\n```\n"
            case extractMarkdownChunks "nb.md" (Just "Missing") md of
                Left (ImportFragmentNotFound _ "Missing") -> pure ()
                other -> assertFailure ("expected ImportFragmentNotFound, got: " ++ show other)
        ]

resolveTests :: TestTree
resolveTests =
    testGroup
        "resolveImportsWithCache"
        [ testCase "resolves local file and merges CabalMeta" $
            withTempDir "scripths-import-local" $ \tmp -> do
                let cacheDir = tmp </> "cache"
                TIO.writeFile
                    (tmp </> "sol.hs")
                    ( T.unlines
                        [ "-- cabal: build-depends: containers"
                        , "solve :: Int -> Int"
                        , "solve x = x + 1"
                        ]
                    )
                let spec = ImportSpec (ImportLocal "./sol.hs" Nothing) "Sol" Nothing
                res <-
                    resolveImportsWithCache cacheDir defaultImportPolicy failingFetcher tmp [spec]
                case res of
                    Left err -> assertFailure (show err)
                    Right [rm] -> do
                        rmName rm @?= "Sol"
                        metaDeps (rmMeta rm) @?= ["containers"]
                        assertBool "module header" ("module Sol where" `T.isInfixOf` rmSource rm)
                        assertBool "solve body" ("solve x = x + 1" `T.isInfixOf` rmSource rm)
                    Right other -> assertFailure ("expected 1 module, got: " ++ show (length other))
        , testCase
            "pins remote import, caches by sha256, and serves offline on second run"
            $ withTempDir "scripths-import-remote"
            $ \tmp -> do
                let cacheDir = tmp </> "cache"
                    body = "widget :: Int -> Int\nwidget x = x + 42\n"
                    digest = sha256Hex body
                    url = "https://example.com/widget.hs"
                fetchCount <- newIORef (0 :: Int)
                let fetcher :: Fetcher
                    fetcher u = do
                        modifyIORef' fetchCount (+ 1)
                        if u == url then pure (Right body) else pure (Left "404")
                    spec = ImportSpec (ImportRemote url Nothing) "Widget" (Just digest)
                res1 <- resolveImportsWithCache cacheDir defaultImportPolicy fetcher tmp [spec]
                case res1 of
                    Left err -> assertFailure (show err)
                    Right [rm] -> rmHash rm @?= digest
                    Right _ -> assertFailure "expected 1 module"
                -- Second run in offline mode must hit cache without calling fetcher
                let offlinePolicy = defaultImportPolicy{ipOffline = True, ipRequirePin = True}
                res2 <- resolveImportsWithCache cacheDir offlinePolicy failingFetcher tmp [spec]
                case res2 of
                    Left err -> assertFailure (show err)
                    Right [rm] -> rmName rm @?= "Widget"
                    Right _ -> assertFailure "expected 1 module"
                n <- readIORef fetchCount
                n @?= 1
        , testCase "detects sha256 mismatch on remote import" $
            withTempDir "scripths-import-mismatch" $ \tmp -> do
                let cacheDir = tmp </> "cache"
                    wrongHash = sha256Hex "expected content"
                    fetcher _ = pure (Right "tampered content\n")
                    spec =
                        ImportSpec
                            (ImportRemote "https://example.com/w.hs" Nothing)
                            "W"
                            (Just wrongHash)
                res <- resolveImportsWithCache cacheDir defaultImportPolicy fetcher tmp [spec]
                case res of
                    Left (ImportHashMismatch _ e _) -> e @?= wrongHash
                    other -> assertFailure ("expected ImportHashMismatch, got: " ++ show other)
        , testCase "frozen mode rejects unpinned remote import" $
            withTempDir "scripths-import-frozen" $ \tmp -> do
                let frozenPolicy = defaultImportPolicy{ipRequirePin = True}
                    spec = ImportSpec (ImportRemote "https://example.com/w.hs" Nothing) "W" Nothing
                res <-
                    resolveImportsWithCache (tmp </> "cache") frozenPolicy failingFetcher tmp [spec]
                case res of
                    Left (ImportPolicyViolation _ _) -> pure ()
                    other -> assertFailure ("expected ImportPolicyViolation, got: " ++ show other)
        , testCase "detects cyclic local imports" $
            withTempDir "scripths-import-cycle" $ \tmp -> do
                TIO.writeFile (tmp </> "a.hs") ":import ./b.hs as B\na = 1\n"
                TIO.writeFile (tmp </> "b.hs") ":import ./a.hs as A\nb = 2\n"
                let spec = ImportSpec (ImportLocal "./a.hs" Nothing) "A" Nothing
                res <-
                    resolveImportsWithCache
                        (tmp </> "cache")
                        defaultImportPolicy
                        failingFetcher
                        tmp
                        [spec]
                case res of
                    Left (ImportCycle _) -> pure ()
                    other -> assertFailure ("expected ImportCycle, got: " ++ show other)
        , testCase "policy rejects forbidden imports and TH" $
            withTempDir "scripths-import-policy" $ \tmp -> do
                TIO.writeFile (tmp </> "bad.hs") "import System.IO.Unsafe\nx = 1\n"
                let strictPolicy =
                        defaultImportPolicy
                            { ipAllowTH = False
                            , ipForbiddenImports = ["System.IO.Unsafe"]
                            }
                    spec = ImportSpec (ImportLocal "./bad.hs" Nothing) "Bad" Nothing
                res <-
                    resolveImportsWithCache (tmp </> "cache") strictPolicy failingFetcher tmp [spec]
                case res of
                    Left (ImportPolicyViolation _ _) -> pure ()
                    other -> assertFailure ("expected ImportPolicyViolation, got: " ++ show other)
        , testCase "policy matches exact module names and ignores $( in literals/comments" $
            withTempDir "scripths-import-policy-exact" $ \tmp -> do
                TIO.writeFile
                    (tmp </> "ok.hs")
                    ( T.unlines
                        [ "import qualified Data.Text.Lazy as TL"
                        , "-- $(not a splice)"
                        , "msg :: String"
                        , "msg = \"$(also not a splice)\""
                        ]
                    )
                let strictPolicy =
                        defaultImportPolicy
                            { ipAllowTH = False
                            , ipForbiddenImports = ["Data.Text"]
                            }
                    spec = ImportSpec (ImportLocal "./ok.hs" Nothing) "Ok" Nothing
                res <-
                    resolveImportsWithCache (tmp </> "cache") strictPolicy failingFetcher tmp [spec]
                case res of
                    Right [rm] -> rmName rm @?= "Ok"
                    other -> assertFailure ("expected Right [Ok], got: " ++ show other)
        , testCase "strips local packages: from remote imports" $
            withTempDir "scripths-import-strip" $ \tmp -> do
                let body = "-- cabal: packages: ../../secret\n-- cabal: build-depends: text\nx = 1\n"
                    digest = sha256Hex body
                    fetcher _ = pure (Right body)
                    spec =
                        ImportSpec
                            (ImportRemote "https://example.com/r.hs" Nothing)
                            "R"
                            (Just digest)
                res <-
                    resolveImportsWithCache (tmp </> "cache") defaultImportPolicy fetcher tmp [spec]
                case res of
                    Left err -> assertFailure (show err)
                    Right [rm] -> do
                        metaPackages (rmMeta rm) @?= []
                        metaDeps (rmMeta rm) @?= ["text"]
                    Right _ -> assertFailure "expected 1 module"
        , testCase "missing relative import outside CWD notes script directory" $
            withTempDir "scripths-import-notfound" $ \tmp -> do
                let spec = ImportSpec (ImportLocal "data/002/Test.hs" Nothing) "T" Nothing
                res <-
                    resolveImportsWithCache
                        (tmp </> "cache")
                        defaultImportPolicy
                        failingFetcher
                        tmp
                        [spec]
                case res of
                    Left (ImportNotFound msg) -> do
                        assertBool
                            ("expected path in: " ++ T.unpack msg)
                            ("data/002/Test.hs" `T.isInfixOf` msg)
                        assertBool
                            ("expected script directory note in: " ++ T.unpack msg)
                            ( "relative :import paths resolve against the script's directory"
                                `T.isInfixOf` msg
                            )
                    other -> assertFailure ("expected ImportNotFound, got: " ++ show other)
        , testCase "missing absolute import omits relative-path note" $
            withTempDir "scripths-import-notfound-abs" $ \tmp -> do
                let missingAbs = tmp </> "nope.hs"
                    spec = ImportSpec (ImportLocal missingAbs Nothing) "T" Nothing
                res <-
                    resolveImportsWithCache
                        (tmp </> "cache")
                        defaultImportPolicy
                        failingFetcher
                        tmp
                        [spec]
                case res of
                    Left (ImportNotFound msg) ->
                        assertBool
                            ("did not expect relative-path note in: " ++ T.unpack msg)
                            (not ("relative :import paths resolve against" `T.isInfixOf` msg))
                    other -> assertFailure ("expected ImportNotFound, got: " ++ show other)
        ]

failingFetcher :: Fetcher
failingFetcher url = pure (Left ("unexpected network fetch: " <> url))

withTempDir :: String -> (FilePath -> IO a) -> IO a
withTempDir name action = do
    sysTmp <- getTemporaryDirectory
    let dir = sysTmp </> name
    createDirectoryIfMissing True dir
    action dir `finally` removeDirectoryRecursive dir
