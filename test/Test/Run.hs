module Test.Run (runTests) where

import Control.Exception (finally)
import Data.Char (isAsciiLower, isDigit)
import Data.List (isInfixOf, isPrefixOf, sort)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import System.Directory (
    canonicalizePath,
    createDirectoryIfMissing,
    getTemporaryDirectory,
    removeDirectoryRecursive,
 )
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import ScriptHs.Parser (CabalMeta (..), Line (..), SourceRepoPin (..))
import ScriptHs.Run (
    PkgDbInfo (..),
    PkgDbState (..),
    WorkspacePkgFlag (..),
    applyUtf8ByteCap,
    cabalArgs,
    cabalExecGhciArgs,
    deriveProjectName,
    extraDepsMissingFromEnv,
    isPkgPrefixOf,
    propagateDownstreamStaleness,
    renderCabalFile,
    renderCabalFileWithModules,
    renderCabalProject,
    resolvePackageTarget,
    scriptGhciBody,
    usesTemplateHaskell,
    workspaceLinkerErrorHint,
 )

emptyMeta :: CabalMeta
emptyMeta = mempty

runTests :: TestTree
runTests =
    testGroup
        "Run"
        [ testGroup
            "cabalArgs"
            [ testCase "uses -ghci-script= and a prelude-free -e terminator for batch mode" $ do
                let args = cabalArgs "/proj" "/proj/script.ghci"
                    replyOpts = filter ("--repl-option=" `isPrefixOf`) args
                replyOpts
                    @?= [ "--repl-option=-ghci-script=/proj/script.ghci"
                        , "--repl-option=-e"
                        , "--repl-option=ScripthsInternalIO.hFlush(ScripthsInternalIO.stdout)"
                        ]
            , testCase
                "the -e terminator has no spaces (cabal splits --repl-option on whitespace)"
                $ do
                    let args = cabalArgs "/proj" "/proj/script.ghci"
                        eTerm = last (filter ("--repl-option=" `isPrefixOf`) args)
                    assertBool "no space in terminator" (' ' `notElem` eTerm)
            , testCase "includes --project-dir" $ do
                let args = cabalArgs "/proj" "/proj/script.ghci"
                assertBool "--project-dir present" $
                    any ("--project-dir=" `isPrefixOf`) args
            ]
        , testGroup
            "renderCabalProject"
            [ testCase "base case has the managed sentinel and packages: ." $ do
                let txt = renderCabalProject [] [] [] [] []
                assertBool "sentinel" (T.isInfixOf "managed by scripths" txt)
                assertBool "packages ." (T.isInfixOf "packages: ." txt)
            , testCase "local package dirs appear as packages entries" $ do
                let txt = renderCabalProject ["/abs/granite"] [] [] [] []
                assertBool "abs path" (T.isInfixOf "/abs/granite" txt)
            , testCase "git pin renders a source-repository-package stanza" $ do
                let pin = SourceRepoPin "https://x/repo" "abc123" (Just "sub")
                    txt = renderCabalProject [] [pin] [] [] []
                assertBool "stanza" (T.isInfixOf "source-repository-package" txt)
                assertBool "type" (T.isInfixOf "type: git" txt)
                assertBool "location" (T.isInfixOf "location: https://x/repo" txt)
                assertBool "tag" (T.isInfixOf "tag: abc123" txt)
                assertBool "subdir" (T.isInfixOf "subdir: sub" txt)
            , testCase "no package * stanza when no extra dirs are declared" $ do
                let txt = renderCabalProject [] [] [] [] []
                assertBool "no package *" (not (T.isInfixOf "package *" txt))
            , testCase "extra dirs render a package * stanza (applies to deps)" $ do
                let txt =
                        renderCabalProject
                            []
                            []
                            ["/opt/homebrew/opt/opencascade/lib"]
                            ["/opt/homebrew/opt/opencascade/include/opencascade"]
                            []
                assertBool "package * header" (T.isInfixOf "package *" txt)
                assertBool
                    "lib dir"
                    (T.isInfixOf "    extra-lib-dirs: /opt/homebrew/opt/opencascade/lib" txt)
                assertBool
                    "inc dir"
                    ( T.isInfixOf
                        "    extra-include-dirs: /opt/homebrew/opt/opencascade/include/opencascade"
                        txt
                    )
            , testCase "allow-newer renders an allow-newer line" $ do
                let txt =
                        renderCabalProject
                            []
                            []
                            []
                            []
                            ["reanimate-svg:transformers", "reanimate:aeson"]
                assertBool
                    "allow-newer line"
                    (T.isInfixOf "allow-newer: reanimate-svg:transformers, reanimate:aeson" txt)
            , testCase "no allow-newer line when empty" $ do
                let txt = renderCabalProject [] [] [] [] []
                assertBool "no allow-newer" (not (T.isInfixOf "allow-newer:" txt))
            ]
        , testGroup
            "deriveProjectName"
            [ testCase "sanitises to a readable stem, then a -h<hash> suffix" $ do
                let n = deriveProjectName "/a/b/probe.md"
                assertBool "readable stem" ("a-b-probe-md-h" `isPrefixOf` n)
                assertBool "no double dash" (not ("--" `isInfixOf` n))
            , testCase "collapses runs and trims so a leading _ is valid" $
                -- '/' then '_' would yield '--' (an empty cabal name component).
                assertBool "stem" ("x-probe-md-h" `isPrefixOf` deriveProjectName "/x/_probe.md")
            , testCase "distinct paths that sanitise alike do NOT collide" $
                -- foo.md and foo-md both sanitise to home-u-foo-md; the hash keeps
                -- them in separate ~/.scripths dirs.
                assertBool "differ" $
                    deriveProjectName "/home/u/foo.md" /= deriveProjectName "/home/u/foo-md"
            , testCase "is stable for the same path" $
                deriveProjectName "/home/u/x.md" @?= deriveProjectName "/home/u/x.md"
            , testCase "non-ASCII letters become dashes (cabal needs ASCII names)" $ do
                let n = deriveProjectName "/проект/данные.md"
                assertBool
                    "ASCII only"
                    (all (\c -> c == '-' || isAsciiLower c || isDigit c) n)
            , testCase "drops all-digit components (cabal rejects them)" $ do
                let n = deriveProjectName "/tmp/claude-1000/2024/notes.md"
                assertBool ("stem: " ++ n) ("tmp-claude-notes-md-h" `isPrefixOf` n)
            , testCase "an all-digit path still yields a valid name" $
                assertBool
                    "fallback stem"
                    ("scripths-script-h" `isPrefixOf` deriveProjectName "/123/456")
            , testCase "an all-symbol path still yields a valid name" $
                assertBool
                    "fallback stem"
                    ("scripths-script-h" `isPrefixOf` deriveProjectName "/---")
            ]
        , testGroup
            "renderCabalFile"
            [ testCase "always includes base and directory" $ do
                let txt = T.pack (renderCabalFile "p" [] emptyMeta)
                assertBool "base" (T.isInfixOf "base" txt)
                assertBool "directory" (T.isInfixOf "directory" txt)
            , testCase "enables OverloadedStrings by default" $ do
                let txt = T.pack (renderCabalFile "p" [] emptyMeta)
                assertBool "OverloadedStrings" (T.isInfixOf "OverloadedStrings" txt)
            , testCase "does not duplicate OverloadedStrings if also user-supplied" $ do
                let meta = emptyMeta{metaExts = ["OverloadedStrings"]}
                    n =
                        length (filter (== "OverloadedStrings") (words' (renderCabalFile "p" [] meta)))
                n @?= 1
            , testCase "adds local package names to build-depends" $ do
                let txt = T.pack (renderCabalFile "p" ["granite", "th-helpers"] emptyMeta)
                assertBool "granite dep" (T.isInfixOf "granite" txt)
                assertBool "th-helpers dep" (T.isInfixOf "th-helpers" txt)
            , testCase "dedups names already present in build-depends" $ do
                let meta = emptyMeta{metaDeps = ["granite"]}
                    txt = renderCabalFile "p" ["granite"] meta
                    occurrences = length (filter (== "granite") (words' txt))
                occurrences @?= 1
            , testCase "renders other-modules when imported modules are present" $ do
                let txt = T.pack (renderCabalFileWithModules "p" [] ["T", "Sol"] emptyMeta)
                assertBool "other-modules" (T.isInfixOf "other-modules:       T, Sol" txt)
            ]
        , testGroup
            "usesTemplateHaskell"
            [ testCase "detects the TemplateHaskell extension" $
                usesTemplateHaskell emptyMeta{metaExts = ["TemplateHaskell"]} [] @?= True
            , testCase "detects a template-haskell dependency" $
                usesTemplateHaskell emptyMeta{metaDeps = ["template-haskell"]} [] @?= True
            , testCase "detects a $(...) splice line" $
                usesTemplateHaskell emptyMeta [HaskellLine "$(declareTable db t)"] @?= True
            , testCase "detects the rewritten _ = (); splice form" $
                usesTemplateHaskell emptyMeta [HaskellLine "_ = (); declareTable db t"] @?= True
            , testCase "false for a plain notebook" $
                usesTemplateHaskell emptyMeta [HaskellLine "1 + 1", Import "import Data.List"]
                    @?= False
            ]
        , testGroup
            "scriptGhciBody"
            [ testCase "wraps a cell with a LINE pragma naming the script path + source line" $ do
                let body = scriptGhciBody "./examples/analysis.ghci" [(11, HaskellLine "duble 5")]
                assertBool
                    "tagged pragma"
                    (T.isInfixOf "{-# LINE 11 \"./examples/analysis.ghci\" #-}" body)
            , testCase "uses the original source line, not the rendered position" $ do
                let body =
                        scriptGhciBody
                            "f.ghci"
                            [(1, Import "import Data.Text"), (5, HaskellLine "x = 1")]
                assertBool "statement at line 5" (T.isInfixOf "{-# LINE 5 \"f.ghci\" #-}" body)
            , testCase "imports stay bare (a LINE pragma cannot attach at the prompt)" $ do
                let body =
                        scriptGhciBody
                            "f.ghci"
                            [(1, Import "import Data.Text"), (5, HaskellLine "x = 1")]
                assertBool "import not pragma'd" (not (T.isInfixOf "{-# LINE 1 " body))
            ]
        , testGroup
            "resolvePackageTarget"
            [ testCase
                "prefers cabal.project over root .cabal and expands globs & .cabal entries"
                $ do
                    sysTmp <- getTemporaryDirectory
                    let root = sysTmp </> "scripths-multi-pkg-test"
                    createDirectoryIfMissing True (root </> "pkg-a")
                    createDirectoryIfMissing True (root </> "pkg-b")
                    createDirectoryIfMissing True (root </> "nested" </> "pkg-c")
                    TIO.writeFile (root </> "root.cabal") "name: root\n"
                    TIO.writeFile (root </> "pkg-a" </> "pkg-a.cabal") "name: pkg-a\n"
                    TIO.writeFile (root </> "pkg-b" </> "pkg-b.cabal") "name: pkg-b\n"
                    TIO.writeFile (root </> "nested" </> "pkg-c" </> "pkg-c.cabal") "name: pkg-c\n"
                    TIO.writeFile
                        (root </> "cabal.project")
                        ( T.unlines
                            [ "packages:"
                            , "  ."
                            , "  pkg-*"
                            , "  nested/*/*.cabal"
                            ]
                        )
                    flip finally (removeDirectoryRecursive root) $ do
                        resDir <- resolvePackageTarget root
                        resFile <- resolvePackageTarget (root </> "cabal.project")
                        expected <-
                            sort
                                <$> mapM
                                    canonicalizePath
                                    [root, root </> "pkg-a", root </> "pkg-b", root </> "nested" </> "pkg-c"]
                        case resDir of
                            Right ds -> sort ds @?= expected
                            Left err -> assertFailure ("expected Right for dir, got Left: " ++ err)
                        case resFile of
                            Right ds -> sort ds @?= expected
                            Left err -> assertFailure ("expected Right for cabal.project file, got Left: " ++ err)
            ]
        , testGroup
            "workspace ABI staleness"
            [ testCase "isPkgPrefixOf does not confuse dataframe with dataframe-core" $ do
                isPkgPrefixOf "dataframe" "dataframe-3.12.0.0-inplace.conf" @?= True
                isPkgPrefixOf "dataframe" "dataframe-core-2.10.0.0-inplace.conf" @?= False
                isPkgPrefixOf "dataframe-core" "dataframe-core-2.10.0.0-inplace.conf" @?= True
            , testCase
                "propagateDownstreamStaleness marks downstream stale when upstream was rebuilt newer"
                $ do
                    let t1 = UTCTime (fromGregorian 2026 1 1) 100
                        t2 = UTCTime (fromGregorian 2026 1 1) 200
                        t3 = UTCTime (fromGregorian 2026 1 1) 300
                        -- core was rebuilt at t3, newer than ops (t1) and root (t2)
                        entries =
                            [ ("dataframe-core", PkgDbInfo PkgFresh (Just t3) [] Nothing)
                            ,
                                ( "dataframe-operations"
                                , PkgDbInfo PkgFresh (Just t1) ["dataframe-core-2.10.0.0-inplace"] Nothing
                                )
                            ,
                                ( "dataframe"
                                , PkgDbInfo PkgFresh (Just t2) ["dataframe-operations-2.10.0.0-inplace"] Nothing
                                )
                            ]
                        res = [(nm, pdiState i) | (nm, i) <- propagateDownstreamStaleness entries]
                    res
                        @?= [ ("dataframe-core", PkgFresh)
                            , ("dataframe-operations", PkgStale)
                            , ("dataframe", PkgStale)
                            ]
            , testCase "propagateDownstreamStaleness leaves consistent chain fresh" $ do
                let t1 = UTCTime (fromGregorian 2026 1 1) 100
                    t2 = UTCTime (fromGregorian 2026 1 1) 200
                    t3 = UTCTime (fromGregorian 2026 1 1) 300
                    entries =
                        [ ("dataframe-core", PkgDbInfo PkgFresh (Just t1) [] Nothing)
                        ,
                            ( "dataframe-operations"
                            , PkgDbInfo PkgFresh (Just t2) ["dataframe-core-2.10.0.0-inplace"] Nothing
                            )
                        ,
                            ( "dataframe"
                            , PkgDbInfo PkgFresh (Just t3) ["dataframe-operations-2.10.0.0-inplace"] Nothing
                            )
                        ]
                    res = [(nm, pdiState i) | (nm, i) <- propagateDownstreamStaleness entries]
                res
                    @?= [ ("dataframe-core", PkgFresh)
                        , ("dataframe-operations", PkgFresh)
                        , ("dataframe", PkgFresh)
                        ]
            , testCase "workspaceLinkerErrorHint proposes remedy on undefined symbol errors" $ do
                let err = "libHSdataframe-operations.so: undefined symbol: foo_info"
                case workspaceLinkerErrorHint "/code/dataframe" err of
                    Just h ->
                        assertBool
                            "mentions dist-newstyle"
                            ("/code/dataframe/dist-newstyle" `T.isInfixOf` h)
                    Nothing -> assertFailure "expected Just hint"
                workspaceLinkerErrorHint "/code/dataframe" "ordinary compile error" @?= Nothing
            , testCase
                "extraDepsMissingFromEnv omits packages already exposed in GHC_ENVIRONMENT"
                $ do
                    let envUnits =
                            [ "dataframe-3.12.0.0-inplace"
                            , "time-1.12.2-77d4"
                            , "text-2.1.3-3792"
                            ]
                    extraDepsMissingFromEnv envUnits ["time", "text", "split"] @?= ["split"]
                    extraDepsMissingFromEnv envUnits ["time"] @?= []
            , testCase
                "cabalExecGhciArgs uses -package-id for unit IDs and -package for extra deps"
                $ do
                    let args =
                            cabalExecGhciArgs
                                False
                                False
                                "/ws"
                                [ExposePackageId "dataframe-3.12.0.0-inplace", ExposePackage "split"]
                                emptyMeta
                                "/tmp/run.ghci"
                    assertBool
                        "has -package-id"
                        ("-package-id" `elem` args && "dataframe-3.12.0.0-inplace" `elem` args)
                    assertBool "has -package split" ("-package" `elem` args && "split" `elem` args)
            ]
        , testGroup
            "applyUtf8ByteCap"
            [ testCase "caps multi-byte UTF-8 text without splitting code points" $ do
                -- 'a' (1B), 'é' (2B), '€' (3B), '🚀' (4B) => total 10 bytes
                let s = "aé€🚀"
                applyUtf8ByteCap (Just 1) s @?= ("a", True)
                applyUtf8ByteCap (Just 2) s @?= ("a", True)
                applyUtf8ByteCap (Just 3) s @?= ("aé", True)
                applyUtf8ByteCap (Just 5) s @?= ("aé", True)
                applyUtf8ByteCap (Just 6) s @?= ("aé€", True)
                applyUtf8ByteCap (Just 9) s @?= ("aé€", True)
                applyUtf8ByteCap (Just 10) s @?= (s, False)
            , testCase "scales linearly on large UTF-8 input" $ do
                let big = T.replicate 50000 "é" -- 100,000 UTF-8 bytes
                    (capped, trunc) = applyUtf8ByteCap (Just 80000) big
                trunc @?= True
                T.length capped @?= 40000
            ]
        ]
  where
    -- crude tokenizer: split build-depends on commas/spaces for the dedup check
    words' = words . map (\c -> if c == ',' then ' ' else c)
