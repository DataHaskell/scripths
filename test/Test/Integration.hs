{-# LANGUAGE OverloadedStrings #-}

module Test.Integration (integrationTests) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Data.Maybe (isJust)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory (
    createDirectoryIfMissing,
    getTemporaryDirectory,
    removeDirectoryRecursive,
 )
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

import ScriptHs.Diagnostic (
    CellResult (..),
    Diagnostic (..),
    DiagnosticKind (..),
    RunResult (..),
    RunStatus (..),
    encodeRunResultJson,
 )
import ScriptHs.Discovery (
    DiscoveryResult (..),
    DiscoveryStatus (..),
    SymbolMatch (..),
    browseModule,
    infoSymbol,
    searchApi,
    typeExpr,
 )
import ScriptHs.Json (parseJsonLine)
import ScriptHs.Markdown
import ScriptHs.Notebook (executeNotebook, processNotebook)
import ScriptHs.Parser (parseScriptNumbered)
import ScriptHs.Run (RunOptions (..), defaultRunOptions, executeScript)

withIntegration :: IO () -> IO ()
withIntegration act = do
    gated <- lookupEnv "SCRIPTHS_INTEGRATION"
    case gated of
        Nothing -> pure ()
        Just _ -> act

integrationTests :: TestTree
integrationTests =
    testGroup
        "Integration (gated by SCRIPTHS_INTEGRATION=1)"
        [ testCase "a NoImplicitPrelude notebook runs and renders, no internals leaked" $
            withIntegration $ do
                let nb =
                        T.unlines
                            [ "# Integration"
                            , ""
                            , "```haskell"
                            , "-- cabal: default-extensions: NoImplicitPrelude"
                            , "import Prelude (String)"
                            , "\"rendered-ok\" :: String"
                            , "```"
                            ]
                out <-
                    processNotebook
                        defaultRenderOptions
                        defaultRunOptions
                        "/tmp/scripths-integration.md"
                        nb
                assertBool "renders the cell value" ("rendered-ok" `T.isInfixOf` out)
                assertBool
                    "no ScripthsInternal leak"
                    (not ("ScripthsInternal" `T.isInfixOf` out))
                assertBool
                    "no scripthsAutoPrint leak"
                    (not ("scripthsAutoPrint" `T.isInfixOf` out))
                assertBool "no block-marker leak" (not ("SCRIPTHS_BLOCK" `T.isInfixOf` out))
                assertBool "no compile error" (not ("error:" `T.isInfixOf` out))
        , testCase ":import loads local test and solution modules end-to-end" $
            withIntegration $ do
                sysTmp <- getTemporaryDirectory
                let dir = sysTmp </> "scripths-import-e2e"
                createDirectoryIfMissing True dir
                TIO.writeFile
                    (dir </> "test_mod.ghci")
                    ( T.unlines
                        [ "runTest :: (Int -> Int) -> String"
                        , "runTest f = if f 20 == 42 then \"PASS-42\" else \"FAIL\""
                        ]
                    )
                TIO.writeFile
                    (dir </> "sol.hs")
                    ( T.unlines
                        [ "solve :: Int -> Int"
                        , "solve x = x * 2 + 2"
                        ]
                    )
                let nb =
                        T.unlines
                            [ "# E2E Import"
                            , ""
                            , "```haskell"
                            , ":import ./test_mod.ghci as T"
                            , ":import ./sol.hs as Sol"
                            , "T.runTest Sol.solve"
                            , "```"
                            ]
                out <-
                    processNotebook
                        defaultRenderOptions
                        defaultRunOptions
                        (dir </> "runner.md")
                        nb
                removeDirectoryRecursive dir
                assertBool
                    ("expected PASS-42 in:\n" ++ T.unpack out)
                    ("PASS-42" `T.isInfixOf` out)
        , testCase
            "R4: failed statement followed by DONE fails with exit code 1 and line info"
            $ withIntegration
            $ do
                let src =
                        T.unlines
                            [ "squares = [1, 4, 9]"
                            , "square 5"
                            , "putStrLn \"DONE\""
                            ]
                    (sf, numbered) = parseScriptNumbered src
                res <-
                    executeScript defaultRunOptions "/tmp/scripths-task10-broken.ghci" sf numbered
                rrStatus res @?= RunFailed
                rrExitCode res @?= 1
                let diags = concatMap crDiagnostics (rrCells res)
                assertBool
                    "has NameError diagnostic"
                    (any (\d -> diagKind d == NameError) diags)
                assertBool "reports line 2" (any (\d -> diagLine d == Just 2) diags)
                assertBool
                    "JSON is parseable"
                    (isJust (parseJsonLine (encodeRunResultJson res)))
        , testCase "R4: printing 'error' and silent <- bind both pass" $
            withIntegration $ do
                let src =
                        T.unlines
                            [ "putStrLn \"error\""
                            , "x <- pure (42 :: Int)"
                            ]
                    (sf, numbered) = parseScriptNumbered src
                res <-
                    executeScript defaultRunOptions "/tmp/scripths-error-word.ghci" sf numbered
                rrStatus res @?= RunOk
                rrExitCode res @?= 0
        , testCase "R4: runtime exception followed by DONE fails with RuntimeError" $
            withIntegration $ do
                let src =
                        T.unlines
                            [ "error \"boom\" :: IO ()"
                            , "putStrLn \"DONE\""
                            ]
                    (sf, numbered) = parseScriptNumbered src
                res <-
                    executeScript defaultRunOptions "/tmp/scripths-runtime-exc.ghci" sf numbered
                rrStatus res @?= RunFailed
                rrExitCode res @?= 1
                let diags = concatMap crDiagnostics (rrCells res)
                assertBool "has RuntimeError" (any (\d -> diagKind d == RuntimeError) diags)
        , testCase
            "R2 & R3: local Orchard discovery, honest absence, and live edit invalidation"
            $ withIntegration
            $ do
                sysTmp <- getTemporaryDirectory
                let dir = sysTmp </> "scripths-orchard-e2e"
                createDirectoryIfMissing True (dir </> "src" </> "Orchard")
                TIO.writeFile
                    (dir </> "orchard.cabal")
                    ( T.unlines
                        [ "cabal-version: 3.0"
                        , "name: orchard"
                        , "version: 2.0.0"
                        , "build-type: Simple"
                        , "library"
                        , "  exposed-modules: Orchard.Batch"
                        , "  hs-source-dirs: src"
                        , "  build-depends: base >= 4 && < 5"
                        , "  default-language: Haskell2010"
                        ]
                    )
                TIO.writeFile
                    (dir </> "src" </> "Orchard" </> "Batch.hs")
                    ( T.unlines
                        [ "module Orchard.Batch (packAll) where"
                        , "-- | Split a list into batches keeping the final short batch."
                        , "packAll :: [a] -> Int -> [[a]]"
                        , "packAll [] _ = []"
                        , "packAll xs n = let (h, t) = splitAt n xs in h : packAll t n"
                        ]
                    )
                let opts = defaultRunOptions{roPackages = [dir]}
                sr <- searchApi opts 5 "batch"
                drStatus sr @?= DiscoveryOk
                drExitCode sr @?= 0
                assertBool "finds packAll" (any (\m -> smName m == "packAll") (drMatches sr))

                absent <- searchApi opts 5 "rollingMean"
                drStatus absent @?= DiscoveryNotFound
                drExitCode absent @?= 0
                drMatches absent @?= []

                tr <- typeExpr opts "Orchard.Batch.packAll [1,2,3 :: Int]"
                drStatus tr @?= DiscoveryOk
                assertBool
                    "type has [[Int]]"
                    (maybe False ("[[Int]]" `T.isInfixOf`) (drRawText tr))

                ir <- infoSymbol opts "Orchard.Batch.packAll"
                drStatus ir @?= DiscoveryOk

                -- Edit local source and verify browse immediately sees the new export (R2, R7)
                TIO.writeFile
                    (dir </> "src" </> "Orchard" </> "Batch.hs")
                    ( T.unlines
                        [ "module Orchard.Batch (packAll, batchCount) where"
                        , "packAll :: [a] -> Int -> [[a]]"
                        , "packAll [] _ = []"
                        , "packAll xs n = let (h, t) = splitAt n xs in h : packAll t n"
                        , "batchCount :: [a] -> Int -> Int"
                        , "batchCount xs n = length (packAll xs n)"
                        ]
                    )
                br <- browseModule opts "Orchard.Batch"
                drStatus br @?= DiscoveryOk
                assertBool
                    "sees updated batchCount export"
                    (any (\m -> smName m == "batchCount") (drMatches br))
                removeDirectoryRecursive dir
        , testCase "R5: timeout terminates child and returns exit code 124" $
            withIntegration $ do
                let src = "Control.Concurrent.threadDelay 10000000\n"
                    (sf, numbered) = parseScriptNumbered src
                    opts = defaultRunOptions{roTimeoutMs = Just 1500}
                res <- executeScript opts "/tmp/scripths-timeout.ghci" sf numbered
                rrStatus res @?= RunTimeout
                rrExitCode res @?= 124
        , testCase "R5: max-output truncates and keeps valid JSON" $
            withIntegration $ do
                let src = "putStrLn (replicate 400 'x')\n"
                    (sf, numbered) = parseScriptNumbered src
                    opts = defaultRunOptions{roMaxOutputBytes = Just 64}
                res <- executeScript opts "/tmp/scripths-maxout.ghci" sf numbered
                rrStatus res @?= RunOk
                rrTruncated res @?= True
                assertBool "JSON parseable" (isJust (parseJsonLine (encodeRunResultJson res)))
        , testCase "R5: offline mode fails without fetching nonexistent package (exit 3)" $
            withIntegration $ do
                let src = "-- cabal: build-depends: nonexistent-scripths-pkg-xyz\n1 + 1\n"
                    (sf, numbered) = parseScriptNumbered src
                    opts = defaultRunOptions{roOffline = True}
                res <- executeScript opts "/tmp/scripths-offline.ghci" sf numbered
                rrStatus res @?= RunInfraError
                rrExitCode res @?= 3
        , testCase "R6: notebook double refresh is byte-identical" $
            withIntegration $ do
                let nb =
                        T.unlines
                            [ "# Report"
                            , ""
                            , "```haskell"
                            , "sum [1..10 :: Int]"
                            , "```"
                            ]
                (r1, md1) <-
                    executeNotebook defaultRenderOptions defaultRunOptions "/tmp/scripths-r6.md" nb
                (r2, md2) <-
                    executeNotebook defaultRenderOptions defaultRunOptions "/tmp/scripths-r6.md" md1
                rrExitCode r1 @?= 0
                rrExitCode r2 @?= 0
                md1 @?= md2
        , testCase
            "R5: multi-cell max-output truncates only overflowing cell, preserving later cells"
            $ withIntegration
            $ do
                let nb =
                        T.unlines
                            [ "# Multi-cell"
                            , "```haskell"
                            , "putStrLn (replicate 400 'x')"
                            , "```"
                            , "```haskell"
                            , "putStrLn \"SECOND-OK\""
                            , "```"
                            ]
                    opts = defaultRunOptions{roMaxOutputBytes = Just 32}
                (res, _) <-
                    executeNotebook defaultRenderOptions opts "/tmp/scripths-multicell-cap.md" nb
                rrExitCode res @?= 0
                case rrCells res of
                    [c1, c2] -> do
                        crTruncated c1 @?= True
                        crTruncated c2 @?= False
                        assertBool "cell 2 preserved" ("SECOND-OK" `T.isInfixOf` crStdout c2)
                    other -> assertBool ("expected 2 cells, got " ++ show (length other)) False
        , testCase "shebang script executes without parse error" $
            withIntegration $ do
                let src = "#!/usr/bin/env scripths\nputStrLn \"SHEBANG-OK\"\n"
                    (sf, numbered) = parseScriptNumbered src
                res <- executeScript defaultRunOptions "/tmp/scripths-shebang.ghci" sf numbered
                rrExitCode res @?= 0
                assertBool
                    "ran cleanly"
                    (any (("SHEBANG-OK" `T.isInfixOf`) . crStdout) (rrCells res))
        , testCase "P1 #1: compile error inside :import module surfaces actual diagnostic" $
            withIntegration $ do
                sysTmp <- getTemporaryDirectory
                let dir = sysTmp </> "scripths-import-err-e2e"
                createDirectoryIfMissing True dir
                TIO.writeFile
                    (dir </> "bad.hs")
                    ( T.unlines
                        [ "x :: Int"
                        , "x = \"not-an-int\""
                        ]
                    )
                let src = ":import ./bad.hs as Bad\nBad.x\n"
                    (sf, numbered) = parseScriptNumbered src
                res <- executeScript defaultRunOptions (dir </> "main.ghci") sf numbered
                removeDirectoryRecursive dir
                rrStatus res @?= RunFailed
                rrExitCode res @?= 1
                let diags = concatMap crDiagnostics (rrCells res)
                assertBool
                    ("expected TypeError in diagnostics: " ++ show diags)
                    (any (\d -> diagKind d == TypeError) diags)
        , testCase "P1 #3: LANGUAGE and OPTIONS_GHC pragmas execute cleanly in GHCi" $
            withIntegration $ do
                let src =
                        T.unlines
                            [ "{-# LANGUAGE BangPatterns #-}"
                            , "{-# OPTIONS_GHC -O2 #-}"
                            , "let !n = (41 :: Int) + 1"
                            , "print n"
                            ]
                    (sf, numbered) = parseScriptNumbered src
                res <- executeScript defaultRunOptions "/tmp/scripths-pragmas.ghci" sf numbered
                rrExitCode res @?= 0
                assertBool "printed 42" (any (("42" `T.isInfixOf`) . crStdout) (rrCells res))
        , testCase
            "P2 #9: user output containing ---SCRIPTHS_ is preserved when not truncated"
            $ withIntegration
            $ do
                let src = "putStrLn \"before---SCRIPTHS_DATA---after\"\n"
                    (sf, numbered) = parseScriptNumbered src
                res <-
                    executeScript defaultRunOptions "/tmp/scripths-literal-marker.ghci" sf numbered
                rrExitCode res @?= 0
                assertBool
                    "preserves literal ---SCRIPTHS_ text"
                    (any (("before---SCRIPTHS_DATA---after" `T.isInfixOf`) . crStdout) (rrCells res))
        , testCase
            "R7: parallel executions of the same script path do not clobber each other"
            $ withIntegration
            $ do
                let src = "sum [1..100 :: Int]\n"
                    (sf, numbered) = parseScriptNumbered src
                    path = "/tmp/scripths-parallel.ghci"
                v1 <- newEmptyMVar
                v2 <- newEmptyMVar
                _ <- forkIO $ executeScript defaultRunOptions path sf numbered >>= putMVar v1
                _ <- forkIO $ executeScript defaultRunOptions path sf numbered >>= putMVar v2
                r1 <- takeMVar v1
                r2 <- takeMVar v2
                rrExitCode r1 @?= 0
                rrExitCode r2 @?= 0
        ]
