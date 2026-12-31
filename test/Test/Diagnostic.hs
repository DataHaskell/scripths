{-# LANGUAGE OverloadedStrings #-}

module Test.Diagnostic (diagnosticTests) where

import Data.Maybe (isJust)
import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import ScriptHs.Diagnostic
import ScriptHs.Json (parseJsonLine)

diagnosticTests :: TestTree
diagnosticTests =
    testGroup
        "Diagnostic & JSON"
        [ testGroup
            "GHC JSON diagnostics"
            [ testCase "parses name error with native code, location, and suggestion" $ do
                let raw =
                        "{\"version\":\"1.0\",\"ghcVersion\":\"ghc-9.10.3\",\"span\":{\"file\":\"solve.ghci\",\"start\":{\"line\":3,\"column\":1},\"end\":{\"line\":3,\"column\":7}},\"severity\":\"Error\",\"code\":88464,\"message\":[\"Variable not in scope: square\"],\"hints\":[\"Perhaps use `squares' (line 1)\"]}"
                    (diags, userErr) = parseStderrDiagnostics raw
                userErr @?= ""
                case diags of
                    [d] -> do
                        diagKind d @?= NameError
                        diagCode d @?= Just "GHC-88464"
                        diagFile d @?= Just "solve.ghci"
                        diagLine d @?= Just 3
                        diagColumn d @?= Just 1
                        diagMessage d @?= "Variable not in scope: square"
                        diagSuggestions d @?= ["squares"]
                        isErrorDiagnostic d @?= True
                    other -> assertFailure ("expected 1 diagnostic, got " ++ show other)
            , testCase "parses warning without failing cell" $ do
                let raw =
                        "{\"version\":\"1.0\",\"ghcVersion\":\"ghc-9.10.3\",\"span\":{\"file\":\"a.ghci\",\"start\":{\"line\":1,\"column\":1}},\"severity\":\"Warning\",\"code\":63394,\"message\":[\"partial function\"],\"hints\":[]}"
                    (diags, _) = parseStderrDiagnostics raw
                case diags of
                    [d] -> do
                        diagKind d @?= Warning
                        isErrorDiagnostic d @?= False
                    other -> assertFailure ("expected 1 diagnostic, got " ++ show other)
            ]
        , testGroup
            "GHC text diagnostics fallback"
            [ testCase "parses standard GHC text error with code" $ do
                let raw =
                        T.unlines
                            [ "solve.ghci:4:5: error: [GHC-83865]"
                            , "    Couldn't match expected type 'Int' with actual type 'String'"
                            ]
                    (diags, userErr) = parseStderrDiagnostics raw
                userErr @?= ""
                case diags of
                    [d] -> do
                        diagKind d @?= TypeError
                        diagCode d @?= Just "GHC-83865"
                        diagFile d @?= Just "solve.ghci"
                        diagLine d @?= Just 4
                        diagColumn d @?= Just 5
                    other -> assertFailure ("expected 1 diagnostic, got " ++ show other)
            , testCase "parses multi-line parenthesized span (GHC < 9.10)" $ do
                let raw =
                        T.unlines
                            [ "solve.ghci:(4,5)-(6,10): error:"
                            , "    Couldn't match expected type 'Int' with actual type 'Bool'"
                            ]
                    (diags, userErr) = parseStderrDiagnostics raw
                userErr @?= ""
                case diags of
                    [d] -> do
                        diagKind d @?= TypeError
                        diagFile d @?= Just "solve.ghci"
                        diagLine d @?= Just 4
                        diagColumn d @?= Just 5
                    other -> assertFailure ("expected 1 diagnostic, got " ++ show other)
            , testCase "parses <no location info>: error:" $ do
                let raw = "<no location info>: error: unknown flag '-fbad-flag'\n"
                    (diags, userErr) = parseStderrDiagnostics raw
                userErr @?= ""
                case diags of
                    [d] -> isErrorDiagnostic d @?= True
                    other -> assertFailure ("expected 1 diagnostic, got " ++ show other)
            ]
        , testGroup
            "Runtime exceptions and user stderr"
            [ testCase "parses *** Exception with CallStack location" $ do
                let raw =
                        T.unlines
                            [ "*** Exception: boom"
                            , "CallStack (from HasCallStack):"
                            , "  error, called at solve.ghci:5:1 in interactive:Ghci3"
                            ]
                    (diags, userErr) = parseStderrDiagnostics raw
                userErr @?= ""
                case diags of
                    [d] -> do
                        diagKind d @?= RuntimeError
                        diagFile d @?= Just "solve.ghci"
                        diagLine d @?= Just 5
                        isErrorDiagnostic d @?= True
                    other -> assertFailure ("expected 1 diagnostic, got " ++ show other)
            , testCase "ordinary user stderr containing 'error' does NOT produce a diagnostic" $ do
                let raw = "error\nsomething failed: error in user log\n"
                    (diags, userErr) = parseStderrDiagnostics raw
                diags @?= []
                userErr @?= raw
            ]
        , testGroup
            "JSON encoding"
            [ testCase
                "encodeRunResultJson produces valid parseable JSON with schema_version 1"
                $ do
                    let rr =
                            RunResult
                                { rrStatus = RunFailed
                                , rrExitCode = 1
                                , rrPackages = [PackageEntry "orchard" (Just "2.0.0") "local checkout"]
                                , rrCells =
                                    [ CellResult
                                        { crId = "1"
                                        , crStatus = CellFailed
                                        , crStdout = "line1\n\"quoted\"\n"
                                        , crStderr = ""
                                        , crDiagnostics =
                                            [ Diagnostic
                                                { diagKind = NameError
                                                , diagCode = Just "GHC-88464"
                                                , diagFile = Just "solve.ghci"
                                                , diagLine = Just 3
                                                , diagColumn = Just 1
                                                , diagMessage = "Variable not in scope: square"
                                                , diagSuggestions = ["squares"]
                                                }
                                            ]
                                        , crTruncated = False
                                        }
                                    ]
                                , rrDurationMs = 42
                                , rrTruncated = False
                                , rrError = Nothing
                                }
                        encoded = encodeRunResultJson rr
                    assertBool "valid JSON" (isJust (parseJsonLine encoded))
                    assertBool "schema_version 1" ("\"schema_version\":1" `T.isInfixOf` encoded)
                    assertBool "status failed" ("\"status\":\"failed\"" `T.isInfixOf` encoded)
                    assertBool
                        "suggestions included"
                        ("\"suggestions\":[\"squares\"]" `T.isInfixOf` encoded)
            ]
        ]
