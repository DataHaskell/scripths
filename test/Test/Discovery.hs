{-# LANGUAGE OverloadedStrings #-}

module Test.Discovery (discoveryTests) where

import Data.Maybe (isJust)
import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import ScriptHs.Discovery
import ScriptHs.Json (parseJsonLine)
import ScriptHs.Notebook (validatePortableNotebook)
import ScriptHs.Run (defaultRunOptions)

discoveryTests :: TestTree
discoveryTests =
    testGroup
        "Discovery & Replay Validation"
        [ testGroup
            "parseBrowseOutput"
            [ testCase "parses single-line and multi-line type signatures" $ do
                let raw =
                        T.unlines
                            [ "-- defined locally"
                            , "packAll ::"
                            , "  [a] -> Int -> [[a]]"
                            , "dropShort :: [a] -> Int -> [[a]]"
                            ]
                    syms =
                        parseBrowseOutput "Orchard.Batch" "orchard" (Just "2.0.0") "local checkout" raw
                case syms of
                    [firstSym, _] -> do
                        smQualifiedName firstSym @?= "Orchard.Batch.packAll"
                        smType firstSym @?= "[a] -> Int -> [[a]]"
                        smImport firstSym @?= "import qualified Orchard.Batch as B"
                    other -> assertFailure ("expected 2 symbols, got " ++ show other)
            , testCase
                "preserves parenthesized qualified operators and simplifies package-qualified types"
                $ do
                    let raw =
                            T.unlines
                                [ "(DataFrame.Internal.|>) :: a -> (a -> b) -> b"
                                , "(dataframe-core-2.9.0.0:DataFrame.Internal.Expression.Operators..&&.) :: Expr Bool -> Expr Bool -> Expr Bool"
                                , "(dataframe-learn-2.8.0.0:internal:DataFrame.Synthesis.Internal.Sketch..&&?) :: Sketch Bool -> Sketch Bool -> Sketch Bool"
                                , "DataFrame.valueCounts :: (Ord a, dataframe-core-2.9.0.0:DataFrame.Internal.Column.Logical.Columnable a) => dataframe-learn-2.8.0.0:internal:DataFrame.Synthesis.Internal.Sketch.Sketch a -> dataframe-core-2.9.0.0:DataFrame.Internal.DataFrame.DataFrame -> [(a, Int)]"
                                ]
                        syms = parseBrowseOutput "DataFrame" "dataframe" (Just "2.9.0.0") "package" raw
                    case syms of
                        [opSym, dotOpSym, subOpSym, vcSym] -> do
                            smName opSym @?= "(|>)"
                            smName dotOpSym @?= "(.&&.)"
                            smName subOpSym @?= "(.&&?)"
                            smName vcSym @?= "valueCounts"
                            smType vcSym @?= "(Ord a, Columnable a) => Sketch a -> DataFrame -> [(a, Int)]"
                        other -> assertFailure ("expected 4 symbols, got " ++ show other)
            ]
        , testGroup
            "GHC environment & browse rendering"
            [ testCase "parseGhcEnvironment extracts package-db and package-id entries" $ do
                let envTxt =
                        T.unlines
                            [ "clear-package-db"
                            , "global-package-db"
                            , "package-db /home/u/.cabal/store/ghc-9.10.3/package.db"
                            , "package-id dataframe-core-2.9.0.0-abc123"
                            , "package-id dataframe-2.9.0.0-def456"
                            ]
                    (dbs, uids) = parseGhcEnvironment envTxt
                dbs @?= ["/home/u/.cabal/store/ghc-9.10.3/package.db"]
                matchPackageUnitId "dataframe" uids @?= Just "dataframe-2.9.0.0-def456"
                matchPackageUnitId "dataframe-core" uids
                    @?= Just "dataframe-core-2.9.0.0-abc123"
                matchPackageUnitId "missing" uids @?= Nothing
            , testCase
                "renderDiscoveryText for browse prints header once and omits placeholder package"
                $ do
                    let mk nm ty =
                            SymbolMatch
                                ("DataFrame." <> nm)
                                nm
                                "DataFrame"
                                ty
                                "package"
                                Nothing
                                "package"
                                "import qualified DataFrame as D"
                                Nothing
                        dr =
                            DiscoveryResult
                                { drKind = DiscoverBrowse
                                , drQuery = "DataFrame"
                                , drStatus = DiscoveryOk
                                , drExitCode = 0
                                , drPackages = []
                                , drMatches =
                                    [mk "valueCounts" "Expr a -> DataFrame -> [(a, Int)]", mk "empty" "DataFrame"]
                                , drRawText = Nothing
                                , drDiagnostics = []
                                , drMessage = Nothing
                                , drDurationMs = 5
                                }
                        txt = renderDiscoveryText dr
                    assertBool
                        "has single Module header"
                        ("Module    DataFrame\n" `T.isPrefixOf` txt)
                    assertBool
                        "omits placeholder package"
                        (not ("Package   package" `T.isInfixOf` txt))
                    length (filter ("Import    " `T.isPrefixOf`) (T.lines txt)) @?= 1
                    assertBool
                        "lists valueCounts"
                        ("valueCounts :: Expr a -> DataFrame -> [(a, Int)]" `T.isInfixOf` txt)
            ]
        , testGroup
            "rankMatches"
            [ testCase "ranks exact match above prefix and substring deterministically" $ do
                let mk nm ty =
                        SymbolMatch
                            ("Orchard.Batch." <> nm)
                            nm
                            "Orchard.Batch"
                            ty
                            "orchard"
                            (Just "2.0.0")
                            "local checkout"
                            "import qualified Orchard.Batch as B"
                    syms =
                        [ mk "repackAll" "[a] -> Int -> [[a]]" Nothing
                        , mk "packAll" "[a] -> Int -> [[a]]" (Just "Split into batches")
                        , mk "packAllStrict" "[a] -> Int -> [[a]]" Nothing
                        ]
                map smName (rankMatches "packAll" syms)
                    @?= ["packAll", "packAllStrict", "repackAll"]
            , testCase "matches type queries with arrows" $ do
                let mk nm ty =
                        SymbolMatch
                            ("Orchard.Batch." <> nm)
                            nm
                            "Orchard.Batch"
                            ty
                            "orchard"
                            (Just "2.0.0")
                            "local checkout"
                            "import qualified Orchard.Batch as B"
                            Nothing
                    syms =
                        [ mk "packAll" "[a] -> Int -> [[a]]"
                        , mk "version" "String"
                        ]
                map smName (rankMatches "[a] -> Int -> [[a]]" syms) @?= ["packAll"]
            ]
        , testGroup
            "filterBrowseMatches"
            [ testCase "filters by case-insensitive grep-like regex on symbol names only" $ do
                let mk nm ty doc =
                        SymbolMatch
                            { smQualifiedName = "DataFrame." <> nm
                            , smName = nm
                            , smModule = "DataFrame"
                            , smType = ty
                            , smPackage = "dataframe"
                            , smVersion = Just "3.12.0.0"
                            , smOrigin = "local checkout"
                            , smImport = "import qualified DataFrame as D"
                            , smDoc = doc
                            }
                    syms =
                        [ mk
                            "derive"
                            "Text -> Expr a -> DataFrame -> DataFrame"
                            (Just "Add a computed column.")
                        , mk "deriveWithExpr" "Text -> Expr a -> DataFrame -> (Expr a, DataFrame)" Nothing
                        , mk "displayWide" "DataFrame -> IO ()" Nothing
                        , mk "explode" "ExplodeOp a => Expr a -> DataFrame -> DataFrame" Nothing
                        , mk
                            "fold"
                            "(a -> DataFrame -> DataFrame) -> [a] -> DataFrame -> DataFrame"
                            Nothing
                        , mk "groupBy" "[Text] -> DataFrame -> GroupedDataFrame" Nothing
                        , mk "NullEq" "NumericWidenOp a b => NullEq a b" Nothing
                        , mk "ungroup" "GroupedDataFrame -> DataFrame" Nothing
                        , mk
                            "(|||)"
                            "TypedDataFrame left -> TypedDataFrame right -> TypedDataFrame (Append left right)"
                            Nothing
                        ]
                fmap (map smName) (filterBrowseMatches [] syms) @?= Right (map smName syms)
                fmap (map smName) (filterBrowseMatches ["^(fold|explode|derive)"] syms)
                    @?= Right ["derive", "deriveWithExpr", "explode", "fold"]
                fmap (map smName) (filterBrowseMatches ["^derive$"] syms)
                    @?= Right ["derive"]
                fmap (map smName) (filterBrowseMatches ["^(un)?group"] syms)
                    @?= Right ["groupBy", "ungroup"]
                -- Matches symbol names only, so "wide" does not match NumericWidenOp in NullEq's type
                fmap (map smName) (filterBrowseMatches ["pivot|wide|long|unpivot|melt"] syms)
                    @?= Right ["displayWide"]
                fmap (map smName) (filterBrowseMatches ["fold", "explode"] syms)
                    @?= Right ["explode", "fold"]
                fmap (map smName) (filterBrowseMatches ["derive.+expr$"] syms)
                    @?= Right ["deriveWithExpr"]
                fmap (map smName) (filterBrowseMatches ["^[a-f].*e$"] syms)
                    @?= Right ["derive", "displayWide", "explode"]
                -- Anchored operator patterns match parenthesized operator names like (|||)
                fmap (map smName) (filterBrowseMatches ["^(union|\\|\\|\\|)$"] syms)
                    @?= Right ["(|||)"]
                fmap (map smName) (filterBrowseMatches ["^\\(\\|\\|\\|\\)$"] syms)
                    @?= Right ["(|||)"]
                -- Uppercase escapes (\D, \W, \S) remain negated despite case-insensitive matching
                fmap
                    (map smName)
                    (filterBrowseMatches ["^\\D+$"] (mk "col2" "Int" Nothing : syms))
                    @?= Right (map smName syms)
                fmap (map smName) (filterBrowseMatches ["\\W"] syms)
                    @?= Right ["(|||)"]
                fmap (map smName) (filterBrowseMatches ["^\\S+$"] syms)
                    @?= Right (map smName syms)
                assertBool
                    "rejects unclosed group"
                    (isLeft (filterBrowseMatches ["(fold"] syms))
                assertBool
                    "rejects unclosed char class"
                    (isLeft (filterBrowseMatches ["[a-z"] syms))
            ]
        , testGroup
            "encodeDiscoveryJson"
            [ testCase "encodes valid JSON with schema_version 1" $ do
                let dr =
                        DiscoveryResult
                            { drKind = DiscoverSearch
                            , drQuery = "rollingMean"
                            , drStatus = DiscoveryNotFound
                            , drExitCode = 0
                            , drPackages = []
                            , drMatches = []
                            , drRawText = Nothing
                            , drDiagnostics = []
                            , drMessage = Just "No matching exports found for 'rollingMean'."
                            , drDurationMs = 15
                            }
                    enc = encodeDiscoveryJson dr
                assertBool "parseable JSON" (isJust (parseJsonLine enc))
                assertBool "not_found status" ("\"status\":\"not_found\"" `T.isInfixOf` enc)
            ]
        , testGroup
            "validatePortableNotebook"
            [ testCase "allows ordinary illustrative code fences (python, sh, json)" $ do
                let md =
                        T.unlines
                            [ "# Report"
                            , "```python"
                            , "print('illustrative only')"
                            , "```"
                            , "```haskell"
                            , "1 + 1"
                            , "```"
                            ]
                validatePortableNotebook md @?= Right ()
            , testCase "splitQualified handles operators with dots safely" $ do
                splitQualified "(.)" @?= (Nothing, "(.)")
                splitQualified "Data.Bits..&." @?= (Just "Data.Bits", ".&.")
                splitQualified "Orchard.Batch.packAll" @?= (Just "Orchard.Batch", "packAll")
            , testCase "sanitizeSingleLineExpr collapses newlines into single command" $ do
                sanitizeSingleLineExpr "1 +\n  2" @?= "1 + 2"
            , testCase
                "browseModule rejects invalid/newline-injected module names immediately"
                $ do
                    res <- browseModule defaultRunOptions "Prelude\n:! echo pwn"
                    drStatus res @?= DiscoveryFailed
                    drExitCode res @?= 2
            , testCase
                "validatePortableNotebook allows -- compile and rejects widgets and python:exec"
                $ do
                    let mdCompile = "```haskell\n-- compile\nx = 1\n```\n"
                        mdWidget = "<!-- sabela:widget slider -->\n```haskell\n1\n```\n"
                        mdPyExec = "```python:exec\nprint(1)\n```\n"
                    validatePortableNotebook mdCompile @?= Right ()
                    assertBool "rejects widget" (isLeft (validatePortableNotebook mdWidget))
                    assertBool "rejects python:exec" (isLeft (validatePortableNotebook mdPyExec))
            ]
        ]
  where
    isLeft (Left _) = True
    isLeft (Right _) = False
