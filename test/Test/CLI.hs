module Test.CLI (cliTests) where

import Data.List (isInfixOf)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import ScriptHs.CLI.Help (helpText)
import ScriptHs.CLI.Types
import ScriptHs.Markdown (RenderMode (..))

expectRight :: (Show e) => Either e a -> IO a
expectRight (Right x) = pure x
expectRight (Left e) = assertFailure ("expected Right, got Left: " ++ show e)

cliTests :: TestTree
cliTests =
    testGroup
        "CLI"
        [ testGroup
            "parseArgs"
            [ testCase "parses -e expression" $ do
                a <- expectRight (parseArgs ["-e", "sum [1..100]"])
                argEval a @?= ["sum [1..100]"]
                argCommand a @?= CmdRun
            , testCase "accumulates repeated -e/--eval expressions in order" $ do
                a <-
                    expectRight $
                        parseArgs
                            ["-e", "import Data.List", "--eval", "sort [3,1,2]", "--eval=length [1..5]"]
                argEval a @?= ["import Data.List", "sort [3,1,2]", "length [1..5]"]
                argCommand a @?= CmdRun
            , testCase "parses repeated -d dependencies" $ do
                a <- expectRight (parseArgs ["-d", "text", "-d", "containers", "solve.ghci"])
                argDeps a @?= ["text", "containers"]
                argScript a @?= Just "solve.ghci"
            , testCase "parses --project and --package identically" $ do
                a <-
                    expectRight
                        (parseArgs ["--project", "./orchard", "-p", "./extra", "solve.ghci"])
                argPackages a @?= ["./orchard", "./extra"]
            , testCase "parses --json --strict --timeout --max-output --offline" $ do
                a <-
                    expectRight $
                        parseArgs
                            [ "--json"
                            , "--strict"
                            , "--timeout"
                            , "30s"
                            , "--max-output"
                            , "16KB"
                            , "--offline"
                            , "--verbose"
                            , "solve.ghci"
                            ]
                argJson a @?= True
                argStrict a @?= True
                argTimeoutMs a @?= Just 30000
                argMaxOutputBytes a @?= Just 16384
                argOffline a @?= True
                argVerbose a @?= True
            , testCase "parses discovery subcommands" $ do
                s <-
                    expectRight
                        (parseArgs ["search", "batch", "--project", "./orchard", "--limit", "3"])
                argCommand s @?= CmdSearch (Just "batch")
                argPackages s @?= ["./orchard"]
                argLimit s @?= 3

                b <- expectRight (parseArgs ["browse", "Orchard.Batch", "--project=./orchard"])
                argCommand b @?= CmdBrowse (Just "Orchard.Batch")
                argMatch b @?= []

                bm <-
                    expectRight $
                        parseArgs ["browse", "DataFrame", "-m", "group", "--match=^(fold|unnest)"]
                argCommand bm @?= CmdBrowse (Just "DataFrame")
                argMatch bm @?= ["group", "^(fold|unnest)"]

                i <- expectRight (parseArgs ["info", "Orchard.Batch.packAll"])
                argCommand i @?= CmdInfo (Just "Orchard.Batch.packAll")

                t <- expectRight (parseArgs ["type", "Orchard.Batch.packAll [1,2,3 :: Int]"])
                argCommand t @?= CmdType (Just "Orchard.Batch.packAll [1,2,3 :: Int]")
            , testCase "parses global flags before subcommands" $ do
                a <-
                    expectRight (parseArgs ["--json", "--project", "./orchard", "search", "batch"])
                argJson a @?= True
                argPackages a @?= ["./orchard"]
                argCommand a @?= CmdSearch (Just "batch")
            , testCase
                "parses negative expressions in discovery subcommands with or without --"
                $ do
                    a1 <- expectRight (parseArgs ["type", "-1 + 2"])
                    argCommand a1 @?= CmdType (Just "-1 + 2")
                    a2 <- expectRight (parseArgs ["type", "--", "-1 + 2"])
                    argCommand a2 @?= CmdType (Just "-1 + 2")
            , testCase "parses explicit stdin '-' argument" $ do
                a <- expectRight (parseArgs ["-d", "text", "-"])
                argScript a @?= Just "-"
                argDeps a @?= ["text"]
            , testCase "parses submenu help forms (help <topic> and <cmd> --help)" $ do
                h0 <- expectRight (parseArgs ["help"])
                argCommand h0 @?= CmdHelp Nothing

                h1 <- expectRight (parseArgs ["help", "browse"])
                argCommand h1 @?= CmdHelp (Just "browse")

                h2 <- expectRight (parseArgs ["help", "directives"])
                argCommand h2 @?= CmdHelp (Just "directives")

                bHelp <- expectRight (parseArgs ["browse", "--help"])
                argCommand bHelp @?= CmdBrowse Nothing
                argHelp bHelp @?= True

                sHelp <- expectRight (parseArgs ["search", "--help"])
                argCommand sHelp @?= CmdSearch Nothing
                argHelp sHelp @?= True
            , testCase "suggests closest subcommand on typo like 'browser DataFrame'" $ do
                parseArgs ["browser", "DataFrame"]
                    @?= Left "unknown command 'browser' (did you mean 'browse'?)"
            , testCase "parses --mode notebook|raw|document and rejects invalid values" $ do
                a0 <- expectRight (parseArgs ["report.md"])
                argRenderMode a0 @?= RenderNotebook
                a1 <- expectRight (parseArgs ["--mode", "raw", "report.md"])
                argRenderMode a1 @?= RenderRaw
                a2 <- expectRight (parseArgs ["--mode=document", "report.md"])
                argRenderMode a2 @?= RenderDocument
                assertBool "bad mode" (isLeft (parseArgs ["--mode", "fancy", "report.md"]))
                assertBool "missing mode" (isLeft (parseArgs ["--mode"]))
            , testCase "rejects invalid timeout and max-output" $ do
                assertBool "bad timeout" (isLeft (parseArgs ["--timeout", "abc", "x.ghci"]))
                assertBool
                    "bad max-output"
                    (isLeft (parseArgs ["--max-output", "0B", "x.ghci"]))
                assertBool "bad limit" (isLeft (parseArgs ["search", "foo", "--limit", "0"]))
                assertBool
                    "missing match arg"
                    (isLeft (parseArgs ["browse", "DataFrame", "--match"]))
            ]
        , testGroup
            "parseDurationMs"
            [ testCase "parses ms, s, m, and bare seconds" $ do
                parseDurationMs "500ms" @?= Just 500
                parseDurationMs "30s" @?= Just 30000
                parseDurationMs "2m" @?= Just 120000
                parseDurationMs "5" @?= Just 5000
                parseDurationMs "0s" @?= Nothing
                parseDurationMs "fast" @?= Nothing
            ]
        , testGroup
            "parseByteSize"
            [ testCase "parses B, KB, MB, and bare bytes" $ do
                parseByteSize "4096" @?= Just 4096
                parseByteSize "64B" @?= Just 64
                parseByteSize "16KB" @?= Just 16384
                parseByteSize "2MB" @?= Just (2 * 1024 * 1024)
                parseByteSize "0KB" @?= Nothing
                parseByteSize "huge" @?= Nothing
            ]
        , testGroup
            "helpText"
            [ testCase "explains top-level GHCi execution, warns against main, and prefers <<'EOF'" $ do
                let txt = helpText "scripths"
                assertBool "mentions GHCi scripts" ("GHCi scripts" `isInfixOf` txt)
                assertBool "mentions top level" ("top level" `isInfixOf` txt)
                assertBool "warns against main" ("no 'main'" `isInfixOf` txt)
                assertBool "prefers <<'EOF' over -e" ("<<'EOF'" `isInfixOf` txt)
            ]
        ]
  where
    isLeft (Left _) = True
    isLeft (Right _) = False
