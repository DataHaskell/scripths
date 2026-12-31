module Main (main) where

import Test.Tasty (defaultMain, testGroup)

import Test.CLI (cliTests)
import Test.Compiled (compiledTests)
import Test.Diagnostic (diagnosticTests)
import Test.Discovery (discoveryTests)
import Test.Import (importTests)
import Test.Integration (integrationTests)
import Test.Markdown (markdownTests)
import Test.Notebook (notebookTests)
import Test.Parser (parseTests)
import Test.Render (renderTests)
import Test.Repl (replTests)
import Test.Run (runTests)
import Test.Version (versionTests)

main :: IO ()
main =
    defaultMain $
        testGroup
            "ScriptHs"
            [ cliTests
            , diagnosticTests
            , discoveryTests
            , parseTests
            , compiledTests
            , importTests
            , renderTests
            , markdownTests
            , notebookTests
            , replTests
            , runTests
            , versionTests
            , integrationTests
            ]
