<!-- scripths: 0.5.7.0 -->

# Static Module Imports (`:import`)

Scripts and Markdown notebooks can import local `.hs` / `.ghci` files and
compiled cells from other `.md` notebooks using `:import`:

```
:import <path-or-url>[#<Fragment>] as <ModuleName> [sha256:<64-hex>]
```

Relative paths resolve against the importing file's directory, and any
`-- cabal:` dependencies declared inside imported files are merged
automatically.

## Importing local Haskell helpers (including transitive imports)

Here we import [`./lib/stats.hs`](./lib/stats.hs) (which declares
`-- cabal: build-depends: text`) and [`./lib/checks.hs`](./lib/checks.hs)
(which transitively imports `./stats.hs`):

```haskell
:import ./lib/stats.hs as Stats
:import ./lib/checks.hs as Checks

import qualified Data.Text.IO as TIO

samples :: [Double]
samples = [2, 4, 4, 4, 5, 5, 7, 9]

TIO.putStrLn (Stats.summarize "samples" samples)
```

```haskell
Checks.runCases
    [ ("mean", Checks.checkMean samples 5.0)
    , ("variance", Checks.assertClose 1e-9 4.0 (Stats.variance samples))
    ]
```

## Importing compiled cells from another Markdown notebook

You can also `:import` another `.md` notebook directly. scripths extracts its
`-- compile` cells (or a specific `-- compile: <Fragment>` section when you
append `#Fragment`) and compiles them as a module. Here we reuse
`collatzLength` from [`./compiled.md`](./compiled.md):

```haskell
:import ./compiled.md as Collatz

map Collatz.collatzLength [1, 6, 27]
```

## Importing a specific `#Fragment` cell from a notebook

When a notebook tags cells with `-- compile: <Fragment>` (see
[`./lib/fragments.md`](./lib/fragments.md)), you can import just that fragment
with `#<Fragment>` without pulling in other fragments or interactive demo cells:

```haskell
:import ./lib/fragments.md#Normalize as Norm

Norm.zScores samples
```

Run this notebook with:

```sh
scripths examples/imports.md
```
