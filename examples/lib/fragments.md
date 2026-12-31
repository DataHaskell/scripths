<!-- scripths: 0.5.7.0 -->

# Named Export Fragments

Cells tagged with `-- compile: <Fragment>` can be imported individually from
other scripts or notebooks using `:import ./fragments.md#<Fragment> as <Mod>`.

## Normalization fragment

```haskell
-- compile: Normalize
zScores :: [Double] -> [Double]
zScores [] = []
zScores xs =
    let n = fromIntegral (length xs)
        mu = sum xs / n
        sigma = sqrt (sum (map (\x -> (x - mu) ^ (2 :: Int)) xs) / n)
     in if sigma == 0 then map (const 0) xs else map (\x -> (x - mu) / sigma) xs
```

## Formatting fragment

```haskell
-- cabal: build-depends: text
-- compile: Format
import qualified Data.Text as T

bulletList :: [T.Text] -> T.Text
bulletList = T.unlines . map ("- " <>)
```

## Interactive demo cell (not exported when importing a fragment)

```haskell
zScores [2, 4, 4, 4, 5, 5, 7, 9]
```
