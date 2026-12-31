-- cabal: build-depends: text
{-# LANGUAGE OverloadedStrings #-}

import qualified Data.Text as T

mean :: [Double] -> Double
mean [] = 0
mean xs = sum xs / fromIntegral (length xs)

variance :: [Double] -> Double
variance [] = 0
variance xs =
    let m = mean xs
     in sum (map (\x -> (x - m) * (x - m)) xs) / fromIntegral (length xs)

summarize :: T.Text -> [Double] -> T.Text
summarize label xs =
    label
        <> ": n="
        <> T.pack (show (length xs))
        <> ", mean="
        <> T.pack (show (mean xs))
        <> ", var="
        <> T.pack (show (variance xs))
