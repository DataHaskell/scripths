{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Pure-Haskell FIPS 180-4 SHA-256 over UTF-8 bytes, used for content-addressed
@:import@ pinning and caching without external crypto dependencies.
-}
module ScriptHs.Internal.Sha256 (
    sha256Hex,
) where

import Data.Bits (Bits (..))
import Data.Char (ord)
import qualified Data.Foldable as F
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32, Word64, Word8)
import Numeric (showHex)

-- | Lowercase 64-character SHA-256 hex digest of UTF-8 encoded 'Text'.
sha256Hex :: Text -> Text
sha256Hex = T.pack . concatMap showWord32Hex . sha256Words . encodeUtf8Bytes

encodeUtf8Bytes :: Text -> [Word8]
encodeUtf8Bytes = concatMap charToUtf8 . T.unpack
  where
    charToUtf8 c
        | cp <= 0x7F = [fromIntegral cp]
        | cp <= 0x7FF =
            [ fromIntegral (0xC0 .|. (cp `shiftR` 6))
            , fromIntegral (0x80 .|. (cp .&. 0x3F))
            ]
        | cp <= 0xFFFF =
            [ fromIntegral (0xE0 .|. (cp `shiftR` 12))
            , fromIntegral (0x80 .|. ((cp `shiftR` 6) .&. 0x3F))
            , fromIntegral (0x80 .|. (cp .&. 0x3F))
            ]
        | otherwise =
            [ fromIntegral (0xF0 .|. (cp `shiftR` 18))
            , fromIntegral (0x80 .|. ((cp `shiftR` 12) .&. 0x3F))
            , fromIntegral (0x80 .|. ((cp `shiftR` 6) .&. 0x3F))
            , fromIntegral (0x80 .|. (cp .&. 0x3F))
            ]
      where
        cp = ord c

data ShaState
    = ShaState !Word32 !Word32 !Word32 !Word32 !Word32 !Word32 !Word32 !Word32

sha256Words :: [Word8] -> [Word32]
sha256Words msg =
    let padded = padMessage msg
        blocks = chunksOf 64 padded
        ShaState h0 h1 h2 h3 h4 h5 h6 h7 = F.foldl' compressBlock initShaState blocks
     in [h0, h1, h2, h3, h4, h5, h6, h7]

initShaState :: ShaState
initShaState =
    ShaState
        0x6a09e667
        0xbb67ae85
        0x3c6ef372
        0xa54ff53a
        0x510e527f
        0x9b05688c
        0x1f83d9ab
        0x5be0cd19

padMessage :: [Word8] -> [Word8]
padMessage msg =
    let len = fromIntegral (length msg) :: Word64
        bitLen = len * 8
        remLen = fromIntegral ((len + 1) `mod` 64) :: Int
        zeroPad = if remLen <= 56 then 56 - remLen else 120 - remLen
        lenBytes =
            [ fromIntegral ((bitLen `shiftR` s) .&. 0xFF)
            | s <- [56, 48, 40, 32, 24, 16, 8, 0]
            ]
     in msg ++ [0x80] ++ replicate zeroPad 0 ++ lenBytes

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs = let (a, b) = splitAt n xs in a : chunksOf n b

sha256K :: [Word32]
sha256K =
    [ 0x428a2f98
    , 0x71374491
    , 0xb5c0fbcf
    , 0xe9b5dba5
    , 0x3956c25b
    , 0x59f111f1
    , 0x923f82a4
    , 0xab1c5ed5
    , 0xd807aa98
    , 0x12835b01
    , 0x243185be
    , 0x550c7dc3
    , 0x72be5d74
    , 0x80deb1fe
    , 0x9bdc06a7
    , 0xc19bf174
    , 0xe49b69c1
    , 0xefbe4786
    , 0x0fc19dc6
    , 0x240ca1cc
    , 0x2de92c6f
    , 0x4a7484aa
    , 0x5cb0a9dc
    , 0x76f988da
    , 0x983e5152
    , 0xa831c66d
    , 0xb00327c8
    , 0xbf597fc7
    , 0xc6e00bf3
    , 0xd5a79147
    , 0x06ca6351
    , 0x14292967
    , 0x27b70a85
    , 0x2e1b2138
    , 0x4d2c6dfc
    , 0x53380d13
    , 0x650a7354
    , 0x766a0abb
    , 0x81c2c92e
    , 0x92722c85
    , 0xa2bfe8a1
    , 0xa81a664b
    , 0xc24b8b70
    , 0xc76c51a3
    , 0xd192e819
    , 0xd6990624
    , 0xf40e3585
    , 0x106aa070
    , 0x19a4c116
    , 0x1e376c08
    , 0x2748774c
    , 0x34b0bcb5
    , 0x391c0cb3
    , 0x4ed8aa4a
    , 0x5b9cca4f
    , 0x682e6ff3
    , 0x748f82ee
    , 0x78a5636f
    , 0x84c87814
    , 0x8cc70208
    , 0x90befffa
    , 0xa4506ceb
    , 0xbef9a3f7
    , 0xc67178f2
    ]

compressBlock :: ShaState -> [Word8] -> ShaState
compressBlock (ShaState !a0 !b0 !c0 !d0 !e0 !f0 !g0 !h0) block =
    let w0 = map toWord32 (chunksOf 4 block)
        ws = expandSchedule w0
        ShaState !a1 !b1 !c1 !d1 !e1 !f1 !g1 !h1 =
            F.foldl' step (ShaState a0 b0 c0 d0 e0 f0 g0 h0) (zip sha256K ws)
     in ShaState
            (a0 + a1)
            (b0 + b1)
            (c0 + c1)
            (d0 + d1)
            (e0 + e1)
            (f0 + f1)
            (g0 + g1)
            (h0 + h1)
  where
    toWord32 [b0', b1', b2', b3'] =
        (fromIntegral b0' `shiftL` 24)
            .|. (fromIntegral b1' `shiftL` 16)
            .|. (fromIntegral b2' `shiftL` 8)
            .|. fromIntegral b3'
    toWord32 _ = 0

    expandSchedule :: [Word32] -> [Word32]
    expandSchedule w16 =
        let ws = w16 ++ zipWith4 nextW ws (drop 1 ws) (drop 9 ws) (drop 14 ws)
         in take 64 ws

    zipWith4 f (x : xs) (y : ys) (z : zs) (w : ws) = f x y z w : zipWith4 f xs ys zs ws
    zipWith4 _ _ _ _ _ = []

    nextW :: Word32 -> Word32 -> Word32 -> Word32 -> Word32
    nextW !w16 !w15 !w7 !w2 =
        let !s0 = rotateR w15 7 `xor` rotateR w15 18 `xor` shiftR w15 3
            !s1 = rotateR w2 17 `xor` rotateR w2 19 `xor` shiftR w2 10
         in w16 + s0 + w7 + s1

    step (ShaState !a !b !c !d !e !f !g !h) (!k, !w) =
        let !s1 = rotateR e 6 `xor` rotateR e 11 `xor` rotateR e 25
            !ch = (e .&. f) `xor` (complement e .&. g)
            !temp1 = h + s1 + ch + k + w
            !s0 = rotateR a 2 `xor` rotateR a 13 `xor` rotateR a 22
            !maj = (a .&. b) `xor` (a .&. c) `xor` (b .&. c)
            !temp2 = s0 + maj
         in ShaState (temp1 + temp2) a b c (d + temp1) e f g

showWord32Hex :: Word32 -> String
showWord32Hex w =
    let s = showHex w ""
     in replicate (8 - length s) '0' ++ s
