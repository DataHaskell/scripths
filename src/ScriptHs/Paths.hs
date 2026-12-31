{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Shared filesystem, state directory, atomic write, hashing, and timing
utilities used across execution, imports, notebooks, and discovery.
-}
module ScriptHs.Paths (
    getScripthsHome,
    getImportCacheDir,
    writeFileAtomic,
    writeFileIfChanged,
    pathHash,
    fnv1aText,
    makeRunNonce,
    elapsedMs,
    ignoreIO,
) where

import Control.Exception (IOException, catch, onException)
import Control.Monad (when)
import Data.Bits (xor)
import Data.Char (ord)
import qualified Data.Foldable as F
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Word (Word32)
import GHC.Clock (getMonotonicTimeNSec)
import Numeric (showHex)
import System.CPUTime (getCPUTime)
import System.Directory (
    createDirectoryIfMissing,
    doesFileExist,
    getHomeDirectory,
    getTemporaryDirectory,
    removeFile,
    renameFile,
 )
import System.Environment (lookupEnv)
import System.FilePath (takeDirectory, (</>))

{- | Resolve scripths' state\/cache directory:
1. @SCRIPTHS_HOME@ environment variable (if set and non-empty),
2. @$XDG_CACHE_HOME\/scripths@ (if set and non-empty),
3. @$HOME\/.scripths@ (if writable),
4. @$TMPDIR\/scripths@ fallback (for read-only container\/Nix\/CI environments).
-}
getScripthsHome :: IO FilePath
getScripthsHome = do
    mOverride <- lookupEnv "SCRIPTHS_HOME"
    case mOverride of
        Just d | not (null d) -> ensureWritableOrTmp d
        _ -> do
            mXdg <- lookupEnv "XDG_CACHE_HOME"
            case mXdg of
                Just d | not (null d) -> ensureWritableOrTmp (d </> "scripths")
                _ -> do
                    mHome <-
                        (Just <$> getHomeDirectory) `catch` (\(_ :: IOException) -> pure Nothing)
                    case mHome of
                        Just h -> ensureWritableOrTmp (h </> ".scripths")
                        Nothing -> fallbackTmp
  where
    ensureWritableOrTmp dir =
        (createDirectoryIfMissing True dir >> pure dir)
            `catch` (\(_ :: IOException) -> fallbackTmp)
    fallbackTmp = do
        tmp <- getTemporaryDirectory
        let d = tmp </> "scripths"
        createDirectoryIfMissing True d
        pure d

-- | Cache directory for pinned remote @:import@ files under 'getScripthsHome'.
getImportCacheDir :: IO FilePath
getImportCacheDir = do
    home <- getScripthsHome
    let dir = home </> "cache"
    createDirectoryIfMissing True dir
    pure dir

{- | Write @content@ atomically to @path@ via a sibling temporary file + rename
so concurrent readers never observe a truncated file.
-}
writeFileAtomic :: FilePath -> Text -> IO ()
writeFileAtomic path content = do
    nonce <- makeRunNonce path
    let dir = takeDirectory path
        tmp = dir </> (".scripths-tmp-" <> T.unpack nonce)
    createDirectoryIfMissing True dir
    (TIO.writeFile tmp content >> renameFile tmp path)
        `onException` ignoreIO (removeFile tmp)

writeFileIfChanged :: FilePath -> Text -> IO ()
writeFileIfChanged path content = do
    exists <- doesFileExist path
    existing <- if exists then TIO.readFile path else pure ""
    when (existing /= content) (writeFileAtomic path content)

-- | 32-bit FNV-1a hex hash of a 'String'.
pathHash :: String -> String
pathHash s = showHex (F.foldl' step 2166136261 s) ""
  where
    step :: Word32 -> Char -> Word32
    step h c = (h `xor` fromIntegral (ord c)) * 16777619

-- | 32-bit FNV-1a hash of a 'Text'.
fnv1aText :: Text -> Word32
fnv1aText = T.foldl' (\h c -> (h `xor` fromIntegral (ord c)) * 16777619) 2166136261

-- | Per-run hex nonce mixing monotonic time, CPU time, and a caller salt.
makeRunNonce :: String -> IO Text
makeRunNonce salt = do
    t1 <- getMonotonicTimeNSec
    t2 <- getCPUTime
    let seed = show t1 ++ ":" ++ show t2 ++ ":" ++ salt
    pure
        ( T.pack
            (pathHash seed ++ showHex (fromIntegral (t1 `mod` 0xFFFFFFFF) :: Word32) "")
        )

-- | Milliseconds elapsed since a 'getMonotonicTimeNSec' timestamp.
elapsedMs :: (Integral a) => a -> IO Int
elapsedMs t0 = do
    t1 <- getMonotonicTimeNSec
    pure
        (fromIntegral ((fromIntegral t1 - fromIntegral t0 :: Integer) `div` 1000000))

-- | Run an 'IO' cleanup action, swallowing any 'IOException'.
ignoreIO :: IO () -> IO ()
ignoreIO act = act `catch` (\(_ :: IOException) -> pure ())
