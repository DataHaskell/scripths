{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Bounded subprocess execution, UTF-8 byte capping, live stdout framing,
and memoized GHC version probing.
-}
module ScriptHs.Process (
    ProcessOutcome (..),
    applyUtf8ByteCap,
    utf8CharBytes,
    utf8ByteLen,
    makeLiveStdoutStreamer,
    runProcessBounded,
    runProcessBoundedWithStream,
    readHandleBounded,
    readHandleBoundedWith,
    getGhcNumericVersion,
    ghcSupportsJsonDiagnostics,
) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (IOException, catch)
import Control.Monad (unless, when)
import Data.Char (isDigit, ord)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory (doesFileExist, findExecutable, getModificationTime)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (
    Handle,
    hClose,
    hFlush,
    hIsEOF,
    hSetEncoding,
    stderr,
    stdout,
    utf8,
 )
import System.IO.Unsafe (unsafePerformIO)
import System.Process (
    CreateProcess (create_group, std_err, std_out),
    StdStream (CreatePipe),
    createProcess,
    interruptProcessGroupOf,
    readProcessWithExitCode,
    terminateProcess,
    waitForProcess,
 )
import System.Timeout (timeout)
import Text.Read (readMaybe)

import ScriptHs.Paths (getScripthsHome, ignoreIO, writeFileAtomic)
import ScriptHs.Repl (scrubInternalNames)

-- | Low-level outcome of running a subprocess with bounded capture and optional timeout.
data ProcessOutcome
    = -- | Exit code, stdout, stdoutTruncated, stderr, stderrTruncated
      ProcessFinished ExitCode T.Text Bool T.Text Bool
    | -- | Partial stdout, stdoutTruncated, partial stderr, stderrTruncated
      ProcessTimedOut T.Text Bool T.Text Bool
    deriving (Show, Eq)

-- | Truncate @Text@ to at most @cap@ UTF-8 bytes without splitting a code point.
applyUtf8ByteCap :: Maybe Int -> T.Text -> (T.Text, Bool)
applyUtf8ByteCap Nothing t = (t, False)
applyUtf8ByteCap (Just cap) t = go 0 0 t
  where
    go !chars !bytes rest = case T.uncons rest of
        Nothing -> (t, False)
        Just (c, rest') ->
            let !cBytes = utf8CharBytes c
             in if bytes + cBytes > cap
                    then (T.take chars t, True)
                    else go (chars + 1) (bytes + cBytes) rest'

utf8CharBytes :: Char -> Int
utf8CharBytes c
    | ord c <= 0x7F = 1
    | ord c <= 0x7FF = 2
    | ord c <= 0xFFFF = 3
    | otherwise = 4

utf8ByteLen :: T.Text -> Int
utf8ByteLen = T.foldl' (\acc c -> acc + utf8CharBytes c) 0

{- | Build a live stdout chunk streamer that strips scripths framing markers
and flushes user output to 'stdout' as soon as it arrives, respecting an
optional per-cell UTF-8 byte cap. When @showProgress@ is enabled, concise
Cabal build progress lines emitted before @startMark@ are forwarded to 'stderr'.
-}
makeLiveStdoutStreamer ::
    Bool ->
    Bool ->
    Maybe Int ->
    T.Text ->
    (T.Text -> T.Text) ->
    [T.Text] ->
    IO (Maybe (T.Text -> IO ()))
makeLiveStdoutStreamer False _ _ _ _ _ = pure Nothing
makeLiveStdoutStreamer True showProgress mMaxBytes startMark endMark cellIds = do
    bufRef <- newIORef ("" :: T.Text)
    startedRef <- newIORef False
    cellBytesRef <- newIORef (0 :: Int)
    let endMarks = map endMark cellIds
        emitUserOut rawTxt = do
            let cleaned = scrubInternalNames rawTxt
            case mMaxBytes of
                Nothing -> TIO.putStr cleaned >> hFlush stdout
                Just cap -> do
                    used <- readIORef cellBytesRef
                    let remCap = max 0 (cap - used)
                    when (remCap > 0) $ do
                        let (chunkToEmit, _) = applyUtf8ByteCap (Just remCap) cleaned
                        unless (T.null chunkToEmit) $ do
                            TIO.putStr chunkToEmit
                            hFlush stdout
                            writeIORef cellBytesRef (used + utf8ByteLen chunkToEmit)
        isCabalProgressLine ln =
            let s = T.stripStart ln
             in any
                    (`T.isPrefixOf` s)
                    [ "Resolving dependencies"
                    , "Downloading"
                    , "Starting "
                    , "Building "
                    , "Installing "
                    , "Completed "
                    ]
        processLine ln = do
            started <- readIORef startedRef
            if not started
                then case T.breakOn startMark ln of
                    (_, "") ->
                        when (showProgress && isCabalProgressLine ln) $ do
                            TIO.hPutStrLn stderr ("scripths: " <> T.strip ln)
                            hFlush stderr
                    (_, _) -> writeIORef startedRef True
                else case firstMatchingMarker endMarks ln of
                    Just (pre, _) -> do
                        unless (T.null pre) (emitUserOut pre)
                        writeIORef cellBytesRef 0
                    Nothing -> emitUserOut (ln <> "\n")
        onChunk chunk
            | T.null chunk = do
                remBuf <- readIORef bufRef
                unless (T.null remBuf) $ do
                    writeIORef bufRef ""
                    started <- readIORef startedRef
                    when started $
                        case firstMatchingMarker endMarks remBuf of
                            Just (pre, _) -> do
                                unless (T.null pre) (emitUserOut pre)
                                writeIORef cellBytesRef 0
                            Nothing ->
                                unless (startMark `T.isInfixOf` remBuf) (emitUserOut remBuf)
            | otherwise = do
                prev <- readIORef bufRef
                let combined = prev <> chunk
                    parts = T.splitOn "\n" combined
                case reverse parts of
                    [] -> pure ()
                    (incomplete : revComplete) -> do
                        writeIORef bufRef incomplete
                        mapM_ processLine (reverse revComplete)
    pure (Just onChunk)
  where
    firstMatchingMarker [] _ = Nothing
    firstMatchingMarker (m : ms) ln =
        case T.breakOn m ln of
            (_, "") -> firstMatchingMarker ms ln
            (pre, suf) -> Just (pre, suf)

{- | Run a subprocess with concurrent bounded pipe capture and optional timeout.
On timeout, kills the child process group so neither cabal nor GHCi is leaked.
-}
runProcessBounded ::
    CreateProcess -> Maybe Int -> Maybe Int -> IO ProcessOutcome
runProcessBounded cp mTimeoutMs mMaxBytes =
    runProcessBoundedWithStream cp mTimeoutMs mMaxBytes Nothing

runProcessBoundedWithStream ::
    CreateProcess ->
    Maybe Int ->
    Maybe Int ->
    Maybe (T.Text -> IO ()) ->
    IO ProcessOutcome
runProcessBoundedWithStream cp mTimeoutMs mMaxBytes mOnStdout = do
    (_, mOut, mErr, ph) <-
        createProcess
            cp
                { std_out = CreatePipe
                , std_err = CreatePipe
                , create_group = True
                }
    outVar <- newEmptyMVar
    errVar <- newEmptyMVar
    _ <- forkIO $ case mOut of
        Just h -> do
            hSetEncoding h utf8
            res <- readHandleBoundedWith mMaxBytes mOnStdout h
            ignoreIO (hClose h)
            putMVar outVar res
        Nothing -> putMVar outVar ("", False)
    _ <- forkIO $ case mErr of
        Just h -> do
            hSetEncoding h utf8
            res <- readHandleBoundedWith mMaxBytes Nothing h
            ignoreIO (hClose h)
            putMVar errVar res
        Nothing -> putMVar errVar ("", False)
    mCode <- case mTimeoutMs of
        Nothing -> Just <$> waitForProcess ph
        Just ms -> timeout (ms * 1000) (waitForProcess ph)
    case mCode of
        Just code -> do
            (outTxt, outTrunc) <- takeMVar outVar
            (errTxt, errTrunc) <- takeMVar errVar
            pure (ProcessFinished code outTxt outTrunc errTxt errTrunc)
        Nothing -> do
            ignoreIO (interruptProcessGroupOf ph)
            ignoreIO (terminateProcess ph)
            _ <- timeout 2000000 (waitForProcess ph)
            (outTxt, outTrunc) <- fromMaybe ("", True) <$> timeout 500000 (takeMVar outVar)
            (errTxt, errTrunc) <- fromMaybe ("", True) <$> timeout 500000 (takeMVar errVar)
            pure (ProcessTimedOut outTxt outTrunc errTxt errTrunc)

{- | Read a handle to EOF, keeping at most @mMaxBytes@ UTF-8 bytes (continuing
to drain any excess so the child process never deadlocks on a full pipe).
-}
readHandleBounded :: Maybe Int -> Handle -> IO (T.Text, Bool)
readHandleBounded mCap = readHandleBoundedWith mCap Nothing

readHandleBoundedWith ::
    Maybe Int -> Maybe (T.Text -> IO ()) -> Handle -> IO (T.Text, Bool)
readHandleBoundedWith mCap mOnChunk h = go [] 0 False
  where
    emit c = maybe (pure ()) (\f -> f c) mOnChunk
    go acc !byteLen truncated = do
        eof <- hIsEOF h `catch` (\(_ :: IOException) -> pure True)
        if eof
            then emit "" >> pure (T.concat (reverse acc), truncated)
            else do
                chunk <- TIO.hGetChunk h `catch` (\(_ :: IOException) -> pure "")
                if T.null chunk
                    then emit "" >> pure (T.concat (reverse acc), truncated)
                    else do
                        emit chunk
                        case mCap of
                            Nothing -> go (chunk : acc) (byteLen + utf8ByteLen chunk) False
                            Just cap
                                | truncated -> go acc byteLen True
                                | otherwise ->
                                    let !cBytes = utf8ByteLen chunk
                                     in if byteLen + cBytes <= cap
                                            then go (chunk : acc) (byteLen + cBytes) False
                                            else
                                                let (keep, _) = applyUtf8ByteCap (Just (max 0 (cap - byteLen))) chunk
                                                 in go (keep : acc) cap True

{-# NOINLINE ghcVersionCache #-}
ghcVersionCache :: IORef (Maybe (Maybe T.Text))
ghcVersionCache = unsafePerformIO (newIORef Nothing)

{- | Active GHC numeric version (e.g. @"9.10.3"@), memoized in-process and
cached on disk keyed by @ghc@ binary path + mtime.
-}
getGhcNumericVersion :: IO (Maybe T.Text)
getGhcNumericVersion = do
    cached <- readIORef ghcVersionCache
    case cached of
        Just mVer -> pure mVer
        Nothing -> do
            mVer <- checkDiskOrProbe
            writeIORef ghcVersionCache (Just mVer)
            pure mVer
  where
    checkDiskOrProbe = do
        mGhc <- findExecutable "ghc"
        case mGhc of
            Nothing -> pure Nothing
            Just ghcPath -> do
                mMtime <-
                    (Just . show <$> getModificationTime ghcPath)
                        `catch` (\(_ :: IOException) -> pure Nothing)
                scripthsHome <- getScripthsHome
                let cacheFile = scripthsHome </> "ghc-version.cache"
                    key = T.pack (ghcPath ++ "|" ++ fromMaybe "" mMtime)
                mDisk <- readCache cacheFile key
                case mDisk of
                    Just v -> pure (Just v)
                    Nothing -> do
                        mV <- probeGhc
                        case mV of
                            Just v -> ignoreIO (writeFileAtomic cacheFile (key <> "\n" <> v <> "\n"))
                            Nothing -> pure ()
                        pure mV

    readCache path key =
        ( do
            exists <- doesFileExist path
            if not exists
                then pure Nothing
                else do
                    txt <- TIO.readFile path
                    case T.lines txt of
                        (k : v : _) | k == key && not (T.null v) -> pure (Just v)
                        _ -> pure Nothing
        )
            `catch` (\(_ :: IOException) -> pure Nothing)

    probeGhc =
        ( do
            (code, out, _) <- readProcessWithExitCode "ghc" ["--numeric-version"] ""
            case code of
                ExitSuccess ->
                    let v = T.strip (T.pack out)
                     in pure (if T.null v then Nothing else Just v)
                ExitFailure _ -> pure Nothing
        )
            `catch` (\(_ :: IOException) -> pure Nothing)

-- | Check whether the active GHC is 9.10+ (supports @-fdiagnostics-as-json@).
ghcSupportsJsonDiagnostics :: IO Bool
ghcSupportsJsonDiagnostics = do
    mVer <- getGhcNumericVersion
    pure $ case mVer of
        Just v ->
            case map (readMaybe . takeWhile isDigit) (splitDots (T.unpack v)) of
                (Just maj : Just mn : _) -> maj > (9 :: Int) || (maj == 9 && mn >= (10 :: Int))
                _ -> False
        Nothing -> False
  where
    splitDots s = case break (== '.') s of
        (w, []) -> [w]
        (w, _ : rest) -> w : splitDots rest
