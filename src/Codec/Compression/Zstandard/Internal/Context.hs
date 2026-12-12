module Codec.Compression.Zstandard.Internal.Context
    ( -- * Parameters
      CompressParams (..)
    , CompressLevelFrom (..)
    , defaultCompressParams
    , maxCompressWorkers
    , DecompressParams (..)
    , defaultDecompressParams
      -- * Compression
    , CompressContext
    , newCompressContext
    , newCompressContext'
    , withCompressContext
    , withCompressContext'
    , closeCompressContext
    , resetCompressContext
    , pledgeFrameSize
    , Directive (..)
    , CompressResult (..)
    , compressBuf
      -- * Decompression
    , DecompressContext
    , newDecompressContext
    , newDecompressContext'
    , withDecompressContext
    , withDecompressContext'
    , closeDecompressContext
    , resetDecompressContext
    , DecompressResult (..)
    , decompressBuf
      -- * Recommended buffer sizes
    , compressInputSize
    , compressOutputSize
    , decompressInputSize
    , decompressOutputSize
      -- * Internal
    , requireCompressIdle
    , requireDecompressIdle
    , viewThreshold
    ) where

import Control.Exception (bracket, mask_, onException, throwIO)
import Control.Monad (forM_, unless, void, when, (<=<))
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Word (Word64, Word8)
import Foreign.C.Types (CInt)
import Foreign.Concurrent qualified as FC
import Foreign.ForeignPtr (ForeignPtr, finalizeForeignPtr, withForeignPtr)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.StablePtr (freeStablePtr, newStablePtr)
import Foreign.Storable (peek, poke)

import Codec.Compression.Zstandard.FFI
import Codec.Compression.Zstandard.Internal.Dictionary
import Codec.Compression.Zstandard.Internal.Error

-- | Compression settings.
--
-- Modify 'defaultCompressParams':
--
-- > defaultCompressParams { compressLevel = Level 19, compressWorkers = 4 }
data CompressParams = CompressParams
    { compressLevel :: !CompressLevelFrom
      -- ^ A compression level, or a dictionary (which sets the level).
    , compressWorkers :: !Int
      -- ^ When greater than zero, 'compressBuf' fans jobs out to this many worker threads.
      -- Throws an t'IOError' if this is more than 'maxCompressWorkers',
      -- which is 0 if libzstd was built without thread support.
    , compressLongDistance :: !(Maybe Bool)
      -- ^ Enables or disables long-distance matching. 'Nothing' lets zstd decide.
    , compressWindowLog :: !(Maybe Int)
      -- ^ The base-2 logarithm of the window size (the maximum back-reference distance).
      -- 'Nothing' (or @Just 0@) lets the level decide. A window above 27 needs a larger
      -- 'decompressWindowLogMax' to decompress.
    , compressChecksum :: !Bool
      -- ^ Write a checksum of the content at the end of each frame.
    }

data CompressLevelFrom
    = Level !Int
      -- ^ 0 is the default level (3), 1-19 are standard,
      -- and 20-22 take significantly more memory.
      -- (Those highest levels require @--ultra@ in the CLI.)
      -- Negative levels correspond to the CLI's @--fast@ ones.
    | Dictionary !CompressDictionary
      -- ^ Dictionaries set the compression level.

-- | Default level, single-threaded, checksums enabled
defaultCompressParams :: CompressParams
defaultCompressParams = CompressParams
    { compressLevel = Level 0
    , compressWorkers = 0
    , compressLongDistance = Nothing
    , compressWindowLog = Nothing
    , compressChecksum = True
    }

-- | The largest 'compressWorkers' that the linked libzstd accepts,
-- or 0 if it was built without thread support.
--
-- This is a fixed limit in zstd. It does not depend on the number of CPU cores.
maxCompressWorkers :: Int
maxCompressWorkers = fromIntegral maxWorkers

-- | Settings for a decompression context. Start from 'defaultDecompressParams'.
data DecompressParams = DecompressParams
    { decompressWindowLogMax :: !(Maybe Int)
      -- ^ The base-2 logarithm of the largest window the context accepts.
      -- A frame that needs a larger window gives 'WindowTooLarge'. This limits the memory that a frame can use.
      -- 'Nothing' (or @Just 0@) uses the zstd default, 27 (128 MiB).
    , decompressDictionary :: !(Maybe DecompressDictionary)
    }

-- | @DecompressParams Nothing Nothing@
defaultDecompressParams :: DecompressParams
defaultDecompressParams = DecompressParams
    { decompressWindowLogMax = Nothing
    , decompressDictionary = Nothing
    }

-- | What should zstd do after the provided input?
data Directive
    = Continue
      -- ^ Consume the input without any special action.
    | Flush
      -- ^ Flush the input (with @ZSTD_e_flush@) and start a new block.
      -- This is a tradeoff: on one hand, a decompressor can immediately decode all input
      -- up to this point (making it useful for framing an RPC message, etc.).
      -- But frequent flushes (less than 128 KiB apart) can harm the compression ratio.
      -- Each block's entropy coding (Huffman and FSE tables) is built from its own stats.
      --
      -- This is more expensive for multi-threaded compression,
      -- since it ends each thread's current job prematurely,
      -- and each job can only reference the one before it.
      -- Flushing also blocks all worker threads until they finish said jobs.
    | EndFrame
      -- ^ End the frame (with @ZSTD_e_end@).
      -- Each is independently compressed. (A typical @.zst@ file is a single frame.)
    deriving stock (Eq, Show, Enum, Bounded)

endDirective :: Directive -> EndDirective
endDirective = \case
    Continue -> ZSTD_e_continue
    Flush -> ZSTD_e_flush
    EndFrame -> ZSTD_e_end

data CState = CState
    { cctx :: !(ForeignPtr CCtx)
    , cPending :: !(Maybe Directive)
      -- ^ A 'Flush' or 'EndFrame' that is not complete.
    , cFrameOpen :: !Bool
    }

-- | zstd compression state.
--
-- Like a file 'System.IO.Handle', a context has a current position and backing buffers,
-- so it is a mistake to call its functions from multiple threads
-- without any enforced ordering or synchronization.
--
-- Use for a single stream at a time from a single thread.
newtype CompressContext = CompressContext (IORef (Maybe CState))

data DState = DState
    { dctx :: !(ForeignPtr DCtx)
    , dDictionary :: !(Maybe DecompressDictionary)
    , dFrameOpen :: !Bool
    }

-- zstd decompression state.
--
-- Like a file 'System.IO.Handle', a context has a current position and backing buffers,
-- so it is a mistake to call its functions from multiple threads
-- without any enforced ordering or synchronization.
--
-- Use for a single stream at a time from a single thread.
newtype DecompressContext = DecompressContext (IORef (Maybe DState))

modifyOpen :: String -> IORef (Maybe s) -> (s -> IO (s, Either IOError a)) -> IO a
modifyOpen loc ref f = withOpen loc ref $ \s -> do
    (s', r) <- f s
    writeIORef ref (Just s')
    either throwIO pure r

withOpen :: String -> IORef (Maybe s) -> (s -> IO a) -> IO a
withOpen loc ref f = readIORef ref >>= \case
    Nothing -> throwIllegal loc "the context is closed"
    Just s -> f s

checkLength :: String -> String -> Int -> IO ()
checkLength loc name n = when (n < 0) $ throwInvalid loc (name <> " length is negative: " <> show n)

newCompressContext :: CompressParams -> IO CompressContext
newCompressContext params = do
    let loc = "newCompressContext"
    level <- case compressLevel params of
        Level n -> Just <$> checkBounds loc "the compression level" ZSTD_c_compressionLevel n
        Dictionary _ -> pure Nothing
    let dict = case compressLevel params of
            Level _ -> Nothing
            Dictionary d -> Just d
    workers <- checkWorkers loc (compressWorkers params)
    window <- traverse (toCInt loc "compressWindowLog") (compressWindowLog params)
    let ldm = longDistanceValue <$> compressLongDistance params
    fp <- mask_ $ do
        p <- createCCtx
        when (p == nullPtr) $ throwResource loc "cannot allocate a compression context"
        -- The CDict must stay alive until ZSTD_freeCCtx returns,
        -- since it can be referenced by worker threads which that function joins.
        dictRoot <- traverse newStablePtr dict
        FC.newForeignPtr p $ do
            void (freeCCtx p)
            forM_ dictRoot freeStablePtr
    let setup = withForeignPtr fp $ \p -> do
            let set param v = void (checkZstd loc =<< cctxSetParameter p param v)
            forM_ level (set ZSTD_c_compressionLevel)
            forM_ window (set ZSTD_c_windowLog)
            forM_ ldm (set ZSTD_c_enableLongDistanceMatching)
            set ZSTD_c_checksumFlag (if compressChecksum params then 1 else 0)
            when (workers /= 0) $ set ZSTD_c_nbWorkers workers
            forM_ dict $ \d ->
                withCompressDictionary d $ \dp -> void (checkZstd loc =<< cctxRefCDict p dp)
    setup `onException` finalizeForeignPtr fp
    CompressContext <$> newIORef (Just CState { cctx = fp, cPending = Nothing, cFrameOpen = False })

-- | 'newCompressContext' with 'defaultCompressParams'.
newCompressContext' :: IO CompressContext
newCompressContext' = newCompressContext defaultCompressParams

checkWorkers :: String -> Int -> IO CInt
checkWorkers loc n = do
    (lower, upper) <- paramBounds loc ZSTD_c_nbWorkers
    when (n < lower || (upper > 0 && n > upper)) $
        throwInvalid loc ("compressWorkers is out of range: " <> show n <> " is not in [" <> show lower <> ", " <> show upper <> "]")
    toCInt loc "compressWorkers" n

-- | The value of @ZSTD_c_enableLongDistanceMatching@: @ZSTD_ps_enable@ (1) or @ZSTD_ps_disable@ (2).
-- The @ZSTD_ps_*@ constants are in the experimental part of @zstd.h@, so they're reproduced here.
longDistanceValue :: Bool -> CInt
longDistanceValue True = 1
longDistanceValue False = 2

-- | Runs an action with a new compression context, and closes the context after the action.
withCompressContext :: CompressParams -> (CompressContext -> IO a) -> IO a
withCompressContext params = bracket (newCompressContext params) closeCompressContext

-- | 'withCompressContext' with 'defaultCompressParams'.
withCompressContext' :: (CompressContext -> IO a) -> IO a
withCompressContext' = withCompressContext defaultCompressParams

-- | Closes a compression context, joins any worker threads, and frees its memory.
-- Subsequent calls using the context throw an t'IOError'.
closeCompressContext :: CompressContext -> IO ()
closeCompressContext (CompressContext ref) = do
    s <- readIORef ref
    writeIORef ref Nothing
    forM_ s (finalizeForeignPtr . cctx)

-- | Drops all in-flight data and restores the context to the start of a new frame.
-- Mostly useful for reusing the context with the same settings after an error.
resetCompressContext :: CompressContext -> IO ()
resetCompressContext (CompressContext ref) = modifyOpen "resetCompressContext" ref $ \s -> do
    r <- withForeignPtr (cctx s) $ \p -> cctxReset p ZSTD_reset_session_only
    if isZstdError r
        then (\err -> (s, Left err)) <$> zstdIOError "resetCompressContext" r
        else pure (s { cPending = Nothing, cFrameOpen = False }, Right ())

-- | Promises the content size of the next frame (@ZSTD_CCtx_setPledgedSrcSize@).
-- This is written into the frame header and checked when the frame ends.
-- Writing less or more throws t'IOError'.
--
-- Call only before the first input of a frame.
pledgeFrameSize :: CompressContext -> Word64 -> IO ()
pledgeFrameSize (CompressContext ref) size = withOpen loc ref $ \s ->
    withForeignPtr (cctx s) $ \p -> void (checkZstd loc =<< cctxSetPledgedSrcSize p (fromIntegral size))
    where
        loc = "pledgeFrameSize"

-- | The result of a 'compressBuf' call.
-- Each variant returns the number of input bytes used and output bytes written.
data CompressResult
    = CompressedAll !Int !Int
      -- ^ zstd consumed all input, completed any 'Flush' or 'EndFrame', and is ready for more.
    | CompressedSome !Int !Int
      -- ^ Call again with the rest of the input and the same directive.
    deriving stock (Eq, Show)

-- | Calls @ZSTD_compressStream2@, taking input from the first buffer
-- and compressing it to the second.
--
-- The provided buffers must be pinned.
-- (@malloc@, 'Data.ByteString.ByteString',
-- and 'Foreign.ForeignPtr.mallocForeignPtrBytes' are safe choices.)
--
-- The output buffer can be any size, but 'compressOutputSize' is recommended.
-- The buffer can be reused after each call.
--
-- Errors from zstd reset the frame (see 'resetCompressContext'), then throw an t'IOError'.
compressBuf
    :: CompressContext
    -> Directive
    -> Ptr Word8 -- ^ Input
    -> Int -- ^ Input length
    -> Ptr Word8 -- ^ Output
    -> Int -- ^ Output length
    -> IO CompressResult
compressBuf (CompressContext ref) dir inP inN outP outN = do
    let loc = "compressBuf"
    checkLength loc "the input" inN
    checkLength loc "the output" outN
    modifyOpen loc ref $ \s -> do
        forM_ (cPending s) $ \pending -> unless (pending == dir) $
            throwIllegal loc ("the last " <> show pending <> " is not complete. Call again with " <> show pending <> ".")
        withForeignPtr (cctx s) $ \p -> alloca $ \inBuf -> alloca $ \outBuf -> do
            poke inBuf (InBuffer inP (fromIntegral inN) 0)
            poke outBuf (OutBuffer outP (fromIntegral outN) 0)
            r <- compressStream2 p outBuf inBuf (endDirective dir)
            if isZstdError r
                then do
                    -- Resets are very cheap,
                    -- even if we don't catch the thrown error and it's closed right after.
                    _ <- cctxReset p ZSTD_reset_session_only
                    err <- zstdIOError loc r
                    pure (s { cPending = Nothing, cFrameOpen = False }, Left err)
                else do
                    used <- fromIntegral . inBufferPos <$> peek inBuf
                    written <- fromIntegral . outBufferPos <$> peek outBuf
                    pure $ if used < inN || (dir /= Continue && r > 0)
                        then
                            ( s { cPending = if dir == Continue then Nothing else Just dir, cFrameOpen = True }
                            , Right (CompressedSome used written) )
                        else
                            ( s { cPending = Nothing, cFrameOpen = dir /= EndFrame }
                            , Right (CompressedAll used written) )

requireCompressIdle :: String -> CompressContext -> IO ()
requireCompressIdle loc (CompressContext ref) = withOpen loc ref $ \s ->
    when (cFrameOpen s) $ throwIllegal loc "the context has an open frame. Reset it first."

newDecompressContext :: DecompressParams -> IO DecompressContext
newDecompressContext params = do
    let loc = "newDecompressContext"
    window <- traverse (toCInt loc "decompressWindowLogMax") (decompressWindowLogMax params)
    fp <- mask_ $ do
        p <- createDCtx
        when (p == nullPtr) $ throwResource loc "cannot allocate a decompression context"
        FC.newForeignPtr p (void (freeDCtx p))
    let setup = withForeignPtr fp $ \p -> do
            forM_ window $ checkZstd loc <=< dctxSetParameter p ZSTD_d_windowLogMax
            forM_ (decompressDictionary params) $ \d ->
                withDecompressDictionary d $ checkZstd loc <=< dctxRefDDict p
    setup `onException` finalizeForeignPtr fp
    DecompressContext <$> newIORef (Just DState { dctx = fp, dDictionary = decompressDictionary params, dFrameOpen = False })

-- | 'newDecompressContext' with 'defaultDecompressParams'.
newDecompressContext' :: IO DecompressContext
newDecompressContext' = newDecompressContext defaultDecompressParams

withDecompressContext :: DecompressParams -> (DecompressContext -> IO a) -> IO a
withDecompressContext params = bracket (newDecompressContext params) closeDecompressContext

-- | 'withDecompressContext' with 'defaultDecompressParams'.
withDecompressContext' :: (DecompressContext -> IO a) -> IO a
withDecompressContext' = withDecompressContext defaultDecompressParams

-- | Closes a decompression context and frees its memory.
-- Subsequent calls using the context throw an t'IOError'.
closeDecompressContext :: DecompressContext -> IO ()
closeDecompressContext (DecompressContext ref) = do
    s <- readIORef ref
    writeIORef ref Nothing
    forM_ s (finalizeForeignPtr . dctx)

-- | Drops all in-flight data and restores the context to the start of a new frame.
-- Mostly useful for reusing the context with the same settings after an error.
resetDecompressContext :: DecompressContext -> IO ()
resetDecompressContext (DecompressContext ref) = modifyOpen "resetDecompressContext" ref $ \s -> do
    r <- withForeignPtr (dctx s) $ \p -> dctxReset p ZSTD_reset_session_only
    if isZstdError r
        then (\err -> (s, Left err)) <$> zstdIOError "resetDecompressContext" r
        else pure (s { dFrameOpen = False }, Right ())

-- | The result of a 'decompressBuf' call.
-- Each variant except 'DecompressFailed' returns
-- the number of input bytes used and output bytes written.
data DecompressResult
    = DecompressReady !Int !Int
      -- ^ zstd consumed all input and is ready for more.
    | DecompressMore !Int !Int
      -- ^ zstd used all input, or the output is full. Call again with the rest of the input.
    | DecompressFrameDone !Int !Int
      -- ^ All output for the frame has been written. The next call starts a new frame.
    | DecompressFailed !DecompressError
    deriving stock (Eq, Show)

-- | Calls @ZSTD_decompressStream@, taking input from the first buffer
-- and decompressing it to the second.
--
-- Like 'compressBuf', buffers must be pinned.
--
-- Errors from bad input data reset the frame and return 'DecompressFailed'.
-- Other errors from zstd reset the frame, then throw an t'IOError'.
decompressBuf
    :: DecompressContext
    -> Ptr Word8 -- ^ Input.
    -> Int -- ^ Input length
    -> Ptr Word8 -- ^ Output
    -> Int -- ^ Output length
    -> IO DecompressResult
decompressBuf (DecompressContext ref) inP inN outP outN = do
    let loc = "decompressBuf"
    checkLength loc "the input" inN
    checkLength loc "the output" outN
    modifyOpen loc ref $ \s ->
        withForeignPtr (dctx s) $ \p -> withDictionary (dDictionary s) $ alloca $ \inBuf -> alloca $ \outBuf -> do
            poke inBuf (InBuffer inP (fromIntegral inN) 0)
            poke outBuf (OutBuffer outP (fromIntegral outN) 0)
            r <- decompressStream p outBuf inBuf
            if isZstdError r
                then do
                    _ <- dctxReset p ZSTD_reset_session_only
                    let s' = s { dFrameOpen = False }
                    case decompressErrorOf (getErrorCode r) of
                        Just de -> pure (s', Right (DecompressFailed de))
                        Nothing -> (\err -> (s', Left err)) <$> zstdIOError loc r
                else do
                    used <- fromIntegral . inBufferPos <$> peek inBuf
                    written <- fromIntegral . outBufferPos <$> peek outBuf
                    let open = dFrameOpen s || used > 0
                    pure $ if
                        | r == 0 -> (s { dFrameOpen = False }, Right (DecompressFrameDone used written))
                        | used < inN -> (s { dFrameOpen = open }, Right (DecompressMore used written))
                        | written == outN -> (s { dFrameOpen = open }, Right (DecompressMore used written))
                        | otherwise -> (s { dFrameOpen = open }, Right (DecompressReady used written))
    where
        withDictionary :: Maybe DecompressDictionary -> IO a -> IO a
        withDictionary Nothing act = act
        withDictionary (Just d) act = withDecompressDictionary d (const act)

requireDecompressIdle :: String -> DecompressContext -> IO ()
requireDecompressIdle loc (DecompressContext ref) = withOpen loc ref $ \s ->
    when (dFrameOpen s) $ throwIllegal loc "the context has an open frame. Reset it first."

-- | zstd's recommended size for each input to 'compressBuf' (@ZSTD_CStreamInSize@), 128 KiB.
compressInputSize :: Int
compressInputSize = fromIntegral cStreamInSize

-- | zstd's recommended size for the output space of 'compressBuf' (@ZSTD_CStreamOutSize@).
compressOutputSize :: Int
compressOutputSize = fromIntegral cStreamOutSize

-- | zstd's recommended size for each input to 'decompressBuf' (@ZSTD_DStreamInSize@).
decompressInputSize :: Int
decompressInputSize = fromIntegral dStreamInSize

-- | zstd's recommended size for the output space of 'decompressBuf' (@ZSTD_DStreamOutSize@), 128 KiB.
decompressOutputSize :: Int
decompressOutputSize = fromIntegral dStreamOutSize

-- | If fewer than this many bytes of the provided 'Data.ByteString.ByteString' are unused after a call,
-- we return the 'Data.ByteString.ByteString' (trimmed to size), and allocate a new one.
-- Otherwise, copy the output and keep the buffer.
--
-- Avoids keeping large 'Data.ByteString.ByteString's resident in memory while a consumer
-- only uses a small portion of them.
--
-- GHC stores large objects (e.g. a pinned byte array of about 3.2 KiB or more) in blocks of 4 KiB,
-- which makes this a convenient threshold.
--
-- The one-shot functions use the same rule for their results.
viewThreshold :: Int
viewThreshold = 4096
