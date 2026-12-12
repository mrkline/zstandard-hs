-- | Streaming compression and decompression over 'ByteString's in a continuation-passing style.
--
-- > decompressHandle :: Handle -> Handle -> IO ()
-- > decompressHandle inH outH =
-- >     withDecompressContext defaultDecompressParams $ \ctx -> do
-- >         let go (DecompressConsume k) = do
-- >                 chunk <- B.hGetSome inH decompressInputSize
-- >                 k (if B.null chunk then Nothing else Just chunk) >>= go
-- >             go (DecompressProduce out k) = B.hPut outH out >> k >>= go
-- >             go (DecompressDone _) = pure ()
-- >             go (DecompressFailed e) = throwIO e
-- >         decompressFrames ctx >>= go
--
-- Contexts can be reused after a frame is completely read (with 'decompressFrame')
-- or written (with 'compressStream') to save on setup and teardown.
--
-- For one-shot use, prefer the @with*@ brackets.
module Codec.Compression.Zstandard.Streaming.ByteString
    ( -- * Compression
      CompressStep (..)
    , Directive (..)
    , compressStream
    , withCompressStream
    , withCompressStream'
      -- * Decompression
    , DecompressStep (..)
    , decompressFrame
    , withDecompressFrame
    , withDecompressFrame'
    , decompressFrames
    , withDecompressFrames
    , withDecompressFrames'
    , DecompressError (..)
    ) where

import Control.Monad ((>=>))
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Internal qualified as BI
import Data.ByteString.Unsafe qualified as BU
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Word (Word8)
import Foreign.Ptr (Ptr, castPtr)

import Codec.Compression.Zstandard.Internal.Context hiding (DecompressFailed)
import Codec.Compression.Zstandard.Internal.Context qualified as C
import Codec.Compression.Zstandard.Internal.Error

-- | A step of a compression stream.
data CompressStep
    = CompressConsume (Directive -> ByteString -> IO CompressStep)
      -- ^ Provide new input with a directive, returning the next step.
      -- To end the stream, provide 'EndFrame' (with or without input),
      -- and continue until the next 'CompressConsume'.
      -- Then close the context, or start a new frame with more input.
    | CompressProduce !ByteString (IO CompressStep)
      -- ^ Consume output from the previous call (never empty) and get the next step.

-- | A step of a decompression stream.
data DecompressStep
    = DecompressConsume (Maybe ByteString -> IO DecompressStep)
      -- ^ Provide new input (or 'Nothing' for end-of-input), returning the next step.
      -- Repeatedly calling this with @Just empty@ eventually throws an error.
      -- (This is stock zstd library behavior.)
    | DecompressProduce !ByteString (IO DecompressStep)
      -- ^ Consume output from the previous call (never empty) and get the next step.
    | DecompressDone ByteString
      -- ^ The stream ended, returning the leftover bytes.
    | DecompressFailed DecompressError
      -- ^ The input is invalid and the frame has been dropped.

-- | The scratch buffer of a stream. It is in an 'IORef', not in the closure of a step,
-- so that a step that runs a second time cannot write into a buffer that a step gave out.
newtype Scratch = Scratch (IORef ByteString)

newScratch :: Int -> IO Scratch
newScratch cap = Scratch <$> (newIORef =<< BI.create cap (\_ -> pure ()))

withScratch :: Scratch -> (Ptr Word8 -> Int -> IO a) -> IO a
withScratch (Scratch ref) f = do
    buf <- readIORef ref
    BU.unsafeUseAsCStringLen buf $ \(p, cap) -> f (castPtr p) cap

-- | Returns the first @n@ bytes of the scratch buffer as a 'ByteString',
-- either by returning that @ByteString@ if it is mostly full, or by copying the @n@ bytes.
-- Essentially @ByteString.Internal.createAndTrim@, but reusing the initial full-sized buffer.
--
-- Introducing a copy seems slower than always allocating a fresh @ByteString@,
-- but consider:
--
-- * Compression usually fills a small portion of its buffer in a given call
--   (because /compression/ means fewer output bytes!)
-- * Allocating a fresh (128 KiB) buffer each call would mean writing to cold memory
--   unlikely to be in the CPU cache.
--
-- Benchmarks across a variety of compression levels from -5 to 19 suggest that copying
-- instead of allocating here (unless the buffer is almost full) is 2-6% faster.
emit :: Scratch -> Int -> IO ByteString
emit (Scratch ref) n = do
    buf <- readIORef ref
    if B.length buf - n < viewThreshold
        then do
            writeIORef ref =<< BI.create (B.length buf) (\_ -> pure ())
            pure (B.take n buf)
        -- Not B.copy: it is pure, so a lazy copy could run after the next call writes into the buffer.
        else BU.unsafeUseAsCString buf $ \p -> B.packCStringLen (p, n)

-- | A produce step with @n@ bytes of output from the scratch buffer, then the given step.
-- With no output, the given step runs at once. That cannot loop forever:
-- with workers, a compression call that uses no input waits for output,
-- and decompression fails after 16 calls with no progress.
produce :: (ByteString -> IO step -> step) -> Scratch -> Int -> IO step -> IO step
produce con scratch n next
    | n == 0 = next
    | otherwise = (`con` next) <$> emit scratch n

-- | Starts a compression stream.
--
-- The stream uses a scratch buffer of 'compressOutputSize' bytes.
compressStream :: CompressContext -> IO CompressStep
compressStream ctx = do
    scratch <- newScratch compressOutputSize
    let call dir input = do
            r <- BU.unsafeUseAsCStringLen input $ \(ip, il) ->
                withScratch scratch $ \op cap -> compressBuf ctx dir (castPtr ip) il op cap
            case r of
                CompressedAll _ n -> produce CompressProduce scratch n (pure (CompressConsume call))
                CompressedSome used n -> produce CompressProduce scratch n (call dir (B.drop used input))
    pure (CompressConsume call)

withCompressStream :: CompressParams -> (CompressStep -> IO a) -> IO a
withCompressStream p f = withCompressContext p (compressStream >=> f)

-- | 'withCompressStream' with 'defaultCompressParams'.
withCompressStream' :: (CompressStep -> IO a) -> IO a
withCompressStream' = withCompressStream defaultCompressParams

-- | Starts a decompression stream that ends after one frame
-- with 'DecompressDone' and the remaining input.
decompressFrame :: DecompressContext -> IO DecompressStep
decompressFrame = decompressStream False

withDecompressFrame :: DecompressParams -> (DecompressStep -> IO a) -> IO a
withDecompressFrame p f = withDecompressContext p (decompressFrame >=> f)

-- | 'withDecompressFrame' with 'defaultDecompressParams'.
withDecompressFrame' :: (DecompressStep -> IO a) -> IO a
withDecompressFrame' = withDecompressFrame defaultDecompressParams

-- | Starts a decompression stream that continues past the first frame,
-- skipping skippable frames.
decompressFrames :: DecompressContext -> IO DecompressStep
decompressFrames = decompressStream True

withDecompressFrames :: DecompressParams -> (DecompressStep -> IO a) -> IO a
withDecompressFrames p f = withDecompressContext p (decompressFrames >=> f)

-- | 'withDecompressFrames' with 'defaultDecompressParams'.
withDecompressFrames' :: (DecompressStep -> IO a) -> IO a
withDecompressFrames' = withDecompressFrames defaultDecompressParams

decompressStream :: Bool -> DecompressContext -> IO DecompressStep
decompressStream allFrames ctx = do
    scratch <- newScratch decompressOutputSize
    let
        consume !inFrame = DecompressConsume $ \case
            Nothing
                | allFrames && not inFrame -> pure (DecompressDone B.empty)
                | otherwise -> do
                    resetDecompressContext ctx
                    pure (DecompressFailed TruncatedInput)
            Just input -> call inFrame input
        call !inFrame input = do
            r <- BU.unsafeUseAsCStringLen input $ \(ip, il) ->
                withScratch scratch $ \op cap -> decompressBuf ctx (castPtr ip) il op cap
            case r of
                C.DecompressFailed e -> pure (DecompressFailed e)
                DecompressFrameDone used n -> do
                    let rest = B.drop used input
                    produce DecompressProduce scratch n $ if
                        | not allFrames -> pure (DecompressDone rest)
                        | B.null rest -> pure (consume False)
                        | otherwise -> call False rest
                DecompressMore used n -> produce DecompressProduce scratch n (call (inFrame || used > 0) (B.drop used input))
                DecompressReady used n -> produce DecompressProduce scratch n (pure (consume (inFrame || used > 0)))
    pure (consume False)
