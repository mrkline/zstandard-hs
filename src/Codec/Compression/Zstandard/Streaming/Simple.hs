-- | Streaming compression and decompression over 'ByteString's, in a continuation-passing style.
-- Makes some simplifying assumptions over 'Codec.Compression.Zstandard.Streaming.ByteString':
--
-- * Compress streams do not need to flush or write multiple frames.
--
-- * Decompress streams do not need to read multiple frames.
--
-- > compressHandle :: Handle -> Handle -> IO ()
-- > compressHandle inH outH = do
-- >     let go (CompressConsume k) = do
-- >             chunk <- B.hGetSome inH compressInputSize
-- >             k (if B.null chunk then Nothing else Just chunk) >>= go
-- >         go (CompressProduce out k) = B.hPut outH out >> k >>= go
-- >         go CompressDone = pure ()
-- >     withCompressStream' go
--
-- Contexts can be reused after a frame is completely read (with 'decompressStream')
-- or written (with 'compressStream') to save on setup and teardown.
--
-- For one-shot use, prefer the @with*@ brackets.
module Codec.Compression.Zstandard.Streaming.Simple
    ( -- * Compression
      CompressStep (..)
    , compressStream
    , withCompressStream
    , withCompressStream'
      -- ** Convenience functions for whole input buffers
    , CompressAllStep (..)
    , compressAll
    , withCompressAll
    , withCompressAll'
      -- * Decompression
    , DecompressStep (..)
    , decompressStream
    , withDecompressStream
    , withDecompressStream'
    , DecompressError (..)
      -- ** Convenience functions for whole input buffers
    , DecompressAllStep (..)
    , decompressAll
    , withDecompressAll
    , withDecompressAll'
    ) where

import Control.Monad ((>=>))
import Data.ByteString (ByteString)
import Data.ByteString qualified as B

import Codec.Compression.Zstandard.Internal.Context hiding (DecompressFailed)
import Codec.Compression.Zstandard.Internal.Error
import Codec.Compression.Zstandard.Streaming.ByteString (DecompressStep (..))
import Codec.Compression.Zstandard.Streaming.ByteString qualified as SB

-- | A step of a compression stream. The stream writes one frame.
data CompressStep
    = CompressConsume (Maybe ByteString -> IO CompressStep)
      -- ^ Provide new input (or 'Nothing' to end the input), returning the next step.
    | CompressProduce !ByteString (IO CompressStep)
      -- ^ Consume output from the previous call and get the next step.
    | CompressDone
      -- ^ The frame is complete.

-- | Start a compression stream.
compressStream :: CompressContext -> IO CompressStep
compressStream ctx = do
    let next !ended = \case
            SB.CompressProduce out k -> pure (CompressProduce out (k >>= next ended))
            SB.CompressConsume k
                | ended -> pure CompressDone
                | otherwise -> pure $ CompressConsume $ \case
                    Nothing -> k EndFrame B.empty >>= next True
                    Just input -> k Continue input >>= next False
    step0 <- SB.compressStream ctx
    next False step0

withCompressStream :: CompressParams -> (CompressStep -> IO a) -> IO a
withCompressStream p f = withCompressContext p (compressStream >=> f)

-- | 'withCompressStream' with 'defaultCompressParams'.
withCompressStream' :: (CompressStep -> IO a) -> IO a
withCompressStream' = withCompressStream defaultCompressParams

-- | An output buffer and the next step, or 'Nothing' when done.
newtype CompressAllStep = CompressAllStep { unStep :: Maybe (ByteString, IO CompressAllStep) }

-- | Streams output from a single input buffer.
--
-- Useful in cases where we still want output chunk-at-a-time,
-- but know all of our input up front (e.g. a memory-mapped file).
--
-- Records the size of the input in the zstd header with 'pledgeFrameSize'.
compressAll :: CompressContext -> ByteString -> IO CompressAllStep
compressAll ctx ibuf = do
    pledgeFrameSize ctx . fromIntegral $ B.length ibuf
    step1 <- compressStream ctx >>= \case
        CompressConsume f -> f $ Just ibuf
        _ -> error "unreachable: first compression step is not CompressConsume"
    let drain :: CompressStep -> IO CompressAllStep
        drain = \case
            CompressConsume f -> f Nothing >>= drain
            CompressProduce obuf next -> pure . CompressAllStep $ Just (obuf, next >>= drain)
            CompressDone -> pure $ CompressAllStep Nothing
    drain step1

withCompressAll :: CompressParams -> ByteString -> (CompressAllStep -> IO a) -> IO a
withCompressAll p ibuf f = withCompressContext p (\c -> compressAll c ibuf >>= f)

-- | 'withCompressAll' with 'defaultCompressParams'
withCompressAll' :: ByteString -> (CompressAllStep -> IO a) -> IO a
withCompressAll' = withCompressAll defaultCompressParams

-- | Starts a decompression stream.
decompressStream :: DecompressContext -> IO DecompressStep
decompressStream = SB.decompressFrame

withDecompressStream :: DecompressParams -> (DecompressStep -> IO a) -> IO a
withDecompressStream p f = withDecompressContext p (decompressStream >=> f)

-- | 'withDecompressStream' with 'defaultDecompressParams'.
withDecompressStream' :: (DecompressStep -> IO a) -> IO a
withDecompressStream' = withDecompressStream defaultDecompressParams

data DecompressAllStep
    = Decompressed !ByteString (IO DecompressAllStep)
      -- ^ The next decompressed buffer and the next step
    | DecompressAllDone !ByteString
      -- ^ Leftover bytes after the zstd frame
    | DecompressAllFailed DecompressError
      -- ^ The input is invalid and the frame has been dropped.

decompressAll :: DecompressContext -> ByteString -> IO DecompressAllStep
decompressAll ctx ibuf = do
    step1 <- decompressStream ctx >>= \case
        DecompressConsume f -> f $ Just ibuf
        _ -> error "unreachable: first decompressionStep is not DecompressConsume"
    let drain :: DecompressStep -> IO DecompressAllStep
        drain = \case
            DecompressConsume f -> f Nothing >>= drain
            DecompressProduce obuf next -> pure $ Decompressed obuf (next >>= drain)
            DecompressDone l -> pure $ DecompressAllDone l
            DecompressFailed e -> pure $ DecompressAllFailed e
    drain step1

withDecompressAll :: DecompressParams -> ByteString -> (DecompressAllStep -> IO a) -> IO a
withDecompressAll p ibuf f = withDecompressContext p (\c -> decompressAll c ibuf >>= f)

-- | 'withDecompressAll' with 'defaultDecompressParams'
withDecompressAll' :: ByteString -> (DecompressAllStep -> IO a) -> IO a
withDecompressAll' = withDecompressAll defaultDecompressParams
