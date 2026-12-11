-- | Streaming compression and decompression over 'ByteString's, in a continuation-passing style.
-- Makes some simplifying assumptions over 'Codec.Compression.Zstandard.Streaming.ByteString':
--
-- * Contexts will not be reused between streams, and so 'compressStream' and 'decompressStream'
--   create one and hold it internally.
--
-- * Compress streams do not need to flush or write multiple frames.
--
-- * Decompress streams do not need to read multiple frames.
--
-- > compressHandle :: Handle -> Handle -> IO ()
-- > compressHandle inH outH = do
-- >     size <- compressInputSize
-- >     let go (CompressConsume k) = do
-- >             chunk <- B.hGetSome inH size
-- >             k (if B.null chunk then Nothing else Just chunk) >>= go
-- >         go (CompressProduce out k) = B.hPut outH out >> k >>= go
-- >         go CompressDone = pure ()
-- >     compressStream defaultCompressParams >>= go
--
-- Streams close their contexts when they end, or when a step throws.
module Codec.Compression.Zstandard.Streaming.Simple
    ( -- * Settings
      CompressParams (..)
    , CompressLevelFrom (..)
    , defaultCompressParams
    , DecompressParams (..)
    , defaultDecompressParams
    , CompressDictionary
    , DecompressDictionary
      -- * Compression
    , CompressStep (..)
    , compressStream
    , compressStream'
      -- * Decompression
    , DecompressStep (..)
    , decompressStream
    , decompressStream'
    , DecompressError (..)
      -- * Recommended input sizes
    , compressInputSize
    , decompressInputSize
    ) where

import Control.Exception (onException)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B

import Codec.Compression.Zstandard.Internal.Context
import Codec.Compression.Zstandard.Internal.Dictionary
import Codec.Compression.Zstandard.Internal.Error
import Codec.Compression.Zstandard.Streaming.ByteString (DecompressStep (..))
import Codec.Compression.Zstandard.Streaming.ByteString qualified as SB

-- | A step of a compression stream. The stream writes one frame.
data CompressStep
    = CompressConsume (Maybe ByteString -> IO CompressStep)
      -- ^ Provide new input (or 'Nothing' to end the input), returning the next step.
    | CompressProduce !ByteString (IO CompressStep)
      -- ^ Consume output from the previous call (never empty) and get the next step.
    | CompressDone
      -- ^ The frame is complete.

-- | Starts a compression stream with a new context. The first step is 'CompressConsume'.
compressStream :: CompressParams -> IO CompressStep
compressStream params = do
    ctx <- newCompressContext params
    let guarded :: IO a -> IO a
        guarded act = act `onException` closeCompressContext ctx
        -- ended: the stream got 'Nothing', and gave 'EndFrame' to zstd.
        next ended = \case
            SB.CompressProduce out k -> pure (CompressProduce out (guarded k >>= next ended))
            SB.CompressConsume k
                | ended -> do
                    closeCompressContext ctx
                    pure CompressDone
                | otherwise -> pure $ CompressConsume $ \case
                    Nothing -> guarded (k EndFrame B.empty) >>= next True
                    Just input -> guarded (k Continue input) >>= next False
    step0 <- guarded $ SB.compressStream ctx
    next False step0

-- | 'compressStream' with 'defaultCompressParams'.
compressStream' :: IO CompressStep
compressStream' = compressStream defaultCompressParams

-- | Starts a decompression stream with a new context. The stream ends after one frame
-- with 'DecompressDone' and the remaining input.
decompressStream :: DecompressParams -> IO DecompressStep
decompressStream params = do
    ctx <- newDecompressContext params
    let close = closeDecompressContext ctx
        guarded act = wrap =<< (act `onException` close)
        wrap = \case
            DecompressConsume k -> pure (DecompressConsume (guarded . k))
            DecompressProduce out k -> pure (DecompressProduce out (guarded k))
            DecompressDone rest -> close >> pure (DecompressDone rest)
            DecompressFail e -> close >> pure (DecompressFail e)
    wrap =<< (SB.decompressFrame ctx `onException` close)

-- | 'decompressStream' with 'defaultDecompressParams'.
decompressStream' :: IO DecompressStep
decompressStream' = decompressStream defaultDecompressParams
