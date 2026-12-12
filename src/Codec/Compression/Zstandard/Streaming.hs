-- | Streaming compression and decompression over raw pointers and lengths.
--
-- Useful if you'd like to reuse buffers, decompress directly into a final destination,
-- or work with memory that is not a 'Data.ByteString.ByteString'.
--
-- > compressHandle :: Handle -> Handle -> IO ()
-- > compressHandle inH outH =
-- >     withCompressContext defaultCompressParams $ \ctx ->
-- >         allocaBytes compressInputSize $ \inBuf -> allocaBytes compressOutputSize $ \outBuf -> do
-- >             let feed dir p n = do
-- >                     r <- compressBuf ctx dir p n outBuf compressOutputSize
-- >                     case r of
-- >                         CompressedAll _ w -> hPutBuf outH outBuf w
-- >                         CompressedSome used w -> hPutBuf outH outBuf w >> feed dir (p `plusPtr` used) (n - used)
-- >                 loop = do
-- >                     n <- hGetBuf inH inBuf compressInputSize
-- >                     if n == 0 then feed EndFrame inBuf 0 else feed Continue inBuf n >> loop
-- >             loop
--
-- Contexts can be reused after a frame is completely read (with 'decompressBuf')
-- or written (with 'compressBuf') to save on setup and teardown.
--
-- For one-shot use, prefer 'withCompressContext' and 'withDecompressContext'.
module Codec.Compression.Zstandard.Streaming
    ( -- * Settings
      CompressParams (..)
    , CompressLevelFrom (..)
    , defaultCompressParams
    , maxCompressWorkers
    , DecompressParams (..)
    , defaultDecompressParams
    , CompressDictionary
    , DecompressDictionary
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
    , DecompressError (..)
    , decompressBuf
      -- * Recommended buffer sizes
    , compressInputSize
    , compressOutputSize
    , decompressInputSize
    , decompressOutputSize
    ) where

import Codec.Compression.Zstandard.Internal.Context
import Codec.Compression.Zstandard.Internal.Dictionary
import Codec.Compression.Zstandard.Internal.Error
