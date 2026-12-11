-- | Streaming compression and decompression over raw pointers and lengths.
--
-- Useful if you'd like to reuse buffers, decompress directly into a final destination,
-- or work with other memory that is not a 'Data.ByteString.ByteString'.
--
-- > compressHandle :: Handle -> Handle -> IO ()
-- > compressHandle inH outH =
-- >     withCompressContext defaultCompressParams $ \ctx -> do
-- >         inSize <- compressInputSize
-- >         outSize <- compressOutputSize
-- >         allocaBytes inSize $ \inBuf -> allocaBytes outSize $ \outBuf -> do
-- >             let feed dir p n = do
-- >                     r <- compressBuf ctx dir p n outBuf outSize
-- >                     case r of
-- >                         CompressReady _ w -> hPutBuf outH outBuf w
-- >                         CompressMore used w -> hPutBuf outH outBuf w >> feed dir (p `plusPtr` used) (n - used)
-- >                 loop = do
-- >                     n <- hGetBuf inH inBuf inSize
-- >                     if n == 0 then feed EndFrame inBuf 0 else feed Continue inBuf n >> loop
-- >             loop
--
-- A stream makes exclusive use of its context until it ends.
-- Prefer "Codec.Compression.Zstandard.Streaming.ByteString" for high-level use.
module Codec.Compression.Zstandard.Streaming
    ( -- * Settings
      CompressParams (..)
    , CompressLevelFrom (..)
    , defaultCompressParams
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
