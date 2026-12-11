-- | Digested dictionaries and functions to load them.
--
-- Dictionaries come in two flavors:
--
-- * raw-content, which is just treated as an arbitrary buffer of "past" input
-- * zstd (from @zstd --train@ or @ZDICT_trainFromBuffer@) which contains magic bytes
--   and a dictionary ID, followed by entropy tables and other goodness.
module Codec.Compression.Zstandard.Internal.Dictionary
    ( CompressDictionary
    , newCompressDictionary
    , withCompressDictionary
    , DecompressDictionary
    , newDecompressDictionary
    , withDecompressDictionary
    ) where

import Control.Exception (mask_)
import Control.Monad (void)
import Data.Bits (shiftL, (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Unsafe qualified as BU
import Data.Word (Word32)
import Foreign.Concurrent qualified as FC
import Foreign.ForeignPtr (ForeignPtr, withForeignPtr)
import Foreign.Ptr (Ptr, castPtr, nullPtr)

import Codec.Compression.Zstandard.FFI
import Codec.Compression.Zstandard.Internal.Error

newtype CompressDictionary = CompressDictionary (ForeignPtr CDict)

newtype DecompressDictionary = DecompressDictionary (ForeignPtr DDict)

-- | True if the dictionary's magic bytes match zstd-format dictionaries.
zstdFormat :: ByteString -> Bool
zstdFormat bytes = B.length bytes >= 8 && le32 == magicDictionary
    where
        le32 :: Word32
        le32 = foldr (\i acc -> (acc `shiftL` 8) .|. fromIntegral (B.index bytes i)) 0 [0 .. 3]

-- | zstd returns @NULL@ both on allocation failure and for a corrupt dictionary.
-- Only a zstd-format dictionary can be corrupt, so for other bytes, @NULL@ is an allocation failure.
nullDictionary :: String -> ByteString -> IO (Maybe a)
nullDictionary loc bytes
    | zstdFormat bytes = pure Nothing
    | otherwise = throwResource loc "cannot allocate the dictionary"

newCompressDictionary :: Int -> ByteString -> IO (Maybe CompressDictionary)
newCompressDictionary level bytes = do
    let loc = "newCompressDictionary"
    lvl <- checkBounds loc "the level" ZSTD_c_compressionLevel level
    mask_ $ do
        p <- BU.unsafeUseAsCStringLen bytes $ \(bp, n) -> createCDict (castPtr bp) (fromIntegral n) lvl
        if p == nullPtr
            then nullDictionary loc bytes
            else do
                fp <- FC.newForeignPtr p (void (freeCDict p))
                pure (Just (CompressDictionary fp))

newDecompressDictionary :: ByteString -> IO (Maybe DecompressDictionary)
newDecompressDictionary bytes = do
    let loc = "newDecompressDictionary"
    mask_ $ do
        p <- BU.unsafeUseAsCStringLen bytes $ \(bp, n) -> createDDict (castPtr bp) (fromIntegral n)
        if p == nullPtr
            then nullDictionary loc bytes
            else do
                fp <- FC.newForeignPtr p (void (freeDDict p))
                pure (Just (DecompressDictionary fp))

withCompressDictionary :: CompressDictionary -> (Ptr CDict -> IO a) -> IO a
withCompressDictionary (CompressDictionary fp) = withForeignPtr fp

withDecompressDictionary :: DecompressDictionary -> (Ptr DDict -> IO a) -> IO a
withDecompressDictionary (DecompressDictionary fp) = withForeignPtr fp
