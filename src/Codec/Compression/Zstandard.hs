-- | Basic zstd use, including one-shot compression and decompression, with and without dictionaries.
--
-- For streams, see "Codec.Compression.Zstandard.Streaming.Simple" and
-- "Codec.Compression.Zstandard.Streaming.ByteString".
module Codec.Compression.Zstandard
    ( -- * Compression
      compress
    , compressUsingDictionary
    , compressWith
      -- * Decompression
    , decompress
    , decompressUsingDictionary
    , decompressWith
    , decompressedSize
    , DecompressError (..)
      -- * Parameters
    , CompressParams (..)
    , CompressLevelFrom (..)
    , defaultCompressParams
    , maxCompressWorkers
    , DecompressParams (..)
    , defaultDecompressParams
      -- * Contexts
      -- | Contexts can be reused between subsequent 'compressWith' or 'decompressWith' calls
      -- to save on setup and teardown if you're handling many frames with the same parameters.
      -- They represent the state of a /single/ stream at a time, driven by a single thread.
    , CompressContext
    , newCompressContext
    , newCompressContext'
    , withCompressContext
    , withCompressContext'
    , closeCompressContext
    , DecompressContext
    , newDecompressContext
    , newDecompressContext'
    , withDecompressContext
    , withDecompressContext'
    , closeDecompressContext
      -- * Dictionaries
      -- | A dictionary pre-trains compression to improve ratios for similar, small inputs.
      -- Train it on samples of such inputs with 'trainDictionary',
      -- then pass that training to 'newCompressDictionary' or 'newDecompressDictionary'.
      -- A decompressor must use the same training as the data was compressed with.
    , trainDictionary
    , Training (..)
    , newCompressDictionary
    , CompressDictionary
    , newDecompressDictionary
    , DecompressDictionary
    ) where

import Control.Monad (when)
import Data.Bits (toIntegralSized)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Internal qualified as BI
import Data.ByteString.Unsafe qualified as BU
import Data.Word (Word64, Word8)
import Foreign.C.Types (CSize)
import Foreign.ForeignPtr (ForeignPtr, withForeignPtr)
import Foreign.Marshal.Array (withArray)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, castPtr, plusPtr)

import Codec.Compression.Zstandard.FFI
import Codec.Compression.Zstandard.Internal.Context
import Codec.Compression.Zstandard.Internal.Dictionary hiding (newCompressDictionary, newDecompressDictionary)
import Codec.Compression.Zstandard.Internal.Dictionary qualified as D
import Codec.Compression.Zstandard.Internal.Error

-- | Compresses the input at the given compression level.
-- 0 is the default level (3), 1-19 are standard,
-- and 20-22 take significantly more memory.
-- (Those highest levels require @--ultra@ in the CLI.)
-- Negative levels correspond to the CLI's @--fast@ ones.
compress :: Int -> ByteString -> IO ByteString
compress level input = withCompressContext defaultCompressParams { compressLevel = Level level } (`compressWith` input)

compressUsingDictionary :: CompressDictionary -> ByteString -> IO ByteString
compressUsingDictionary dict input = withCompressContext defaultCompressParams { compressLevel = Dictionary dict } (`compressWith` input)

compressWith :: CompressContext -> ByteString -> IO ByteString
compressWith ctx input = do
    let loc = "compressWith"
    requireCompressIdle loc ctx
    -- With an output buffer of this size, zstd compresses in one pass.
    bound <- fromIntegral <$> checkZstd loc (compressBound (fromIntegral (B.length input)))
    buf0 <- BI.mallocByteString bound
    let loop :: ForeignPtr Word8 -> Int -> Int -> Ptr Word8 -> Int -> IO ByteString
        loop buf cap written ip il = do
            r <- withForeignPtr buf $ \op -> compressBuf ctx EndFrame ip il (op `plusPtr` written) (cap - written)
            case r of
                CompressedAll _ n -> finish buf cap (written + n)
                CompressedSome used n -> do
                    let written' = written + n
                    (buf', cap') <- growIfFull bound buf cap written'
                    loop buf' cap' written' (ip `plusPtr` used) (il - used)
    BU.unsafeUseAsCStringLen input $ \(ip, il) -> loop buf0 bound 0 (castPtr ip) il

-- | Decompresses the input.
--
-- __WARNING:__ As is the entire point, a small input can produce very large output.
-- Consider streaming decompression for "serious" use, especially on untrusted inputs.
decompress :: ByteString -> IO (Either DecompressError ByteString)
decompress input = withDecompressContext defaultDecompressParams (`decompressWith` input)

decompressUsingDictionary :: DecompressDictionary -> ByteString -> IO (Either DecompressError ByteString)
decompressUsingDictionary dict input = withDecompressContext defaultDecompressParams { decompressDictionary = Just dict } (`decompressWith` input)

decompressWith :: DecompressContext -> ByteString -> IO (Either DecompressError ByteString)
decompressWith ctx input = do
    let loc = "decompressWith"
    requireDecompressIdle loc ctx
    BU.unsafeUseAsCStringLen input $ \(ip0, il0) -> if il0 == 0 then pure (Right B.empty) else do
        contentSize <- getFrameContentSize (castPtr ip0) (fromIntegral il0)
        let start
                | contentSize == contentSizeUnknown || contentSize == contentSizeError = max decompressOutputSize (saturatingMul 4 il0)
                -- A 4-byte block decodes to at most 128 KiB. A header that claims more is corrupt,
                -- and zstd reports that at the end of the frame.
                | otherwise = fromInteger (min (toInteger contentSize) (toInteger (saturatingMul maxRatio il0)))
        buf0 <- BI.mallocByteString start
        let loop :: ForeignPtr Word8 -> Int -> Int -> Ptr Word8 -> Int -> IO (Either DecompressError ByteString)
            loop buf cap written ip il = do
                r <- withForeignPtr buf $ \op -> decompressBuf ctx ip il (op `plusPtr` written) (cap - written)
                case r of
                    DecompressFailed e -> pure (Left e)
                    DecompressFrameDone used n
                        | used == il -> Right <$> finish buf cap (written + n)
                        | otherwise -> next used n
                    DecompressMore used n -> next used n
                    DecompressReady _ _ -> do
                        resetDecompressContext ctx
                        pure (Left TruncatedInput)
                where
                    next used n = do
                        let written' = written + n
                        (buf', cap') <- growIfFull decompressOutputSize buf cap written'
                        loop buf' cap' written' (ip `plusPtr` used) (il - used)
        loop buf0 start 0 (castPtr ip0) il0
    where
        maxRatio :: Int
        maxRatio = 32768

-- | The total size that 'decompress' would produce from the input.
-- This is taken from the frame(s') header(s) and does not decompress the input.
decompressedSize :: ByteString -> IO (Either DecompressError (Maybe Word64))
decompressedSize input = BU.unsafeUseAsCStringLen input $ \(p, n) -> go (Just 0) (castPtr p) n
    where
        go :: Maybe Word64 -> Ptr Word8 -> Int -> IO (Either DecompressError (Maybe Word64))
        go total _ 0 = pure (Right total)
        go total p n = do
            r <- findFrameCompressedSize p (fromIntegral n)
            if isZstdError r
                then case getErrorCode r of
                    -- Here, this error means that the input ends inside a frame.
                    ZSTD_error_srcSize_wrong -> pure (Left TruncatedInput)
                    code -> maybe (throwZstd "decompressedSize" r) (pure . Left) (decompressErrorOf code)
                else do
                    contentSize <- getFrameContentSize p (fromIntegral n)
                    let used = fromIntegral r
                        next t = go t (p `plusPtr` used) (n - used)
                    if
                        | contentSize == contentSizeUnknown -> next Nothing
                        -- zstd has already read this header without an error, so this is not expected.
                        | contentSize == contentSizeError -> pure (Left CorruptData)
                        | otherwise -> case total of
                            Nothing -> next Nothing
                            Just !t -> do
                                let t' = t + fromIntegral contentSize
                                -- Overflow check:
                                if t' < t then pure (Left CorruptData) else next (Just t')

saturatingMul :: Int -> Int -> Int
saturatingMul a b
    | b > maxBound `div` a = maxBound
    | otherwise = a * b

-- | The first @n@ bytes of a buffer of capacity @cap@, by the rule of 'viewThreshold'.
finish :: ForeignPtr Word8 -> Int -> Int -> IO ByteString
finish buf cap n
    | n == 0 = pure B.empty
    | cap - n < viewThreshold = pure (BI.BS buf n)
    | otherwise = BI.create n $ \dst -> withForeignPtr buf $ \src -> copyBytes dst src n

-- | Doubles the buffer if it is full, but makes it at least the given size.
growIfFull :: Int -> ForeignPtr Word8 -> Int -> Int -> IO (ForeignPtr Word8, Int)
growIfFull minSize buf cap written
    | written < cap = pure (buf, cap)
    | otherwise = do
        let cap' = max minSize (saturatingMul 2 cap)
        buf' <- BI.mallocByteString cap'
        withForeignPtr buf $ \src -> withForeignPtr buf' $ \dst -> copyBytes dst src written
        pure (buf', cap')

newtype Training = Training { trainedBytes :: ByteString }
    deriving stock (Eq, Show)

-- | Loads and digests a dictionary for compression at the given level.
--
-- Returns 'Nothing' for a corrupt zstd-format dictionary.
-- Anything without the zstd-format magic bytes is loaded as a raw-content dictionary.
newCompressDictionary :: Int -> Training -> IO (Maybe CompressDictionary)
newCompressDictionary level (Training bytes) = D.newCompressDictionary level bytes

-- | Loads and digests a dictionary for decompression.
--
-- Returns 'Nothing' for a corrupt zstd-format dictionary, as 'newCompressDictionary' does.
newDecompressDictionary :: Training -> IO (Maybe DecompressDictionary)
newDecompressDictionary (Training bytes) = D.newDecompressDictionary bytes

-- | Trains a dictionary on samples (calling @ZDICT_trainFromBuffer@).
-- The first argument is the maximum dictionary size, which must be at least 256 bytes.
-- Around 100 kB is typical, and the dictionary should be built from about 100x
-- its size of samples.
--
-- Returns 'Nothing' if zstd cannot train a dictionary from the samples.
trainDictionary :: Int -> [ByteString] -> IO (Maybe Training)
trainDictionary maxSize samples = do
    let loc = "trainDictionary"
    when (maxSize < 0) $ throwInvalid loc ("the maximum size is negative: " <> show maxSize)
    let joined = B.concat samples
        sizes = map (fromIntegral . B.length) samples :: [CSize]
    count <- case toIntegralSized (length samples) of
        Just c -> pure c
        Nothing -> throwInvalid loc ("too many samples: " <> show (length samples))
    buf <- BI.mallocByteString maxSize
    r <- withForeignPtr buf $ \dp -> BU.unsafeUseAsCString joined $ \sp -> withArray sizes $ \szp ->
        trainFromBuffer dp (fromIntegral maxSize) (castPtr sp) szp count
    if not (isZstdError r)
        then Just . Training <$> copyOut buf (fromIntegral r)
        else case getErrorCode r of
            ZSTD_error_srcSize_wrong -> pure Nothing
            ZSTD_error_dictionaryCreation_failed -> pure Nothing
            _ -> throwZstd loc r
    where
        copyOut :: ForeignPtr Word8 -> Int -> IO ByteString
        copyOut buf n = BI.create n $ \dst -> withForeignPtr buf $ \src -> copyBytes dst src n
