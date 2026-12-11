module Codec.Compression.Zstandard.Internal.Error
    ( DecompressError (..)
    , decompressErrorOf
    , isZstdError
    , zstdIOError
    , throwZstd
    , checkZstd
    , throwInvalid
    , throwIllegal
    , throwResource
    , toCInt
    , paramBounds
    , checkBounds
    ) where

import Control.Exception (Exception)
import Control.Monad (when)
import Data.Bits (toIntegralSized)
import Foreign.C.ConstPtr (ConstPtr (..))
import Foreign.C.String (peekCString)
import Foreign.C.Types (CInt, CSize)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Storable (peek)
import GHC.IO.Exception (IOErrorType (..), IOException (..))

import Codec.Compression.Zstandard.FFI

-- | Failures due to invalid input.
--
-- All other failures (allocation, bad parameters, misuse) are thrown as t'IOError'.
data DecompressError
    = NotZstandard
    | UnsupportedFrame
    | WindowTooLarge
      -- ^ See 'Codec.Compression.Zstandard.Streaming.decompressWindowLogMax'.
    | CorruptData
    | ChecksumMismatch
    | WrongDictionary
    | TruncatedInput
    deriving stock (Eq)

instance Show DecompressError where
    show NotZstandard = "input does not start with a zstd frame or a skippable frame"
    show UnsupportedFrame = "zstd frame uses an unsupported version or parameter"
    show WindowTooLarge = "zstd frame needs a larger window than the decompression context's max"
    show CorruptData = "data cannot be decompressed as a zstd frame"
    show ChecksumMismatch = "zstd frame does not match its checksum"
    show WrongDictionary = "zstd frame needs a dictionary the decompression context does not have"
    show TruncatedInput = "zstd frame ended prematurely"

instance Exception DecompressError

decompressErrorOf :: ErrorCode -> Maybe DecompressError
decompressErrorOf = \case
    ZSTD_error_prefix_unknown -> Just NotZstandard
    ZSTD_error_version_unsupported -> Just UnsupportedFrame
    ZSTD_error_frameParameter_unsupported -> Just UnsupportedFrame
    ZSTD_error_frameParameter_windowTooLarge -> Just WindowTooLarge
    ZSTD_error_corruption_detected -> Just CorruptData
    ZSTD_error_literals_headerWrong -> Just CorruptData
    ZSTD_error_tableLog_tooLarge -> Just CorruptData
    ZSTD_error_maxSymbolValue_tooLarge -> Just CorruptData
    ZSTD_error_maxSymbolValue_tooSmall -> Just CorruptData
    ZSTD_error_srcSize_wrong -> Just CorruptData
    ZSTD_error_checksum_wrong -> Just ChecksumMismatch
    ZSTD_error_dictionary_wrong -> Just WrongDictionary
    _ -> Nothing

ioErrorTypeOf :: ErrorCode -> IOErrorType
ioErrorTypeOf = \case
    ZSTD_error_memory_allocation -> ResourceExhausted
    ZSTD_error_workSpace_tooSmall -> ResourceExhausted
    ZSTD_error_parameter_unsupported -> UnsupportedOperation
    ZSTD_error_parameter_combination_unsupported -> InvalidArgument
    ZSTD_error_parameter_outOfBound -> InvalidArgument
    ZSTD_error_dstSize_tooSmall -> InvalidArgument
    ZSTD_error_dstBuffer_null -> InvalidArgument
    ZSTD_error_noForwardProgress_destFull -> InvalidArgument
    ZSTD_error_noForwardProgress_inputEmpty -> InvalidArgument
    -- In compression, this is a pledged size that does not match the input.
    -- Decompression checks for its own meaning first, with 'decompressErrorOf'.
    ZSTD_error_srcSize_wrong -> InvalidArgument
    ZSTD_error_stage_wrong -> IllegalOperation
    ZSTD_error_init_missing -> IllegalOperation
    _ -> OtherError

isZstdError :: CSize -> IO Bool
isZstdError r = (/= 0) <$> isError r

ioErrorOf :: IOErrorType -> String -> String -> IOError
ioErrorOf t loc desc = IOError
    { ioe_handle = Nothing
    , ioe_type = t
    , ioe_location = loc
    , ioe_description = desc
    , ioe_errno = Nothing
    , ioe_filename = Nothing
    }

zstdIOError :: String -> CSize -> IO IOError
zstdIOError loc r = do
    code <- getErrorCode r
    name <- peekCString . unConstPtr =<< getErrorName r
    pure (ioErrorOf (ioErrorTypeOf code) loc name)

throwZstd :: String -> CSize -> IO a
throwZstd loc r = ioError =<< zstdIOError loc r

checkZstd :: String -> CSize -> IO CSize
checkZstd loc r = do
    e <- isZstdError r
    if e then throwZstd loc r else pure r

throwInvalid :: String -> String -> IO a
throwInvalid loc = ioError . ioErrorOf InvalidArgument loc

throwIllegal :: String -> String -> IO a
throwIllegal loc = ioError . ioErrorOf IllegalOperation loc

throwResource :: String -> String -> IO a
throwResource loc = ioError . ioErrorOf ResourceExhausted loc

toCInt :: String -> String -> Int -> IO CInt
toCInt loc name n = case toIntegralSized n of
    Just c -> pure c
    Nothing -> throwInvalid loc (name <> " is out of range: " <> show n)

paramBounds :: String -> CParameter -> IO (Int, Int)
paramBounds loc param = alloca $ \lp -> alloca $ \up -> do
    _ <- checkZstd loc =<< cParamGetBounds param lp up
    lower <- peek lp
    upper <- peek up
    pure (fromIntegral lower, fromIntegral upper)

checkBounds :: String -> String -> CParameter -> Int -> IO CInt
checkBounds loc name param n = do
    (lower, upper) <- paramBounds loc param
    when (n < lower || n > upper) $
        throwInvalid loc (name <> " is out of range: " <> show n <> " is not in [" <> show lower <> ", " <> show upper <> "]")
    pure (fromIntegral n)
