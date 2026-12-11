{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE PatternSynonyms #-}

-- Calls that can take a long time (compression, decompression, dictionary load and training, frame scans,
-- and the release of a compression context, which can wait on worker threads) are @safe@
-- so that they don't block other Haskell threads or the GC.
module Codec.Compression.Zstandard.FFI
    ( CCtx
    , DCtx
    , CDict
    , DDict
    , InBuffer (..)
    , OutBuffer (..)
    , CParameter
        ( CParameter
        , ZSTD_c_compressionLevel
        , ZSTD_c_windowLog
        , ZSTD_c_enableLongDistanceMatching
        , ZSTD_c_checksumFlag
        , ZSTD_c_nbWorkers
        )
    , DParameter
        ( DParameter
        , ZSTD_d_windowLogMax
        )
    , EndDirective
        ( EndDirective
        , ZSTD_e_continue
        , ZSTD_e_flush
        , ZSTD_e_end
        )
    , ResetDirective
        ( ResetDirective
        , ZSTD_reset_session_only
        )
    , ErrorCode
        ( ErrorCode
        , ZSTD_error_prefix_unknown
        , ZSTD_error_version_unsupported
        , ZSTD_error_frameParameter_unsupported
        , ZSTD_error_frameParameter_windowTooLarge
        , ZSTD_error_corruption_detected
        , ZSTD_error_checksum_wrong
        , ZSTD_error_literals_headerWrong
        , ZSTD_error_dictionary_wrong
        , ZSTD_error_dictionaryCreation_failed
        , ZSTD_error_parameter_unsupported
        , ZSTD_error_parameter_combination_unsupported
        , ZSTD_error_parameter_outOfBound
        , ZSTD_error_tableLog_tooLarge
        , ZSTD_error_maxSymbolValue_tooLarge
        , ZSTD_error_maxSymbolValue_tooSmall
        , ZSTD_error_stage_wrong
        , ZSTD_error_init_missing
        , ZSTD_error_memory_allocation
        , ZSTD_error_workSpace_tooSmall
        , ZSTD_error_dstSize_tooSmall
        , ZSTD_error_srcSize_wrong
        , ZSTD_error_dstBuffer_null
        , ZSTD_error_noForwardProgress_destFull
        , ZSTD_error_noForwardProgress_inputEmpty
        )
    , contentSizeUnknown
    , contentSizeError
    , magicDictionary
    , createCCtx
    , freeCCtx
    , cctxSetParameter
    , cctxSetPledgedSrcSize
    , cctxReset
    , cctxRefCDict
    , cParamGetBounds
    , createDCtx
    , freeDCtx
    , dctxSetParameter
    , dctxReset
    , dctxRefDDict
    , compressStream2
    , decompressStream
    , cStreamInSize
    , cStreamOutSize
    , dStreamInSize
    , dStreamOutSize
    , createCDict
    , freeCDict
    , createDDict
    , freeDDict
    , trainFromBuffer
    , compressBound
    , getFrameContentSize
    , findFrameCompressedSize
    , isError
    , getErrorName
    , getErrorCode
    ) where

import Data.Word
import Foreign.C.ConstPtr (ConstPtr (..))
import Foreign.C.Types (CChar, CInt (..), CSize (..), CUInt (..), CULLong (..))
import Foreign.Ptr (Ptr)
import Foreign.Storable (Storable (..))

#include <zstd.h>
#include <zstd_errors.h>

-- | @ZSTD_CCtx@, a compression context.
data CCtx

-- | @ZSTD_DCtx@, a decompression context. @ZSTD_DStream@ is the same type.
data DCtx

-- | @ZSTD_CDict@, a digested dictionary for compression.
data CDict

-- | @ZSTD_DDict@, a digested dictionary for decompression.
data DDict

-- | @ZSTD_inBuffer@
data InBuffer = InBuffer
    { inBufferSrc  :: !(Ptr Word8) -- ^ @src@: start of the input.
    , inBufferSize :: !CSize       -- ^ @size@: size of the input.
    , inBufferPos  :: !CSize       -- ^ @pos@: bytes of the input used. Advanced by the caller.
    }
    deriving stock (Eq, Show)

instance Storable InBuffer where
    sizeOf _ = #{size ZSTD_inBuffer}
    alignment _ = #{alignment ZSTD_inBuffer}
    peek p = InBuffer
        <$> #{peek ZSTD_inBuffer, src} p
        <*> #{peek ZSTD_inBuffer, size} p
        <*> #{peek ZSTD_inBuffer, pos} p
    poke p b = do
        #{poke ZSTD_inBuffer, src} p (inBufferSrc b)
        #{poke ZSTD_inBuffer, size} p (inBufferSize b)
        #{poke ZSTD_inBuffer, pos} p (inBufferPos b)

-- | @ZSTD_outBuffer@
data OutBuffer = OutBuffer
    { outBufferDst  :: !(Ptr Word8) -- ^ @dst@: start of the output space.
    , outBufferSize :: !CSize       -- ^ @size@: size of the output space.
    , outBufferPos  :: !CSize       -- ^ @pos@: bytes that zstd wrote. Advanced by the caller.
    }
    deriving stock (Eq, Show)

instance Storable OutBuffer where
    sizeOf _ = #{size ZSTD_outBuffer}
    alignment _ = #{alignment ZSTD_outBuffer}
    peek p = OutBuffer
        <$> #{peek ZSTD_outBuffer, dst} p
        <*> #{peek ZSTD_outBuffer, size} p
        <*> #{peek ZSTD_outBuffer, pos} p
    poke p b = do
        #{poke ZSTD_outBuffer, dst} p (outBufferDst b)
        #{poke ZSTD_outBuffer, size} p (outBufferSize b)
        #{poke ZSTD_outBuffer, pos} p (outBufferPos b)

-- | @ZSTD_cParameter@
newtype CParameter = CParameter CInt
    deriving stock (Eq, Show)

pattern ZSTD_c_compressionLevel :: CParameter
pattern ZSTD_c_compressionLevel = CParameter #{const ZSTD_c_compressionLevel}

pattern ZSTD_c_windowLog :: CParameter
pattern ZSTD_c_windowLog = CParameter #{const ZSTD_c_windowLog}

pattern ZSTD_c_enableLongDistanceMatching :: CParameter
pattern ZSTD_c_enableLongDistanceMatching = CParameter #{const ZSTD_c_enableLongDistanceMatching}

pattern ZSTD_c_checksumFlag :: CParameter
pattern ZSTD_c_checksumFlag = CParameter #{const ZSTD_c_checksumFlag}

pattern ZSTD_c_nbWorkers :: CParameter
pattern ZSTD_c_nbWorkers = CParameter #{const ZSTD_c_nbWorkers}

-- | @ZSTD_dParameter@
newtype DParameter = DParameter CInt
    deriving stock (Eq, Show)

pattern ZSTD_d_windowLogMax :: DParameter
pattern ZSTD_d_windowLogMax = DParameter #{const ZSTD_d_windowLogMax}

-- | @ZSTD_EndDirective@
newtype EndDirective = EndDirective CInt
    deriving stock (Eq, Show)

pattern ZSTD_e_continue :: EndDirective
pattern ZSTD_e_continue = EndDirective #{const ZSTD_e_continue}

pattern ZSTD_e_flush :: EndDirective
pattern ZSTD_e_flush = EndDirective #{const ZSTD_e_flush}

pattern ZSTD_e_end :: EndDirective
pattern ZSTD_e_end = EndDirective #{const ZSTD_e_end}

-- | @ZSTD_ResetDirective@
newtype ResetDirective = ResetDirective CInt
    deriving stock (Eq, Show)

pattern ZSTD_reset_session_only :: ResetDirective
pattern ZSTD_reset_session_only = ResetDirective #{const ZSTD_reset_session_only}

-- | @ZSTD_ErrorCode@, from @zstd_errors.h@
newtype ErrorCode = ErrorCode CInt
    deriving stock (Eq, Show)

pattern ZSTD_error_prefix_unknown :: ErrorCode
pattern ZSTD_error_prefix_unknown = ErrorCode #{const ZSTD_error_prefix_unknown}

pattern ZSTD_error_version_unsupported :: ErrorCode
pattern ZSTD_error_version_unsupported = ErrorCode #{const ZSTD_error_version_unsupported}

pattern ZSTD_error_frameParameter_unsupported :: ErrorCode
pattern ZSTD_error_frameParameter_unsupported = ErrorCode #{const ZSTD_error_frameParameter_unsupported}

pattern ZSTD_error_frameParameter_windowTooLarge :: ErrorCode
pattern ZSTD_error_frameParameter_windowTooLarge = ErrorCode #{const ZSTD_error_frameParameter_windowTooLarge}

pattern ZSTD_error_corruption_detected :: ErrorCode
pattern ZSTD_error_corruption_detected = ErrorCode #{const ZSTD_error_corruption_detected}

pattern ZSTD_error_checksum_wrong :: ErrorCode
pattern ZSTD_error_checksum_wrong = ErrorCode #{const ZSTD_error_checksum_wrong}

pattern ZSTD_error_literals_headerWrong :: ErrorCode
pattern ZSTD_error_literals_headerWrong = ErrorCode #{const ZSTD_error_literals_headerWrong}

pattern ZSTD_error_dictionary_wrong :: ErrorCode
pattern ZSTD_error_dictionary_wrong = ErrorCode #{const ZSTD_error_dictionary_wrong}

pattern ZSTD_error_dictionaryCreation_failed :: ErrorCode
pattern ZSTD_error_dictionaryCreation_failed = ErrorCode #{const ZSTD_error_dictionaryCreation_failed}

pattern ZSTD_error_parameter_unsupported :: ErrorCode
pattern ZSTD_error_parameter_unsupported = ErrorCode #{const ZSTD_error_parameter_unsupported}

pattern ZSTD_error_parameter_combination_unsupported :: ErrorCode
pattern ZSTD_error_parameter_combination_unsupported = ErrorCode #{const ZSTD_error_parameter_combination_unsupported}

pattern ZSTD_error_parameter_outOfBound :: ErrorCode
pattern ZSTD_error_parameter_outOfBound = ErrorCode #{const ZSTD_error_parameter_outOfBound}

pattern ZSTD_error_tableLog_tooLarge :: ErrorCode
pattern ZSTD_error_tableLog_tooLarge = ErrorCode #{const ZSTD_error_tableLog_tooLarge}

pattern ZSTD_error_maxSymbolValue_tooLarge :: ErrorCode
pattern ZSTD_error_maxSymbolValue_tooLarge = ErrorCode #{const ZSTD_error_maxSymbolValue_tooLarge}

pattern ZSTD_error_maxSymbolValue_tooSmall :: ErrorCode
pattern ZSTD_error_maxSymbolValue_tooSmall = ErrorCode #{const ZSTD_error_maxSymbolValue_tooSmall}

pattern ZSTD_error_stage_wrong :: ErrorCode
pattern ZSTD_error_stage_wrong = ErrorCode #{const ZSTD_error_stage_wrong}

pattern ZSTD_error_init_missing :: ErrorCode
pattern ZSTD_error_init_missing = ErrorCode #{const ZSTD_error_init_missing}

pattern ZSTD_error_memory_allocation :: ErrorCode
pattern ZSTD_error_memory_allocation = ErrorCode #{const ZSTD_error_memory_allocation}

pattern ZSTD_error_workSpace_tooSmall :: ErrorCode
pattern ZSTD_error_workSpace_tooSmall = ErrorCode #{const ZSTD_error_workSpace_tooSmall}

pattern ZSTD_error_dstSize_tooSmall :: ErrorCode
pattern ZSTD_error_dstSize_tooSmall = ErrorCode #{const ZSTD_error_dstSize_tooSmall}

pattern ZSTD_error_srcSize_wrong :: ErrorCode
pattern ZSTD_error_srcSize_wrong = ErrorCode #{const ZSTD_error_srcSize_wrong}

pattern ZSTD_error_dstBuffer_null :: ErrorCode
pattern ZSTD_error_dstBuffer_null = ErrorCode #{const ZSTD_error_dstBuffer_null}

pattern ZSTD_error_noForwardProgress_destFull :: ErrorCode
pattern ZSTD_error_noForwardProgress_destFull = ErrorCode #{const ZSTD_error_noForwardProgress_destFull}

pattern ZSTD_error_noForwardProgress_inputEmpty :: ErrorCode
pattern ZSTD_error_noForwardProgress_inputEmpty = ErrorCode #{const ZSTD_error_noForwardProgress_inputEmpty}

-- | @ZSTD_CONTENTSIZE_UNKNOWN@: returned by 'getFrameContentSize' when the frame header has no content size.
contentSizeUnknown :: CULLong
contentSizeUnknown = #{const ZSTD_CONTENTSIZE_UNKNOWN}

-- | @ZSTD_CONTENTSIZE_ERROR@: returned by 'getFrameContentSize' when the input is not a valid frame header.
contentSizeError :: CULLong
contentSizeError = #{const ZSTD_CONTENTSIZE_ERROR}

-- | @ZSTD_MAGIC_DICTIONARY@: the first 4 bytes (little-endian) of a zstd-format dictionary.
magicDictionary :: Word32
magicDictionary = #{const ZSTD_MAGIC_DICTIONARY}

-- | @ZSTD_createCCtx@
foreign import capi unsafe "zstd.h ZSTD_createCCtx"
    createCCtx :: IO (Ptr CCtx)

-- | @safe@ because it joins worker threads
foreign import capi safe "zstd.h ZSTD_freeCCtx"
    freeCCtx :: Ptr CCtx -> IO CSize

foreign import capi unsafe "zstd.h ZSTD_CCtx_setParameter"
    cctxSetParameter :: Ptr CCtx -> CParameter -> CInt -> IO CSize

foreign import capi unsafe "zstd.h ZSTD_CCtx_setPledgedSrcSize"
    cctxSetPledgedSrcSize :: Ptr CCtx -> CULLong -> IO CSize

foreign import capi unsafe "zstd.h ZSTD_CCtx_reset"
    cctxReset :: Ptr CCtx -> ResetDirective -> IO CSize

foreign import capi unsafe "zstd.h ZSTD_CCtx_refCDict"
    cctxRefCDict :: Ptr CCtx -> Ptr CDict -> IO CSize

-- | @ZSTD_cParam_getBounds@, via a wrapper
-- (since the Haskell FFI doesn't know struct return ABI).
foreign import capi unsafe "hs_zstandard.h hs_zstandard_cParam_getBounds"
    cParamGetBounds :: CParameter -> Ptr CInt -> Ptr CInt -> IO CSize

foreign import capi unsafe "zstd.h ZSTD_createDCtx"
    createDCtx :: IO (Ptr DCtx)

foreign import capi unsafe "zstd.h ZSTD_freeDCtx"
    freeDCtx :: Ptr DCtx -> IO CSize

foreign import capi unsafe "zstd.h ZSTD_DCtx_setParameter"
    dctxSetParameter :: Ptr DCtx -> DParameter -> CInt -> IO CSize

foreign import capi unsafe "zstd.h ZSTD_DCtx_reset"
    dctxReset :: Ptr DCtx -> ResetDirective -> IO CSize

foreign import capi unsafe "zstd.h ZSTD_DCtx_refDDict"
    dctxRefDDict :: Ptr DCtx -> Ptr DDict -> IO CSize

foreign import capi safe "zstd.h ZSTD_compressStream2"
    compressStream2 :: Ptr CCtx -> Ptr OutBuffer -> Ptr InBuffer -> EndDirective -> IO CSize

foreign import capi safe "zstd.h ZSTD_decompressStream"
    decompressStream :: Ptr DCtx -> Ptr OutBuffer -> Ptr InBuffer -> IO CSize

-- | The recommended size of each input to 'compressStream2'.
foreign import capi unsafe "zstd.h ZSTD_CStreamInSize"
    cStreamInSize :: IO CSize

-- | The recommended size of the output space for 'compressStream2'.
foreign import capi unsafe "zstd.h ZSTD_CStreamOutSize"
    cStreamOutSize :: IO CSize

-- | The recommended size of each input to 'decompressStream'.
foreign import capi unsafe "zstd.h ZSTD_DStreamInSize"
    dStreamInSize :: IO CSize

-- | The recommended size of the output space for 'decompressStream'.
foreign import capi unsafe "zstd.h ZSTD_DStreamOutSize"
    dStreamOutSize :: IO CSize

-- | Copies the dictionary bytes.
-- Returns 'Foreign.Ptr.nullPtr' if allocation fails or if the dictionary is corrupt.
foreign import capi safe "zstd.h ZSTD_createCDict"
    createCDict :: Ptr Word8 -> CSize -> CInt -> IO (Ptr CDict)

foreign import capi unsafe "zstd.h ZSTD_freeCDict"
    freeCDict :: Ptr CDict -> IO CSize

-- | Copies the dictionary bytes.
-- Returns 'Foreign.Ptr.nullPtr' if allocation fails or if the dictionary is corrupt.
foreign import capi safe "zstd.h ZSTD_createDDict"
    createDDict :: Ptr Word8 -> CSize -> IO (Ptr DDict)

foreign import capi unsafe "zstd.h ZSTD_freeDDict"
    freeDDict :: Ptr DDict -> IO CSize

-- | Returns the dictionary size, or an error code.
foreign import capi safe "zdict.h ZDICT_trainFromBuffer"
    trainFromBuffer :: Ptr Word8 -> CSize -> Ptr Word8 -> Ptr CSize -> CUInt -> IO CSize

foreign import capi unsafe "zstd.h ZSTD_compressBound"
    compressBound :: CSize -> IO CSize

foreign import capi unsafe "zstd.h ZSTD_getFrameContentSize"
    getFrameContentSize :: Ptr Word8 -> CSize -> IO CULLong

-- | Returns the size of the first frame (or skippable frame) of the input, or an error code.
-- @safe@ because it reads each block header of the frame, and a frame can have very many blocks.
foreign import capi safe "zstd.h ZSTD_findFrameCompressedSize"
    findFrameCompressedSize :: Ptr Word8 -> CSize -> IO CSize

foreign import capi unsafe "zstd.h ZSTD_isError"
    isError :: CSize -> IO CUInt

foreign import capi unsafe "zstd.h ZSTD_getErrorName"
    getErrorName :: CSize -> IO (ConstPtr CChar)

-- | ZDICT functions give the same error codes.
foreign import capi unsafe "hs_zstandard.h ZSTD_getErrorCode"
    getErrorCode :: CSize -> IO ErrorCode
