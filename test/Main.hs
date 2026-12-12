{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Exception (throwIO, try)
import Control.Monad (forM_, replicateM_, void, when)
import Data.Bits (shiftL, shiftR, testBit, xor, (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Unsafe qualified as BU
import Data.Bifunctor (first)
import Data.Char (digitToInt)
import Data.Maybe (fromJust, fromMaybe, isNothing)
import Data.Word (Word32, Word64, Word8)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr, castPtr, nullPtr, plusPtr)
import GHC.IO.Exception (IOErrorType (..))
import System.IO.Error (ioeGetErrorType)
import System.Mem (performMajorGC)
import Test.QuickCheck.Monadic (assert, monadicIO, run)
import Test.Tasty (TestTree, defaultMain, testGroup, withResource)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))
import Test.Tasty.QuickCheck (Arbitrary (..), Gen, NonNegative (..), choose, forAll, frequency, listOf, listOf1, resize, testProperty, vector)

import Codec.Compression.Zstandard
import Codec.Compression.Zstandard.Streaming hiding (DecompressFailed)
import Codec.Compression.Zstandard.Streaming qualified as Streaming
import Codec.Compression.Zstandard.Streaming.ByteString
import Codec.Compression.Zstandard.Streaming.Simple qualified as S

main :: IO ()
main = defaultMain $ testGroup "zstandard"
    [ testGroup "one-shot" oneShotTests
    , testGroup "decompressedSize" decompressedSizeTests
    , testGroup "Streaming" pointerTests
    , testGroup "Streaming.ByteString" byteStringTests
    , testGroup "Streaming.Simple" simpleTests
    , testGroup "cross-layer" crossLayerTests
    , testGroup "parameters" parameterTests
    , testGroup "decompression errors" decompressErrorTests
    , testGroup "misuse" misuseTests
    , testGroup "dictionaries" dictionaryTests
    ]

-- Test data

-- | Input data with compressible and incompressible parts, sometimes larger than one zstd block (128 KiB).
newtype Payload = Payload ByteString

instance Show Payload where
    show (Payload b) = "Payload (" <> show (B.length b) <> " bytes, starting " <> show (B.take 32 b) <> ")"

instance Arbitrary Payload where
    arbitrary = Payload . B.concat <$> resize 8 (listOf segment)
        where
            segment = frequency
                [ (4, B.pack <$> (choose (0, 3000) >>= vector))
                , (4, B.replicate <$> choose (0, 5000) <*> arbitrary)
                , (3, (\n t -> B.concat (replicate n t)) <$> choose (1, 1000) <*> (B.pack <$> resize 100 (listOf1 arbitrary)))
                , (1, B.replicate <$> choose (100000, 300000) <*> arbitrary)
                ]
    shrink (Payload b)
        | B.null b = []
        | otherwise = [Payload (B.take (B.length b `div` 2) b), Payload (B.drop 1 b)]

-- | Sizes to cut input into chunks. The sizes repeat.
newtype Chunking = Chunking [Int]
    deriving stock (Show)

instance Arbitrary Chunking where
    arbitrary = Chunking <$> listOf1 (frequency [(3, choose (1, 100)), (3, choose (100, 20000)), (1, choose (20000, 200000))])

chunk :: Chunking -> ByteString -> [ByteString]
chunk (Chunking sizes) = go (cycle sizes)
    where
        go [] _ = []
        go (n : ns) b
            | B.null b = []
            | otherwise = let (h, t) = B.splitAt n b in h : go ns t

-- | An output space size for the pointer layer: small, to make many calls, or zstd's recommended size.
outSizeGen :: Gen (Maybe Int)
outSizeGen = frequency [(2, Just <$> choose (1, 64)), (2, Just <$> choose (64, 5000)), (1, pure Nothing)]

hex :: String -> ByteString
hex = B.pack . go
    where
        go (a : b : rest) = fromIntegral (digitToInt a * 16 + digitToInt b) : go rest
        go _ = []

-- Frames from the zstd 1.5.7 command-line tool.

-- | @printf 'hello, zstandard\n' > hello.txt; zstd -19 hello.txt@: a raw block, content size, and a checksum.
helloFrame :: ByteString
helloFrame = hex "28b52ffd241189000068656c6c6f2c207a7374616e646172640a851d094d"

helloText :: ByteString
helloText = "hello, zstandard\n"

-- | The same text from standard input: the header has no content size.
helloStdinFrame :: ByteString
helloStdinFrame = hex "28b52ffd045889000068656c6c6f2c207a7374616e646172640a851d094d"

-- | 30000 lines of @zstandard@ (300000 bytes), @zstd -3@ from a file.
yesFrame :: ByteString
yesFrame = hex "28b52ffda4e0930400940000507a7374616e646172640a0100f3ffcd0b124c000008740100fcff3910024d0000086e0100dc131d0801c4d00155"

yesText :: ByteString
yesText = B.concat (replicate 30000 "zstandard\n")

-- | @abc@ (no checksum) and @def@ (with a checksum), each from standard input, joined.
abcDefFrames :: ByteString
abcDefFrames = hex "28b52ffd005819000061626328b52ffd0458190000646566a8d553db"

-- | A skippable frame with 3 bytes of content.
skippableFrame :: ByteString
skippableFrame = hex "502a4d1803000000787878"

-- | A frame with a raw block of 1 byte, whose header claims 2^63 bytes of content.
-- libzstd before 1.6.0 does not check the content size of a frame whose last block is empty.
bigClaimFrame :: ByteString
bigClaimFrame = hex "28b52ffdc058000000000000008009000078"

-- Helpers for each layer

-- | Compresses chunks with the pointer layer, into an output space of the given size.
ptrCompress :: CompressContext -> Maybe Int -> [ByteString] -> IO ByteString
ptrCompress ctx size chunks = do
    let outSize = fromMaybe compressOutputSize size
    allocaBytes outSize $ \out -> do
        let feed dir input = BU.unsafeUseAsCStringLen input $ \(p, n) -> go dir (castPtr p) n
            go :: Directive -> Ptr Word8 -> Int -> IO [ByteString]
            go dir p n = do
                r <- compressBuf ctx dir p n out outSize
                case r of
                    CompressedAll _ w -> (: []) <$> B.packCStringLen (castPtr out, w)
                    CompressedSome used w -> do
                        o <- B.packCStringLen (castPtr out, w)
                        (o :) <$> go dir (p `plusPtr` used) (n - used)
        outs <- mapM (feed Continue) chunks
        end <- feed EndFrame B.empty
        pure (B.concat (concat outs <> end))

-- | Decompresses all frames in chunks with the pointer layer, into an output space of the given size.
ptrDecompress :: DecompressContext -> Maybe Int -> [ByteString] -> IO (Either DecompressError ByteString)
ptrDecompress ctx size chunks = do
    let outSize = fromMaybe decompressOutputSize size
    allocaBytes outSize $ \out -> do
        let go True [] = do
                resetDecompressContext ctx
                pure (Left TruncatedInput)
            go False [] = pure (Right [])
            go inFrame (c : cs) = BU.unsafeUseAsCStringLen c $ \(p, n) -> step inFrame (castPtr p) n cs
            step :: Bool -> Ptr Word8 -> Int -> [ByteString] -> IO (Either DecompressError [ByteString])
            step inFrame p n cs = do
                r <- decompressBuf ctx p n out outSize
                case r of
                    Streaming.DecompressFailed e -> pure (Left e)
                    DecompressFrameDone used w
                        | used == n -> emit w (go False cs)
                        | otherwise -> emit w (step False (p `plusPtr` used) (n - used) cs)
                    DecompressMore used w -> emit w (step True (p `plusPtr` used) (n - used) cs)
                    DecompressReady used w -> emit w (go (inFrame || used > 0) cs)
            emit w k = do
                o <- B.packCStringLen (castPtr out, w)
                fmap (o :) <$> k
        fmap B.concat <$> go False chunks

-- | Fails if a produce step has no output.
produced :: ByteString -> IO ()
produced o = when (B.null o) (assertFailure "a produce step has no output")

-- | Runs compression steps on inputs with directives. Gives all output.
feedSteps :: CompressStep -> [(Directive, ByteString)] -> IO [ByteString]
feedSteps (CompressProduce o k) xs = do
    produced o
    (o :) <$> (k >>= \s -> feedSteps s xs)
feedSteps (CompressConsume _) [] = pure []
feedSteps (CompressConsume k) ((d, c) : xs) = k d c >>= \s -> feedSteps s xs

-- | Compresses chunks into one frame with the 'ByteString' layer.
bsCompress :: CompressParams -> [ByteString] -> IO ByteString
bsCompress params chunks = withCompressStream params $ \s ->
    B.concat <$> feedSteps s ([(Continue, c) | c <- chunks] <> [(EndFrame, B.empty)])

-- | Runs decompression steps on chunks. Gives the output and the input after the stream.
drainSteps :: DecompressStep -> [ByteString] -> IO (Either DecompressError (ByteString, ByteString))
drainSteps step0 = fmap (fmap (first B.concat)) . go step0
    where
        go (DecompressConsume k) [] = k Nothing >>= \s -> go s []
        go (DecompressConsume k) (c : cs) = k (Just c) >>= \s -> go s cs
        go (DecompressProduce o k) cs = do
            produced o
            fmap (first (o :)) <$> (k >>= \s -> go s cs)
        go (DecompressDone rest) cs = pure (Right ([], B.concat (rest : cs)))
        go (DecompressFailed e) _ = pure (Left e)

bsDecompress :: DecompressContext -> [ByteString] -> IO (Either DecompressError ByteString)
bsDecompress ctx chunks = do
    s <- decompressFrames ctx
    fmap fst <$> drainSteps s chunks

-- | Compresses chunks into one frame with the "Streaming.Simple" layer.
simpleCompress :: CompressParams -> [ByteString] -> IO ByteString
simpleCompress params chunks = S.withCompressStream params $ \s -> B.concat <$> simpleFeed s chunks

-- | Runs "Streaming.Simple" compression steps on chunks, then ends the input. Gives all output.
simpleFeed :: S.CompressStep -> [ByteString] -> IO [ByteString]
simpleFeed (S.CompressConsume k) [] = k Nothing >>= \s -> simpleFeed s []
simpleFeed (S.CompressConsume k) (c : cs) = k (Just c) >>= \s -> simpleFeed s cs
simpleFeed (S.CompressProduce o k) cs = do
    produced o
    (o :) <$> (k >>= \s -> simpleFeed s cs)
simpleFeed S.CompressDone _ = pure []

-- | Decompresses all frames in chunks with the "Streaming.Simple" layer, with a new stream for each frame.
simpleDecompress :: DecompressContext -> [ByteString] -> IO (Either DecompressError ByteString)
simpleDecompress ctx chunks = do
    s <- S.decompressStream ctx
    drainSteps s chunks >>= \case
        Left e -> pure (Left e)
        Right (out, rest)
            | B.null rest -> pure (Right out)
            | otherwise -> fmap (out <>) <$> simpleDecompress ctx [rest]

-- | Compresses the input into one frame with 'S.withCompressAll'.
simpleCompressAll :: CompressParams -> ByteString -> IO ByteString
simpleCompressAll params input = S.withCompressAll params input (fmap B.concat . drainCompressAll)

-- | Runs 'S.compressAll' steps. Gives the output of each step.
drainCompressAll :: S.CompressAllStep -> IO [ByteString]
drainCompressAll (S.CompressAllStep Nothing) = pure []
drainCompressAll (S.CompressAllStep (Just (o, k))) = do
    produced o
    (o :) <$> (k >>= drainCompressAll)

-- | Decompresses one frame with 'S.withDecompressAll'. Gives the same result type as 'drainSteps'.
simpleDecompressAll :: DecompressParams -> ByteString -> IO (Either DecompressError (ByteString, ByteString))
simpleDecompressAll params input = S.withDecompressAll params input $ \s -> do
    (outs, end) <- drainDecompressAll s
    pure ((B.concat outs,) <$> end)

-- | Runs 'S.decompressAll' steps. Gives the output of each step, also before an error, and the input after the frame.
drainDecompressAll :: S.DecompressAllStep -> IO ([ByteString], Either DecompressError ByteString)
drainDecompressAll (S.Decompressed o k) = do
    produced o
    first (o :) <$> (k >>= drainDecompressAll)
drainDecompressAll (S.DecompressAllDone rest) = pure ([], Right rest)
drainDecompressAll (S.DecompressAllFailed e) = pure ([], Left e)

-- | Bytes that zstd cannot compress, from xorshift32.
noise :: Int -> ByteString
noise n = fst (B.unfoldrN n next (2463534242 :: Word32))
    where
        next x0 =
            let x1 = x0 `xor` (x0 `shiftL` 13)
                x2 = x1 `xor` (x1 `shiftR` 17)
                x3 = x2 `xor` (x2 `shiftL` 5)
            in Just (fromIntegral (x3 `shiftR` 24), x3)

-- | True if the linked libzstd has thread support. A libzstd without it rejects workers.
threadsSupported :: Bool
threadsSupported = maxCompressWorkers > 0

-- | 2 if the linked libzstd has thread support, else 0.
testWorkers :: Int
testWorkers = if threadsSupported then 2 else 0

-- | Runs a test that needs worker threads. Without thread support, checks that workers throw.
needsThreads :: Assertion -> Assertion
needsThreads act
    | threadsSupported = act
    | otherwise = expectIOError UnsupportedOperation (newCompressContext defaultCompressParams { compressWorkers = 2 })

expectIOError :: IOErrorType -> IO a -> Assertion
expectIOError t act = try act >>= \case
    Left e -> ioeGetErrorType e @?= t
    Right _ -> assertFailure ("expected an IOError of type " <> show t)

-- Tests

oneShotTests :: [TestTree]
oneShotTests =
    [ testProperty "round trip" $ \(Payload p) -> forAll (choose (-5, 9)) $ \level -> monadicIO $ do
        c <- run (compress level p)
        d <- run (decompress c)
        assert (d == Right p)
    , testCase "empty input" $ do
        c <- compress 3 B.empty
        d <- decompress c
        d @?= Right B.empty
        e <- decompress B.empty
        e @?= Right B.empty
    , testCase "zstd CLI frames" $ do
        d1 <- decompress helloFrame
        d1 @?= Right helloText
        d2 <- decompress helloStdinFrame
        d2 @?= Right helloText
        d3 <- decompress yesFrame
        d3 @?= Right yesText
        d4 <- decompress abcDefFrames
        d4 @?= Right "abcdef"
    , testCase "skippable frames are skipped" $ do
        d <- decompress (skippableFrame <> helloFrame <> skippableFrame <> helloFrame <> skippableFrame)
        d @?= Right (helloText <> helloText)
    , testCase "bytes after the last frame" $ do
        d <- decompress (helloFrame <> "garbage!")
        d @?= Left NotZstandard
    , testCase "a context does many calls" $
        withCompressContext defaultCompressParams $ \cctx -> withDecompressContext defaultDecompressParams $ \dctx ->
            forM_ [B.empty, "a", helloText, yesText, B.replicate 200000 7] $ \p -> do
                c <- compressWith cctx p
                d <- decompressWith dctx c
                d @?= Right p
    ]

decompressedSizeTests :: [TestTree]
decompressedSizeTests =
    [ testProperty "the total of one-shot frames" $ \(Payload a) (Payload b) -> monadicIO $ do
        ca <- run (compress 3 a)
        cb <- run (compress 3 b)
        r <- run (decompressedSize (ca <> cb))
        assert (r == Right (Just (fromIntegral (B.length a + B.length b))))
    , testCase "zstd CLI frames" $
        forM_ [(helloFrame, Just 17), (helloStdinFrame, Nothing), (yesFrame, Just 300000), (abcDefFrames, Nothing)] $ \(c, size) -> do
            r <- decompressedSize c
            r @?= Right size
    , testCase "empty input" $ do
        r <- decompressedSize B.empty
        r @?= Right (Just 0)
    , testCase "skippable frames have no content" $ do
        r1 <- decompressedSize skippableFrame
        r1 @?= Right (Just 0)
        r2 <- decompressedSize (skippableFrame <> helloFrame <> skippableFrame <> yesFrame <> skippableFrame)
        r2 @?= Right (Just (17 + 300000))
    , testCase "one frame with no content size makes the total unknown" $ do
        r <- decompressedSize (helloFrame <> helloStdinFrame <> yesFrame)
        r @?= Right Nothing
    , testCase "streamed frames" $ do
        unknown <- simpleCompress defaultCompressParams [helloText]
        r1 <- decompressedSize unknown
        r1 @?= Right Nothing
        pledged <- withCompressContext defaultCompressParams $ \ctx -> do
            pledgeFrameSize ctx (fromIntegral (B.length yesText))
            ptrCompress ctx Nothing (chunk (Chunking [1000]) yesText)
        r2 <- decompressedSize pledged
        r2 @?= Right (Just 300000)
    , testCase "bad data" $
        forM_
            ( [ ("this is not zstd data", NotZstandard)
              , (helloFrame <> "garbage!", NotZstandard)
              , (helloStdinFrame <> "garbage!", NotZstandard)
              , (orByte 4 0x08 helloFrame, UnsupportedFrame)
              , (orByte 6 0x06 helloFrame, CorruptData)
              , (helloFrame <> B.take 10 helloFrame, TruncatedInput)
              , (B.take 5 skippableFrame, TruncatedInput)
              , (B.take 10 skippableFrame, TruncatedInput)
              ]
              <> [(B.take n helloFrame, TruncatedInput) | n <- [1, 4, B.length helloFrame - 1]]
            ) $ \(input, e) -> do
                r <- decompressedSize input
                r @?= Left e
    , testCase "a header can claim any size" $ do
        r1 <- decompressedSize bigClaimFrame
        r1 @?= Right (Just (2 ^ (63 :: Int) :: Word64))
        d <- decompress bigClaimFrame
        d @?= Left CorruptData
        -- The total does not fit in a Word64.
        r2 <- decompressedSize (bigClaimFrame <> bigClaimFrame)
        r2 @?= Left CorruptData
    ]

pointerTests :: [TestTree]
pointerTests =
    [ testProperty "round trip with chunks and output sizes" $ \(Payload p) chunking ->
        forAll outSizeGen $ \cOut -> forAll outSizeGen $ \dOut -> monadicIO $ do
            c <- run $ withCompressContext defaultCompressParams $ \ctx -> ptrCompress ctx cOut (chunk chunking p)
            d <- run $ withDecompressContext defaultDecompressParams $ \ctx -> ptrDecompress ctx dOut (chunk chunking c)
            assert (d == Right p)
    , testCase "frame done gives the position after the frame" $
        withDecompressContext defaultDecompressParams $ \ctx -> do
            let input = helloFrame <> "tail"
            r <- BU.unsafeUseAsCStringLen input $ \(p, n) -> allocaBytes decompressOutputSize $ \out ->
                decompressBuf ctx (castPtr p) n out decompressOutputSize
            r @?= DecompressFrameDone (B.length helloFrame) (B.length helloText)
    , testCase "a context reset drops the frame" $
        withCompressContext defaultCompressParams $ \ctx -> do
            _ <- ptrCompressPart ctx "abandoned"
            resetCompressContext ctx
            c <- compressWith ctx helloText
            d <- decompress c
            d @?= Right helloText
    , testCase "a pledged size is in the frame header" $
        withCompressContext defaultCompressParams $ \ctx -> do
            pledgeFrameSize ctx (fromIntegral (B.length yesText))
            c <- ptrCompress ctx Nothing (chunk (Chunking [1000]) yesText)
            -- Frame header descriptor: a content size field (bits 6 and 7) is present.
            assertBool "content size flag" (B.index c 4 >= 0x40 || testBit (B.index c 4) 5)
            d <- decompress c
            d @?= Right yesText
    ]

-- | Gives input to a compression context with 'Continue', so that the frame is open.
ptrCompressPart :: CompressContext -> ByteString -> IO CompressResult
ptrCompressPart ctx input =
    BU.unsafeUseAsCStringLen input $ \(p, n) -> allocaBytes compressOutputSize $ \out ->
        compressBuf ctx Continue (castPtr p) n out compressOutputSize

byteStringTests :: [TestTree]
byteStringTests =
    [ testProperty "round trip with chunks" $ \(Payload p) chunking -> monadicIO $ do
        c <- run $ bsCompress defaultCompressParams (chunk chunking p)
        d <- run $ withDecompressFrames' $ \s -> drainSteps s (chunk chunking c)
        assert (d == Right (p, B.empty))
    , testProperty "flush makes all input so far decodable" $ \(Payload a) -> monadicIO $ do
        part <- run $ withCompressStream' $ \s -> B.concat <$> feedSteps s [(Flush, a)]
        -- The decompressor gives all of a, and waits for more input.
        let go (DecompressConsume _) [] = pure (Right ([], True))
            go (DecompressConsume k) (x : xs) = k (Just x) >>= \s -> go s xs
            go (DecompressProduce o k) xs = k >>= \s -> fmap (first (o :)) <$> go s xs
            go (DecompressDone _) _ = pure (Right ([], False))
            go (DecompressFailed e) _ = pure (Left e)
        r <- run $ withDecompressFrames' $ \s -> fmap (first B.concat) <$> go s [part]
        assert (r == Right (a, True))
    , testCase "decompressFrame stops after one frame" $
        withDecompressContext defaultDecompressParams $ \ctx -> do
            let input = helloFrame <> yesFrame <> "tail"
            s1 <- decompressFrame ctx
            r1 <- drainSteps s1 (chunk (Chunking [7]) input)
            r1 @?= Right (helloText, yesFrame <> "tail")
            s2 <- decompressFrame ctx
            r2 <- drainSteps s2 [yesFrame <> "tail"]
            r2 @?= Right (yesText, "tail")
    , testCase "decompressFrame on a skippable frame" $ do
        r <- withDecompressFrame' (`drainSteps` [skippableFrame <> helloFrame])
        r @?= Right (B.empty, helloFrame)
    , testCase "decompressFrame with no input" $ do
        r <- withDecompressFrame' (`drainSteps` [])
        r @?= Left TruncatedInput
    , testCase "decompressFrames decodes all frames" $ do
        let input = helloFrame <> skippableFrame <> yesFrame <> abcDefFrames
        forM_ [[input], chunk (Chunking [1]) input, chunk (Chunking [5, 13]) input] $ \chunks -> do
            r <- withDecompressFrames' (`drainSteps` chunks)
            r @?= Right (helloText <> yesText <> "abcdef", B.empty)
    , testCase "decompressFrames with no input" $ do
        r <- withDecompressFrames' (`drainSteps` [])
        r @?= Right (B.empty, B.empty)
    , testCase "decompressFrames with bytes after the last frame" $ do
        r <- withDecompressFrames' (`drainSteps` [helloFrame, "garbage!"])
        r @?= Left NotZstandard
    , testCase "empty chunks call zstd" $
        withDecompressContext defaultDecompressParams $ \ctx -> do
            -- Inside a frame, after the header, zstd allows 15 calls in a row with no progress.
            -- While it loads a frame header, it does not count calls.
            let (front, back) = B.splitAt 10 helloFrame
            s1 <- decompressFrames ctx
            r <- drainSteps s1 (replicate 20 B.empty <> [front] <> replicate 15 B.empty <> [back] <> replicate 20 B.empty)
            r @?= Right (helloText, B.empty)
            s2 <- decompressFrames ctx
            expectIOError InvalidArgument (drainSteps s2 ([front] <> replicate 16 B.empty <> [back]))
            -- The error reset the context.
            d <- decompressWith ctx helloFrame
            d @?= Right helloText
    , testCase "one small input gives many output steps" $ do
        let count (DecompressConsume k) inputs = case inputs of
                [] -> k Nothing >>= \s -> count s []
                x : xs -> k (Just x) >>= \s -> count s xs
            count (DecompressProduce _ k) inputs = k >>= \s -> (+ 1) <$> count s inputs
            count _ _ = pure (0 :: Int)
        -- 300000 bytes of output, in scratch buffers of 128 KiB.
        n <- withDecompressFrames' (`count` [yesFrame])
        n @?= 3
    ]

simpleTests :: [TestTree]
simpleTests =
    [ testProperty "round trip with chunks" $ \(Payload p) chunking -> monadicIO $ do
        c <- run $ simpleCompress defaultCompressParams (chunk chunking p)
        d <- run $ S.withDecompressStream' $ \s -> drainSteps s (chunk chunking c)
        assert (d == Right (p, B.empty))
    , testCase "empty input" $ do
        c <- simpleCompress defaultCompressParams []
        d <- decompress c
        d @?= Right B.empty
        e <- S.withDecompressStream' (`drainSteps` [])
        e @?= Left TruncatedInput
    , testCase "incompressible input gives produce steps" $ do
        let input = noise 1000000
            count (S.CompressConsume k) inputs = case inputs of
                [] -> k Nothing >>= \s -> count s []
                x : xs -> k (Just x) >>= \s -> count s xs
            count (S.CompressProduce o k) inputs = k >>= \s -> (\(n, os) -> (n + 1, o : os)) <$> count s inputs
            count S.CompressDone _ = pure (0 :: Int, [])
        (n, outs) <- S.withCompressStream' (`count` [input])
        assertBool ("produce steps: " <> show n) (n >= 5)
        d <- decompress (B.concat outs)
        d @?= Right input
    , testCase "decompressStream stops after one frame" $
        withDecompressContext defaultDecompressParams $ \ctx -> do
            s1 <- S.decompressStream ctx
            r1 <- drainSteps s1 (chunk (Chunking [7]) (helloFrame <> yesFrame <> "tail"))
            r1 @?= Right (helloText, yesFrame <> "tail")
            s2 <- S.decompressStream ctx
            r2 <- drainSteps s2 [yesFrame <> "tail"]
            r2 @?= Right (yesText, "tail")
    , testCase "a compression context makes the same frame after a stream ends" $
        withCompressContext defaultCompressParams $ \ctx -> do
            let frame = S.compressStream ctx >>= \s -> B.concat <$> simpleFeed s [helloText]
            c1 <- frame
            c2 <- frame
            c2 @?= c1
            d <- decompress c1
            d @?= Right helloText
    , testCase "a decompression context works after a failed stream" $
        withDecompressContext defaultDecompressParams $ \ctx ->
            forM_ [(["this is not zstd data"], NotZstandard), ([B.take 10 helloFrame], TruncatedInput)] $ \(input, e) -> do
                s1 <- S.decompressStream ctx
                r1 <- drainSteps s1 input
                r1 @?= Left e
                s2 <- S.decompressStream ctx
                r2 <- drainSteps s2 [helloFrame]
                r2 @?= Right (helloText, B.empty)
    , testCase "a decompression context works after a step throws" $
        withDecompressContext defaultDecompressParams $ \ctx -> do
            let (front, back) = B.splitAt 10 helloFrame
            s1 <- S.decompressStream ctx
            expectIOError InvalidArgument (drainSteps s1 ([front] <> replicate 16 B.empty <> [back]))
            s2 <- S.decompressStream ctx
            r <- drainSteps s2 [helloFrame]
            r @?= Right (helloText, B.empty)
    , testProperty "compressAll and decompressAll round trip" $ \(Payload p) -> monadicIO $ do
        c <- run $ simpleCompressAll defaultCompressParams p
        d <- run $ simpleDecompressAll defaultDecompressParams c
        assert (d == Right (p, B.empty))
    , testCase "compressAll and decompressAll give at most one buffer of output per step" $ do
        -- A Payload rarely compresses to more than one output buffer.
        let input = noise 1000000
        cs <- S.withCompressAll' input drainCompressAll
        assertBool "compressed output sizes" (all ((<= compressOutputSize) . B.length) cs)
        (ds, end) <- S.withDecompressAll' (B.concat cs) drainDecompressAll
        assertBool "decompressed output sizes" (all ((<= decompressOutputSize) . B.length) ds)
        B.concat ds @?= input
        end @?= Right B.empty
    , testCase "decompressAll gives the output before an error" $ do
        c <- simpleCompressAll defaultCompressParams yesText
        -- The cut removes part of the checksum, after all of the content.
        (ds, end) <- S.withDecompressAll' (B.dropEnd 1 c) drainDecompressAll
        B.concat ds @?= yesText
        end @?= Left TruncatedInput
    , testCase "a size from compressAll applies to one frame only" $
        withCompressContext' $ \ctx -> do
            c1 <- S.compressAll ctx yesText >>= drainCompressAll
            c2 <- S.compressAll ctx helloText >>= drainCompressAll
            c3 <- S.compressStream ctx >>= \s -> simpleFeed s [helloText]
            sizes <- mapM (decompressedSize . B.concat) [c1, c2, c3]
            sizes @?= [Right (Just 300000), Right (Just 17), Right Nothing]
            d <- decompress (B.concat (c1 <> c2 <> c3))
            d @?= Right (yesText <> helloText <> helloText)
    , testCase "decompressAll decodes the next frame from the leftover bytes" $
        withDecompressContext' $ \ctx -> do
            (ds1, end1) <- S.decompressAll ctx (helloFrame <> yesFrame <> "tail") >>= drainDecompressAll
            B.concat ds1 @?= helloText
            end1 @?= Right (yesFrame <> "tail")
            (ds2, end2) <- S.decompressAll ctx (yesFrame <> "tail") >>= drainDecompressAll
            B.concat ds2 @?= yesText
            end2 @?= Right "tail"
    , testProperty "compressAll writes the content size to the frame header" $ \(Payload p) -> monadicIO $ do
        c <- run $ simpleCompressAll defaultCompressParams p
        size <- run $ decompressedSize c
        assert (size == Right (Just (fromIntegral (B.length p))))
    ]

crossLayerTests :: [TestTree]
crossLayerTests =
    [ testProperty "each layer decodes the output of each layer" $ \(Payload p) chunking -> monadicIO $ do
        let chunks = chunk chunking p
        cs <- run $ withCompressContext defaultCompressParams $ \ctx -> sequence
            [ compressWith ctx p
            , ptrCompress ctx Nothing chunks
            ]
        cBs <- run $ bsCompress defaultCompressParams chunks
        cSimple <- run $ simpleCompress defaultCompressParams chunks
        cAll <- run $ simpleCompressAll defaultCompressParams p
        ds <- run $ withDecompressContext defaultDecompressParams $ \ctx -> concat <$> mapM
            (\c -> sequence
                [ decompressWith ctx c
                , ptrDecompress ctx Nothing (chunk chunking c)
                , bsDecompress ctx (chunk chunking c)
                , simpleDecompress ctx (chunk chunking c)
                , fmap fst <$> simpleDecompressAll defaultDecompressParams c
                ])
            (cBs : cSimple : cAll : cs)
        assert (all (== Right p) ds)
    , testCase "layers decode zstd CLI frames" $
        withDecompressContext defaultDecompressParams $ \ctx ->
            forM_ [(helloFrame, helloText), (helloStdinFrame, helloText), (yesFrame, yesText), (abcDefFrames, "abcdef")] $ \(c, t) -> do
                r1 <- ptrDecompress ctx (Just 100) [c]
                r1 @?= Right t
                r2 <- bsDecompress ctx (chunk (Chunking [3]) c)
                r2 @?= Right t
                r3 <- simpleDecompress ctx (chunk (Chunking [3]) c)
                r3 @?= Right t
    , withResource sameBytesParams (const (pure ())) $ \getParams ->
        testProperty "the streaming layers give the same bytes for any chunking" $ \(Payload p) c1 c2 ->
            forAll outSizeGen $ \outSize -> monadicIO $ do
                params <- run getParams
                forM_ params $ \cp -> do
                    a <- run $ withCompressContext cp $ \ctx -> ptrCompress ctx outSize (chunk c1 p)
                    b <- run $ bsCompress cp (chunk c2 p)
                    c <- run $ simpleCompress cp (chunk c1 p)
                    assert (a == b && b == c)
    , withResource sameBytesParams (const (pure ())) $ \getParams ->
        testProperty "compressAll gives the same bytes as compressStream with a pledged size" $ \(Payload p) chunking -> monadicIO $ do
            params <- run getParams
            forM_ params $ \cp -> do
                -- compressAll pledges the size. Without the same pledge here, the frame headers are different.
                viaStream <- run $ withCompressContext cp $ \ctx -> do
                    pledgeFrameSize ctx (fromIntegral (B.length p))
                    s <- S.compressStream ctx
                    B.concat <$> simpleFeed s (chunk chunking p)
                viaAll <- run $ simpleCompressAll cp p
                assert (viaAll == viaStream)
    , testProperty "decompressAll gives the same result as decompressStream" $ \(Payload p) (Payload rest) chunking ->
        forAll (choose (0, 99)) $ \percent -> monadicIO $ do
            c <- run $ simpleCompress defaultCompressParams (chunk chunking p)
            let cut = B.take (B.length c * percent `div` 100) c
            forM_ [c, c <> rest, cut] $ \input -> do
                viaStream <- run $ S.withDecompressStream' $ \s -> drainSteps s (chunk chunking input)
                viaAll <- run $ simpleDecompressAll defaultDecompressParams input
                assert (viaAll == viaStream)
    , testCase "decompressAll and decompressStream on zstd CLI frames and bad data" $
        forM_
            [ (helloFrame, Right (helloText, B.empty))
            , (helloStdinFrame, Right (helloText, B.empty))
            , (yesFrame <> "tail", Right (yesText, "tail"))
            , (skippableFrame <> helloFrame, Right (B.empty, helloFrame))
            , (B.empty, Left TruncatedInput)
            , (B.take 10 helloFrame, Left TruncatedInput)
            , ("this is not zstd data", Left NotZstandard)
            , (orByte 4 0x08 helloFrame, Left UnsupportedFrame)
            , (orByte 6 0x06 helloFrame, Left CorruptData)
            , (flipByte (B.length helloFrame - 1) 0x01 helloFrame, Left ChecksumMismatch)
            ] $ \(input, expected) -> do
                viaStream <- S.withDecompressStream' (`drainSteps` [input])
                viaStream @?= expected
                viaAll <- simpleDecompressAll defaultDecompressParams input
                viaAll @?= expected
    ]

-- | The settings for the same-bytes property. The dictionary is trained once for all cases.
sameBytesParams :: IO [CompressParams]
sameBytesParams = do
    (cdict, _) <- trainedDictionaries
    pure [defaultCompressParams, defaultCompressParams { compressLevel = Dictionary cdict }]

-- | A large input with compressible and incompressible parts, for parameters that act on large inputs.
largeInput :: ByteString
largeInput = B.concat
    [ B.concat (replicate 20000 "a line of text that repeats, ")
    , B.pack (take 300000 (iterate (\x -> x * 33 + 7) (1 :: Word8)))
    , B.concat (map (BC.pack . show) [1 .. 100000 :: Int])
    ]

roundTripWith :: CompressParams -> DecompressParams -> ByteString -> Assertion
roundTripWith cp dp p = do
    c1 <- withCompressContext cp (`compressWith` p)
    c2 <- withCompressContext cp $ \ctx -> ptrCompress ctx Nothing (chunk (Chunking [65536]) p)
    c3 <- bsCompress cp (chunk (Chunking [100000]) p)
    c4 <- simpleCompress cp (chunk (Chunking [100000]) p)
    c5 <- simpleCompressAll cp p
    forM_ [c1, c2, c3, c4, c5] $ \c -> do
        d <- withDecompressContext dp (`decompressWith` c)
        d @?= Right p
    d1 <- S.withDecompressStream dp $ \s -> drainSteps s (chunk (Chunking [100000]) c1)
    d1 @?= Right (p, B.empty)
    d2 <- simpleDecompressAll dp c1
    d2 @?= Right (p, B.empty)

parameterTests :: [TestTree]
parameterTests =
    [ testCase "levels" $ forM_ [-5, 0, 1, 19] $ \level ->
        roundTripWith defaultCompressParams { compressLevel = Level level } defaultDecompressParams largeInput
    , testCase "two workers" $ needsThreads $
        roundTripWith defaultCompressParams { compressWorkers = 2 } defaultDecompressParams (B.concat (replicate 8 largeInput))
    , testCase "two workers give the same bytes for any chunking" $ needsThreads $ do
        -- 11 MB, and a job of 8 MiB (4 times the window of 2^21): more than one job.
        let cp = defaultCompressParams { compressWorkers = 2 }
            input = B.concat (replicate 8 largeInput)
        a <- bsCompress cp (chunk (Chunking [65536]) input)
        b <- withCompressContext cp $ \ctx -> ptrCompress ctx (Just 1000) (chunk (Chunking [100, 300000]) input)
        c <- simpleCompress cp (chunk (Chunking [7777]) input)
        assertBool "the outputs are not the same" (a == b && b == c)
    , testCase "long-distance matching" $ forM_ [Just True, Just False] $ \ldm ->
        roundTripWith defaultCompressParams { compressLongDistance = ldm } defaultDecompressParams largeInput
    , testCase "window log" $
        roundTripWith defaultCompressParams { compressWindowLog = Just 20 } defaultDecompressParams { decompressWindowLogMax = Just 20 } largeInput
    , testCase "checksum flag" $ do
        on <- compress 3 helloText
        off <- withCompressContext defaultCompressParams { compressChecksum = False } (`compressWith` helloText)
        -- Bit 2 of the frame header descriptor is the checksum flag.
        assertBool "checksum on" (testBit (B.index on 4) 2)
        assertBool "checksum off" (not (testBit (B.index off 4) 2))
        B.length on @?= B.length off + 4
        d <- decompress off
        d @?= Right helloText
    , testCase "all settings together" $
        roundTripWith
            defaultCompressParams
                { compressLevel = Level 7, compressWorkers = testWorkers, compressLongDistance = Just True
                , compressWindowLog = Just 24, compressChecksum = False }
            defaultDecompressParams { decompressWindowLogMax = Just 24 }
            largeInput
    ]

-- | A frame with a window log of 28. With no content size in the header, zstd keeps the window that the frame asks for.
windowLog28Frame :: IO ByteString
windowLog28Frame = bsCompress defaultCompressParams { compressWindowLog = Just 28 } ["window log 28"]

flipByte :: Int -> Word8 -> ByteString -> ByteString
flipByte i mask b = B.take i b <> B.singleton (B.index b i `xor` mask) <> B.drop (i + 1) b

orByte :: Int -> Word8 -> ByteString -> ByteString
orByte i bits b = B.take i b <> B.singleton (B.index b i .|. bits) <> B.drop (i + 1) b

-- | Checks a 'DecompressError' at all four layers.
expectDecompressError :: DecompressParams -> ByteString -> DecompressError -> Assertion
expectDecompressError dp input e = withDecompressContext dp $ \ctx -> do
    r1 <- decompressWith ctx input
    r1 @?= Left e
    r2 <- ptrDecompress ctx (Just 50) (chunk (Chunking [3]) input)
    r2 @?= Left e
    r3 <- bsDecompress ctx [input]
    r3 @?= Left e
    r4 <- simpleDecompress ctx [input]
    r4 @?= Left e
    -- After the error, the context works.
    ok <- decompressWith ctx helloFrame
    ok @?= Right helloText

decompressErrorTests :: [TestTree]
decompressErrorTests =
    [ testCase "not zstd" $ expectDecompressError defaultDecompressParams "this is not zstd data" NotZstandard
    , testCase "a reserved bit in the frame header" $
        expectDecompressError defaultDecompressParams (orByte 4 0x08 helloFrame) UnsupportedFrame
    , testCase "a reserved block type" $
        -- The block header starts at byte 6. Bits 1 and 2 are the block type. Type 3 is reserved.
        expectDecompressError defaultDecompressParams (orByte 6 0x06 helloFrame) CorruptData
    , testCase "a wrong checksum" $
        expectDecompressError defaultDecompressParams (flipByte (B.length helloFrame - 1) 0x01 helloFrame) ChecksumMismatch
    , testCase "a window that is too large" $ do
        frame <- windowLog28Frame
        expectDecompressError defaultDecompressParams { decompressWindowLogMax = Just 27 } frame WindowTooLarge
        d <- withDecompressContext defaultDecompressParams { decompressWindowLogMax = Just 28 } (`decompressWith` frame)
        d @?= Right "window log 28"
    , testCase "a missing dictionary" $ do
        (cdict, _) <- trainedDictionaries
        frame <- compressUsingDictionary cdict "a frame that needs a dictionary"
        expectDecompressError defaultDecompressParams frame WrongDictionary
    , testCase "truncated input" $
        forM_ [1, 4, B.length helloFrame - 1] $ \n ->
            expectDecompressError defaultDecompressParams (B.take n helloFrame) TruncatedInput
    , testCase "truncated input after a complete frame" $
        expectDecompressError defaultDecompressParams (helloFrame <> B.take 10 helloFrame) TruncatedInput
    , withResource trainedDictionaries (const (pure ())) $ \getDictionaries ->
        testProperty "a cut compressed frame is truncated input, at each layer" $ \(Payload p) chunking (NonNegative k) ->
            forAll (choose (-5, 9)) $ \level -> monadicIO $ do
                (cdict, ddict) <- run getDictionaries
                forM_ [(Level level, Nothing), (Dictionary cdict, Just ddict)] $ \(levelFrom, dict) -> do
                    c <- run $ bsCompress defaultCompressParams { compressLevel = levelFrom } (chunk chunking p)
                    -- 1 to (length - 1) bytes: never empty, and never the full frame.
                    let cut = B.take (1 + k `mod` (B.length c - 1)) c
                        dp = defaultDecompressParams { decompressDictionary = dict }
                    rs <- run $ withDecompressContext dp $ \ctx -> sequence
                        [ decompressWith ctx cut
                        , ptrDecompress ctx Nothing (chunk chunking cut)
                        , bsDecompress ctx (chunk chunking cut)
                        , simpleDecompress ctx (chunk chunking cut)
                        ]
                    assert (all (== Left TruncatedInput) rs)
    , testCase "DecompressError is an exception" $ do
        r <- try (throwIO CorruptData)
        r @?= (Left CorruptData :: Either DecompressError ())
    ]

misuseTests :: [TestTree]
misuseTests =
    [ testCase "a closed compression context" $ do
        ctx <- newCompressContext defaultCompressParams
        closeCompressContext ctx
        closeCompressContext ctx
        expectIOError IllegalOperation (compressWith ctx helloText)
        expectIOError IllegalOperation (ptrCompressPart ctx helloText)
        expectIOError IllegalOperation (resetCompressContext ctx)
        expectIOError IllegalOperation (pledgeFrameSize ctx 1)
        expectIOError IllegalOperation (compressStream ctx >>= \s -> feedSteps s [(Continue, "x")])
    , testCase "a closed decompression context" $ do
        ctx <- newDecompressContext defaultDecompressParams
        closeDecompressContext ctx
        closeDecompressContext ctx
        expectIOError IllegalOperation (decompressWith ctx helloFrame)
        expectIOError IllegalOperation (ptrDecompress ctx Nothing [helloFrame])
        expectIOError IllegalOperation (resetDecompressContext ctx)
    , testCase "a changed directive" $
        withCompressContext defaultCompressParams $ \ctx -> allocaBytes 1 $ \out ->
            BU.unsafeUseAsCStringLen helloText $ \(p, n) -> do
                r <- compressBuf ctx EndFrame (castPtr p) n out 1
                case r of
                    CompressedSome _ _ -> pure ()
                    CompressedAll _ _ -> assertFailure "expected CompressedSome"
                expectIOError IllegalOperation (compressBuf ctx Continue nullIn 0 out 1)
                expectIOError IllegalOperation (compressBuf ctx Flush nullIn 0 out 1)
                r2 <- compressBuf ctx EndFrame nullIn 0 out 1
                case r2 of
                    CompressedSome _ w -> w @?= 1
                    CompressedAll _ w -> w @?= 1
    , testCase "a level out of range" $ do
        expectIOError InvalidArgument (compress 23 helloText)
        expectIOError InvalidArgument (compress (-1000000) helloText)
        expectIOError InvalidArgument (newCompressContext defaultCompressParams { compressLevel = Level (2 ^ (40 :: Int)) })
    , testCase "a worker count out of range" $ do
        expectIOError InvalidArgument (newCompressContext defaultCompressParams { compressWorkers = -1 })
        expectIOError (if threadsSupported then InvalidArgument else UnsupportedOperation)
            (newCompressContext defaultCompressParams { compressWorkers = maxCompressWorkers + 1 })
    , testCase "the largest worker count" $
        withCompressContext defaultCompressParams { compressWorkers = maxCompressWorkers } (const (pure ()))
    , testCase "a window log out of range" $ do
        expectIOError InvalidArgument (newCompressContext defaultCompressParams { compressWindowLog = Just 5 })
        expectIOError InvalidArgument (newCompressContext defaultCompressParams { compressWindowLog = Just (2 ^ (33 :: Int)) })
        expectIOError InvalidArgument (newDecompressContext defaultDecompressParams { decompressWindowLogMax = Just 5 })
    , testCase "a one-shot call on an open frame" $ do
        withCompressContext defaultCompressParams $ \ctx -> do
            _ <- ptrCompressPart ctx "part of a frame"
            expectIOError IllegalOperation (compressWith ctx helloText)
            resetCompressContext ctx
            c <- compressWith ctx helloText
            d <- decompress c
            d @?= Right helloText
        withDecompressContext defaultDecompressParams $ \ctx -> do
            r <- BU.unsafeUseAsCStringLen (B.take 10 helloFrame) $ \(p, n) -> allocaBytes decompressOutputSize $ \out ->
                decompressBuf ctx (castPtr p) n out decompressOutputSize
            -- 4 bytes of magic, 2 of frame header, 3 of block header, and 1 byte of a raw block.
            case r of
                DecompressReady 10 _ -> pure ()
                _ -> assertFailure ("unexpected result: " <> show r)
            expectIOError IllegalOperation (decompressWith ctx helloFrame)
            resetDecompressContext ctx
            d <- decompressWith ctx helloFrame
            d @?= Right helloText
    , testCase "a pledged size that does not match" $
        withCompressContext defaultCompressParams $ \ctx -> do
            pledgeFrameSize ctx 1000
            expectIOError InvalidArgument (ptrCompress ctx Nothing [helloText])
            -- The error reset the frame.
            c <- compressWith ctx helloText
            d <- decompress c
            d @?= Right helloText
    , testCase "a pledge in the middle of a frame" $
        withCompressContext defaultCompressParams $ \ctx -> do
            _ <- ptrCompressPart ctx "part of a frame"
            expectIOError IllegalOperation (pledgeFrameSize ctx 100)
    , testCase "negative lengths" $
        withCompressContext defaultCompressParams $ \ctx -> allocaBytes 10 $ \out -> do
            expectIOError InvalidArgument (compressBuf ctx Continue nullIn (-1) out 10)
            expectIOError InvalidArgument (compressBuf ctx Continue nullIn 0 out (-1))
    ]
    where
        nullIn :: Ptr Word8
        nullIn = nullPtr

-- | Samples for dictionary training: small JSON records that are like each other.
jsonSamples :: [ByteString]
jsonSamples =
    [ BC.pack $ concat
        [ "{\"id\": ", show i, ", \"name\": \"user", show i, "\", \"email\": \"user", show i
        , "@example.com\", \"active\": ", if even i then "true" else "false", ", \"score\": ", show ((i * 7919) `mod` 1000), "}" ]
    | i <- [1 .. 3000 :: Int]
    ]

-- | Other samples, for a second dictionary with a different ID.
xmlSamples :: [ByteString]
xmlSamples =
    [ BC.pack $ concat ["<item><key>", show i, "</key><value>", show (i * i), "</value><tag>t", show (i `mod` 17), "</tag></item>"]
    | i <- [1 .. 3000 :: Int]
    ]

trainedDictionaries :: IO (CompressDictionary, DecompressDictionary)
trainedDictionaries = do
    Just bytes <- trainDictionary 4096 jsonSamples
    Just cdict <- newCompressDictionary 5 bytes
    Just ddict <- newDecompressDictionary bytes
    pure (cdict, ddict)

dictionaryTests :: [TestTree]
dictionaryTests =
    [ testCase "train, load, and round trip" $ do
        Just training@(Training bytes) <- trainDictionary 4096 jsonSamples
        assertBool "dictionary size" (B.length bytes > 0 && B.length bytes <= 4096)
        Just cdict <- newCompressDictionary 5 training
        Just ddict <- newDecompressDictionary training
        forM_ (take 20 jsonSamples) $ \sample -> do
            c <- compressUsingDictionary cdict sample
            plain <- compress 5 sample
            assertBool "the dictionary makes the output smaller" (B.length c < B.length plain)
            d <- decompressUsingDictionary ddict c
            d @?= Right sample
        -- All layers, with the dictionary in the parameters.
        roundTripWith defaultCompressParams { compressLevel = Dictionary cdict } defaultDecompressParams { decompressDictionary = Just ddict }
            (B.concat (take 200 jsonSamples))
    , testCase "a dictionary with workers" $ needsThreads $ do
        (cdict, ddict) <- trainedDictionaries
        roundTripWith defaultCompressParams { compressLevel = Dictionary cdict, compressWorkers = 2 }
            defaultDecompressParams { decompressDictionary = Just ddict } (B.concat (replicate 10 largeInput))
    , testCase "the wrong dictionary" $ do
        (cdict, _) <- trainedDictionaries
        Just otherBytes <- trainDictionary 4096 xmlSamples
        Just other <- newDecompressDictionary otherBytes
        c <- compressUsingDictionary cdict (head jsonSamples)
        d <- decompressUsingDictionary other c
        d @?= Left WrongDictionary
    , testCase "a raw-content dictionary" $ do
        let raw = Training (B.concat (take 50 jsonSamples))
        Just cdict <- newCompressDictionary 3 raw
        Just ddict <- newDecompressDictionary raw
        c <- compressUsingDictionary cdict (jsonSamples !! 1000)
        d <- decompressUsingDictionary ddict c
        d @?= Right (jsonSamples !! 1000)
    , testCase "a corrupt zstd-format dictionary" $ do
        let corrupt = Training (hex "37a430ec" <> hex "01020304" <> B.replicate 200 0xff)
        c <- newCompressDictionary 3 corrupt
        assertBool "compression dictionary" (isNothing c)
        d <- newDecompressDictionary corrupt
        assertBool "decompression dictionary" (isNothing d)
    , testCase "a level out of range for a dictionary" $
        expectIOError InvalidArgument (newCompressDictionary 100 (Training "raw dictionary content"))
    , testCase "too few samples" $ do
        r1 <- trainDictionary 4096 ["a", "b"]
        r1 @?= Nothing
        r2 <- trainDictionary 4096 []
        r2 @?= Nothing
    , testCase "a maximum size that is too small" $
        expectIOError InvalidArgument (trainDictionary 100 jsonSamples)
    , testCase "a context keeps its dictionary alive" $ do
        bytes <- fromJust <$> trainDictionary 4096 jsonSamples
        -- The handle of the compression dictionary is garbage after this action. Only the context refers to the CDict.
        ctx <- do
            Just cdict <- newCompressDictionary 5 bytes
            newCompressContext defaultCompressParams { compressLevel = Dictionary cdict, compressWorkers = testWorkers }
        replicateM_ 3 (performMajorGC >> threadDelay 10000)
        Just ddict <- newDecompressDictionary bytes
        forM_ [B.concat (take 100 jsonSamples), largeInput] $ \p -> do
            c <- compressWith ctx p
            d <- decompressUsingDictionary ddict c
            d @?= Right p
        closeCompressContext ctx
    , testCase "a dictionary outlives its contexts" $ do
        (cdict, ddict) <- trainedDictionaries
        forM_ [1 .. 20 :: Int] $ \_ -> do
            ctx <- newCompressContext defaultCompressParams { compressLevel = Dictionary cdict, compressWorkers = testWorkers }
            void (compressWith ctx (B.concat (take 100 jsonSamples)))
        replicateM_ 3 (performMajorGC >> threadDelay 10000)
        c <- compressUsingDictionary cdict (head jsonSamples)
        d <- decompressUsingDictionary ddict c
        d @?= Right (head jsonSamples)
    ]
