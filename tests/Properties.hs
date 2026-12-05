-- Copyright (c) 2016-present, Facebook, Inc.
-- All rights reserved.
--
-- This source code is licensed under the BSD-style license found in
-- the LICENSE file in the root directory of this source tree. An
-- additional grant of patent rights can be found in the PATENTS file
-- in the same directory.

{-# LANGUAGE OverloadedStrings #-}

-- We're better off without type signatures on properties
{-# OPTIONS_GHC -Wno-missing-signatures #-}

module Properties
    (
      tests
    ) where

import Codec.Compression.Zstd
import qualified Codec.Compression.Zstd.Efficient as Eff
import qualified Codec.Compression.Zstd.Lazy as L
import qualified Codec.Compression.Zstd.Streaming as S
import Data.Bits ((.|.))
import Data.ByteString (ByteString, pack, unpack)
import Data.Either (isLeft)
import GHC.IO.Exception (ioe_description)
import System.IO.Unsafe (unsafePerformIO)
import Test.Framework (Test, testGroup)
import Test.Framework.Providers.QuickCheck2 (testProperty)
import Test.QuickCheck
import qualified Control.Exception as E
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as L
import QuickCheckUtils

dict = unsafePerformIO $ do
  training0 <- B8.lines <$> B.readFile "tests/Properties.hs"
  let training = concat (replicate 20 training0)
  case trainFromSamples 1000 training of
    Left e -> do
        print e
        error e
    Right d -> return d

t_rechunk cs bs = L.toStrict (rechunk cs bs) == bs

t_roundtrip (CLevel n) (NE s) = decompress (compress n s) == Decompress s

t_dict_roundtrip (CLevel n) (NE s) =
  decompressUsingDict dict (compressUsingDict dict n s) == Decompress s

t_lazy_roundtrip (CLevel n) cs s =
  L.decompress (L.compress n (rechunk cs s)) == L.fromStrict s

-- Two lazy representations of an input compress to the same result.
t_lazy_compress_equiv (CLevel n) = unsquare $ \cs ds s ->
  L.compress n (rechunk cs s) == L.compress n (rechunk ds s)

t_stream_lazy_compress (CLevel n) = unsquare $ \cs ds s ->
  L.fromChunks (stream (S.compress n) cs s) == L.compress n (rechunk ds s)

t_stream_roundtrip (CLevel n) cs s =
  (B.concat . stream S.decompress cs . L.toStrict . L.compress n . L.fromStrict) s == s

streamCompress :: Int -> ByteString -> ByteString
streamCompress n = L.toStrict . L.compress n . L.fromStrict

-- | A proper prefix of a payload (can be empty)
prefixOf :: Int -> ByteString -> ByteString
prefixOf k c = B.take (k `mod` B.length c) c

isError :: Decompress -> Bool
isError (Error _) = True
isError _         = False

t_stream_truncated (CLevel n) cs s (NonNegative k) =
  isLeft (streamEither S.decompress cs (prefixOf k (streamCompress n s)))

t_lazy_truncated (CLevel n) cs s (NonNegative k) =
  throwsException (L.length . L.decompress . rechunk cs)
                  (prefixOf k (streamCompress n s))

-- zstd returns 0 at the end of each frame, not just the end of the input.
t_stream_concat_frames (CLevel n) cs s t =
  fmap B.concat
    (streamEither S.decompress cs (streamCompress n s <> streamCompress n t))
  == Right (s <> t)

t_decompress_not_zstd s = isError (decompress (B.cons 0 s))

t_decompress_truncated (CLevel n) (NE s) (NonNegative k) =
  isError (decompress (prefixOf k (compress n s)))

-- Bit 3 of the frame header descriptor is reserved and must be 0.
t_decompress_reserved_bit (CLevel n) (NE s) =
  let c = compress n s
      c' = B.take 4 c <> B.singleton (B.index c 4 .|. 0x08) <> B.drop 5 c
  in isError (decompress c')

t_decompress_streamed_skip (CLevel n) s =
  decompress (streamCompress n s) == Skip

-- A zstd dictionary header (magic number and dictionary ID),
-- followed by invalid entropy tables.
badDict :: Dict
badDict = mkDict (B.pack [0x37, 0xa4, 0x30, 0xec, 1, 0, 0, 0]
                  <> B.replicate 200 0xff)

ioErrorDescription :: a -> IO (Maybe String)
ioErrorDescription x =
  either (Just . ioe_description) (const Nothing) <$> E.try (E.evaluate x)

t_bad_cdict = once . ioProperty $
  (== Just "invalid dictionary or out of memory") <$>
    ioErrorDescription (Eff.createCDict 3 badDict)

t_bad_ddict = once . ioProperty $
  (== Just "invalid dictionary or out of memory") <$>
    ioErrorDescription (Eff.createDDict badDict)

t_cdict_roundtrip (CLevel n) (NE s) = ioProperty $ do
  c <- Eff.withCCtx $ \cctx ->
    Eff.compressUsingCDict cctx (Eff.createCDict n dict) s
  d <- Eff.withDCtx $ \dctx ->
    Eff.decompressUsingDDict dctx (Eff.createDDict dict) c
  return (d == Decompress s)

tests :: Test
tests = testGroup "properties" [
    testProperty "rechunk" t_rechunk
  , testProperty "roundtrip" t_roundtrip
  , testProperty "dict_roundtrip" t_dict_roundtrip
  , testProperty "lazy_roundtrip" t_lazy_roundtrip
  , testProperty "lazy_compress_equiv" t_lazy_compress_equiv
  , testProperty "stream_lazy_compress" t_stream_lazy_compress
  , testProperty "stream_roundtrip" t_stream_roundtrip
  , testProperty "stream_truncated" t_stream_truncated
  , testProperty "lazy_truncated" t_lazy_truncated
  , testProperty "stream_concat_frames" t_stream_concat_frames
  , testProperty "decompress_not_zstd" t_decompress_not_zstd
  , testProperty "decompress_truncated" t_decompress_truncated
  , testProperty "decompress_reserved_bit" t_decompress_reserved_bit
  , testProperty "decompress_streamed_skip" t_decompress_streamed_skip
  , testProperty "bad_cdict" t_bad_cdict
  , testProperty "bad_ddict" t_bad_ddict
  , testProperty "cdict_roundtrip" t_cdict_roundtrip
  ]
