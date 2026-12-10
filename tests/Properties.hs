-- Copyright (c) 2016-present, Facebook, Inc.
-- All rights reserved.
--
-- This source code is licensed under the BSD-style license found in
-- the LICENSE file in the root directory of this source tree. An
-- additional grant of patent rights can be found in the PATENTS file
-- in the same directory.

{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- We're better off without type signatures on properties
{-# OPTIONS_GHC -Wno-missing-signatures #-}

module Properties
    (
      tests
    ) where

import Codec.Compression.Zstd
import qualified Codec.Compression.Zstd.Efficient as E
import qualified Codec.Compression.Zstd.Lazy as L
import qualified Codec.Compression.Zstd.Streaming as S
import Codec.Compression.Zstd.Streaming (Result(..))
import Data.ByteString (ByteString, pack, unpack)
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

t_cdict_roundtrip (CLevel n) (NE s) = unsafePerformIO $ do
  c <- E.withCCtx $ \ctx -> E.compressUsingCDict ctx (E.createCDict n dict) s
  d <- E.withDCtx $ \ctx -> E.decompressUsingDDict ctx (E.createDDict dict) c
  return (d == Decompress s)

t_lazy_roundtrip (CLevel n) cs s =
  L.decompress (L.compress n (rechunk cs s)) == L.fromStrict s

-- Two lazy representations of an input compress to the same result.
t_lazy_compress_equiv (CLevel n) = unsquare $ \cs ds s ->
  L.compress n (rechunk cs s) == L.compress n (rechunk ds s)

t_stream_lazy_compress (CLevel n) = unsquare $ \cs ds s ->
  L.fromChunks (stream (S.compress n) cs s) == L.compress n (rechunk ds s)

t_stream_roundtrip (CLevel n) cs s =
  (B.concat . stream S.decompress cs . L.toStrict . L.compress n . L.fromStrict) s == s

t_lazy_dict_roundtrip (CLevel n) cs s =
  L.decompressUsingDict dict (L.compressUsingDict dict n (rechunk cs s))
    == L.fromStrict s

t_lazy_cdict_roundtrip (CLevel n) cs s =
  L.decompressUsingDDict (E.createDDict dict)
    (L.compressUsingCDict (E.createCDict n dict) (rechunk cs s))
    == L.fromStrict s

-- A raw dictionary and its pre-digested form are interchangeable.
t_lazy_dict_cdict_interop (CLevel n) cs s =
  L.decompressUsingDDict (E.createDDict dict) (L.compressUsingDict dict n input)
    == L.fromStrict s &&
  L.decompressUsingDict dict (L.compressUsingCDict (E.createCDict n dict) input)
    == L.fromStrict s
  where input = rechunk cs s

-- The output really depends on the dictionary: decompressing it
-- without one fails.
t_lazy_dict_required (CLevel n) (NE s) = unsafePerformIO $ do
  r <- E.try (E.evaluate (L.length (L.decompress (L.compressUsingDict dict n (L.fromStrict s)))))
  return $ case r of
    Left (_ :: E.ErrorCall) -> True
    Right _ -> False

t_stream_lazy_dict_compress (CLevel n) = unsquare $ \cs ds s ->
  L.fromChunks (stream (S.compressUsingDict dict n) cs s)
    == L.compressUsingDict dict n (rechunk ds s)

t_stream_dict_roundtrip (CLevel n) cs s =
  (B.concat . stream (S.decompressUsingDict dict) cs . L.toStrict
   . L.compressUsingDict dict n . L.fromStrict) s == s

t_stream_cdict_roundtrip (CLevel n) cs ds s =
  (B.concat . stream (S.decompressUsingDDict (E.createDDict dict)) ds
   . B.concat . stream (S.compressUsingCDict (E.createCDict n dict)) cs) s == s

tests :: Test
tests = testGroup "properties" [
    testProperty "rechunk" t_rechunk
  , testProperty "roundtrip" t_roundtrip
  , testProperty "dict_roundtrip" t_dict_roundtrip
  , testProperty "cdict_roundtrip" t_cdict_roundtrip
  , testProperty "lazy_roundtrip" t_lazy_roundtrip
  , testProperty "lazy_compress_equiv" t_lazy_compress_equiv
  , testProperty "stream_lazy_compress" t_stream_lazy_compress
  , testProperty "stream_roundtrip" t_stream_roundtrip
  , testProperty "lazy_dict_roundtrip" t_lazy_dict_roundtrip
  , testProperty "lazy_cdict_roundtrip" t_lazy_cdict_roundtrip
  , testProperty "lazy_dict_cdict_interop" t_lazy_dict_cdict_interop
  , testProperty "lazy_dict_required" t_lazy_dict_required
  , testProperty "stream_lazy_dict_compress" t_stream_lazy_dict_compress
  , testProperty "stream_dict_roundtrip" t_stream_dict_roundtrip
  , testProperty "stream_cdict_roundtrip" t_stream_cdict_roundtrip
  ]
