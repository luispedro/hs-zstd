-- Copyright (c) 2016-present, Facebook, Inc.
-- All rights reserved.
--
-- This source code is licensed under the BSD-style license found in
-- the LICENSE file in the root directory of this source tree. An
-- additional grant of patent rights can be found in the PATENTS file
-- in the same directory.

{-# LANGUAGE MultiWayIf #-}

-- |
-- Module      : Codec.Compression.Zstd.Streaming
-- Copyright   : (c) 2016-present, Facebook, Inc. All rights reserved.
--
-- License     : BSD3
-- Maintainer  : bryano@fb.com
-- Stability   : experimental
-- Portability : GHC
--
-- Streaming compression and decompression support for zstd.

module Codec.Compression.Zstd.Streaming
    (
      Result(..)
    , compress
    , decompress
    , maxCLevel

    -- * Dictionary-based compression
    , compressUsingDict
    , decompressUsingDict

    -- ** Pre-digested dictionaries
    , compressUsingCDict
    , decompressUsingDDict
    ) where

import Codec.Compression.Zstd.FFI hiding (compress, decompress,
                                          compressUsingDict, decompressUsingDict,
                                          compressUsingCDict, decompressUsingDDict,
                                          CDict, DDict)
import Codec.Compression.Zstd.Base.Types (CDict(..), DDict(..))
import Codec.Compression.Zstd.Internal (withDict)
import Codec.Compression.Zstd.Types (Dict)
import Codec.Compression.Zstd.FFI.Types (peekPos)
import qualified Data.ByteString as B
import Data.ByteString.Internal (ByteString(..), mallocByteString)
import Foreign.Marshal.Alloc (finalizerFree, malloc)
import Foreign.C.Types (CSize)
import Foreign.ForeignPtr (ForeignPtr, FinalizerPtr, finalizeForeignPtr, touchForeignPtr, withForeignPtr, newForeignPtr)
import Foreign.ForeignPtr.Unsafe (unsafeForeignPtrToPtr)
import Foreign.Storable (poke)
import Foreign.Ptr (Ptr, plusPtr)
import Data.Word (Word8)

-- | The result of a streaming compression or decompression step.
data Result
  = Produce ByteString (IO Result)
    -- ^ A single frame of transformed data, and an action that when
    -- executed will yield the next step in the streaming operation.
    -- The action is ephemeral; you should discard it as soon as you
    -- use it.
  | Consume (ByteString -> IO Result)
    -- ^ Provide the function with more input for the streaming
    -- operation to continue.  This function is ephemeral. You should
    -- call it exactly once, and discard it immediately after you call
    -- it.
    --
    -- To signal the end of a stream of data, supply an 'B.empty'
    -- input.
  | Error String String
    -- ^ An error has occurred. If an error occurs, the streaming
    -- operation cannot continue.
  | Done ByteString
    -- ^ The streaming operation has ended.  This payload may be
    -- empty. If it is not, it must be written out.
    --
    -- A non-empty payload consists of a frame epilogue, possibly
    -- preceded by any data left over from the final streaming step.

instance Show Result where
    show (Produce bs _) = "Produce " ++ show bs ++ " _"
    show (Consume _)    = "Consume _"
    show (Error n d)    = "Error " ++ show n ++ " " ++ show d
    show (Done bs)      = "Done " ++ show bs

-- | Begin a streaming compression operation.
--
-- The initial result will be either an 'Error' or a 'Consume'.
--
-- This will create and retain a (large)
-- t'Codec.Compression.Zstd.Efficient.CCtx' outside the RTS @-M@
-- heap until 'Error' or 'Done' is returned.
compress :: Int
         -- ^ Compression level. Must be >= 1 and <= 'maxCLevel'.
         -> IO Result
compress level
  | level < 1 || level > maxCLevel =
    return (Error "compress" "unsupported compression level")
  | otherwise =
  compressWith (\cs -> initCStream cs (fromIntegral level)) (return ())

-- | Begin a streaming compression operation that uses a dictionary.
-- The output must be decompressed with the same dictionary, for
-- example with 'decompressUsingDict'.
--
-- The initial result will be either an 'Error' or a 'Consume'.
--
-- To compress many streams with the same dictionary, it is cheaper
-- to digest the dictionary once and use 'compressUsingCDict'.
compressUsingDict :: Dict
                  -- ^ Compression dictionary.
                  -> Int
                  -- ^ Compression level. Must be >= 1 and <= 'maxCLevel'.
                  -> IO Result
compressUsingDict dict level
  | level < 1 || level > maxCLevel =
    return (Error "compressUsingDict" "unsupported compression level")
  | otherwise =
  compressWith start (return ())
 where
  -- initCStream clears any dictionary, so it must come first.
  -- The dictionary is copied into the context.
  start cs = initCStream cs (fromIntegral level)
             `andThen` withDict dict (cstreamLoadDictionary cs)

-- | Begin a streaming compression operation that uses a pre-digested
-- dictionary, created by
-- 'Codec.Compression.Zstd.Efficient.createCDict'.  The compression
-- level is the one the dictionary was created with.
--
-- The initial result will be either an 'Error' or a 'Consume'.
compressUsingCDict :: CDict
                   -- ^ Pre-digested compression dictionary.
                   -> IO Result
compressUsingCDict (CD fp) =
  -- The context only references the dictionary, so it must stay
  -- alive for as long as the context is used.
  compressWith (\cs -> withForeignPtr fp (cstreamRefCDict cs))
               (touchForeignPtr fp)

-- | Run a streaming compression. @start@ prepares a new context.
-- @keepAlive@ runs after every call that uses the context, to keep
-- alive anything the context references.
compressWith :: (Ptr CStream -> IO CSize) -> IO () -> IO Result
compressWith start keepAlive =
  streaming
  createCStream
  p_freeCStream
  outSize
  start
  (\cs obuf ibuf -> compressStream cs obuf ibuf <* keepAlive)
  finish
 where
  outSize = fromIntegral cstreamOutSize
  finish cfp obfp _ _ dfp = do
    let cptr = unsafeForeignPtrToPtr cfp
        obuf = unsafeForeignPtrToPtr obfp
    check cfp "endStream" (endStream cptr obuf <* keepAlive) $ \leftover -> do
      touchForeignPtr cfp
      touchForeignPtr obfp
      if | leftover <= 0 -> do -- leftover will never be <0, but compiler does not know that
             opos1 <- fromIntegral `fmap` peekPos obuf
             r <- shrink outSize dfp opos1
             -- The Result contract requires that cfp is not referenced anymore.
             -- We finalize the context asap, freeing significant memory
             finalizeForeignPtr cfp
             pure (Done r)
         | leftover > 0 -> do
             opos1 <- fromIntegral `fmap` peekPos obuf
             dfp1 <- mallocByteString (fromIntegral leftover)
             poke obuf (buffer (unsafeForeignPtrToPtr dfp1) leftover)
             touchForeignPtr obfp
             bs <- shrink outSize dfp opos1
             return (Produce bs (finish cfp obfp 0 0 dfp1))

type ConsumeBlock ctx io = Ptr ctx -> Ptr (Buffer Out)
                         -> Ptr (Buffer In) -> IO CSize

type Finish ctx io = ForeignPtr ctx -> ForeignPtr (Buffer Out)
                   -> CSize -> Int -> ForeignPtr Word8 -> IO Result

streaming :: IO (Ptr ctx)
          -> FinalizerPtr ctx
          -> Int
          -> (Ptr ctx -> IO CSize)
          -> ConsumeBlock ctx io
          -> Finish ctx io
          -> IO Result
streaming createStream freeStream outSize initStream consumeBlock finish = do
  cx <- checkAlloc "createStream" createStream
  cxfp <- newForeignPtr freeStream cx
  check cxfp "initStream" (initStream cx) $ \hint -> do
    ibfp <- newForeignPtr finalizerFree =<< malloc
    obfp <- newForeignPtr finalizerFree =<< malloc
    dfp <- newOutput obfp
    advanceInput cxfp ibfp obfp hint 0 dfp
 where
  advanceInput cxfp ibfp obfp hint opos dfp = do
    let prompt (PS fp off len)
          | len == 0 = finish cxfp obfp hint opos dfp
          | otherwise = do
              withForeignPtr fp $ \sp0 ->
                withForeignPtr ibfp $ \ibuf ->
                  poke ibuf (buffer (sp0 `plusPtr` off) (fromIntegral len))
              consume cxfp ibfp 0 len obfp hint 0 dfp fp
    return (Consume prompt)
  newOutput obfp = do
    dfp <- mallocByteString outSize
    withForeignPtr dfp $ \dp ->
      withForeignPtr obfp $ \obuf ->
        poke obuf (buffer dp (fromIntegral outSize))
    return dfp
  consume cxfp ibfp ipos ilen obfp hint opos dfp fp = do
    if | fromIntegral ipos == ilen -> advanceInput cxfp ibfp obfp hint opos dfp
       | opos == outSize -> do
           let go = do
                 ndfp <- newOutput obfp
                 consume cxfp ibfp ipos ilen obfp hint 0 ndfp fp
           return (Produce (PS dfp 0 opos) go)
       | otherwise -> do
           let obuf = unsafeForeignPtrToPtr obfp
               ibuf = unsafeForeignPtrToPtr ibfp
           check cxfp "consumeBlock"
             (withForeignPtr cxfp $ \cptr ->
               consumeBlock cptr obuf ibuf <* touchForeignPtr fp) $ \hint1 -> do
             opos1 <- fromIntegral `fmap` peekPos obuf
             ipos1 <- peekPos ibuf
             touchForeignPtr obfp
             touchForeignPtr ibfp
             consume cxfp ibfp ipos1 ilen obfp hint1 opos1 dfp fp

-- | Begin a streaming decompression operation.
--
-- The initial result will be either an 'Error' or a 'Consume'.
--
-- This will create and retain a (large)
-- t'Codec.Compression.Zstd.Efficient.DCtx' outside the RTS @-M@
-- heap until 'Error' or 'Done' is returned.
decompress :: IO Result
decompress = decompressWith initDStream (return ())

-- | Begin a streaming decompression operation, for a payload that was
-- compressed with a dictionary.  The dictionary must be the one used
-- for compression.
--
-- The initial result will be either an 'Error' or a 'Consume'.
--
-- To decompress many streams with the same dictionary, it is cheaper
-- to digest the dictionary once and use 'decompressUsingDDict'.
decompressUsingDict :: Dict
                    -- ^ Dictionary used for compression.
                    -> IO Result
decompressUsingDict dict = decompressWith start (return ())
 where
  -- initDStream clears any dictionary, so it must come first.
  -- The dictionary is copied into the context.
  start ds = initDStream ds
             `andThen` withDict dict (dstreamLoadDictionary ds)

-- | Begin a streaming decompression operation that uses a
-- pre-digested dictionary, created by
-- 'Codec.Compression.Zstd.Efficient.createDDict'.
--
-- The initial result will be either an 'Error' or a 'Consume'.
decompressUsingDDict :: DDict
                     -- ^ Pre-digested dictionary used for compression.
                     -> IO Result
decompressUsingDDict (DD fp) =
  -- The context only references the dictionary, so it must stay
  -- alive for as long as the context is used.
  decompressWith start (touchForeignPtr fp)
 where
  start ds = initDStream ds
             `andThen` withForeignPtr fp (dstreamRefDDict ds)

-- | Run a streaming decompression. See 'compressWith'.
decompressWith :: (Ptr DStream -> IO CSize) -> IO () -> IO Result
decompressWith start keepAlive =
  streaming
  createDStream
  p_freeDStream
  outSize
  start
  (\ds obuf ibuf -> decompressStream ds obuf ibuf <* keepAlive)
  finish
 where
  outSize = fromIntegral dstreamOutSize
  finish cfp _obfp hint opos dfp = do
    -- The Result contract requires that cfp is not referenced anymore,
    -- so we finalize the context asap, freeing significant memory.
    finalizeForeignPtr cfp
    if hint /= 0
      then return (Error "decompress" "unexpected end of input")
      else Done `fmap` shrink outSize dfp opos

-- Returns a shrunk view of the buffer retaining the 'ForeignPtr',
-- or a copy when the view could create too much slop (unused but retained memory).
shrink :: Int -> ForeignPtr Word8 -> Int -> IO B.ByteString
shrink capacity dfp opos
  | opos == 0  = return B.empty
  | let unused = capacity - opos
    in unused >= 1024 || unused > capacity `rem` 8
               = return (B.copy (PS dfp 0 opos))
  | otherwise  = return (PS dfp 0 opos)

-- | Run the second action only if the first one succeeds.
-- If both succeed, return the result of the first action.
-- For 'initDStream', this result is the input size that it expects,
-- which 'streaming' uses to find truncated input.
andThen :: IO CSize -> IO CSize -> IO CSize
andThen first second = do
  ret <- first
  if isError ret then return ret else do
    ret2 <- second
    return (if isError ret2 then ret2 else ret)

buffer :: Ptr a -> CSize -> Buffer io
buffer ptr size = Buffer ptr size 0

check :: ForeignPtr ctx -> String -> IO CSize -> (CSize -> IO Result) -> IO Result
check cfp name act onSuccess = do
  ret <- act
  if isError ret
    then do
      -- The Result contract requires that cfp is not referenced anymore,
      -- so we finalize the context asap, freeing significant memory.
      finalizeForeignPtr cfp
      return (Error name (getErrorName ret))
    else onSuccess ret
