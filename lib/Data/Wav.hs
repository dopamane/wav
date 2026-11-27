module Data.Wav (Wav, getWav, putWav, Chunk(..)) where

import Control.Applicative
import Control.Monad
import Data.Binary
import Data.Binary.Get
import Data.Binary.Put
import Data.ByteString.Lazy (ByteString)
import Data.Rap

type Wav = [Chunk]

getWav :: Get Wav
getWav = mapM getChunk =<< getRap

putWav :: Wav -> Put
putWav = putRap . map rap

data Chunk
  = Hdr Wav
  | Fmt
      Word16 -- ^ compression code
      Word16 -- ^ number of channels
      Word32 -- ^ sample rate
      Word32 -- ^ avg bytes per sec
      Word16 -- ^ block align
      (Maybe (Word16, ByteString)) -- ^ extra format bytes
  | Dat ByteString
  | Chk String ByteString
  | Lst String String Wav
  deriving (Eq, Read, Show)

getChunk :: Riff -> Get Chunk
getChunk r = case r of
  Stanza "RIFF" "WAVE" rs -> Hdr <$> mapM getChunk rs
  Stanza n t rs -> Lst n t <$> mapM getChunk rs
  Verse "fmt " bs -> either (fail . ("getFmt: " ++) . show) (\(_,_,f) -> return f) $
    runGetOrFail getFmt bs
  Verse "data" bs -> return $ Dat bs
  Verse v bs -> return $ Chk v bs

getFmt :: Get Chunk
getFmt =  Fmt <$> getWord16le <*> getWord16le <*> getWord32le <*> getWord32le
  <*> getWord16le <*> optional getExtra
  where
    getExtra = do
      l <- getWord16le
      (,) l <$> getLazyByteString (fromIntegral l)

rap :: Chunk -> Riff
rap c = case c of
  Hdr cs -> Stanza "RIFF" "WAVE" $ map rap cs
  Fmt ccode nchans sr avgbs balign extM -> Verse "fmt " $ runPut $ do
    putWord16le ccode
    putWord16le nchans
    putWord32le sr
    putWord32le avgbs
    putWord16le balign
    forM_ extM $ \(l, bs) -> putWord16le l <> putLazyByteString bs
  Dat bs -> Verse "data" bs
  Chk n bs -> Verse n bs
  Lst n ty cs -> Stanza n ty $ map rap cs
