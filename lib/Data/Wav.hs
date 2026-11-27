module Data.Wav (Wav, getWav, Chunk(..)) where

import Control.Applicative
import Data.Binary
import Data.Binary.Get
import Data.ByteString.Lazy (ByteString)
import Data.Rap

type Wav = [Chunk]

getWav :: Get Wav
getWav = mapM getChunk =<< getRap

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
getChunk c = case c of
  Stanza "RIFF" "WAVE" rs -> Hdr <$> mapM getChunk rs
  Stanza n t rs -> Lst n t <$> mapM getChunk rs
  Verse "fmt " bs -> case runGetOrFail getFmt bs of
    Left  (_, _, e) -> fail $ "getFmt: " ++ e
    Right (_, _, f) -> return f
  Verse "data" bs -> return $ Dat bs
  Verse v bs -> return $ Chk v bs

getFmt :: Get Chunk
getFmt =  Fmt <$> getWord16le <*> getWord16le <*> getWord32le <*> getWord32le
  <*> getWord16le <*> optional getExtra
  where
    getExtra = do
      l <- getWord16le
      (,) l <$> getLazyByteString (fromIntegral l)

writeWav :: Wav -> Either String ByteString
writeWav = undefined
