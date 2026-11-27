module Data.Wav (Wav, getWav, putWav, Chunk(..)) where

import Control.Applicative
import Data.Binary
import Data.Binary.Get
import Data.Binary.Put
import Data.ByteString.Lazy (ByteString)
import qualified Data.ByteString.Lazy as BS
import Data.Rap

type Wav = [Chunk]

getWav :: Get Wav
getWav = mapM getChunk =<< getRap

putWav :: Wav -> Either String Put
putWav = fmap putRap . mapM riff

data Chunk
  = Hdr Wav
  | Fmt
      Word16 -- ^ compression code
      Word16 -- ^ number of channels
      Word32 -- ^ sample rate
      Word32 -- ^ avg bytes per sec
      Word16 -- ^ block align
      (Maybe ByteString) -- ^ extra format bytes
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
  <*> getWord16le <*> optional (getLazyByteString . fromIntegral =<< getWord16le)

riff :: Chunk -> Either String Riff
riff c = case c of
  Hdr cs -> Stanza "RIFF" "WAVE" <$> mapM riff cs
  Fmt ccode nchans sr avgbs balign extM ->
    let l = maybe 0 BS.length extM
    in if l > fromIntegral (maxBound :: Word16)
         then Left $ "extra format bytes too long: " ++ show l
         else Right $ Verse "fmt " $ runPut $ do
           putWord16le ccode
           putWord16le nchans
           putWord32le sr
           putWord32le avgbs
           putWord16le balign
           maybe mempty (mappend (putWord16le $ fromIntegral l) . putLazyByteString) extM
  Dat bs
    | BS.length bs > fromIntegral (maxBound :: Word32) ->
      Left $ "data bytes too long: " ++ show (BS.length bs)
    | otherwise -> Right $ Verse "data" bs
  Chk n bs
    | BS.length bs > fromIntegral (maxBound :: Word32) ->
      Left $ "chunk bytes too long: " ++ show (BS.length bs)
    | otherwise -> Right $ Verse n bs
  Lst n ty cs -> Stanza n ty <$> mapM riff cs
