-- | wav file format
module Data.Wav (Wav(..), toWav, toRap) where

import Control.Applicative
import Control.Monad
import Data.Binary
import Data.Binary.Get
import Data.Binary.Put
import Data.ByteString.Lazy (ByteString)
import qualified Data.ByteString.Lazy as BS
import Data.Rap

-- | wav language
data Wav
  = Wav [Wav]
  | Fmt
      Word16 -- ^ compression code
      Word16 -- ^ number of channels
      Word32 -- ^ sample rate
      Word32 -- ^ avg bytes per sec
      Word16 -- ^ block align
      Word16 -- ^ bits per sample
      (Maybe ByteString) -- ^ extra format bytes
  | Dat ByteString
  | Chk String ByteString
  | Lst String String [Wav]
  deriving (Eq, Read, Show)

-- | decompile riff to wav
toWav :: Rap -> Either String Wav
toWav = fmap Wav . mapM go <=< fromRiffWave
  where
    go r = case r of
      Stanza "RIFF" "WAVE" _ -> Left "unexpected chunk: more than one RIFF WAVE"
      Stanza n t rs -> Lst n t <$> mapM go rs
      Verse "fmt " bs -> either (Left . ("getFmt: " ++) . show) (\(_,_,f) -> Right f) $
        runGetOrFail getFmt bs
      Verse "data" bs -> Right $ Dat bs
      Verse v bs -> Right $ Chk v bs

fromRiffWave :: Rap -> Either String [Rap]
fromRiffWave (Stanza "RIFF" "WAVE" rs) = Right rs
fromRiffWave r = Left $ "must begin with RIFF WAVE but got " ++ case r of
  Stanza n ty _ -> n ++ " " ++ ty
  Verse n _ -> n

getFmt :: Get Wav
getFmt = Fmt <$> getWord16le <*> getWord16le <*> getWord32le <*> getWord32le
  <*> getWord16le <*> getWord16le
  <*> optional (getLazyByteString . fromIntegral =<< getWord16le)

-- | compile wav to riff
toRap :: Wav -> Either String Rap
toRap c = case c of
  Wav cs -> Stanza "RIFF" "WAVE" <$> mapM toRapChunk cs
  _ -> Left "unexpected chunk: must begin with Wav"

toRapChunk :: Wav -> Either String Rap
toRapChunk w = case w of
  Wav{} -> Left "unexpected chunk: only one Wav allowed"
  Fmt ccode nchans sr avgbs balign bps extM ->
    let l = maybe 0 BS.length extM
    in if l > fromIntegral (maxBound :: Word16)
         then Left "extra format: length > Word16"
         else Right $ Verse "fmt " $ runPut $ do
           putWord16le ccode
           putWord16le nchans
           putWord32le sr
           putWord32le avgbs
           putWord16le balign
           putWord16le bps
           maybe mempty (mappend (putWord16le $ fromIntegral l) . putLazyByteString) extM
  Dat bs -> Right $ Verse "data" bs
  Chk n bs -> Right $ Verse n bs
  Lst n ty cs -> Stanza n ty <$> mapM toRapChunk cs
