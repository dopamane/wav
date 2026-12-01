-- | wav file format
module Data.Wav (Wav(..), toWav, fromWav) where

import Control.Applicative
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
      (Maybe ByteString) -- ^ extra format bytes
  | Dat ByteString
  | Chk String ByteString
  | Lst String String [Wav]
  deriving (Eq, Read, Show)

-- | decompile riff to wav
toWav :: Rap -> Either String Wav
toWav r = case r of
  Stanza "RIFF" "WAVE" rs -> Wav <$> mapM toWav rs
  Stanza n t rs -> Lst n t <$> mapM toWav rs
  Verse "fmt " bs -> either (Left . ("getFmt: " ++) . show) (\(_,_,f) -> Right f) $
    runGetOrFail getFmt bs
  Verse "data" bs -> Right $ Dat bs
  Verse v bs -> Right $ Chk v bs

getFmt :: Get Wav
getFmt =  Fmt <$> getWord16le <*> getWord16le <*> getWord32le <*> getWord32le
  <*> getWord16le <*> optional (getLazyByteString . fromIntegral =<< getWord16le)

-- | compile wav to riff
fromWav :: Wav -> Either String Rap
fromWav c = case c of
  Wav cs -> Stanza "RIFF" "WAVE" <$> mapM fromWav cs
  Fmt ccode nchans sr avgbs balign extM ->
    let l = maybe 0 BS.length extM
    in if l > fromIntegral (maxBound :: Word16)
         then Left $ "extra format: length > Word16"
         else Right $ Verse "fmt " $ runPut $ do
           putWord16le ccode
           putWord16le nchans
           putWord32le sr
           putWord32le avgbs
           putWord16le balign
           maybe mempty (mappend (putWord16le $ fromIntegral l) . putLazyByteString) extM
  Dat bs -> Right $ Verse "data" bs
  Chk n bs -> Right $ Verse n bs
  Lst n ty cs -> Stanza n ty <$> mapM fromWav cs
