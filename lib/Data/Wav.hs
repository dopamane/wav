-- | wav file format
module Data.Wav (Wav(..), toWav, toRap) where

import Control.Applicative
import Control.Monad
import Data.Binary
import Data.Binary.Get
import Data.Binary.Put
import Data.ByteString.Lazy (ByteString)
import qualified Data.ByteString.Lazy as BS
import Data.Int
import Data.Maybe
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
  | Aud [Double]
  | Chk String ByteString
  | Lst String String [Wav]
  deriving (Eq, Read, Show)

-- | decompile riff to wav
toWav :: Rap -> Either String Wav
toWav riff = do
  w <- fmap Wav . mapM go =<< fromRiffWave riff
  return $ case findBitsPerSample w of
    Just 16 -> unpackAudio w
    Nothing -> w
  where
    go r = case r of
      Stanza "RIFF" "WAVE" _ -> Left "unexpected chunk: more than one RIFF WAVE"
      Stanza n t rs -> Lst n t <$> mapM go rs
      Verse "fmt " bs -> either (Left . ("getFmt: " ++) . show) (\(_,_,f) -> Right f) $
        runGetOrFail getFmt bs
      Verse v bs -> Right $ Chk v bs

unpackAudio :: Wav -> Wav
unpackAudio (Wav cs) = Wav $ unpackAudio <$> cs
unpackAudio (Chk "data" bs) = Aud $ runGet (many $ norm <$> getInt16le) bs
unpackAudio c@Chk{} = c
unpackAudio a@Aud{} = a
unpackAudio (Lst n t cs) = Lst n t $ unpackAudio <$> cs

maxb :: Num a => a
maxb = fromIntegral (maxBound :: Int16)

minb :: Num a => a
minb = fromIntegral (minBound :: Int16)

norm :: Int16 -> Double
norm i
  | i > 0 = min   1  $ fromIntegral i / maxb
  | i < 0 = max (-1) $ negate $ fromIntegral i / minb
  | otherwise = 0

denorm :: Double -> Int16
denorm d
  | d > 0 = fromIntegral $ min (maxb :: Integer) $ round (d * maxb)
  | d < 0 = fromIntegral $ max (minb :: Integer) $ negate $ round (d * minb)
  | otherwise = 0

fromRiffWave :: Rap -> Either String [Rap]
fromRiffWave (Stanza "RIFF" "WAVE" rs) = Right rs
fromRiffWave r = Left $ "must begin with RIFF WAVE but got " ++ case r of
  Stanza n ty _ -> n ++ " " ++ ty
  Verse n _ -> n

findBitsPerSample :: Wav -> Maybe Word16
findBitsPerSample (Fmt _ _ _ _ _ bps _) = Just bps
findBitsPerSample (Wav cs) = listToMaybe $ catMaybes $ findBitsPerSample <$> cs
findBitsPerSample _ = Nothing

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
  Aud s -> Right $ Verse "data" $ runPut $ foldMap (putInt16le . denorm) s
  Chk n bs -> Right $ Verse n bs
  Lst n ty cs -> Stanza n ty <$> mapM toRapChunk cs
