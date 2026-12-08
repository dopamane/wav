-- | wav file format
module Data.Wav (Wav(..), Format(..), toWav, toRap, denorm, norm) where

import Control.Applicative
import Control.Monad
import Data.Binary
import Data.Binary.Get
import Data.Binary.Put
import Data.Bits
import Data.ByteString.Lazy (ByteString)
import qualified Data.ByteString.Lazy as BS
import Data.Foldable
import Data.Int
import Data.Maybe
import Data.Rap

-- | wav language
data Wav
  = Wav [Wav]
  | Fmt Format
  | -- | nchans, sampRate, bitsPerSamp
    PCM Word16 Word32 Word16
  | Aud [Double]
  | Chk String ByteString
  | Lst String String [Wav]
  deriving (Eq, Read, Show)

data Format = Format{ccode :: Word16, nchans :: Word16, sampRate :: Word32
  , avgBytesPerSec :: Word32, balign :: Word16, bitsPerSamp :: Word16
  , extraFmt :: Maybe ByteString} deriving (Eq, Read, Show)

-- | put 'extraFmt' byte length not checked
instance Binary Format where
  get = Format <$> getWord16le <*> getWord16le <*> getWord32le <*> getWord32le
    <*> getWord16le <*> getWord16le
    <*> optional (getLazyByteString . fromIntegral =<< getWord16le)

  put (Format c n sr avgbs bali bps extM) = do
    putWord16le c >> putWord16le n >> putWord32le sr >> putWord32le avgbs
    putWord16le bali >> putWord16le bps
    maybe mempty (mappend (putWord16le l) . putLazyByteString) extM
    where
      l = fromIntegral $ maybe 0 BS.length extM

-- | decompile rap to wav
toWav :: Rap -> Either String Wav
toWav r = do
  w <- decodeFormat =<< fromRiff (fromRap r)
  case findFormat w of
    Just (Fmt Format{ccode=1, bitsPerSamp=bps}) -> decodeAudio bps w
    Just (PCM _ _ bps) -> decodeAudio bps w
    Just  _ -> Right w
    Nothing -> Left "toWav: no format found"

fromRap :: Rap -> Wav
fromRap (Stanza n t s) = Lst n t $ fromRap <$> s
fromRap (Verse n b) = Chk n b

fromRiff :: Wav -> Either String Wav
fromRiff w = case w of
  Lst "RIFF" "WAVE" cs -> Right $ Wav cs
  _ -> Left "fromRiff: must begin with RIFF WAVE list"

decodeFormat :: Wav -> Either String Wav
decodeFormat w = case w of
  Wav cs -> Wav <$> mapM decodeFormat cs
  Chk "fmt " bs -> case runGetOrFail get bs of
    Left  (_, _, e) -> Left $ "decodeFormat: " ++ e
    Right (_, _, Format{ccode=1,nchans=chs,sampRate=sr,bitsPerSamp=bps}) ->
      Right $ PCM chs sr bps
    Right (_, _, f) -> Right $ Fmt f
  _ -> Right w

findFormat :: Wav -> Maybe Wav
findFormat w = case w of
  Wav cs -> find isFormat cs
  _ -> Nothing
  where
    isFormat Fmt{} = True
    isFormat PCM{} = True
    isFormat _ = False

decodeAudio :: Word16 -> Wav -> Either String Wav
decodeAudio bps w = case w of
  Wav cs -> Wav <$> mapM (decodeAudio bps) cs
  Chk "data" bs -> Aud <$> norm bps bs
  _ -> Right w

-- | compile wav to riff
toRap :: Wav -> Either String Rap
toRap c = case c of
  Wav cs -> Stanza "RIFF" "WAVE" <$> mapM (toRiff fmtM) cs
  _ -> Left "toRap: must begin with RIFF WAVE"
  where
    fmtM = findFormat c

toRiff :: Maybe Wav -> Wav -> Either String Rap
toRiff fmtM w = case w of
  Wav{} -> Left "toRiff: only one RIFF WAVE allowed"
  Fmt f@Format{extraFmt=extM} -> do
    when (BS.compareLength (fromMaybe mempty extM) (fromIntegral (maxBound :: Word16)) == GT) $
      Left "toRiff: extra format length > Word16"
    Right $ Verse "fmt " $ runPut $ put f
  PCM chs sr bps ->
    let l=bps`div`8
    in Right $ Verse "fmt " $ runPut $ put Format{ccode=1,nchans=chs,sampRate=sr
         ,avgBytesPerSec=fromIntegral chs*sr*fromIntegral l,balign=chs*l
         ,bitsPerSamp=bps,extraFmt=Nothing}
  Aud s -> case fmtM of
    Just (Fmt Format{ccode=1, bitsPerSamp=bps}) -> Verse "data" <$> denorm bps s
    Just (PCM _ _ bps) -> Verse "data" <$> denorm bps s
    Just  _ -> Left "toRiff: unsupported audio format"
    Nothing -> Left "toRiff: unknown audio format"
  Chk n bs -> Right $ Verse n bs
  Lst n ty cs -> Stanza n ty <$> mapM (toRiff fmtM) cs

-- | normalize PCM
norm :: Word16 -> ByteString -> Either String [Double]
norm bps
  | bps >= 1 && bps <= 8  = (fmap . map) (normU bps . fromIntegral . (`shiftR` (8 - bps')))
    . fromGet . runGetOrFail (many getWord8)
  | bps >  8 && bps <= 16 = (fmap . map) (normS bps . fromIntegral . (`shiftR` (16 - bps')))
    . fromGet . runGetOrFail (many getInt16le)
  | bps > 16 && bps <= 24 = (fmap . map) (normS bps . fromIntegral . (`shiftR` (24 - bps')))
    . fromGet . runGetOrFail (many getInt24le)
  | bps > 24 && bps <= 32 = (fmap . map) (normS bps . fromIntegral . (`shiftR` (32 - bps')))
    . fromGet . runGetOrFail (many getInt32le)
  | otherwise = const $ Left $ "norm: unsupported bits-per-sample " ++ show bps
  where
    bps' = fromIntegral bps
    fromGet (Left  (_, _, e)) = Left $ "norm: " ++ e
    fromGet (Right (_, _, a)) = Right a

normU :: Word16 -> Integer -> Double
normU bps s = (fromIntegral s - 2 ^ (bps - 1)) / 2 ^ (bps - 1)

normS :: Word16 -> Integer -> Double
normS bps s = fromIntegral s / 2 ^ (bps - 1)

-- | denormalize PCM
denorm :: Word16 -> [Double] -> Either String ByteString
denorm bps
  | bps >= 1 && bps <= 8 = Right . runPut .
    foldMap (putWord8 . (`shiftL` (8 - bps')) . fromIntegral . denormU bps)
  | bps >  8 && bps <= 16 = Right . runPut .
    foldMap (putInt16le . (`shiftL` (16 - bps')) . fromIntegral . denormS bps)
  | bps > 16 && bps <= 24 = Right . runPut .
    foldMap (putInt24le . (`shiftL` (24 - bps')) . fromIntegral . denormS bps)
  | bps > 24 && bps <= 32 = Right . runPut .
    foldMap (putInt32le . (`shiftL` (32 - bps')) . fromIntegral . denormS bps)
  | otherwise = const $ Left $ "denorm: unsupported bits-per-sample " ++ show bps
  where
    bps' = fromIntegral bps

denormU :: Word16 -> Double -> Integer
denormU bps s = min (2 ^ bps - 1) $ round $ s * 2 ^ (bps - 1) + 2 ^ (bps - 1)

denormS :: Word16 -> Double -> Integer
denormS bps s = min (2 ^ (bps - 1) - 1) $ round $ s * 2 ^ (bps - 1)

putInt24le :: Int32 -> Put
putInt24le i32 = foldMap (putWord8 . fromIntegral) [i32, i32 `shiftR` 8, i32 `shiftR` 16]

getInt24le :: Get Int32
getInt24le = getWord8 >>= \a -> getWord8 >>= \b -> getWord8 >>= \c -> do
  let i32 = fromIntegral a .|. fromIntegral b `shiftL` 8 .|. fromIntegral c `shiftL` 16
  return $ i32 `shiftL` 8 `shiftR` 8
