{-# LANGUAGE BinaryLiterals #-}
{-# LANGUAGE NumericUnderscores #-}
module Main (main) where

import Data.Binary.Put
import qualified Data.ByteString.Lazy as BS
import Data.Rap
import Data.Wav
import Test.Tasty
import Test.Tasty.HUnit

main :: IO ()
main = defaultMain $ testGroup "Data.Wav" [toWavTest, toRapTest, denormTest]

toWavTest :: TestTree
toWavTest = testCaseSteps "toWav" $ \step -> do
  step "basic"
  toWav basicRap @?= Right basicWav

toRapTest :: TestTree
toRapTest = testCaseSteps "toRap" $ \step -> do
  step "basic"
  toRap basicWav @?= Right basicRap

basicRap :: Rap
basicRap = Stanza "RIFF" "WAVE"
  [ Verse "fmt " $ runPut $ do
      putWord16le 1 -- PCM
      putWord16le 1 -- MONO
      putWord32le 44100 -- sample rate
      putWord32le 2 -- bytes per second
      putWord16le 2 -- block align
      putWord16le 16 -- bits per sample
  , Verse "data" $ BS.pack [0x00, 0x00, 0x00, 0x00]
  ]

basicWav :: Wav
basicWav = Wav [Fmt $ Format 1 1 44100 2 2 16 Nothing, Aud [0, 0]]

denormTest :: TestTree
denormTest = testCaseSteps "denorm" $ \step -> do
  step "8-bit"
  BS.unpack <$> denorm 8 [-1] @?= Right [0x00]
  BS.unpack <$> denorm 8 [0]  @?= Right [128]
  BS.unpack <$> denorm 8 [1]  @?= Right [0xFF]
  step "16-bit"
  denorm 16 [-1] @?= Right (runPut $ putInt16le minBound)
  denorm 16 [0]  @?= Right (runPut $ putInt16le 0)
  denorm 16 [1]  @?= Right (runPut $ putInt16le maxBound)
