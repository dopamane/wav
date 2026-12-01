module Main (main) where

import Data.Binary.Put
import qualified Data.ByteString.Lazy as BS
import Data.Rap
import Data.Wav
import Test.Tasty
import Test.Tasty.HUnit

main :: IO ()
main = defaultMain $ testGroup "Data.Wav" [toWavTest, toRapTest]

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
  , Verse "data" $ BS.replicate 2 0xFF
  ]

basicWav :: Wav
basicWav = Wav [Fmt 1 1 44100 2 2 16 Nothing, Dat $ BS.replicate 2 0xFF]
