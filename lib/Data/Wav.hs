module Data.Wav (Wav, Chunk(..)) where

import Data.ByteString.Lazy (ByteString)
import Data.Rap
import Data.Word

type Wav = [Chunk]

data Chunk
  = Fmt
      Word16 -- ^ compression code
      Word16 -- ^ number of channels
      Word32 -- ^ sample rate
      Word32 -- ^ avg bytes per sec
      Word16 -- ^ block align
      (Maybe (Word16, ByteString)) -- ^ extra format bytes
  | Dat ByteString
  | Rap Rap
  deriving (Eq, Read, Show)
