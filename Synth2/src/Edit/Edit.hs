module Edit.Edit
  ( cutSegment, assembleTrack
  ) where

import Audio.Types (Signal, Seconds)
import Effects.Effects (Effect)

-- Вырезать сегмент
cutSegment :: Seconds -> Seconds -> Signal -> Signal
cutSegment s e sig = take (endIdx - startIdx) $ drop startIdx sig
  where
    startIdx = round $ s * 44100
    endIdx   = round $ e * 44100

-- Собрать трек из сегментов
assembleTrack :: [Signal] -> Signal
assembleTrack = concat

