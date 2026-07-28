module Music.Notelength
  ( Notelength
  , whole, half, quarter, eighth, sixteenth
  , wn, hn, qn, en, sn
  , dotted, doubleDotted, tripleDotted
  , triplet, quintuplet
  , TempoInfo(..)
  , timePerNotelength
  ) where

import Data.Ratio (Ratio, (%), numerator, denominator)
import Numeric.Natural (Natural)

type Notelength = Ratio Natural

whole, half, quarter, eighth, sixteenth :: Notelength
whole      = 1 % 1
half       = 1 % 2
quarter    = 1 % 4
eighth     = 1 % 8
sixteenth  = 1 % 16

-- Short aliases for DSL
wn, hn, qn, en, sn :: Notelength
wn = whole
hn = half
qn = quarter
en = eighth
sn = sixteenth

dots :: Natural -> Notelength -> Notelength
dots n x = x + x * (1 % (2 ^ n))

dotted, doubleDotted, tripleDotted :: Notelength -> Notelength
dotted         = dots 1
doubleDotted   = dots 2
tripleDotted   = dots 3

tuplet :: Natural -> Notelength -> Notelength
tuplet n x = x * (2 % n)

triplet, quintuplet :: Notelength -> Notelength
triplet    = tuplet 3
quintuplet = tuplet 5

type BPM = Double

data TempoInfo = TempoInfo
  { beatsPerMinute    :: BPM
  , beatsPerWholeNote :: Double
  }

timePerBeat :: BPM -> Double
timePerBeat bpm = 60 / bpm

timePerNotelength :: TempoInfo -> Notelength -> Double
timePerNotelength (TempoInfo bpm bpw) nl =
  (bpw * toDouble nl) * timePerBeat bpm
  where
    toDouble r = fromInteger (toInteger (numerator r)) / fromInteger (toInteger (denominator r))