{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeSynonymInstances #-}

module Music.Pitch where

import Numeric.Natural (Natural)

type Hz = Double

class Pitchable a where
  toFrequency :: a -> Hz

instance Pitchable Hz where
  toFrequency = id

type Semitone = Integer

instance Pitchable Semitone where
  toFrequency s = 440 * (2 ** (fromInteger s / 12))

data ChromaticName = A | As | B | C | Cs | D | Ds | E | F | Fs | G | Gs
  deriving (Show, Eq)

data Chromatic = Chromatic ChromaticName Natural
  deriving (Show, Eq)

a, as, b, c, cs, d, ds, e, f, fs, g, gs :: Natural -> Chromatic
a = Chromatic A; as = Chromatic As; b = Chromatic B
c = Chromatic C; cs = Chromatic Cs; d = Chromatic D
ds = Chromatic Ds; e = Chromatic E; f = Chromatic F
fs = Chromatic Fs; g = Chromatic G; gs = Chromatic Gs

chromaticToSemitone :: Chromatic -> Semitone
chromaticToSemitone (Chromatic name oct) =
  (12 * (fromIntegral oct - 4)) + offset
  where
    offset = case name of
      C  -> -9; Cs -> -8; D  -> -7; Ds -> -6; E  -> -5
      F  -> -4; Fs -> -3; G  -> -2; Gs -> -1; A  -> 0
      As -> 1;  B  -> 2

instance Pitchable Chromatic where
  toFrequency = toFrequency . chromaticToSemitone

data Pitch = forall a. (Pitchable a, Show a) => Pitch a
deriving instance Show Pitch

instance Pitchable Pitch where
  toFrequency (Pitch p) = toFrequency p