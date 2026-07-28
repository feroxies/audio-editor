module Audio.Envelope (ADSR(..), applyADSR) where

import Audio.Types

data ADSR = ADSR
  { attack  :: Seconds
  , decay   :: Seconds
  , sustain :: Double
  , release :: Seconds
  }

applyADSR :: ADSR -> Signal -> Signal
applyADSR (ADSR a d s r) sig = zipWith3 (\x y z -> x * y * z) adsCurve releaseCurve sig
  where
    n = length sig
    attackN   = samplesPerSecond a
    decayN    = samplesPerSecond d
    releaseN  = samplesPerSecond r

    att = map (/ fromIntegral attackN) [0 .. fromIntegral attackN]
    dec = reverse $ map (\i -> (fromIntegral i / fromIntegral decayN) * (1 - s) + s)
                       [0 .. fromIntegral decayN - 1]
    sus = repeat s
    adsCurve = take n (att ++ dec ++ sus)

    rel = reverse $ take n (map (/ fromIntegral releaseN) [0 .. fromIntegral releaseN] ++ repeat 1)
    releaseCurve = rel