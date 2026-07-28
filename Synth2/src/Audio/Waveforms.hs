module Audio.Waveforms (Wave, sinWave, sqw, saw, tri, tone, silence) where

import Audio.Types

type Wave = Double -> Sample

sinWave :: Wave
sinWave t = Prelude.sin (2 * pi * t)

sqw :: Wave
sqw t | t <= 0.5 = -1
      | otherwise = 1

saw :: Wave
saw t | t < 0 = -1
      | t > 1 = 1
      | otherwise = 2 * t - 1

tri :: Wave
tri t | t < 0 = -1
      | t > 1 = -1
      | t < 0.5 = 4 * t - 1
      | otherwise = -4 * t + 3

tone :: Wave -> Hz -> Seconds -> Signal
tone wave freq dur = map wave $ take (samplesPerSecond dur) periodCycle
  where
    n = samplesPerPeriod freq
    period = take n $ map (\x -> fromIntegral x / fromIntegral n) [0..]
    periodCycle = cycle period

silence :: Seconds -> Signal
silence t = replicate (samplesPerSecond t) 0