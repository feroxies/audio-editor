module Effects.Effects
  ( Effect
  , amplitudeProportionalShift
  , frequencyProportionalShift
  , amplitudeShift
  , frequencyShift
  , removeAmplitude
  , normalize
  , echo
  , distortion
  , removeByPredicate
  ) where

import Audio.Types (Signal, Seconds, samplingRate)
import Data.List (genericTake)
import qualified Data.Vector as V

type Effect = Signal -> Signal

-- пропорциональное изменение амплитуды
amplitudeProportionalShift :: Double -> Effect
amplitudeProportionalShift k = map (* k)

-- пропорциональное изменение частоты через ресемплинг
frequencyProportionalShift :: Double -> Effect
frequencyProportionalShift factor
  | factor <= 0 = const []
  | otherwise   = resample (1 / factor)

resample :: Double -> Signal -> Signal
resample rateFactor sig = go 0
  where
    lenF = fromIntegral (length sig)
    go t
      | t >= lenF - 1 = []
      | otherwise =
          let i = floor t
              frac = t - fromIntegral i
              s1 = sig !! i
              s2 = sig !! min (i+1) (length sig - 1)
          in s1 * (1-frac) + s2 * frac : go (t + rateFactor)

-- смещение амплитуды на фиксированное значение
amplitudeShift :: Double -> Effect
amplitudeShift v = map (+ v)

-- смещение частоты на фиксированное значение
frequencyShift :: Double -> Double -> Effect
frequencyShift baseFreq delta sig
  | baseFreq + delta <= 0 = sig
  | otherwise             = resample rateFactor sig
  where
    newFreq    = baseFreq + delta
    rateFactor = baseFreq / newFreq

-- нормализация громкости
normalize :: Effect
normalize [] = []
normalize s =
  let m = maximum $ map abs s
  in if m == 0 then s else map (/ m) s

-- удаление амплитуды по предикату
removeByPredicate :: Int -> Double -> Effect
removeByPredicate cond thr =
  case cond of
    0 -> removeAmplitude (>  thr)
    1 -> removeAmplitude (<  thr)
    2 -> removeAmplitude (== thr)
    _ -> id
    
removeAmplitude :: (Double -> Bool) -> Effect
removeAmplitude p = map (\x -> if p x then 0 else x)

-- эхо
echo :: Seconds -> Effect
echo delayTime input =
  let delaySamples = max 1 (round $ delayTime * samplingRate)
      len = length input
      delayed = replicate delaySamples 0 ++ input
      result = zipWith (+) (input ++ replicate delaySamples 0) delayed
  in result

-- дисторшн
distortion :: Double -> Effect
distortion t = map (\x -> max (-t) (min t x))