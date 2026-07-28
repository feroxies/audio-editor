module Synth.Oscillator
  ( Oscillator(..)
  , Performer(..)
  , mix
  , perform
  ) where

import Music.Structure (Event(..), eventStart, eventDuration)
import Audio.Types (Signal, Seconds)
import Audio.Waveforms(silence)
import Data.List (sortBy)

class Performer p where
  perform :: p -> [Event] -> Signal

newtype Oscillator = Osc (Event -> Signal)

instance Performer Oscillator where
  perform (Osc render) events = mix $ map playGroup grouped
    where
      grouped = groupOverlapping $ sortEvents events
      playGroup evts = concatMap (\e -> let s = eventStart e; d = eventDuration e in silence (s - 0) ++ render e) evts

-- группировка по overlap
groupOverlapping :: [Event] -> [[Event]]
groupOverlapping = foldr insert []
  where
    insert e [] = [[e]]
    insert e (g:gs)
      | any (overlaps e) g = (e:g):gs
      | otherwise = g:insert e gs

overlaps :: Event -> Event -> Bool
overlaps e1 e2 = eventStart e1 < eventStart e2 + eventDuration e2
               && eventStart e2 < eventStart e1 + eventDuration e1

sortEvents :: [Event] -> [Event]
sortEvents = sortBy (\a b -> compare (eventStart a) (eventStart b))

-- микширование сигналов
mix :: [Signal] -> Signal
mix signals = (/ n) <$> foldl' addSignals [] signals
  where
    n :: Double
    n = fromIntegral $ length signals
    addSignals :: Signal -> Signal -> Signal
    addSignals xs [] = xs
    addSignals [] ys = ys
    addSignals (x:xs) (y:ys) = (x + y) : addSignals xs ys
