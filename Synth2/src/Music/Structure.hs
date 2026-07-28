{-# LANGUAGE NoFieldSelectors #-}

module Music.Structure where

import Music.Pitch
import Music.Notelength
import Audio.Types (Seconds)

data Event
  = Tone { freq :: Hz, start :: Seconds, duration :: Seconds }
  | Silence { start :: Seconds, duration :: Seconds }
  deriving (Show, Eq)

eventStart :: Event -> Seconds
eventStart (Tone _ s _) = s
eventStart (Silence s _) = s

eventDuration :: Event -> Seconds
eventDuration (Tone _ _ d) = d
eventDuration (Silence _ d) = d

eventEnd :: Event -> Seconds
eventEnd e = eventStart e + eventDuration e

data NoteStructure
  = Note Notelength Pitch
  | Pause Notelength
  | Sequence [NoteStructure]
  | Group [NoteStructure]
  deriving (Show)

{-# LANGUAGE NamedFieldPuns #-}

toPerformance :: TempoInfo -> NoteStructure -> [Event]
toPerformance ti = snd . go 0
  where
    go :: Seconds -> NoteStructure -> (Seconds, [Event])
    go t0 (Note nl p) =
      let d = timePerNotelength ti nl
          f = toFrequency p
      in (t0 + d, [Tone {freq = f, start = t0, duration = d}])
    go t0 (Pause nl) =
      let d = timePerNotelength ti nl
      in (t0 + d, [Silence {start = t0, duration = d}])
    go t0 (Group ns) =
      let results = map (go t0) ns
          events = concatMap snd results
          maxEnd = maximum (t0 : map fst results)
      in (maxEnd, events)
    go t0 (Sequence []) = (t0, [])
    go t0 (Sequence (n:ns)) =
      let (t1, es1) = go t0 n
          (t2, es2) = go t1 (Sequence ns)
      in (t2, es1 ++ es2)