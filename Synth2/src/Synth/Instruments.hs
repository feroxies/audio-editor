module Synth.Instruments where

import Synth.Oscillator
import Audio.Waveforms
import Audio.Envelope
import Music.Structure

piano :: Oscillator
piano = Osc playEvent
  where
    adsrParams = ADSR 0.01 0.6 0.3 0.2
    playEvent (Silence _ d) = silence d
    playEvent (Tone f _ d)   = applyADSR adsrParams (tone saw f d)
