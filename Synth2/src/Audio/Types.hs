module Audio.Types where

type Sample = Double
type Signal = [Sample]
type Hz = Double
type Seconds = Double

samplingRate :: Double
samplingRate = 44100.0

samplesPerSecond :: Seconds -> Int
samplesPerSecond t = round (t * samplingRate)

samplesPerPeriod :: Hz -> Int
samplesPerPeriod hz = round (samplingRate / hz)