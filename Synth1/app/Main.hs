{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeSynonymInstances #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE NamedFieldPuns #-}

module Main where

import Data.Array.Unboxed (listArray)
import Data.Audio hiding (Sample, sampleRate)
import qualified Data.Audio as Audio
import qualified Codec.Wav as Wav
import Data.Int (Int16)
import Data.List (foldl', sortBy, concatMap)
import Data.Ratio ((%), denominator, numerator)
import Numeric.Natural (Natural)
import System.IO (putStrLn)
import Data.Ratio (Ratio, (%), numerator, denominator)

-- ========== Глава 10: Моделирование звука ==========

-- Типы для работы со звуком
type Sample = Double
type Signal = [Sample]
type Hz = Double
type Seconds = Double

-- Параметры для сэмплирования
samplingRate :: Double
samplingRate = 44100.0

-- Вспомогательные функции
samplesPerPeriod :: Hz -> Int
samplesPerPeriod hz = round $ samplingRate / hz

samplesPerSecond :: Seconds -> Int
samplesPerSecond duration = round $ duration * samplingRate

-- Тип для волновой формы
type Wave = Double -> Sample

-- Реализация волновых форм
sin :: Wave
sin t = Prelude.sin $ 2 * pi * t

sqw :: Wave
sqw t
  | t <= 0.5 = -1
  | otherwise = 1

saw :: Wave
saw t
  | t < 0 = -1
  | t > 1 = 1
  | otherwise = (2 * t) - 1

tri :: Wave
tri t
  | t < 0 = -1
  | t > 1 = -1
  | t < 0.5 = 4 * t - 1
  | otherwise = -4 * t + 3

-- Функции для генерации сигналов
silence :: Seconds -> Signal
silence t = replicate (samplesPerSecond t) 0

tone :: Wave -> Hz -> Seconds -> Signal
tone wave freq t = map wave periodValues
  where
    numSamples = samplesPerPeriod freq
    periodValues = map (\x -> fromIntegral (x `mod` numSamples) / fromIntegral numSamples) [0.. samplesPerSecond t - 1]

-- Тип для ADSR-огибающей
data ADSR = ADSR
  { attack :: Seconds
  , decay :: Seconds
  , sustain :: Double
  , release :: Seconds
  } deriving (Show)

-- Применение ADSR-огибающей к сигналу
adsr :: ADSR -> Signal -> Signal
adsr (ADSR a d s r) signal = zipWith3 (\adsCurve rCurve sample -> adsCurve * rCurve * sample) (att ++ dec ++ sus) rel signal
  where
    attackSamples = fromIntegral $ samplesPerSecond a
    decaySamples = fromIntegral $ samplesPerSecond d
    releaseSamples = fromIntegral $ samplesPerSecond r
    att = map (/ attackSamples) [0.0 .. attackSamples] -- Линейный подъем
    dec = reverse $ map (\x -> ((x / decaySamples) * (1 - s)) + s) [0.0 .. decaySamples - 1] -- Линейное падение до sustain
    sus = repeat s -- Бесконечный sustain
    rel = reverse $ take (length signal) (map (/ releaseSamples) [0.0 .. releaseSamples] ++ repeat 1.0) -- Линейное падение до 0

-- Осциллятор
newtype Oscillator = Osc { playEvent :: Event -> Signal }

osc :: Wave -> ADSR -> Oscillator
osc wave adsrParams = Osc oscf
  where
    oscf (Silence _ t) = silence t
    oscf (Tone f _ t) = adsr adsrParams $ tone wave f t

-- ========== Глава 11: Моделирование композиции ==========

-- Тип для события (нота или пауза)
data Event
  = Tone { freq :: Hz, start :: Seconds, duration :: Seconds }
  | Silence { start :: Seconds, duration :: Seconds }
  deriving (Show)

-- Вспомогательные функции для Event
isTone :: Event -> Bool
isTone Tone{} = True
isTone _ = False

isSilence :: Event -> Bool
isSilence Silence{} = True
isSilence _ = False

eventEnd :: Event -> Seconds
eventEnd e = eventStart e + eventDuration e

-- Поле start и duration общие для обоих конструкторов, поэтому можно определить их явно
eventStart :: Event -> Seconds
eventStart (Tone _ s _) = s
eventStart (Silence s _) = s

eventDuration :: Event -> Seconds
eventDuration (Tone _ _ d) = d
eventDuration (Silence _ d) = d

-- Тип для высоты звука (экзистенциальный тип)
data Pitch = forall a. (Pitchable a, Show a) => Pitch a
deriving instance Show Pitch

class Pitchable a where
  toFrequency :: a -> Hz

instance Pitchable Pitch where
  toFrequency (Pitch p) = toFrequency p

instance Pitchable Hz where
  toFrequency = id

-- Тип для полутонов
type Semitone = Integer

instance Pitchable Semitone where
  toFrequency semitone = 440 * (2.0 ** (fromInteger semitone / 12))

-- Тип для хроматических нот
data ChromaticName = A | As | B | C | Cs | D | Ds | E | F | Fs | G | Gs
  deriving (Show, Eq)

data Chromatic = Chromatic ChromaticName Natural
  deriving (Show, Eq)

-- Конструкторы для удобства
a, as, b, c, cs, d, ds, e, f, fs, g, gs :: Natural -> Chromatic
a = Chromatic A
as = Chromatic As
b = Chromatic B
c = Chromatic C
cs = Chromatic Cs
d = Chromatic D
ds = Chromatic Ds
e = Chromatic E
f = Chromatic F
fs = Chromatic Fs
g = Chromatic G
gs = Chromatic Gs

-- Конвертация хроматической ноты в полутон
chromaticToSemitone :: Chromatic -> Semitone
chromaticToSemitone (Chromatic name oct) = (12 * (fromIntegral oct - 4)) + noteOffset name
  where
    noteOffset C = -9
    noteOffset Cs = -8
    noteOffset D = -7
    noteOffset Ds = -6
    noteOffset E = -5
    noteOffset F = -4
    noteOffset Fs = -3
    noteOffset G = -2
    noteOffset Gs = -1
    noteOffset A = 0
    noteOffset As = 1
    noteOffset B = 2

-- Инстанс Pitchable для Chromatic
instance Pitchable Chromatic where
  toFrequency = toFrequency . chromaticToSemitone

-- Тип для длительности ноты
type Notelength = Ratio Natural

whole :: Notelength
whole = 1 % 1

half :: Notelength
half = 1 % 2

quarter :: Notelength
quarter = 1 % 4

eighth :: Notelength
eighth = 1 % 8

sixteenth :: Notelength
sixteenth = 1 % 16

-- Модификаторы длительности
dots :: Natural -> Notelength -> Notelength
dots n x = x + x * (1 % (2 ^ n))

dotted :: Notelength -> Notelength
dotted = dots 1

doubleDotted :: Notelength -> Notelength
doubleDotted = dots 2

tripleDotted :: Notelength -> Notelength
tripleDotted = dots 3

tuplet :: Natural -> Notelength -> Notelength
tuplet n x = x * (2 % n)

triplet :: Notelength -> Notelength
triplet = tuplet 3

quintuplet :: Notelength -> Notelength
quintuplet = tuplet 5

-- Тип для информации о темпе
type BPM = Double

data TempoInfo = TempoInfo
  { beatsPerMinute :: BPM
  , beatsPerWholeNote :: Double
  } deriving (Show)

-- Конвертация длительности ноты в секунды
timePerBeat :: BPM -> Seconds
timePerBeat bpm = 60.0 / bpm

timePerNotelength :: TempoInfo -> Notelength -> Seconds
timePerNotelength (TempoInfo beatsPerMinute beatsPerWholeNote) noteLength =
  let beatsForNoteLength = beatsPerWholeNote * toDouble noteLength
      secondsPerBeat = timePerBeat beatsPerMinute
  in beatsForNoteLength * secondsPerBeat
  where
    toDouble :: Ratio Natural -> Double
    toDouble r = (fromIntegral . toInteger $ numerator r) / (fromIntegral . toInteger $ denominator r)

-- Тип для структуры нот
data NoteStructure
  = Note Notelength Pitch
  | Pause Notelength
  | Sequence [NoteStructure]
  | Group [NoteStructure]
  deriving (Show)

-- Преобразование структуры в список событий
structureToPerformance :: TempoInfo -> Seconds -> NoteStructure -> (Seconds, [Event])
structureToPerformance tempoInfo currentTime structure = case structure of
  Note length pitch ->
    let freq = toFrequency pitch
        dur  = timePerNotelength tempoInfo length
        ev   = Tone { freq, start = currentTime, duration = dur }
    in (currentTime + dur, [ev])

  Pause length ->
    let dur = timePerNotelength tempoInfo length
        ev  = Silence { start = currentTime, duration = dur }
    in (currentTime + dur, [ev])

  Group structs ->
    foldl' (\(maxEnd, acc) struct -> 
      let (end', evs) = structureToPerformance tempoInfo currentTime struct
      in (max maxEnd end', acc ++ evs)) (currentTime, []) structs

  Sequence structs ->
    foldl' (\(currTime, acc) struct ->
      let (nextTime, evs) = structureToPerformance tempoInfo currTime struct
      in (nextTime, acc ++ evs)) (currentTime, []) structs

-- Обертка для упрощения использования
toPerformance :: TempoInfo -> NoteStructure -> [Event]
toPerformance tempoInfo = sortBy (\x y -> compare (eventStart x) (eventStart y)) . snd . structureToPerformance tempoInfo 0

-- ========== Глава 11: Воспроизведение ==========

-- Класс для исполнителей
class Performer p where
  play :: p -> [Event] -> Signal

-- Инстанс для осциллятора
instance Performer Oscillator where
  play (Osc oscf) perf = mix $ fmap (playEvents 0) eventGroups
    where
      eventGroups :: [[Event]]
      eventGroups = foldr insertGroup [] perf
        where
          insertGroup x [] = [[x]]
          insertGroup x (es:ess)
            | or [x `overlaps` e | e <- es] = es : insertGroup x ess
            | otherwise = (x:es) : ess

      playEvents :: Seconds -> [Event] -> Signal
      playEvents _ [] = []
      playEvents curTime (event:xs)
        | curTime < ts = concat [silence (ts - curTime), oscf event, playEvents te xs]
        | curTime == ts = oscf event ++ playEvents te xs
        | otherwise = error "Event occurs in the past!"
        where
          ts = eventStart event
          te = eventEnd event

-- Функция для проверки перекрытия событий
overlaps :: Event -> Event -> Bool
overlaps e1 e2 = eventStart e1 `between` (eventStart e2, eventEnd e2) || eventStart e2 `between` (eventStart e1, eventEnd e1)
  where
    between x (a, b) = x >= a && x <= b

-- Функция для смешивания сигналов
mix :: [Signal] -> Signal
mix signals = (/ n) <$> foldl' addSignals [] signals
  where
    n :: Double
    n = fromIntegral $ length signals
    addSignals :: Signal -> Signal -> Signal
    addSignals xs [] = xs
    addSignals [] ys = ys
    addSignals (x:xs) (y:ys) = (x + y) : addSignals xs ys

-- ========== Вывод в WAV-файл ==========

-- Конвертация сигнала в формат, понятный HCodecs
signalToSampleData :: Signal -> SampleData Int16
signalToSampleData signal = listArray (0, n) $ map fromSample signal
  where
    n = length signal - 1

-- Функция для ограничения амплитуды
limit :: Signal -> Signal
limit = map (min threshold . max (-threshold))
  where
    threshold = 0.9

-- Запись сигнала в WAV-файл
writeWav :: FilePath -> Signal -> IO ()
writeWav filePath signal = do
  putStrLn $ "Writing " ++ show (length signal) ++ " samples to " ++ filePath
  let sampleData = signalToSampleData $ limit signal
  let audio = Audio
        { Audio.sampleRate = round samplingRate
        , channelNumber = 1
        , sampleData = sampleData
        }
  Wav.exportFile filePath audio

-- ========== Пример использования ==========

main :: IO ()
main = do
  -- Создание простой мелодии
  let melody = Sequence
        [ Note whole (Pitch $ c 4)
        , Note half (Pitch $ e 4)
        , Note quarter (Pitch $ g 4)
        , Note eighth (Pitch $ f 4)
        ]

  -- Настройка темпа (120 BPM, 4 доли в целой ноте)
  let tempo = TempoInfo 120 4

  -- Преобразование в события
  let events = toPerformance tempo melody

  -- Создание осциллятора (например, пианино)
  let piano = osc saw $ ADSR 0.01 0.6 0.3 0.2

  -- Генерация сигнала
  let signal = play piano events

  -- Запись в файл
  writeWav "melody.wav" signal
  putStrLn "Melody generated successfully!"
