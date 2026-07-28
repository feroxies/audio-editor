{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Main where

import System.IO
import qualified Data.Map as Map
import Data.Char (toUpper, toLower)
import Data.List (isSuffixOf)

import Audio.Types
import IO.ReadWAV
import IO.WriteWAV
import IO.ParseMusic
import Edit.Edit
import Effects.Effects
import Music.Structure
import Music.Notelength
import Synth.Instruments
import Synth.Oscillator

------------------------------------------------------------
-- Константа пути

baseDir :: FilePath
baseDir =
  "D:\\university\\5_semester\\func_prog\\kurs\\Synth2\\resources\\"

------------------------------------------------------------
-- Состояние приложения

data AppState = AppState
  { files    :: Map.Map Int Signal   -- WAV + сгенерированные мелодии
  , segments :: Map.Map Int Signal   -- вырезанные сегменты
  , nextId   :: Int
  }

emptyState :: AppState
emptyState = AppState Map.empty Map.empty 0

------------------------------------------------------------
-- Main loop

main :: IO ()
main = loop emptyState

loop :: AppState -> IO ()
loop st = do
  putStrLn "\n===== Audio Processor ====="
  putStrLn "1. Загрузить WAV-файл"
  putStrLn "2. Сгенерировать мелодию из нотного файла"
  putStrLn "3. Вырезать сегмент из файла"
  putStrLn "4. Посмотреть файлы"
  putStrLn "5. Наложить эффект"
  putStrLn "6. Собрать файл из сегментов"
  putStrLn "7. Микшировать загруженные файлы"
  putStrLn "8. Сохранить файл"
  putStrLn "0. Выход"
  putStr "Выбор: "
  hFlush stdout

  getLine >>= \case
    "1" -> loadWav st >>= loop
    "2" -> generateMelody st >>= loop
    "3" -> cutSegmentMenu st >>= loop
    "4" -> showAll st >> loop st
    "5" -> applyEffectMenu st >>= loop
    "6" -> assembleSegments st >> loop st
    "7" -> mixFiles st >> loop st
    "8" -> saveAny st >> loop st
    "0" -> putStrLn "Выход."
    _   -> putStrLn "Некорректный ввод" >> loop st

------------------------------------------------------------
-- Проверка и нормализация имени WAV

invalidChars :: [Char]
invalidChars = "\\/:*?\"<>|"

reservedNames :: [String]
reservedNames =
  [ "CON","PRN","AUX","NUL" ] ++
  [ "COM" ++ show i | i <- [1..9] ] ++
  [ "LPT" ++ show i | i <- [1..9] ]

isValidFileName :: String -> Bool
isValidFileName name =
     not (null name)
  && not (any (`elem` invalidChars) name)
  && map toUpper (takeWhile (/='.') name) `notElem` reservedNames

normalizeWavName :: String -> Either String String
normalizeWavName name
  | not (isValidFileName name) =
      Left "Недопустимое имя файла"
  | ".wav" `isSuffixOf` map toLower name =
      Right name
  | '.' `elem` name =
      Left "Неверное расширение (ожидалось .wav)"
  | otherwise =
      Right (name ++ ".wav")

saveSignal :: Signal -> IO ()
saveSignal sig = do
  putStr "Имя WAV-файла: "
  hFlush stdout
  name <- getLine
  case normalizeWavName name of
    Left err -> putStrLn err
    Right good -> do
      writeWavMono (baseDir ++ good) sig
      putStrLn $ "Файл сохранён: " ++ good

------------------------------------------------------------
-- 1. Загрузка WAV

loadWav :: AppState -> IO AppState
loadWav st = do
  putStr "Имя WAV-файла: "
  hFlush stdout
  name <- getLine
  case normalizeWavName name of
    Left err -> putStrLn err >> return st
    Right good -> do
      sig <- readWavMono (baseDir ++ good)
      let i = nextId st
      putStrLn $ "Загружен файл с индексом " ++ show i
      return st { files = Map.insert i sig (files st)
                , nextId = i + 1 }

------------------------------------------------------------
-- 2. Генерация мелодии

generateMelody :: AppState -> IO AppState
generateMelody st = do
  putStr "Имя нотного файла (.txt): "
  hFlush stdout
  name <- getLine
  let path = baseDir ++ name
  parseScoreFile path >>= \case
    Nothing -> putStrLn "Ошибка парсинга" >> return st
    Just score -> do
      let events = toPerformance (TempoInfo 120 4) score
          sig    = perform piano events
          i      = nextId st
      putStrLn $ "Мелодия сохранена с индексом " ++ show i
      return st { files = Map.insert i sig (files st)
                , nextId = i + 1 }

------------------------------------------------------------
-- 3. Вырезка сегмента

cutSegmentMenu :: AppState -> IO AppState
cutSegmentMenu st = do
  showFilesOnly st
  putStr "Индекс файла: "
  hFlush stdout
  idx <- readLn
  case Map.lookup idx (files st) of
    Nothing -> putStrLn "Файл не найден" >> return st
    Just sig -> do
      putStr "Начало (сек): "
      hFlush stdout
      s <- readLn
      putStr "Конец (сек): "
      hFlush stdout
      e <- readLn
      let seg = cutSegment s e sig
          i   = nextId st
      putStrLn $ "Сегмент сохранён с индексом " ++ show i
      return st { segments = Map.insert i seg (segments st)
                , nextId = i + 1 }

------------------------------------------------------------
-- 4. Просмотр файлов

showAll :: AppState -> IO ()
showAll st = do
  putStrLn "\n--- Файлы ---"
  showMap (files st)
  putStrLn "\n--- Сегменты ---"
  showMap (segments st)

showFilesOnly :: AppState -> IO ()
showFilesOnly st = showMap (files st)

showMap :: Map.Map Int Signal -> IO ()
showMap mp =
  mapM_ (\(i,s) ->
    putStrLn $ show i ++ " | " ++ show (length s) ++ " samples")
    (Map.toList mp)

------------------------------------------------------------
-- 5. Эффекты

applyEffectMenu :: AppState -> IO AppState
applyEffectMenu st = do
  putStrLn "Применить эффект к:"
  putStrLn "1. Файлу"
  putStrLn "2. Сегменту"
  getLine >>= \case
    "1" -> applyTo files (\m s -> s { files = m }) st
    "2" -> applyTo segments (\m s -> s { segments = m }) st
    _   -> putStrLn "Ошибка" >> return st

applyTo
  :: (AppState -> Map.Map Int Signal)
  -> (Map.Map Int Signal -> AppState -> AppState)
  -> AppState
  -> IO AppState
applyTo getMap setMap st = do
  let mp = getMap st
  showMap mp
  putStr "Индекс: "
  hFlush stdout
  idx <- readLn
  case Map.lookup idx mp of
    Nothing -> putStrLn "Не найдено" >> return st
    Just sig -> do
      eff <- effectMenu
      return $ setMap (Map.insert idx (eff sig) mp) st

effectMenu :: IO Effect
effectMenu = do
  putStrLn "Эффект:"
  putStrLn "0. Амплитуда (пропорционально)"
  putStrLn "1. Частота (пропорционально)"
  putStrLn "2. Амплитуда (сдвиг)"
  putStrLn "3. Частота (сдвиг)"
  putStrLn "4. Удаление по порогу"
  putStrLn "5. Нормализация"
  putStrLn "6. Эхо"
  putStrLn "7. Дисторшн"
  getLine >>= \case
    "0" -> coeff amplitudeProportionalShift
    "1" -> coeff frequencyProportionalShift
    "2" -> coeff amplitudeShift
    "3" -> coeff (frequencyShift 440)
    "4" -> do
      putStr "cond (0 >,1 <,2 =): "
      hFlush stdout
      c <- readLn
      putStr "порог: "
      hFlush stdout
      t <- readLn
      return $ removeByPredicate c t
    "5" -> return normalize
    "6" -> do
      putStr "задержка (сек): "
      hFlush stdout
      d <- readLn
      return $ echo d
    "7" -> do
      putStr "threshold: "
      hFlush stdout
      t <- readLn
      return $ distortion t
    _   -> return id

coeff :: (Double -> Effect) -> IO Effect
coeff f = do
  putStr "Значение: "
  hFlush stdout
  f <$> readLn

------------------------------------------------------------
-- 6. Сборка сегментов

assembleSegments :: AppState -> IO ()
assembleSegments st =
  saveSignal (assembleTrack (Map.elems (segments st)))

------------------------------------------------------------
-- 7. Микширование файлов

mixFiles :: AppState -> IO ()
mixFiles st =
  saveSignal (mix (Map.elems (files st)))

------------------------------------------------------------
-- 8. Сохранение любого объекта

saveAny :: AppState -> IO ()
saveAny st = do
  putStrLn "1. Файл"
  putStrLn "2. Сегмент"
  getLine >>= \case
    "1" -> saveFrom (files st)
    "2" -> saveFrom (segments st)
    _   -> putStrLn "Ошибка"

saveFrom :: Map.Map Int Signal -> IO ()
saveFrom mp = do
  showMap mp
  putStr "Индекс: "
  hFlush stdout
  idx <- readLn
  case Map.lookup idx mp of
    Nothing  -> putStrLn "Не найдено"
    Just sig -> saveSignal sig
