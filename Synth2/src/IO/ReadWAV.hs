module IO.ReadWAV (readWavMono) where

import qualified Data.ByteString.Lazy as BL
import Data.Int (Int16)
import Data.Bits (shiftL, (.|.))
import Audio.Types (Signal, Sample)

-- читаем WAV (только PCM 16-bit)
readWavMono :: FilePath -> IO Signal
readWavMono path = do
    bytes <- BL.readFile path
    let numChannels = parseNumChannels bytes
        dataBytes   = BL.drop 44 bytes
        samples     = parseSamples numChannels dataBytes
    return samples

-- парсим количество каналов (байты 22-23 в заголовке)
parseNumChannels :: BL.ByteString -> Int
parseNumChannels bs = fromIntegral $ BL.index bs 22 + (BL.index bs 23 `shiftL` 8)

-- парсим сэмплы с учётом количества каналов
parseSamples :: Int -> BL.ByteString -> Signal
parseSamples 1 bs = map toSample $ chunks2 bs
parseSamples 2 bs = map toSample $ stereoToMono $ pairs2 bs
parseSamples n _  = error $ "Unsupported number of channels: " ++ show n

-- конвертируем байты в Int16
toSample :: Int16 -> Sample
toSample x = fromIntegral x / 32767

-- разбиваем моно на сэмплы
chunks2 :: BL.ByteString -> [Int16]
chunks2 bs
    | BL.null bs = []
    | otherwise =
        let lo = fromIntegral (BL.index bs 0)
            hi = fromIntegral (BL.index bs 1)
            sample = (hi `shiftL` 8) .|. lo
        in sample : chunks2 (BL.drop 2 bs)

-- для стерео: разбиваем на пары (L,R)
pairs2 :: BL.ByteString -> [(Int16, Int16)]
pairs2 bs
    | BL.null bs = []
    | BL.length bs < 4 = error "Corrupted stereo WAV"
    | otherwise =
        let l = (fromIntegral (BL.index bs 1) `shiftL` 8) .|. fromIntegral (BL.index bs 0)
            r = (fromIntegral (BL.index bs 3) `shiftL` 8) .|. fromIntegral (BL.index bs 2)
        in (l,r) : pairs2 (BL.drop 4 bs)

-- усредняем стерео в моно
stereoToMono :: [(Int16, Int16)] -> [Int16]
stereoToMono = map (\(l,r) -> (l + r) `div` 2)
