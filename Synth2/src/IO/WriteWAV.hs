module IO.WriteWAV (writeWavMono) where

import qualified Data.ByteString.Lazy as BL
import Data.Int (Int16)
import Data.Word (Word8)
import Data.Bits ((.&.), shiftR)
import Audio.Types (Signal, Sample)

limit :: Sample -> Sample
limit x = max (-0.99) (min 0.99 x)

-- конвертируем Int16 в два байта
toBytes :: Int16 -> [Word8]
toBytes x = [fromIntegral (x .&. 0xFF), fromIntegral ((x `shiftR` 8) .&. 0xFF)]

writeWavMono :: FilePath -> Signal -> IO ()
writeWavMono path sig = do
    let clipped     = map limit sig
        ints        = map (\x -> round (x * 32767)) clipped :: [Int16]
        sampleBytes = BL.pack (concatMap toBytes ints)
        header      = makeHeader (length ints)
    BL.writeFile path (header <> sampleBytes)

makeHeader :: Int -> BL.ByteString
makeHeader nSamples =
    let byteRate      = 44100 * 2
        subChunk2Size = nSamples * 2
        chunkSize     = 36 + subChunk2Size
    in BL.pack $
       map (fromIntegral . fromEnum) "RIFF" ++
       intToBytesLE chunkSize ++
       map (fromIntegral . fromEnum) "WAVEfmt " ++
       intToBytesLE 16 ++  
       [1,0] ++ [1,0] ++  
       intToBytesLE 44100 ++
       intToBytesLE byteRate ++
       [2,0,16,0] ++   
       map (fromIntegral . fromEnum) "data" ++
       intToBytesLE subChunk2Size

intToBytesLE :: Int -> [Word8]
intToBytesLE x = map (\shift -> fromIntegral ((x `shiftR` shift) .&. 0xFF)) [0,8,16,24]
