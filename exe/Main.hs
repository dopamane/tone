module Main (main) where

import Control.Monad
import Data.Binary.Put
import Data.ByteString.Lazy (ByteString)
import qualified Data.ByteString.Lazy as BS
import Data.Rap
import Data.Version
import Data.Wav
import Data.Word
import Options.Applicative
import Paths_tone
import Sound.Tone

main :: IO ()
main = do
  (t, a, sr, p, f) <- customExecParser prefs' $
    info (parser <**> simpleVersioner (showVersion version) <**> helper)
    (progDesc "tone synthesizer")
  when (a < 0 || a > 100) $ fail $ "amp percent out of range: " ++ show a
  when (sr <= 0) $ fail $ "sample rate not positive: " ++ show sr
  when (p < 0 || p >= 2 * pi) $ fail $ "phase offset rads out of range: " ++ show p
  when (f < 0 || f >= fromIntegral sr / 2) $ fail $ "frequency out of range: " ++ show f
  let smpCnt = round (fromIntegral sr * t) :: Integer
  when (smpCnt > fromIntegral (maxBound :: Word32)) $
    fail $ "sample count out of range: " ++ show smpCnt
  let sound = tone (fromIntegral sr) (a / 100) (p / (2 * pi)) f
  either fail BS.putStr $ encodeTone sr $ take (fromIntegral smpCnt) sound

prefs' :: ParserPrefs
prefs' = prefs $ showHelpOnError <> showHelpOnEmpty

parser :: Parser (Double, Double, Word32, Double, Double)
parser = (,,,,)
  <$> option auto (short 't' <> long "time" <> metavar "DBL" <> value 1
      <> showDefault <> help "duration sec")
  <*> option auto (short 'a' <> long "amp" <> metavar "DBL" <> value 80
      <> showDefault <> help "amplitude percent")
  <*> option auto (short 's' <> long "samp" <> metavar "INT" <> value 44100
      <> showDefault <> help "sample rate")
  <*> option auto (short 'p' <> long "phase" <> metavar "DBL" <> value 0
      <> showDefault <> help "phase offset rads")
  <*> argument auto (metavar "DBL" <> help "frequency Hz")

encodeTone :: Word32 -> Tone -> Either String ByteString
encodeTone sr t = fmap runPut $ putRap =<< toRap (wav sr t)

wav :: Word32 -> Tone -> Wav
wav sr t = Wav [Fmt f, Aud t]
  where
   f=Format{ccode=1,nchans=1,sampRate=sr,avgBytesPerSec=sr*2,balign=2
    ,bitsPerSamp=16,extraFmt=Nothing}
