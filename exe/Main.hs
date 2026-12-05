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
  (t,a,sr,p,bps,chs,f) <- customExecParser prefs' $
    info (parser <**> simpleVersioner (showVersion version) <**> helper)
    (progDesc "tone synthesizer")
  when (a < 0 || a > 100) $ fail $ "amp percent out of range: " ++ show a
  when (sr <= 0) $ fail $ "sample rate not positive: " ++ show sr
  when (p < 0 || p >= 2 * pi) $ fail $ "phase offset rads out of range: " ++ show p
  when (f < 0 || f >= fromIntegral sr / 2) $ fail $ "frequency out of range: " ++ show f
  let smpCnt = fromIntegral chs * round (fromIntegral sr * t) :: Integer
  when (smpCnt > fromIntegral (maxBound :: Word32)) $
    fail $ "sample count out of range: " ++ show smpCnt
  let sound = tone (fromIntegral sr) (a / 100) (p / (2 * pi)) f
  either fail BS.putStr $ encodeTone chs sr bps $ take (fromIntegral smpCnt) $
    replicate (fromIntegral chs) =<< sound

prefs' :: ParserPrefs
prefs' = prefs $ showHelpOnError <> showHelpOnEmpty

parser :: Parser (Double, Double, Word32, Double, Word16, Word16, Double)
parser = (,,,,,,)
  <$> option auto (short 't' <> long "time" <> metavar "DBL" <> value 1
      <> showDefault <> help "duration sec")
  <*> option auto (short 'a' <> long "amp" <> metavar "DBL" <> value 80
      <> showDefault <> help "amplitude percent")
  <*> option auto (short 's' <> long "samp" <> metavar "INT" <> value 44100
      <> showDefault <> help "sample rate")
  <*> option auto (short 'p' <> long "phase" <> metavar "DBL" <> value 0
      <> showDefault <> help "phase offset rads")
  <*> option auto (short 'b' <> long "bps" <> metavar "INT" <> value 16
      <> showDefault <> help "bits per sample")
  <*> option auto (short 'c' <> long "chs" <> metavar "INT" <> value 1
      <> showDefault <> help "channels")
  <*> argument auto (metavar "DBL" <> help "frequency Hz")

encodeTone :: Word16 -> Word32 -> Word16 -> [Double] -> Either String ByteString
encodeTone chs sr bps io = fmap runPut $ putRap <=< toRap $ Wav [Fmt f, Aud io]
  where
   f=Format{ccode=1,nchans=chs,sampRate=sr,avgBytesPerSec=fromIntegral chs*sr*fromIntegral l
    ,balign=chs*l,bitsPerSamp=bps,extraFmt=Nothing}
    where
      l=bps`div`8
