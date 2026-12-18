module Main (play, main, sandstorm, megalovania) where

import qualified Data.ByteString.Lazy as B
import qualified Data.ByteString.Builder as B hiding (writeFile)
import Data.Foldable
import System.Process
import Text.Printf
import Data.List
import Data.Char

type Seconds   = Float
type Samples   = Float
type Hz        = Float
type Pulse     = Float
type Semitones = Float
type Beats     = Float

outputFilePath :: FilePath
outputFilePath = "output.bin"

volume :: Float
volume = 0.5

sampleRate :: Samples
sampleRate = 48000.0

pitchStandard :: Hz
pitchStandard = 440.0

bpm :: Beats
bpm = 120.0

beatDuration :: Seconds
beatDuration = 60.0 / bpm

f :: Semitones -> Hz
f n = pitchStandard * (2 ** (1.0 / 12.0)) ** n

note :: Semitones -> Beats -> [Pulse]
note n beats = freq (f n) (beats * beatDuration)

freq :: Hz -> Seconds -> [Pulse]
freq hz duration = map (* volume) $ zipWith3 (\x y z -> x * y * z) release attack output
    where
      step = (hz * 2 * pi) / sampleRate

      attack :: [Pulse]
      attack = map (min 1.0) [0.0, 0.001 ..]

      release :: [Pulse]
      release = reverse $ take (length output) attack

      output :: [Pulse]
      output = map sin $ map (* step) [0.0 .. sampleRate * duration]


sandstorm :: [Pulse]
sandstorm = concat
    [ note 0 0.25
    , note 0 0.25
    , note 0 0.25
    , note 0 0.25
    , note 0 0.5
    , note 0 0.25
    , note 0 0.25
    , note 0 0.25
    , note 0 0.25
    , note 0 0.25
    , note 0 0.25
    , note 0 0.5
    , note 5 0.25
    , note 5 0.25
    , note 5 0.25
    , note 5 0.25
    , note 5 0.25
    , note 5 0.25
    , note 5 0.5
    , note 3 0.25
    , note 3 0.25
    , note 3 0.25
    , note 3 0.25
    , note 3 0.25
    , note 3 0.25
    , note 3 0.5
    , note (-2) 0.5
    , note 0 0.25
    , note 0 0.25
    , note 0 0.25
    , note 0 0.25
    , note 0 0.5
    ]

megalovania :: [Pulse]
megalovania = concat
            [ note 0 0.25
            , note 0 0.25
            , note 12 0.5
            , note 7 (0.5 + 0.25)
            , note 6 0.5
            , note 5 0.5
            , note 3 0.5
            , note 0 0.25
            , note 3 0.25
            , note 5 0.25
            ]

save :: [Pulse] -> FilePath -> IO ()
save s filePath = B.writeFile filePath $ B.toLazyByteString $ fold $ map B.floatLE s

play :: [Pulse] -> IO ()
play s = do
  save s outputFilePath
  _ <- runCommand $ printf "ffplay -autoexit -showmode 1 -f f32le -ar %f %s" sampleRate outputFilePath
  return ()

main :: IO ()
main = do
  putStrLn "What song?"
  putStrLn "A) Sandstorm"
  putStrLn "B) Megalovania"
  ans <- getLine
  case map toLower ans of
    "a" -> play sandstorm
    "b" -> play megalovania
    _   -> do
            putStrLn "invalid choice"
            main
