{-# LANGUAGE BlockArguments, LambdaCase, ViewPatterns, BangPatterns, TupleSections #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE UndecidableInstances #-}
module Main where

import Clash.Prelude
import Protocols.Internal (simulateCSE)
import Data.Word
import Morse
import Data.Foldable
import Control.Monad
import Control.Arrow.Transformer.Automaton
import Control.Monad.Trans.Maybe
import Control.Monad.IO.Class

import Protocols
import qualified Protocols.Df as Df

import qualified SDL
import qualified Data.Vector.Storable.Mutable as MV
import Data.Int
import Data.IORef
import Control.Concurrent

sim_boardDf :: String -> [Bit]
sim_boardDf =
    simulateCSE @System (exposeClockResetEnable (board 1)) .
    fmap ascii

-- sim_topEntity :: Sudoku 3 3 -> String
-- sim_topEntity =
--     fmap (chr . fromIntegral) .
--     simSerial dataRate (hideClockResetEnable \clk rst _en -> topEntity clk rst) .
--     fmap ascii . showGrid @3 @3
--   where
--     dataRate = 9_600

startSound :: Float -> IO (IO (), Bool -> IO ())
startSound freq = do
    phase <- newIORef (0 :: Float)

    let fillBuffer :: forall sample. SDL.AudioFormat sample -> MV.IOVector sample -> IO ()
        fillBuffer SDL.FloatingLEAudio buf = do
            phase0 <- readIORef phase
            let n = MV.length buf

            let sample i = amplitude * sin (phase0 + fromIntegral i * step)
            for_ [0..n-1] \i -> MV.write buf i (sample i)
            writeIORef phase $ mod2pi (phase0 + fromIntegral n * step)

    let devSpec = SDL.OpenDeviceSpec
          { SDL.openDeviceName = Nothing
          , SDL.openDeviceUsage = SDL.ForPlayback
          , SDL.openDeviceFreq = SDL.Mandate sampleRate
          , SDL.openDeviceFormat = SDL.Mandate SDL.FloatingLEAudio
          , SDL.openDeviceChannels = SDL.Mandate SDL.Mono
          , SDL.openDeviceSamples = 512
          , SDL.openDeviceCallback = fillBuffer
          }

    (device, _) <- SDL.openAudioDevice devSpec
    let stop = SDL.closeAudioDevice device
        toggle b = SDL.setAudioDevicePlaybackState device $ if b then SDL.Play else SDL.Pause
    pure (stop, toggle)
  where
    sampleRate = 48_000
    amplitude :: Float
    amplitude = 0.2
    step = 2 * pi * freq / fromIntegral sampleRate

    mod2pi x = x - period * fromIntegral (floor (x / period) :: Int)
      where
        period = 2 * pi

main :: IO ()
main = do
    SDL.initialize [SDL.InitAudio]

    (stop, toggle) <- startSound 440

    let go inp (Automaton step) = do
            let (this, inp') = case inp of
                    [] -> (ascii ' ', Nothing)
                    c:inp' -> (ascii c, Just inp')

            let ((Ack ack, bit), sim') = step (Just this)
            liftIO do
                toggle (bitToBool bit)
                threadDelay $ floor (1000 * 1000 * 1/60)

            inp'' <- if ack then MaybeT (pure inp') else pure inp
            go inp'' sim'

    void $ runMaybeT $ go "SOS" $
      signalAutomaton @System $
      bundle . toSignals (board 10) . (, pure ()) . fmap Df.maybeToData

    stop
