{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE LambdaCase, BlockArguments #-}
{-# OPTIONS -fplugin=Protocols.Plugin #-}
module Morse where

import Clash.Prelude hiding (lift, print, drop, until)
import Clash.Annotations.TH
import Clash.Class.Counter

import Data.Word
import Data.Char
import Data.Foldable
import Control.Monad.State.Strict

import Protocols
import qualified Protocols.Df as Df

import Serial

ascii :: Char -> Word8
ascii = fromIntegral . ord

data DitDah = Dit | Dah
    deriving (Show)

type Alpha = 26
type Digit = 10
type AlphaNum = Alpha + Digit

type Letter = Index (1 + AlphaNum)

data Morse
    = Start
    | SendDit (Index 5) (Index 1)
    | SendDah (Index 5) (Index 3)
    | SpaceEl (Index 5) (Index 1)
    | SpaceCh (Index 2)
    | SpaceWd (Index 7)
    deriving (Generic, NFDataX, Show)

fromAscii :: Word8 -> Maybe Letter
fromAscii c
    | c == ascii ' ' = Just 0
    | ascii 'a' <= c && c <= ascii 'z' = Just $ fromIntegral $ 1 + c - ascii 'a'
    | ascii 'A' <= c && c <= ascii 'Z' = Just $ fromIntegral $ 1 + c - ascii 'A'
    | ascii '0' <= c && c <= ascii '9' = Just $ fromIntegral $ 1 + 10 + c - ascii '0'
    | otherwise = Nothing

type Codebook = Vec (1 + AlphaNum) (Vec 5 (Maybe DitDah))

ditDah :: Index 5 -> DitDah -> Morse
ditDah j = \case
    Dit -> SendDit j 0
    Dah -> SendDah j 0

morseStep :: Vec 5 (Maybe DitDah) -> Morse -> (Bit, Maybe Morse)
morseStep code = \case
    Start -> (low, Just $ maybe (SpaceWd 0) (ditDah 0) (code!!0))
    SendDit j i -> (high, Just $ maybe (SpaceEl j 0) (SendDit j) $ countSucc (Just i))
    SendDah j i -> (high, Just $ maybe (SpaceEl j 0) (SendDah j) $ countSucc (Just i))
    SpaceEl j i -> (low, Just $ case countSucc (Just i) of
                          Just i' -> SpaceEl j i'
                          Nothing -> case countSucc (Just j) of
                              Nothing -> SpaceCh 0
                              Just j' -> maybe (SpaceCh 0) (ditDah j') (code!!j'))
    SpaceCh i -> (low, SpaceCh <$> countSucc (Just i))
    SpaceWd i -> (low, SpaceWd <$> countSucc (Just i))

letterFun :: Codebook -> Letter -> [Bit]
letterFun codes c = go Start
  where
    go s = let (b, s') = morseStep (codes!!c) s in b : maybe [] go s'

morseCodebook :: Codebook
morseCodebook =
    -- Space
    done :>

    -- Letters
    (dit :> dah :> done) :>
    (dah :> dit :> dit :> dit :> done) :>
    (dah :> dit :> dah :> dit :> done) :>
    (dah :> dit :> dit :> done) :>
    (dit :> done) :>
    (dit :> dit :> dah :> dit :> done) :>
    (dah :> dah :> dit :> done) :>
    (dit :> dit :> dit :> dit :> done) :>
    (dit :> dit :> done) :>
    (dit :> dah :> dah :> dah :> done) :>
    (dah :> dit :> dah :> done) :>
    (dit :> dah :> dit :> dit :> done) :>
    (dah :> dah :> done) :>
    (dah :> dit :> done) :>
    (dah :> dah :> dah :> done) :>
    (dit :> dah :> dah :> dit :> done) :>
    (dah :> dah :> dit :> dah :> done) :>
    (dit :> dah :> dit :> done) :>
    (dit :> dit :> dit :> done) :>
    (dah :> done) :>
    (dit :> dit :> dah :> done) :>
    (dit :> dit :> dit :> dah :> done):>
    (dit :> dah :> dah :> done) :>
    (dah :> dit :> dit :> dah :> done) :>
    (dah :> dit :> dah :> dah :> done) :>
    (dah :> dah :> dit :> dit :> done) :>

    -- Digits
    (dit :> dah :> dah :> dah :> dah :> done) :>
    (dit :> dit :> dah :> dah :> dah :> done) :>
    (dit :> dit :> dit :> dah :> dah :> done) :>
    (dit :> dit :> dit :> dit :> dah :> done) :>
    (dit :> dit :> dit :> dit :> dit :> done) :>
    (dah :> dit :> dit :> dit :> dit :> done) :>
    (dah :> dah :> dit :> dit :> dit :> done) :>
    (dah :> dah :> dah :> dit :> dit :> done) :>
    (dah :> dah :> dah :> dah :> dit :> done) :>
    (dah :> dah :> dah :> dah :> dah :> done) :>

    Nil
  where
    dit = Just Dit
    dah = Just Dah
    done :: (KnownNat n) => Vec n (Maybe DitDah)
    done = repeat Nothing

-- type Stream dom a b = (Signal dom (Df.Data a), Signal dom Ack) -> (Signal dom Ack, Signal dom (Df.Data b))

-- controller
--     :: forall n m dom. (Solvable n m, HiddenClockResetEnable dom)
--     => Stream dom (Cell n m) (Either Word8 (Cell n m))

data St div
    = Idle
    | Sending Letter (Index div) Morse
    deriving (Generic, NFDataX, Show)

morseTx
    :: forall (div :: Nat) -> (KnownNat div, 1 <= div)
    => (HiddenClockResetEnable dom)
    => Signal dom (Df.Data Letter)
    -> (Signal dom Ack, Signal dom Bit)
morseTx div = mealySB step (Idle @div)
  where
    step inp = get >>= \case
        Idle -> do
            for_ (Df.dataToMaybe inp) \letter -> do
                put $ Sending letter 0 Start
            pure (Ack True, low)
        Sending letter i morse -> do
            let code = morseCodebook !! letter
            let (out, morse') = morseStep code morse
            put $ case countSucc (Just i) of
                Nothing -> maybe Idle (Sending letter 0) morse'
                Just i' -> Sending letter i' morse
            pure (Ack False, out)

morseTxDf
    :: forall (div :: Nat) -> (KnownNat div, 1 <= div)
    => (HiddenClockResetEnable dom)
    => Circuit (Df dom Letter) (CSignal dom Bit)
morseTxDf div = Circuit (morseTx div . fst)

board
    :: forall (div :: Nat) -> (KnownNat div, 1 <= div)
    => (HiddenClockResetEnable dom)
    => Circuit (Df dom Word8) (CSignal dom Bit)
board div = morseTxDf div <| Df.fifo (SNat @8) <| Df.compressor True toLetter
  where
    toLetter dropSpace c = case fromAscii c of
        Nothing -> (dropSpace, Nothing)
        i@(Just 0) -> (True, if dropSpace then Nothing else i)
        i@(Just _) -> (False, i)

createDomain vSystem{vName="Dom100", vPeriod = hzToPeriod 100_000_000}

topEntity
    :: "CLK_100MHZ" ::: Clock Dom100
    -> "RESET"      ::: Reset Dom100
    -> "RX"         ::: Signal Dom100 Bit
    -> "MORSE"      ::: Signal Dom100 Bit
topEntity clk rst = withClockResetEnable clk rst enableGen $
    uncircuit $ circuit \rx -> do
    in_byte <- uartRxDf (SNat @9600) -< rx
    board (ClockDivider Dom100 (Milliseconds 200)) <| Df.map unpack <| buffer -< in_byte

makeTopEntity 'topEntity
