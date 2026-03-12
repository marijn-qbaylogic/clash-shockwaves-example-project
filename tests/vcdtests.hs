{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes,TypeApplications,ScopedTypeVariables,KindSignatures,TypeSynonymInstances,FlexibleInstances,AllowAmbiguousTypes,DeriveAnyClass,DeriveGeneric,DerivingVia,DataKinds,TypeOperators,UndecidableInstances,FlexibleContexts #-}

import qualified Prelude
import Clash.Prelude
import qualified Data.Text as Text
import Example.Project (topEntity,Dom50)

import Clash.Shockwaves.Trace.CRE



import qualified Data.List as L
import Data.Typeable
import Data.Bifunctor (second)

import Clash.Shockwaves
import Clash.Shockwaves.Waveform
import Clash.Shockwaves.Trace as T
import Clash.Shockwaves.LUT

newtype DomCol (dom::Domain) a = DomCol{unDomCol :: a}
  deriving (BitPack,Generic,Typeable,NFDataX)
  deriving Waveform via WaveformForLUT (DomCol dom a)

traceSignalDom :: forall dom a. (DomHasCol dom,Waveform a,KnownDomain dom,NFDataX a,BitPack a,NFDataX a) => String -> Signal dom a -> Signal dom a
traceSignalDom name sig = unDomCol <$> T.traceSignal name (DomCol <$> sig :: Signal dom (DomCol dom a))

class DomHasCol (dom :: Domain) where
  domCol :: WaveStyle

instance (KnownDomain dom, DomHasCol dom, Waveform a) => WaveformLUT (DomCol dom a) where
  structureL = structure @a
  translateL (DomCol x) = replaceDef (domCol @dom) $ translate x
    where
      replaceDef  style (Translation ren subs) = Translation (replaceDefR style ren) $ L.map (second $ replaceDef style) subs
      replaceDefR  style (Just (v,s,p)) = Just (v,replaceDefS style s,p)
      replaceDefR _style ren            = ren
      replaceDefS style WSDefault = style
      replaceDefS style (WSVar v f) = WSVar v (replaceDefS style f)
      replaceDefS _style s = s

instance DomHasCol System where
  domCol = "green"

instance DomHasCol Dom50 where
  domCol = WSDefault--"blue"




-- trace = T.traceSignal
trace = traceSignalDom

-- main :: IO ()
-- main = do
--   let accumOut = trace "accumOut" $ traceClockResetEnable "control" topEntity clockGen (resetGenN d5) enableGen $ trace "accumIn" $ fromList (L.repeat 5)
--   vcd <- T.dumpVCD (0, 100) accumOut ["accumOut","accumIn"]
--   case vcd of
--     Left msg ->
--       error msg
--     Right (contents,meta) -> do
--       writeFile     "test/waveform.vcd"  $ Text.unpack contents
--       writeFileJSON "test/waveform.json" meta

data MyColor = Red | Green | Blue Int
  deriving (Generic,Typeable,NFDataX)

instance (KnownNat (CLog 2 3 + 64)) => BitPack MyColor
instance Waveform MyColor

main :: IO ()
main = do
  let signal = T.traceSignal "color" $ fromList [undefined, Red, Green, Blue]
  vcd <- T.dumpVCD (0, 100) signal ["color"]
  case vcd of
    Left msg ->
      error msg
    Right (contents,meta) -> do
      writeFile     "test/waveform.vcd"  $ Text.unpack contents
      writeFileJSON "test/waveform.json" meta
