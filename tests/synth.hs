{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
module Main where

import Prelude
import Data.Proxy (Proxy(..))
import GHC.TypeLits (natVal)
import System.Directory (createDirectoryIfMissing)

import Hdl.Types
import Hdl.Net (DomId(..), ClockEdge(..), ResetPolarity(..), execDesign, NetM, freshWire, emit, NetNode(..))
import Hdl.Emit.Vhdl
import Isacle.ISA.Backend.SynthCPU (synthHarvardCPU', CpuMemIface(..))

import MCS51.ISA (mcs51ISA)
import MCS51.ISA.Types (mcs51CPUDef, Mcs51Core)

data Sys

instance KnownDom Sys where
    domId _ = DomId "sys" 12000000 Rising ActiveHigh "rst"

-- | Standalone top-level entity for the abstract 'synthHarvardCPU'': create the
-- CPU's input/output ports (an isolated smoke test of the VHDL emitter).
-- 8051 is byte-wide (@wordW=8@) with a 16-bit code address space (@codeAddrW=16@).
mcs51Top :: NetM ()
mcs51Top = do
    let domInfo = domId (Proxy @Sys)
        codeAddrBits = fromIntegral (natVal (Proxy @16)) :: Int
        inPort :: forall a. String -> Int -> NetM (Sig Sys a)
        inPort name bits = do { wid <- freshWire; emit (NInput wid name bits domInfo); pure (SWire wid) }
        outPort :: forall a. String -> Int -> Sig Sys a -> NetM ()
        outPort name bits sig = do { wid <- materialize sig; emit (NOutput wid name bits domInfo) }
    codeD  <- inPort "code_rd_data" 8   -- single code read port
    dmemRd <- inPort "data_rd_data" 8
    stall  <- inPort "stall"        1
    irqP   <- inPort "irq_pending"  1
    irqV   <- inPort "irq_vector"   codeAddrBits
    cmi <- synthHarvardCPU' @Mcs51Core @Sig @NetM @Sys @8 @8 @8 @16
               mcs51CPUDef mcs51ISA codeD dmemRd stall irqP irqV
    outPort "code_rd_addr" (cmiCodeAddrW cmi) (cmiCodeRdAddr cmi)
    outPort "data_rd_addr" (cmiDataAddrW cmi) (cmiDataRdAddr cmi)
    outPort "data_wr_en"   1                  (cmiDataWrEn   cmi)
    outPort "data_wr_addr" (cmiDataAddrW cmi) (cmiDataWrAddr cmi)
    outPort "data_wr_data" (cmiWordW     cmi) (cmiDataWrData cmi)

main :: IO ()
main = do
    let outDir = "build/mcs51_cpu"
    createDirectoryIfMissing True outDir
    let design = execDesign "mcs51_cpu" mcs51Top
    emitVhdlDesignFiles outDir design
    putStrLn $ "MCS-51 synthesis done — VHDL written to " ++ outDir
