-- | MCS-51 ISA definition using the ISACLE ISA DSL.
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
module MCS51.ISA
    ( module MCS51.ISA.Types
    , module MCS51.ISA.Arith
    , module MCS51.ISA.Move
    , module MCS51.ISA.Branch
    , mcs51IrqBody
    , mcs51ISA
    , mcs51Chip
    ) where

import Prelude hiding (Word)
import Hdl.Bits hiding (zeroExtend, signExtend, truncateB, bitCoerce, slice, add, mul, shiftL, shiftR, xor, (.&.), (.|.))
import Hdl.Types (HdlType)
import Isacle.ISA
import MCS51.ISA.Types
import MCS51.ISA.Arith
import MCS51.ISA.Move
import MCS51.ISA.Branch

-- ---------------------------------------------------------------------------
-- Interrupt body
-- ---------------------------------------------------------------------------

-- | MCS-51 interrupt service entry sequence.
-- Gates on the global interrupt enable (IE.7 / IEA), pushes the 16-bit PC
-- as two bytes (low then high) onto the 8-bit stack, then jumps to the
-- externally-supplied vector address.
mcs51IrqBody :: (MCS51 m, MonadIRQ m, HdlType (IrqAddr m)) => m ()
mcs51IrqBody = do
    irqGate (readFlag mcsIEA)
    pcR  <- cpu mcsPC
    pc   <- readReg pcR
    eight <- litC 8
    -- 8051 stack grows UP: push PCL then PCH to SP+1, SP+2, then SP += 2.  The
    -- generic 'push' is a /decrementing/ stack (AVR), and calling it twice in one
    -- body collides (SP is not seen updated between the two), so — like LCALL —
    -- compute the two addresses explicitly and write SP once.  This is what lets
    -- RETI recover the interrupted PC.
    sp0  <- readField mcsSP
    one  <- litC 1
    let sp1 = sp0 + one
    lo   <- resizeBits pc              -- Unsigned 16 → Unsigned 8 (PCL)
    writeMem sp1 lo
    hi   <- resizeBits (shiftR pc eight)   -- PCH
    let sp2 = sp1 + one
    writeMem sp2 hi
    writeField mcsSP sp2
    vec   <- irqVector
    vecPC <- resizeBits vec             -- Unsigned (IrqAddrW m) → Unsigned 16
    writeReg pcR vecPC

-- ---------------------------------------------------------------------------
-- ISA definition
-- ---------------------------------------------------------------------------

mcs51ISA :: (MCS51 m, MonadIRQ m, HdlType (IrqAddr m)) => ISADef m
mcs51ISA = defineISA ISADef
    { isaPc            = SomeCPURegister <$> cpu mcsPC
    , isaInterruptBody = Just mcs51IrqBody
    , isaReset         = do
        resetReg  mcsA   0x00
        resetReg  mcsB   0x00
        resetReg  mcsSP  0x07
        resetReg  mcsDPL 0x00
        resetReg  mcsDPH 0x00
        resetReg  mcsIE  0x00
        resetReg  mcsIP  0x00
        resetFlag mcsCY  Lo
        resetFlag mcsAC  Lo
        resetFlag mcsF0  Lo
        resetFlag mcsRS1 Lo
        resetFlag mcsRS0 Lo
        resetFlag mcsOV  Lo
        resetFlag mcsF1  Lo
        resetFlag mcsP   Lo
    , isaInstrs =
        [ nopDef
        -- Arithmetic
        , addARnDef, addADirDef, addAImmDef
        , addcARnDef, addcAImmDef
        , subbARnDef, subbAImmDef
        , incADef, incRnDef, incDirDef
        , decADef, decRnDef, decDirDef
        , mulABDef, divABDef
        -- Data movement
        , movARnDef, movADirDef, movAImmDef
        , movRnADef, movDirADef
        , movRnImmDef, movDirImmDef, movDirDirDef
        , pushDirDef, popDirDef
        , xchARnDef, xchADirDef
        -- Control flow
        , sjmpDef, ljmpDef, ajmpDef
        , jcDef, jncDef, jzDef, jnzDef
        , djnzRnDef, djnzDirDef
        , lcallDef, acallDef
        , retDef, retiDef
        ]
    }

-- | The MCS-51 \"chip\": storage core ('mcs51CPUDef') + ISA ('mcs51ISA') bundled,
-- widths pinned (8-bit word, 8-bit data address, 8-bit code words, 16-bit code
-- address).  Hand this to 'createHarvardCPU'.
mcs51Chip :: Chip Mcs51Core MCS51ALU 8 8 8 16
mcs51Chip = Chip mcs51CPUDef mcs51ISA
