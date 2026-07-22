-- | MCS-51 SoC example — ported to the ISACLE SystemDSL / CLI.
--
-- The whole SoC is built inline and handed to 'systemMain', which parses argv
-- and generates the artifacts (VHDL + memory map + C header + linker + the
-- reloadable @.mem@/@.coe@ bank files).  Run it:
--
-- > cabal build all
-- > cabal exec runghc example/Example/Project.hs -- --out build/mcs51_soc
-- >   # or, once the executable is built:
-- > cabal run mcs51-soc-synth -- --out build/mcs51_soc
--
-- The 8051 program is loaded from the assembled binary at generation time via
-- 'loadFileBytes' (a deferred read the interpreter resolves) → 'romFromBytes'.
--
-- Memory map — note the ISACLE MCS-51 core models an __8-bit data address
-- space__ (@addrW = 8@ in 'mcs51Chip'), so peripherals live in the 8-bit direct
-- data space rather than the original Clash demo's 16-bit MOVX/XRAM window
-- (GPIO was at 0xFF10 there):
--
--   Data bus (8-bit addresses):
--     0x00 – 0x7F   128-byte data RAM
--     0x80 – 0x82   Timer  (register-mapped; overflow drives the interrupt)
--     0x90 – 0x92   GPIO Port A (PIN / DDR / PORT)
--   Code bus (16-bit addresses):
--     0x0000 …      256-byte code ROM (byte-addressed, one 8-bit fetch/word)
--   Interrupt vector (code address):
--     0x0003        INT0 — timer overflow (latched by 'createIrq')
{-# LANGUAGE DataKinds           #-}
{-# LANGUAGE TypeApplications    #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE DeriveGeneric       #-}
{-# LANGUAGE DeriveAnyClass      #-}
module Main where

import GHC.Generics (Generic)
import Isacle.System.CLI
import Isacle.System.HdlCircuit (GpioPhys(..), TimerPhys(..))
import MCS51.ISA (mcs51Chip)

main :: IO ()
main = systemMain "mcs51_soc" mcs51Soc

-- The SoC's output pins: GPIO Port A's driven value + direction.
data Mcs51Out = Mcs51Out
    { gpio_a_port :: Sig Sys (Unsigned 8)
    , gpio_a_ddr  :: Sig Sys (Unsigned 8)
    } deriving (Generic, Named)

-- The SoC is a top-level entity.  Its input pin — GPIO Port A's 8 pin inputs
-- (read back via the PIN register) — is the argument bundle, and its output pins
-- are the returned 'Mcs51Out'; both bound by the entity flow (no @sysInput@).
-- 'attachPeripheral' returns the GPIO's physical outputs, threaded into 'Mcs51Out'.
mcs51Soc :: Port "gpio_a_in" (Sig Sys (Unsigned 8)) -> SysNet Mcs51Out
mcs51Soc (Port gpioAIn) = do
    -- Program image, read from the assembled 8051 binary at generation time.
    prog <- loadFileBytes "example/Example/program.bin"

    -- Peripheral tokens.
    ram0    <- createRam  128 [] "ram0"
    timer0  <- createTimer "timer0" sigTrue                     -- tick every cycle → overflow
    gpioA   <- createGpio  "gpio_a" gpioAIn                      -- Port A pin inputs
    coderom <- createRom  256 (romFromBytes prog :: RomImage (Unsigned 8)) "coderom"

    -- Data bus: RAM + timer + GPIO in the 8-bit direct data space.  Each
    -- 'attachPeripheral' returns the peripheral's outputs — the GPIO's are threaded
    -- into 'Mcs51Out' below; the timer's feed the interrupt controller.
    (dataBus, (timerOut, gpioOut)) <- createBus @_ @SimpleBus "databus" $ do
        _         <- attachPeripheral 0x00 ram0
        timerOut' <- attachPeripheral 0x80 timer0
        gpioOut'  <- attachPeripheral 0x90 gpioA
        return (timerOut', gpioOut')

    -- Code bus: a combinational byte-wide ROM holding the program.
    (codeBus, ()) <- createBus @_ @SimpleBus "codebus" $ do
        _ <- attachPeripheral 0x0 coderom
        return ()

    -- Timer overflow is the interrupt source; 'createIrq' latches it (held until
    -- the CPU acknowledges) and vectors the CPU to INT0 at code address 0x0003.
    irq <- createIrq sigTrue [(timerOvfIrq timerOut, 0x0003)]
    createHarvardCPU "cpu" mcs51Chip codeBus dataBus irq

    pure Mcs51Out { gpio_a_port = gpioPort gpioOut, gpio_a_ddr = gpioDdr gpioOut }
