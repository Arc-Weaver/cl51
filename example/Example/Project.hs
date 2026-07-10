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
module Main where

import Isacle.System.CLI
import Isacle.System.HdlCircuit (TimerPhys(..))
import MCS51.ISA (mcs51Chip)

main :: IO ()
main = systemMain "mcs51_soc" $ do
    -- Program image, read from the assembled 8051 binary at generation time.
    prog <- loadFileBytes "example/Example/program.bin"

    -- Top-level inputs: GPIO Port A pin inputs (read back via the PIN register).
    gpioAIn <- sysInput "gpio_a_in" :: SysDSL (Sig Sys (Unsigned 8))

    -- Peripheral tokens.
    ram0    <- createRam  128 [] "ram0"
    timer0  <- createTimer "timer0" sigTrue                     -- tick every cycle → overflow
    gpioA   <- createGpio  "gpio_a" gpioAIn                      -- Port A pin inputs
    coderom <- createRom  256 (romFromBytes prog :: RomImage (Unsigned 8)) "coderom"

    -- Data bus: RAM + timer + GPIO in the 8-bit direct data space.  Attaching a
    -- peripheral promotes its physical outputs (GPIO PORT/DDR) to top-level ports
    -- automatically; the timer handle feeds the interrupt controller below.
    (dataBus, timerOut) <- createBus @SimpleBus "databus" $ do
        _         <- attachPeripheral 0x00 ram0
        timerOut' <- attachPeripheral 0x80 timer0
        _         <- attachPeripheral 0x90 gpioA
        return timerOut'

    -- Code bus: a combinational byte-wide ROM holding the program.
    (codeBus, ()) <- createBus @SimpleBus "codebus" $ do
        _ <- attachPeripheral 0x0 coderom
        return ()

    -- Timer overflow is the interrupt source; 'createIrq' latches it (held until
    -- the CPU acknowledges) and vectors the CPU to INT0 at code address 0x0003.
    irq <- createIrq sigTrue [(timerOvfIrq timerOut, 0x0003)]
    createHarvardCPU "cpu" mcs51Chip codeBus dataBus irq
