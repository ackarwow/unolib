# fix16 self-checking tests

Self-checking test of the fix16 module (Q16.16 fixed-point numbers) for two targets:

- **AVRSIM** emulator (AVRPascalDbg)
- **Arduino Uno and compatible** (atmega328p, arduinouno, arduinonano)

The target is selected by the controller type, as in UnoLib modules.

| Program | Tests | Count |
|---|---|---|
| test_fix16.pas | Fix16Add, Fix16Sub, Fix16Mul, Fix16Div, Fix16Mod, Fix16Sqrt, Fix16Floor, Fix16Ceil, Fix16Abs, IntToFix16, Fix16ToInt, Fix16ToStr | 666 |

Other files: `emutest.inc` (common test code) and `data_fix16.inc` (test data).

## How the test works

Each test vector contains two expected values:

- **ref**: the correct result according to libfixmath (rounding, overflow detection)
- **pc**: the result of the same library compiled for PC (FPC x86_64)

For every vector two checks are made:

- **=PC**: the result is bit-exact with the PC result. This checks the compiler and the emulator.
- **=ref**: the result is identical with the correct result. This checks the library.
  The only exception is Fix16Sqrt, which rounds down: the result may be 1 LSB lower.

The vectors are random (with a fixed seed) and include special values:
0, 1, -1, the largest and smallest numbers, overflows (fix16_overflow),
division by zero, rounding of halves.

## Running

- **AVRSIM (AVRPascalDbg)**: compile `test_fix16.pas` (not `emutest.inc`) for the AVRSIM controller
  and run it. The results appear in the emulator output, the program ends by `Halt`
  with exit code 0 (passed) or 1 (failed).
  Note: the program (about 27 KB) is too large for the demo mode of the emulator.
- **Arduino Uno and compatible**: the results are sent to the serial port (115200 bps, 8N1).
  The test runs once, press RESET to run it again.

Results are written one line per group, with a summary at the end:

```
UnoLib emulator test: fix16
group      tests  =PC  =ref
add           87   87   87
...
------------------------------
tests: 666
  = PC  (emulator/compiler): ok 666, errors 0
  = ref (library accuracy) : ok 666, errors 0
free RAM (never used by stack): 813 bytes
RESULT: PASSED
```

For every failed vector (max. 3 per group) the arguments, the result and the expected values are shown.

Test data are placed in flash memory (progmem), so the program fits into ATmega328P
(about 26 KB of flash, RAM about 0.6 KB).

## Test data

The `data_fix16.inc` file contains a ready set of test vectors with expected results
(correct results according to libfixmath and results of the library compiled for PC).
Do not edit it.

## Notes

- FPC 3.3.1 for AVR reads parameters passed on the stack from a wrong location.
  Parameters of test routines are therefore kept within 18 bytes (passed in registers).
- FPC 3.3.1 for AVR (-O2) may overwrite a value in r26 when it reads a local variable
  placed far in the stack frame (offset above 63) through register X. Procedures that
  test vectors therefore keep their stack frames small.
