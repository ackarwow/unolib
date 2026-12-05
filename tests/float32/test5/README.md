# float32 self-checking tests

Self-checking tests of the float32 module for two targets:

- **AVRSIM** emulator (AVRPascalDbg)
- **Arduino Uno and compatible** (atmega328p, arduinouno, arduinonano)

The target is selected by the controller type, as in UnoLib modules.

| Program | Tests | Count |
|---|---|---|
| test_float32_arith.pas | add, sub, mul, div, mod, sqrt, Int, IntToFloat32, Float32ToInt, comparison operators of TFloat32 | 596 |
| test_float32_trig.pas | sin, cos, tan, Inv, InvSqrt, IntPow | 320 |
| test_float32_exp.pas | ln, log2, log10, exp, pow | 156 |
| test_float32_tostr.pas | Float32ToStr, Float32ToStrE | 185 |
| test_float32_strtof.pas | StrToFloat32 | 132 |

Other files: `emutest.inc` (common test code) and `data_float32_*.inc` (test data).

## How the tests work

Each test vector contains two expected values:

- **ref**: the correct result, calculated exactly and correctly rounded (Python, mpmath)
- **pc**: the result of the same library compiled for PC (FPC x86_64)

For every vector two checks are made:

- **=PC**: the result is bit-exact with the PC result. This checks the compiler and the emulator.
- **=ref**: the result is within the tolerance of the correct result. This checks the library accuracy.

Tolerances correspond to the accuracy of the algorithms used in float32
(they are also given at the top of every program):

| Function | Tolerance |
|---|---|
| add, sub, mul, IntToFloat32 | 1 ulp |
| div, exp, pow, Inv | 2 ulps |
| ln, log2, log10 | 3 ulps |
| IntPow | 32 ulps |
| tan | 64 ulps |
| sin, cos (CORDIC) | absolute error 2^-19 (1.9e-6) |
| InvSqrt (approximation) | 32768 ulps (relative error about 0.2%) |
| StrToFloat32 | 8 ulps |
| mod, sqrt, Int, Float32ToInt, comparisons, Float32ToStr, Float32ToStrE | exact |

The vectors are random (with a fixed seed) and include special values:
0, -0, Inf, -Inf, NaN, subnormal numbers, the largest and smallest numbers, overflows.

## Running

- **AVRSIM (AVRPascalDbg)**: compile the program (`test_*.pas`, not `emutest.inc`) for the AVRSIM
  controller and run it. The results appear in the emulator output, the program ends by `Halt`
  with exit code 0 (passed) or 1 (failed).
  Note: the programs (23-34 KB) are too large for the demo mode of the emulator.
- **Arduino Uno and compatible**: the results are sent to the serial port (115200 bps, 8N1).
  The test runs once, press RESET to run it again.

Results are written one line per group, with a summary at the end:

```
UnoLib emulator test: float32 arithmetic
group      tests  =PC  =ref
add           72   72   72
...
------------------------------
tests: 596
  = PC  (emulator/compiler): ok 596, errors 0
  = ref (library accuracy) : ok 596, errors 0
free RAM (never used by stack): 794 bytes
RESULT: PASSED
```

For every failed vector (max. 3 per group) the arguments, the result and the expected values are shown.

Test data are placed in flash memory (progmem), so every program fits into ATmega328P
(max. 32.1 KB of flash, RAM about 1.3 KB).

## Test data

The `data_float32_*.inc` files contain a ready set of test vectors with expected results
(correct results calculated with mpmath and results of the library compiled for PC).
Do not edit them.

## Notes

- FPC 3.3.1 for AVR reads parameters passed on the stack from a wrong location.
  Parameters of test routines are therefore kept within 18 bytes (passed in registers).
- FPC 3.3.1 for AVR (-O2) may overwrite a value in r26 when it reads a local variable
  placed far in the stack frame (offset above 63) through register X. Procedures that
  test vectors therefore keep their stack frames small: details of errors and strings
  are global variables and errors are printed by separate procedures.
- `shortstring` local variables take 256 bytes of stack. The tests use short string types
  instead (free RAM is shown at the end of every test).
