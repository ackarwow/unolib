program test_float32_trig;

{
  UnoLib emulator test: float32 trigonometric functions, inverses and integer powers.
  Tolerances correspond to the accuracy of the algorithms used in float32:
  - sin, cos: absolute error 2^-19 (CORDIC), tan 64 ulps
  - inv: 2 ulps, IntPow: 32 ulps
  - InvSqrt: 32768 ulps (approximation with relative error about 0.2%)
}

{$IF DEFINED(avrsim) or DEFINED(fpc_mcu_avrsim)}
  {$DEFINE EMUTEST_AVRSIM}  // AVRSIM emulator (AVRPascalDbg): output to the emulator
{$ELSEIF DEFINED(atmega328p) or DEFINED(arduinouno) or DEFINED(arduinonano) or DEFINED(fpc_mcu_atmega328p) or DEFINED(fpc_mcu_arduinouno) or DEFINED(fpc_mcu_arduinonano)}
  {$DEFINE TEST_UART}       // Arduino Uno and compatible: output to the serial port
{$ELSE}
  {$Fatal Invalid controller type, expected: avrsim, atmega328p, arduinouno, or arduinonano}
{$ENDIF}

{$mode objfpc}

uses
  float32{$ifdef TEST_UART}, consoleio{$endif};

{$i emutest.inc}
{$i data_float32_trig.inc}

{$warn 5024 off} // tested functions have the same parameters (a, b), not all are used
{$warn 5028 off} // not every test uses all routines and types of emutest.inc

const
  ABS_2_19 = $36000000; // 2^-19 = 1.9e-6

function T_sin(a, b: UInt32): UInt32; begin Result := Float32Sin(a); end;
function T_cos(a, b: UInt32): UInt32; begin Result := Float32Cos(a); end;
function T_tan(a, b: UInt32): UInt32; begin Result := Float32Tan(a); end;
function T_inv(a, b: UInt32): UInt32; begin Result := Float32Inv(a); end;
function T_isqrt(a, b: UInt32): UInt32; begin Result := Float32InvSqrt(a); end;
function T_ipow(a, b: UInt32): UInt32; begin Result := Float32IntPow(a, Int32(b)); end;

begin
  TestInit('float32 trigonometric functions, powers');
  RunGroup('sin',   @T_sin,   @D_sin,   Length(D_sin),   cmFloat, 0, ABS_2_19);
  RunGroup('cos',   @T_cos,   @D_cos,   Length(D_cos),   cmFloat, 0, ABS_2_19);
  RunGroup('tan',   @T_tan,   @D_tan,   Length(D_tan),   cmFloat, 64, 0);
  RunGroup('inv',   @T_inv,   @D_inv,   Length(D_inv),   cmFloat, 2, 0);
  RunGroup('invsqrt', @T_isqrt, @D_isqrt, Length(D_isqrt), cmFloat, 32768, 0);
  RunGroup('intpow', @T_ipow, @D_ipow,  Length(D_ipow),  cmFloat, 32, 0);
  TestSummary;
  TestEnd;
end.
