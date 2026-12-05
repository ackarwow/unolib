program test_float32_exp;

{
  UnoLib emulator test: float32 logarithms, exponential function and power.
  Tolerances correspond to the accuracy of the algorithms used in float32:
  - ln, log2, log10: 3 ulps, exp, pow: 2 ulps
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
{$i data_float32_exp.inc}

{$warn 5024 off} // tested functions have the same parameters (a, b), not all are used
{$warn 5028 off} // not every test uses all routines and types of emutest.inc

function T_ln(a, b: UInt32): UInt32; begin Result := Float32Ln(a); end;
function T_log2(a, b: UInt32): UInt32; begin Result := Float32Log2(a); end;
function T_log10(a, b: UInt32): UInt32; begin Result := Float32Log10(a); end;
function T_exp(a, b: UInt32): UInt32; begin Result := Float32Exp(a); end;
function T_pow(a, b: UInt32): UInt32; begin Result := Float32Pow(a, b); end;

begin
  TestInit('float32 logarithms, exp, power');
  RunGroup('ln',    @T_ln,    @D_ln,    Length(D_ln),    cmFloat, 3, 0);
  RunGroup('log2',  @T_log2,  @D_log2,  Length(D_log2),  cmFloat, 3, 0);
  RunGroup('log10', @T_log10, @D_log10, Length(D_log10), cmFloat, 3, 0);
  RunGroup('exp',   @T_exp,   @D_exp,   Length(D_exp),   cmFloat, 2, 0);
  RunGroup('pow',   @T_pow,   @D_pow,   Length(D_pow),   cmFloat, 2, 0);
  TestSummary;
  TestEnd;
end.
