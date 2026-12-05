program test_float32_arith;

{
  UnoLib emulator test: float32 arithmetic, conversions and comparisons.
  Tolerances (ulp) correspond to the documented accuracy of float32:
  add/sub/mul 1, div 2 (truncation), IntToFloat32 1 (truncation), others exact.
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
{$i data_float32_arith.inc}

{$warn 5024 off} // tested functions have the same parameters (a, b), not all are used
{$warn 5028 off} // not every test uses all routines and types of emutest.inc

function T_add(a, b: UInt32): UInt32; begin Result := Float32Add(a, b); end;
function T_sub(a, b: UInt32): UInt32; begin Result := Float32Sub(a, b); end;
function T_mul(a, b: UInt32): UInt32; begin Result := Float32Mul(a, b); end;
function T_div(a, b: UInt32): UInt32; begin Result := Float32Div(a, b); end;
function T_mod(a, b: UInt32): UInt32; begin Result := Float32Mod(a, b); end;
function T_sqrt(a, b: UInt32): UInt32; begin Result := Float32Sqrt(a); end;
function T_int(a, b: UInt32): UInt32; begin Result := Float32Int(a); end;
function T_i2f(a, b: UInt32): UInt32; begin Result := IntToFloat32(Int32(a)); end;
function T_toint(a, b: UInt32): UInt32; begin Result := UInt32(Float32ToInt(a)); end;

// TFloat32 comparison operators as bit mask: = <> < > <= >=
function T_cmp(a, b: UInt32): UInt32;
var
  fa, fb: TFloat32;
begin
  fa.RawData.Raw := a;
  fb.RawData.Raw := b;
  Result := 0;
  if fa = fb then Result := Result or 1;
  if fa <> fb then Result := Result or 2;
  if fa < fb then Result := Result or 4;
  if fa > fb then Result := Result or 8;
  if fa <= fb then Result := Result or 16;
  if fa >= fb then Result := Result or 32;
end;

begin
  TestInit('float32 arithmetic');
  RunGroup('add',   @T_add,   @D_add,   Length(D_add),   cmFloat, 1, 0);
  RunGroup('sub',   @T_sub,   @D_sub,   Length(D_sub),   cmFloat, 1, 0);
  RunGroup('mul',   @T_mul,   @D_mul,   Length(D_mul),   cmFloat, 1, 0);
  RunGroup('div',   @T_div,   @D_div,   Length(D_div),   cmFloat, 2, 0);
  RunGroup('mod',   @T_mod,   @D_mod,   Length(D_mod),   cmFloat, 0, 0);
  RunGroup('sqrt',  @T_sqrt,  @D_sqrt,  Length(D_sqrt),  cmFloat, 0, 0);
  RunGroup('int',   @T_int,   @D_int,   Length(D_int),   cmFloat, 0, 0);
  RunGroup('i2f',   @T_i2f,   @D_i2f,   Length(D_i2f),   cmFloat, 1, 0);
  RunGroup('toint', @T_toint, @D_toint, Length(D_toint), cmExact, 0, 0);
  RunGroup('cmp',   @T_cmp,   @D_cmp,   Length(D_cmp),   cmExact, 0, 0);
  TestSummary;
  TestEnd;
end.
