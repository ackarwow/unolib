program test_fix16;

{
  UnoLib emulator test: fix16 (Q16.16) arithmetic and conversions.
  Results must be identical to libfixmath, except Fix16Sqrt (1 LSB: rounding down).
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
  fix16{$ifdef TEST_UART}, consoleio{$endif};

{$define EMUTEST_NOFLOAT32}
{$i emutest.inc}
{$i data_fix16.inc}

{$warn 5024 off} // tested functions have the same parameters (a, b), not all are used
{$warn 5028 off} // not every test uses all routines and types of emutest.inc

function T_add(a, b: UInt32): UInt32; begin Result := UInt32(Fix16Add(TFix16(a), TFix16(b))); end;
function T_sub(a, b: UInt32): UInt32; begin Result := UInt32(Fix16Sub(TFix16(a), TFix16(b))); end;
function T_mul(a, b: UInt32): UInt32; begin Result := UInt32(Fix16Mul(TFix16(a), TFix16(b))); end;
function T_div(a, b: UInt32): UInt32; begin Result := UInt32(Fix16Div(TFix16(a), TFix16(b))); end;
function T_mod(a, b: UInt32): UInt32; begin Result := UInt32(Fix16Mod(TFix16(a), TFix16(b))); end;
function T_sqrt(a, b: UInt32): UInt32; begin Result := UInt32(Fix16Sqrt(TFix16(a))); end;
function T_floor(a, b: UInt32): UInt32; begin Result := UInt32(Fix16Floor(TFix16(a))); end;
function T_ceil(a, b: UInt32): UInt32; begin Result := UInt32(Fix16Ceil(TFix16(a))); end;
function T_abs(a, b: UInt32): UInt32; begin Result := UInt32(Fix16Abs(TFix16(a))); end;
function T_i2f(a, b: UInt32): UInt32; begin Result := UInt32(IntToFix16(Int32(a))); end;
function T_toint(a, b: UInt32): UInt32; begin Result := UInt32(Fix16ToInt(TFix16(a))); end;

procedure C_tostr(a: UInt32; d: UInt8; out s: TResStr);
var
  ss: shortstring;
begin
  ss := '';
  Fix16ToStr(TFix16(a), d, ss);
  s := ss;
end;

begin
  TestInit('fix16');
  RunGroup('add',   @T_add,   @D_fadd,   Length(D_fadd),   cmExact, 0, 0);
  RunGroup('sub',   @T_sub,   @D_fsub,   Length(D_fsub),   cmExact, 0, 0);
  RunGroup('mul',   @T_mul,   @D_fmul,   Length(D_fmul),   cmExact, 0, 0);
  RunGroup('div',   @T_div,   @D_fdiv,   Length(D_fdiv),   cmExact, 0, 0);
  RunGroup('mod',   @T_mod,   @D_fmod,   Length(D_fmod),   cmExact, 0, 0);
  RunGroup('sqrt',  @T_sqrt,  @D_fsqrt,  Length(D_fsqrt),  cmInt,   1, 0);
  RunGroup('floor', @T_floor, @D_ffloor, Length(D_ffloor), cmExact, 0, 0);
  RunGroup('ceil',  @T_ceil,  @D_fceil,  Length(D_fceil),  cmExact, 0, 0);
  RunGroup('abs',   @T_abs,   @D_fabs,   Length(D_fabs),   cmExact, 0, 0);
  RunGroup('i2f',   @T_i2f,   @D_fi2f,   Length(D_fi2f),   cmExact, 0, 0);
  RunGroup('toint', @T_toint, @D_ftoint, Length(D_ftoint), cmExact, 0, 0);
  RunStrGroup('tostr', @C_tostr, @D_ftostr, Length(D_ftostr));
  TestSummary;
  TestEnd;
end.
