program test_float32_tostr;

{
  UnoLib emulator test: float32 conversions to strings (Float32ToStr, Float32ToStrE).
  Results must be identical to the correctly rounded strings.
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
{$i data_float32_tostr.inc}

{$warn 5024 off} // tested functions have the same parameters (a, b), not all are used
{$warn 5028 off} // not every test uses all routines and types of emutest.inc

procedure C_tostr(a: UInt32; d: UInt8; out s: TResStr);
var
  buf: array[0..23] of char;
begin
  Float32ToStr(@buf[0], 20, d, a);
  s := PChar(@buf[0]);
end;

procedure C_tostre(a: UInt32; d: UInt8; out s: TResStr);
var
  buf: array[0..23] of char;
begin
  Float32ToStrE(@buf[0], 20, d, a);
  s := PChar(@buf[0]);
end;

begin
  TestInit('float32 to string');
  RunStrGroup('tostr',  @C_tostr,  @D_tostr,  Length(D_tostr));
  RunStrGroup('tostre', @C_tostre, @D_tostre, Length(D_tostre));
  TestSummary;
  TestEnd;
end.
