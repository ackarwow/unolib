program test_float32_strtof;

{
  UnoLib emulator test: float32 conversion from string (StrToFloat32).
  Results may differ from the correctly rounded value by 8 ulps
  for long numbers and numbers with exponent.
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
{$i data_float32_strtof.inc}

{$warn 5024 off} // tested functions have the same parameters (a, b), not all are used
{$warn 5028 off} // not every test uses all routines and types of emutest.inc

const
  STRTOF_TOL = 8; // ulps

procedure ShowStrToFError(const Name: shortstring; i: UInt16; err, rErr: boolean);
begin
  Write('  ', Name, ' #'); WriteNum(i, 1);
  Write(' s=''', ExpStr, ''' got=$', HexStr(ErrGot, 8));
  if err then Write(' ERR');
  Write(' ref=$', HexStr(ErrRef, 8));
  if rErr then Write(' ERR');
  WriteLn;
end;

procedure RunStrToF(const Name: shortstring; Data: PStrToFVec; Count: UInt16);
var
  i, PCErr, RefErr, Shown: UInt16;
  ref, pc, got: UInt32;
  rErr, pErr: boolean;
  err, okPC, okRef: boolean;
begin
  PCErr := 0;
  RefErr := 0;
  Shown := 0;
  for i := 0 to Count - 1 do
  begin
    PgmStr(@Data^.s, ExpStr, 23);  // ExpStr: tested string (global, see emutest.inc)
    ref := PgmDWord(@Data^.ref);
    rErr := PgmByte(@Data^.referr) <> 0;
    pc := PgmDWord(@Data^.pc);
    pErr := PgmByte(@Data^.pcerr) <> 0;
    got := StrToFloat32(@ExpStr[1], Length(ExpStr), err);
    // on error the value is not compared (it is 0 or +-Inf)
    okPC := (err = pErr) and (err or (got = pc));
    okRef := (err = rErr) and (err or UlpWithin(got, ref, STRTOF_TOL));
    if not okPC then Inc(PCErr);
    if not okRef then Inc(RefErr);
    if (not (okPC and okRef)) and (Shown < MAX_SHOWN) then
    begin
      ErrGot := got;
      ErrRef := ref;
      ShowStrToFError(Name, i, err, rErr);
      Inc(Shown);
    end;
    Inc(Data);
  end;
  ShowGroup(Name, Count, PCErr, RefErr);
end;

begin
  TestInit('string to float32');
  RunStrToF('strtof', @D_strtof, Length(D_strtof));
  TestSummary;
  TestEnd;
end.
