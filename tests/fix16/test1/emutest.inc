{
  Common code of UnoLib emulator tests (float32, fix16).

  Every test vector contains two expected values:
    ref - correct result (calculated exactly and correctly rounded),
    pc  - result of the same library compiled for PC.
  Two checks are made for every vector:
    PC  - result is bit-exact with the PC result: checks emulator and compiler,
    ref - result is within tolerance of the correct result: checks library accuracy.

  Results are written by Write/WriteLn: on AVRSIM (AVRPascalDbg) to the emulator
  output (EMUTEST_AVRSIM), on Arduino Uno and compatible to the serial port, 115200 bps
  (TEST_UART). Both are defined at the beginning of every test program.
  On AVRSIM the test ends with exit code 0 (passed) or 1 (failed).

  Define EMUTEST_NOFLOAT32 before including this file in tests without float32.

  Test data (data_*.inc) are a ready set of test vectors with expected results,
  placed in flash memory (progmem). Do not edit them.
}

type
  TTestVec = packed record
    a, b, ref, pc: UInt32;
  end;
  PTestVec = ^TTestVec;

  // string conversion: the correct string is identical with the PC result
  TStrVec = packed record
    a: UInt32;
    d: UInt8;
    s: array[0..19] of char;
  end;
  PStrVec = ^TStrVec;

  TStrToFVec = packed record
    s: array[0..23] of char;
    ref: UInt32;
    referr: UInt8;
    pc: UInt32;
    pcerr: UInt8;
  end;
  PStrToFVec = ^TStrToFVec;

  // tested function: a, b -> result (unused arguments are 0)
  TTestFunc = function(a, b: UInt32): UInt32;

  // comparison of the result with ref value
  TCmpMode = (cmExact,  // bit-exact
              cmFloat,  // float32: within TolUlp ulps or TolAbs (absolute, float32)
              cmInt);   // integer (fix16): |got - ref| <= TolUlp

const
  MAX_SHOWN = 3; // number of errors shown for each group

var
  TotalTests, TotalPCErr, TotalRefErr: UInt16;
  // Details of a failed vector and result strings are global variables:
  // procedures testing vectors must have small stack frames (below 64 bytes).
  // FPC 3.3.1 for AVR accesses distant local variables through register X
  // and may overwrite a value loaded to r26 (XL) before (e.g. constant in 'Shown < 3').
  ErrA, ErrB, ErrGot, ErrRef, ErrPC: UInt32;
  GotStr, ExpStr: string[23];
  BssEnd: byte; external name '__bss_end'; // end of static data in RAM
  // stack pointer (I/O registers $3D, $3E), defined here because
  // not every controller unit defines SP (e.g. AVRSIM)
  StackPtr: UInt16 absolute $5D;

const
  STACK_PATTERN = $A5;

// fills free RAM (between static data and stack) with a pattern
procedure PaintStack;
var
  p, top: PByte;
begin
  p := @BssEnd;
  top := nil;
  Inc(top, StackPtr - 32);
  while p < top do
  begin
    p^ := STACK_PATTERN;
    Inc(p);
  end;
end;

// number of bytes of RAM that were never used by stack
function FreeStack: UInt16;
var
  p: PByte;
begin
  p := @BssEnd;
  Result := 0;
  while p^ = STACK_PATTERN do
  begin
    Inc(Result);
    Inc(p);
  end;
end;

{$push}{$warn 5024 off} // UartWrite/UartRead: parameters required by consoleio
{$ifdef TEST_UART}
function UartWrite(ACh: AnsiChar; AUserData: pointer): boolean;
begin
  while (UCSR0A and (1 shl UDRE0)) = 0 do;
  UDR0 := byte(ACh);
  Result := true;
end;

function UartRead(var ACh: AnsiChar; AUserData: pointer): boolean;
begin
  Result := false;
end;
{$endif}
{$pop}

procedure TestInit(const Title: shortstring);
begin
{$ifdef TEST_UART}
  UBRR0 := 16;              // 115200 bps at 16 MHz, U2X
  UCSR0A := 1 shl U2X0;
  UCSR0B := 1 shl TXEN0;
  UCSR0C := 3 shl UCSZ0;    // 8N1
  OpenIO(Output, @UartWrite, @UartRead, fmOutput, nil);
{$endif}
  PaintStack;
  TotalTests := 0;
  TotalPCErr := 0;
  TotalRefErr := 0;
  WriteLn;
  WriteLn('UnoLib emulator test: ', Title);
  WriteLn('group      tests  =PC  =ref');
end;

// reading from flash memory
function PgmDWord(p: pointer): UInt32; assembler; nostackframe;
asm
  movw ZL, r24
  lpm r22, Z+
  lpm r23, Z+
  lpm r24, Z+
  lpm r25, Z
end;

function PgmByte(p: pointer): UInt8; assembler; nostackframe;
asm
  movw ZL, r24
  lpm r24, Z
end;

// copies a null-terminated string from flash memory
procedure PgmStr(p: PChar; out s: openstring; maxlen: UInt8);
var
  c: char;
begin
  s := '';
  while Length(s) < maxlen do
  begin
    c := char(PgmByte(p));
    if c = #0 then
      Break;
    s := s + c;
    Inc(p);
  end;
end;

function RawIsNaN(u: UInt32): boolean;
begin
  Result := ((u and $7F800000) = $7F800000) and ((u and $007FFFFF) <> 0);
end;

function RawIsFinite(u: UInt32): boolean;
begin
  Result := (u and $7F800000) <> $7F800000;
end;

function UlpWithin(got, ref: UInt32; tol: UInt16): boolean;
var
  d: UInt32;
begin
  if RawIsNaN(ref) then
    Exit(RawIsNaN(got));
  if got = ref then
    Exit(true);
  if RawIsNaN(got) then
    Exit(false);
  if ((got xor ref) and $80000000) = 0 then
  begin
    if got > ref then d := got - ref else d := ref - got;
  end
  else
    d := (got and $7FFFFFFF) + (ref and $7FFFFFFF);
  Result := d <= tol;
end;

{$push}{$warn 5024 off} // TolAbs is not used without float32
// Note: parameters must not exceed 18 bytes (passed in registers): FPC 3.3.1 for AVR
// reads parameters passed on the stack from a wrong location
function Within(got, ref: UInt32; Mode: TCmpMode; TolUlp: UInt16; TolAbs: UInt32): boolean;
var
  d: Int32;
begin
  case Mode of
    cmFloat:
      begin
        Result := UlpWithin(got, ref, TolUlp);
        {$ifndef EMUTEST_NOFLOAT32}
        if (not Result) and (TolAbs <> 0) and RawIsFinite(got) and RawIsFinite(ref) then
          Result := Float32Comp(Float32Abs(Float32Sub(got, ref)), TolAbs) <= 0;
        {$endif}
      end;
    cmInt:
      begin
        d := Int32(got) - Int32(ref);
        if d < 0 then d := -d;
        Result := UInt32(d) <= TolUlp;
      end;
  else
    Result := got = ref;
  end;
end;
{$pop}

procedure WriteNum(n: UInt16; w: UInt8);
// writes number right-aligned in w columns (without 256-byte shortstring temporaries)
var
  buf: array[0..5] of char;
  i, len: UInt8;
begin
  len := 0;
  repeat
    buf[len] := char(Ord('0') + n mod 10);
    n := n div 10;
    Inc(len);
  until n = 0;
  for i := len + 1 to w do Write(' ');
  for i := len downto 1 do Write(buf[i - 1]);
end;

procedure ShowGroup(const Name: shortstring; Count, PCErr, RefErr: UInt16);
var
  i: UInt8;
begin
  Write(Name);
  for i := Length(Name) + 1 to 10 do Write(' ');
  WriteNum(Count, 6);
  WriteNum(Count - PCErr, 5);
  WriteNum(Count - RefErr, 5);
  WriteLn;
  Inc(TotalTests, Count);
  Inc(TotalPCErr, PCErr);
  Inc(TotalRefErr, RefErr);
end;

procedure ShowVecError(const Name: shortstring; i: UInt16);
begin
  Write('  ', Name, ' #');
  WriteNum(i, 1);
  Write(' a=$', HexStr(ErrA, 8));
  Write(' b=$', HexStr(ErrB, 8));
  Write(' got=$', HexStr(ErrGot, 8));
  Write(' ref=$', HexStr(ErrRef, 8));
  WriteLn(' pc=$', HexStr(ErrPC, 8));
end;

procedure RunGroup(const Name: shortstring; F: TTestFunc; Data: PTestVec; Count: UInt16;
  Mode: TCmpMode; TolUlp: UInt16; TolAbs: UInt32);
var
  i, PCErr, RefErr, Shown: UInt16;
  a, b, ref, pc, got: UInt32;
  okPC, okRef: boolean;
begin
  PCErr := 0;
  RefErr := 0;
  Shown := 0;
  for i := 0 to Count - 1 do
  begin
    a := PgmDWord(@Data^.a);
    b := PgmDWord(@Data^.b);
    ref := PgmDWord(@Data^.ref);
    pc := PgmDWord(@Data^.pc);
    got := F(a, b);
    okPC := got = pc;
    okRef := Within(got, ref, Mode, TolUlp, TolAbs);
    if not okPC then Inc(PCErr);
    if not okRef then Inc(RefErr);
    if (not (okPC and okRef)) and (Shown < MAX_SHOWN) then
    begin
      ErrA := a; ErrB := b; ErrGot := got; ErrRef := ref; ErrPC := pc;
      ShowVecError(Name, i);
      Inc(Shown);
    end;
    Inc(Data);
  end;
  ShowGroup(Name, Count, PCErr, RefErr);
end;

// string conversion test: Conv converts a with parameter d to string
type
  TResStr = string[23]; // short strings save stack (shortstring takes 256 bytes)
  TStrConv = procedure(a: UInt32; d: UInt8; out s: TResStr);

procedure ShowStrError(const Name: shortstring; i: UInt16; d: UInt8);
begin
  Write('  ', Name, ' #'); WriteNum(i, 1);
  Write(' a=$', HexStr(ErrA, 8), ' d='); WriteNum(d, 1);
  WriteLn(' got=', GotStr, ' expected=', ExpStr);
end;

procedure RunStrGroup(const Name: shortstring; Conv: TStrConv; Data: PStrVec; Count: UInt16);
var
  i, Errors, Shown: UInt16;
  a: UInt32;
  d: UInt8;
begin
  Errors := 0;
  Shown := 0;
  for i := 0 to Count - 1 do
  begin
    a := PgmDWord(@Data^.a);
    d := PgmByte(@Data^.d);
    PgmStr(@Data^.s, ExpStr, 20);
    Conv(a, d, GotStr);
    if GotStr <> ExpStr then
    begin
      Inc(Errors);
      if Shown < MAX_SHOWN then
      begin
        ErrA := a;
        ShowStrError(Name, i, d);
        Inc(Shown);
      end;
    end;
    Inc(Data);
  end;
  ShowGroup(Name, Count, Errors, Errors);
end;

// end of test: AVRSIM stops with exit code 0 (passed) or 1 (failed),
// on a real microcontroller the program waits in an endless loop
procedure TestEnd;
begin
{$ifdef EMUTEST_AVRSIM}
  if (TotalPCErr = 0) and (TotalRefErr = 0) then
    Halt(0)
  else
    Halt(1);
{$else}
  while true do;
{$endif}
end;

procedure TestSummary;
begin
  WriteLn('------------------------------');
  Write('tests: '); WriteNum(TotalTests, 1); WriteLn;
  Write('  = PC  (emulator/compiler): ok '); WriteNum(TotalTests - TotalPCErr, 1);
  Write(', errors '); WriteNum(TotalPCErr, 1); WriteLn;
  Write('  = ref (library accuracy) : ok '); WriteNum(TotalTests - TotalRefErr, 1);
  Write(', errors '); WriteNum(TotalRefErr, 1); WriteLn;
  Write('free RAM (never used by stack): '); WriteNum(FreeStack, 1); WriteLn(' bytes');
  if (TotalPCErr = 0) and (TotalRefErr = 0) then
    WriteLn('RESULT: PASSED')
  else
    WriteLn('RESULT: FAILED');
end;
