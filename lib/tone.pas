unit tone;

{$IFDEF AVRPascal}
  {$IF NOT (DEFINED(atmega328p) or DEFINED(arduinouno) or DEFINED(arduinonano))}
    {$Fatal Invalid controller type, expected: atmega328p, arduinouno, or arduinonano}
  {$ENDIF}
{$ELSE}
  {$IF NOT (DEFINED(fpc_mcu_atmega328p) or DEFINED(fpc_mcu_arduinouno) or DEFINED(fpc_mcu_arduinonano))}
    {$Fatal Invalid controller type, expected: atmega328p, arduinouno, or arduinonano}
  {$ENDIF}
{$ENDIF}

{$mode objfpc}

{
  Based on Arduino library source
  ported to Pascal 2025 by @ackarwow

  ToneNoInt routine written 2024 by @Myel

  Changes by @ackarwow:

  v2
  - ToneNoInt: half period as UInt32 and delays longer than 16 ms split into
    Delay + DelayMicroseconds (frequencies below 31 Hz were wrong, e.g. 4 Hz gave 8.3 Hz)
  - ToneNoInt: loop condition Micros() - Start < WaveTime (correct when Micros wraps around),
    Freq = 0 generates no wave instead of division by zero
  - _tone: toggle count calculated in unsigned 32-bit arithmetic as in Arduino
    (previously 64-bit, slower and bigger code); frequency 0 means no sound (rest); previously it was changed to 1 Hz,
    which is out of timer 2 range and gave about 59 Hz
}

interface

procedure ToneNoInt(Pin: UInt8; Freq: UInt16; WaveTime: UInt32);

procedure _tone(_pin: UInt8; frequency: UInt16; duration: UInt32 = 0);
procedure noTone(_pin: UInt8);


implementation

uses
  defs, timer, digital;

//@cakarwow: only timer2 is used!
const
  tone_pin_to_timer_PGM: UInt8 = 2; {$ifdef CPUAVR}section '.progmem';{$endif}

var
  tone_pins: UInt8 = 255;

  timer2_toggle_count: Int32;
  timer2_pin_port: PUint8;
  timer2_pin_mask: UInt8;

function GetProgmemByte(const Address: Pointer): UInt8; assembler; nostackframe;
asm
  movw ZL, r24
  lpm r24, Z
end;

// DelayMicroseconds gives correct delays only up to 16383 us,
// longer delays are split into milliseconds and microseconds
procedure LongDelayMicroseconds(us: UInt32);
begin
  if us > 16000 then
  begin
    Delay(us div 1000);
    us:=us mod 1000;
  end;
  DelayMicroseconds(us);
end;

procedure ToneNoInt(Pin: UInt8; Freq: UInt16; WaveTime: UInt32);
// Generates a square wave of specified frequency on a pin during a certain time
// It is not "interrupt" based.

// Inputs:
// Pin: pin
// Freq: wave frequency
// WaveTime: wave time
var
 Start: UInt32;
 WaveHalfPeriod: UInt32; // Half period of wave in microseconds (up to 500000 for 1 Hz)
begin
 if Freq = 0 then
   Exit; // no wave (and no division by zero)
 WaveHalfPeriod := 500000 Div Freq;
 Start := Micros();
 // difference of UInt32 values is correct also when Micros() wraps around (every ~71.6 min)
 while (Micros() - Start < WaveTime) do
 begin
  DigitalWrite(Pin, HIGH);
  LongDelayMicroseconds(WaveHalfPeriod);
  DigitalWrite(Pin, LOW);
  LongDelayMicroseconds(WaveHalfPeriod);
 end;
end;

function toneBegin(_pin:UInt8): Int8;
var
  _timer: Int8 = -1;
begin
  // if we're already using the pin, the timer should be configured.
  if tone_pins = _pin then
    Exit(GetProgMemByte(@tone_pin_to_timer_PGM));

  // search for an unused timer.
  if (tone_pins = 255) then
  begin
    tone_pins:= _pin;
    _timer:= GetProgMemByte(@tone_pin_to_timer_PGM);
  end;

  if (_timer=2) then
  begin
    // Set timer specific stuff
    // All timers in CTC mode
    // 8 bit timers will require changing prescalar values,
    // whereas 16 bit timers are set to either ck/1 or ck/64 prescalar
    // 8 bit timer
    TCCR2A:= 0;
    TCCR2B:= 0;
    bitWrite(TCCR2A, WGM21, 1);
    bitWrite(TCCR2B, CS20, 1);
    timer2_pin_port:= portOutputRegister(digitalPinToPort(_pin));
    timer2_pin_mask:= digitalPinToBitMask(_pin);
  end;

  Result:=_timer;
end;

// frequency (in hertz) and duration (in milliseconds).
procedure _tone(_pin: UInt8; frequency: UInt16; duration: UInt32 = 0);
var
  prescalarbits: UInt8 = %001;
  toggle_count: Int32 = 0;
  ocr: UInt32 = 0;
  _timer: Int8;
begin
  _timer:= toneBegin(_pin);

  if (_timer = 2) then
  begin
    if frequency = 0 then  // rest: no sound
    begin
      noTone(_pin);
      Exit;
    end;

    // Set the pinMode as OUTPUT
    pinMode(_pin, OUTPUT);

    // if we are using an 8 bit timer, scan through prescalars to find the best fit
    ocr:= F_CPU div frequency div 2 - 1;
    prescalarbits:= %001;  // ck/1: same for both timers
    if (ocr > 255) then
    begin
      ocr:= F_CPU div frequency div 2 div 8 - 1;
      prescalarbits:= %010;  // ck/8: same for both timers

      if (ocr > 255) then
      begin
        ocr:= F_CPU div frequency div 2 div 32 - 1;
        prescalarbits:= %011;
      end;

      if (ocr > 255) then
      begin
        ocr:= F_CPU div frequency div 2 div 64 - 1;
        prescalarbits:=%100;

        if (ocr > 255) then
        begin
          ocr:= F_CPU div frequency div 2 div 128 - 1;
          prescalarbits:= %101;
        end;

        if (ocr > 255) then
        begin
          ocr:= F_CPU div frequency div 2 div 256 - 1;
          prescalarbits:=%110;
          if (ocr > 255) then
          begin
            // can't do any better than /1024
            ocr:= F_CPU div frequency div 2 div 1024 - 1;
            prescalarbits:=%111;
          end;
        end;
      end;
    end;

    TCCR2B:= (TCCR2B and %11111000) or prescalarbits;

    // Calculate the toggle count
    if (duration > 0) then
      toggle_count:= Int32(UInt32(frequency) * duration * UInt32(2) div UInt32(1000)) // unsigned 32-bit, as in Arduino (previously Int64)
    else
      toggle_count:= -1;

    // Set the OCR for the given timer,
    // set the toggle count,
    // then turn on the interrupts
    OCR2A:= ocr;
    timer2_toggle_count:= toggle_count;
    bitWrite(TIMSK2, OCIE2A, 1);
  end;
end;

// this function only works properly for timer 2 (the only one we use
// currently).  for the others, it should end the tone, but won't restore
// proper PWM functionality for the timer.
procedure disableTimer(_timer: UInt8);
begin
  if _timer=2 then
  begin
  //#if defined(TIMSK2) && defined(OCIE2A)
    bitWrite(TIMSK2, OCIE2A, 0); // disable interrupt
  //#if defined(TCCR2A) && defined(WGM20)
    TCCR2A:= (1 shl WGM20);
  //#if defined(TCCR2B) && defined(CS22)
    TCCR2B:= (TCCR2B and %11111000) or (1 shl CS22);
  //#if defined(OCR2A)
    OCR2A:= 0;
  end;
end;

procedure noTone(_pin: UInt8);
var
  _timer: Int8 = -1;
begin
  if (tone_pins = _pin) then
  begin
    _timer:= GetProgMemByte(@tone_pin_to_timer_PGM);
    tone_pins:= 255;
  end;

  disableTimer(_timer);
  digitalWrite(_pin, 0);
end;

procedure TIMER2_COMPA_Vect; alias: 'TIMER2_COMPA_ISR'; interrupt; public;
begin
  if (timer2_toggle_count <> 0) then
  begin
    // toggle the pin
    timer2_pin_port^:= timer2_pin_port^ xor timer2_pin_mask;

    if (timer2_toggle_count > 0) then
      Dec(timer2_toggle_count);
  end
  else
  begin
    // need to call noTone() so that the tone_pins[] entry is reset, so the
    // timer gets initialized next time we call tone().
    // XXX: this assumes timer 2 is always the first one used.
    noTone(tone_pins);
//    disableTimer(2);
//    *timer2_pin_port &= ~(timer2_pin_mask);  // keep pin low after stop
  end;
end;

end.
