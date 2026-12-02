unit onewire;

{$IFDEF AVRPascal}
  {$IF NOT (DEFINED(atmega328p) or DEFINED(arduinouno) or DEFINED(arduinonano))}
    {$Fatal Invalid controller type, expected: atmega328p, arduinouno, or arduinonano}
  {$ENDIF}
{$ELSE}
  {$IF NOT (DEFINED(fpc_mcu_atmega328p) or DEFINED(fpc_mcu_arduinouno) or DEFINED(fpc_mcu_arduinonano))}
    {$Fatal Invalid controller type, expected: atmega328p, arduinouno, or arduinonano}
  {$ENDIF}
{$ENDIF}

{$MODE objfpc} {$H-}

{
  Based on https://github.com/PaulStoffregen/OneWire
  Ported to Pascal by Andrzej Karwowski 2026.

  ToDo: place const arrays in progmem

  Original copyright and license notice:

  Copyright (c) 2007, Jim Studt  (original old version - many contributors since)
  OneWire has been maintained by Paul Stoffregen (paul@pjrc.com) since
  January 2010.

  Permission is hereby granted, free of charge, to any person obtaining
  a copy of this software and associated documentation files (the
  "Software"), to deal in the Software without restriction, including
  without limitation the rights to use, copy, modify, merge, publish,
  distribute, sublicense, and/or sell copies of the Software, and to
  permit persons to whom the Software is furnished to do so, subject to
  the following conditions:

  The above copyright notice and this permission notice shall be
  included in all copies or substantial portions of the Software.

  THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND,
  EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
  MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
  NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS BE
  LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION
  OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN CONNECTION
  WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.

  The CRC code was excerpted and inspired by the Dallas Semiconductor
  sample code bearing this copyright:

  Copyright (C) 2000 Dallas Semiconductor Corporation, All Rights Reserved.

  Permission is hereby granted, free of charge, to any person obtaining a
  copy of this software and associated documentation files (the "Software"),
  to deal in the Software without restriction, including without limitation
  the rights to use, copy, modify, merge, publish, distribute, sublicense,
  and/or sell copies of the Software, and to permit persons to whom the
  Software is furnished to do so, subject to the following conditions:

  The above copyright notice and this permission notice shall be included
  in all copies or substantial portions of the Software.

  THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS
  OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
  MERCHANTABILITY,  FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT.
  IN NO EVENT SHALL DALLAS SEMICONDUCTOR BE LIABLE FOR ANY CLAIM, DAMAGES
  OR OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE,
  ARISING FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR
  OTHER DEALINGS IN THE SOFTWARE.

  Except as contained in this notice, the name of Dallas Semiconductor
  shall not be used except as stated in the Dallas Semiconductor
  Branding Policy.
}

interface

uses
  timer;

type
  TOneWireAddress = array[0..7] of UInt8;

  TOneWire = object
  private
    FBitMask: UInt8;
    FPortReg: PUInt8; // Pointer to PORTx register
    FDdrReg:  PUInt8; // Pointer to DDRx register
    FPinReg:  PUInt8; // Pointer to PINx register

    // variables for ROM Search algorithm
    ROM_NO: TOneWireAddress;
    LastDiscrepancy: UInt8;
    LastFamilyDiscrepancy: UInt8;
    LastDeviceFlag: Boolean;

    procedure DirectInput; inline;
    procedure DirectOutput; inline;
    procedure DirectWriteLow; inline;
    procedure DirectWriteHigh; inline;
    function DirectRead: Byte; inline;
  public
    procedure Start(Pin: UInt8); //originally begin

    // main operations

    // Perform a 1-Wire reset cycle. Returns 1 if a device responds
    // with a presence pulse.  Returns 0 if there is no device or the
    // bus is shorted or otherwise held low for more than 250uS
    function Reset: Boolean;
    // Write a bit. The bus is always left powered at the end, see
    // note in write() about that.
    procedure Write_Bit(V: UInt8);
    function Read_Bit: UInt8;
    // Write a byte. If 'power' is one then the wire is held high at
    // the end for parasitically powered devices. You are responsible
    // for eventually depowering it by calling depower() or doing
    // another read or write.
    procedure Write(V: UInt8; Power: Boolean = False);
    procedure Write_Bytes(const BufPtr: PUInt8; Count: UInt16; Power: Boolean = False);
    // Read a byte
    function Read: UInt8;
    procedure Read_Bytes(const BufPtr: PUint8; Count: UInt16);

    // addressing of devices

    // Issue a 1-Wire rom select command, you do the reset first.
    procedure Select(const Rom: TOneWireAddress);
    // Issue a 1-Wire rom skip command, to address all on bus.
    procedure Skip;
    // Stop forcing power onto the bus. You only need to do this if
    // you used the 'power' flag to write() or used a write_bit() call
    // and aren't about to do another read or write. You would rather
    // not leave this powered if you don't have to, just in case
    // someone shorts your bus.
    procedure Depower;

    // searching devices

    // Clear the search state so that if will start from the beginning again.
    procedure Reset_Search;
    // Setup the search to find the device type 'family_code' on the next call
    // to search(*newAddr) if it is present.
    procedure Target_Search(FamilyCode: UInt8);
    // Look for the next device. Returns 1 if a new address has been
    // returned. A zero might mean that the bus is shorted, there are
    // no devices, or you have already retrieved all of them.  It
    // might be a good idea to check the CRC to make sure you didn't
    // get garbage.  The order is deterministic. You will always get
    // the same devices in the same order.
    function Search(var NewAddr: TOneWireAddress; SearchMode: Boolean = True): Boolean;

    // Compute a Dallas Semiconductor 8 bit CRC, these are used in the
    // ROM and scratchpad registers.
    function CRC8(const Addr: PUInt8; Len: UInt8): Byte; static;
    // Compute the 1-Wire CRC16 and compare it against the received CRC.
    // Example usage (reading a DS2408):
    //    // Put everything in a buffer so we can compute the CRC easily.
    //    uint8_t buf[13];
    //    buf[0] = 0xF0;    // Read PIO Registers
    //    buf[1] = 0x88;    // LSB address
    //    buf[2] = 0x00;    // MSB address
    //    WriteBytes(net, buf, 3);    // Write 3 cmd bytes
    //    ReadBytes(net, buf+3, 10);  // Read 6 data bytes, 2 0xFF, 2 CRC16
    //    if (!CheckCRC16(buf, 11, &buf[11])) {
    //        // Handle error.
    //    }
    //
    // @param input - Array of bytes to checksum.
    // @param len - How many bytes to use.
    // @param inverted_crc - The two CRC16 bytes in the received data.
    //                       This should just point into the received data,
    //                       *not* at a 16-bit integer.
    // @param crc - The crc starting value (optional)
    // @return True, iff the CRC matches.
    // Compute a Dallas Semiconductor 16 bit CRC.  This is required to check
    // the integrity of data received from many 1-Wire devices.  Note that the
    // CRC computed here is *not* what you'll get from the 1-Wire network,
    // for two reasons:
    //   1) The CRC is transmitted bitwise inverted.
    //   2) Depending on the endian-ness of your processor, the binary
    //      representation of the two-byte return value may have a different
    //      byte order than the two bytes you get from 1-Wire.
    // @param input - Array of bytes to checksum.
    // @param len - How many bytes to use.
    // @param crc - The crc starting value (optional)
    // @return The CRC16, as defined by Dallas Semiconductor.
    function CRC16(const Input: PUInt8; Len: UInt16; CRC: Word = 0): Word;
    function Check_CRC16(const Input: PUInt8; Len: UInt16; const InvertedCRC: array of UInt8; CRC: UInt16 = 0): Boolean;
  end;

var
  OW: TOneWire;

implementation

const
  // Dow-CRC using polynomial X^8 + X^5 + X^4 + X^0
  // Tiny 2x16 entry CRC table created by Arjen Lentz
  // See http://lentz.com.au/blog/calculating-crc-with-a-tiny-32-entry-lookup-table

  //originally in progmem
  dscrc2x16_table: array[0..31] of UInt8 = (
    $00, $5E, $BC, $E2, $61, $3F, $DD, $83,
    $C2, $9C, $7E, $20, $A3, $FD, $1F, $41,
    $00, $9D, $23, $BE, $46, $DB, $65, $F8,
    $8C, $11, $AF, $32, $CA, $57, $E9, $74
  );

  // array for quick calculating of CRC16
  oddparity: array[0..15] of UInt8 = (
    0, 1, 1, 0, 1, 0, 0, 1, 1, 0, 0, 1, 0, 1, 1, 0
  );

{ inline procedures for direct access to ATmega328P (Arduino Uno) registers }

procedure TOneWire.DirectInput;
begin
  FDdrReg^ := FDdrReg^ and (not FBitMask);
end;

procedure TOneWire.DirectOutput;
begin
  FDdrReg^ := FDdrReg^ or FBitMask;
end;

procedure TOneWire.DirectWriteLow;
begin
  FPortReg^ := FPortReg^ and (not FBitMask);
end;

procedure TOneWire.DirectWriteHigh;
begin
  FPortReg^ := FPortReg^ or FBitMask;
end;

function TOneWire.DirectRead: Byte;
begin
  if (FPinReg^ and FBitMask) <> 0 then
    Result := 1
  else
    Result := 0;
end;

{ initialization of ATmega328P pin (Arduino Uno: D0..D13 and A0..A5 as D14..D19) }
procedure TOneWire.Start(Pin: UInt8);
begin
  if Pin <= 7 then
  begin
    // Port D (D0..D7)
    FBitMask := 1 shl Pin;
    FPortReg := @PORTD;
    FDdrReg  := @DDRD;
    FPinReg  := @PIND;
  end
  else if Pin <= 13 then
  begin
    // Port B (D8..D13)
    FBitMask := 1 shl (Pin - 8);
    FPortReg := @PORTB;
    FDdrReg  := @DDRB;
    FPinReg  := @PINB;
  end
  else if Pin <= 19 then
  begin
    // Port C (A0..A5 as D14..D19)
    FBitMask := 1 shl (Pin - 14);
    FPortReg := @PORTC;
    FDdrReg  := @DDRC;
    FPinReg  := @PINC;
  end
  else
    Exit; // unsupported pin

  // set pin as input (equivalent of pinMode(pin, INPUT))
  DirectInput;
  DirectWriteLow;
  Reset_Search;
end;

function TOneWire.Reset: Boolean;
var
  R: UInt8;
  Retries: UInt8;
begin
  Retries := 125;

  asm cli end;
  DirectInput;
  asm sei end;

  // wait for high state
  repeat
    Dec(Retries);
    if Retries = 0 then
      Exit(False);
    delayMicroseconds(2);
  until DirectRead <> 0;

  asm cli end;
  DirectWriteLow;
  DirectOutput; // Force a low state (0)
  asm sei end;

  delayMicroseconds(480);

  asm cli end;
  DirectInput; // Release the line (the pull-up resistor will set it to a high state)
  delayMicroseconds(70);
  R := DirectRead;
  asm sei end;

  delayMicroseconds(410);
  Result := (R = 0); // 0 means Presence Pulse from slave device
end;

procedure TOneWire.Write_Bit(V: UInt8);
begin
  if (V and 1) <> 0 then
  begin
    asm cli end;
    DirectWriteLow;
    DirectOutput;
    delayMicroseconds(10);
    DirectWriteHigh;
    asm sei end;
    delayMicroseconds(55);
  end
  else
  begin
    asm cli end;
    DirectWriteLow;
    DirectOutput;
    delayMicroseconds(65);
    DirectWriteHigh;
    asm sei end;
    delayMicroseconds(5);
  end;
end;

function TOneWire.Read_Bit: UInt8;
begin
  asm cli end;
  DirectOutput;
  DirectWriteLow;
  delayMicroseconds(3);
  DirectInput; // Release the pin, allow the slave device to drive the line
  delayMicroseconds(10);
  Result := DirectRead;
  asm sei end;
  delayMicroseconds(53);
end;

procedure TOneWire.Write(V: UInt8; Power: Boolean = False);
var
  BitMask: UInt8;
begin
  BitMask := $01;
  while BitMask <> 0 do
  begin
    if (BitMask and V) <> 0 then
      Write_Bit(1)
    else
      Write_Bit(0);
    BitMask := BitMask shl 1;
  end;

  if not Power then
  begin
    asm cli end;
    DirectInput;
    DirectWriteLow;
    asm sei end;
  end;
end;

procedure TOneWire.Write_Bytes(const BufPtr: PUInt8; Count: UInt16; Power: Boolean = False);
var
  I: UInt16;
begin
  for I := 0 to Count - 1 do
    Write(BufPtr[I], False);

  if not Power then
  begin
    asm cli end;
    DirectInput;
    DirectWriteLow;
    asm sei end;
  end;
end;

function TOneWire.Read: UInt8;
var
  BitMask: UInt8;
  R: UInt8;
begin
  R := 0;
  BitMask := $01;
  while BitMask <> 0 do
  begin
    if Read_Bit <> 0 then
      R := R or BitMask;
    BitMask := BitMask shl 1;
  end;
  Result := R;
end;

procedure TOneWire.Read_Bytes(const BufPtr: PUint8; Count: UInt16);
var
  I: UInt16;
begin
  for I := 0 to Count - 1 do
    BufPtr[I]:= Read;
end;

procedure TOneWire.Select(const Rom: TOneWireAddress);
var
  I: UInt8;
begin
  Write($55); // Match ROM command
  for I := 0 to 7 do
    Write(Rom[I]);
end;

procedure TOneWire.Skip;
begin
  Write($CC); // Skip ROM command
end;

procedure TOneWire.Depower;
begin
  asm cli end;
  DirectInput;
  asm sei end;
end;

procedure TOneWire.Reset_Search;
var
  I: UInt8;
begin
  LastDiscrepancy := 0;
  LastDeviceFlag := False;
  LastFamilyDiscrepancy := 0;
  for I := 0 to 7 do
    ROM_NO[I] := 0;
end;

procedure TOneWire.Target_Search(FamilyCode: Byte);
var
  I: UInt8;
begin
  ROM_NO[0] := FamilyCode;
  for I := 1 to 7 do
    ROM_NO[I] := 0;
  LastDiscrepancy := 64;
  LastFamilyDiscrepancy := 0;
  LastDeviceFlag := False;
end;

function TOneWire.Search(var NewAddr: TOneWireAddress; SearchMode: Boolean = True): Boolean;
var
  IdBitNumber: UInt8;
  LastZero, RomByteNumber: UInt8;
  SearchResult: Boolean;
  IdBit, CmpIdBit: UInt8;
  RomByteMask, SearchDirection: UInt8;
  I: UInt8;
begin
  IdBitNumber := 1;
  LastZero := 0;
  RomByteNumber := 0;
  RomByteMask := 1;
  SearchResult := False;

  if not LastDeviceFlag then
  begin
    if not Reset then
    begin
      LastDiscrepancy := 0;
      LastDeviceFlag := False;
      LastFamilyDiscrepancy := 0;
      Exit(False);
    end;

    if SearchMode then
      Write($F0)  // Normal Search
    else
      Write($EC); // Conditional Search (Alarm)

    repeat
      IdBit := Read_Bit;
      CmpIdBit := Read_Bit;

      if (IdBit = 1) and (CmpIdBit = 1) then
        Break
      else
      begin
        if IdBit <> CmpIdBit then
          SearchDirection := IdBit
        else
        begin
          if IdBitNumber < LastDiscrepancy then
          begin
            if (ROM_NO[RomByteNumber] and RomByteMask) > 0 then
              SearchDirection := 1
            else
              SearchDirection := 0;
          end
          else
          begin
            if IdBitNumber = LastDiscrepancy then
              SearchDirection := 1
            else
              SearchDirection := 0;
          end;

          if SearchDirection = 0 then
          begin
            LastZero := IdBitNumber;
            if LastZero < 9 then
              LastFamilyDiscrepancy := LastZero;
          end;
        end;

        if SearchDirection = 1 then
          ROM_NO[RomByteNumber] := ROM_NO[RomByteNumber] or RomByteMask
        else
          ROM_NO[RomByteNumber] := ROM_NO[RomByteNumber] and (not RomByteMask);

        Write_Bit(SearchDirection);

        Inc(IdBitNumber);
        RomByteMask := RomByteMask shl 1;

        if RomByteMask = 0 then
        begin
          Inc(RomByteNumber);
          RomByteMask := 1;
        end;
      end;
    until RomByteNumber >= 8;

    if not (IdBitNumber < 65) then
    begin
      LastDiscrepancy := LastZero;
      if LastDiscrepancy = 0 then
        LastDeviceFlag := True;
      SearchResult := True;
    end;
  end;

  if (not SearchResult) or (ROM_NO[0] = 0) then
  begin
    LastDiscrepancy := 0;
    LastDeviceFlag := False;
    LastFamilyDiscrepancy := 0;
    SearchResult := False;
  end
  else
  begin
    for I := 0 to 7 do
      NewAddr[I] := ROM_NO[I];
  end;

  Result := SearchResult;
end;

function TOneWire.CRC8(const Addr: PUInt8; Len: UInt8): UInt8;
var
  CRC: UInt8;
  I: UInt8;
  InByte: UInt8;
begin
  CRC := 0;
  for I := 0 to Len - 1 do
  begin
    InByte := Addr[I];
    CRC := InByte xor CRC;
    CRC := dscrc2x16_table[CRC and $0F] xor dscrc2x16_table[16 + ((CRC shr 4) and $0F)];
  end;
  Result := CRC;
end;

function TOneWire.CRC16(const Input: PUInt8; Len: UInt16; CRC: UInt16 = 0): UInt16;
var
  I: UInt16;
  CData: UInt16;
begin
  for I := 0 to Len - 1 do
  begin
    CData := (Input[I] xor CRC) and $FF;
    CRC := CRC shr 8;

    if (oddparity[CData and $0F] xor oddparity[CData shr 4]) <> 0 then
      CRC := CRC xor $C001;

    CData := CData shl 6;
    CRC := CRC xor CData;
    CData := CData shl 1;
    CRC := CRC xor CData;
  end;
  Result := CRC;
end;

function TOneWire.Check_CRC16(const Input: PUInt8; Len: UInt16; const InvertedCRC: array of UInt8; CRC: UInt16 = 0): Boolean;
var
  CalcCRC: UInt16;
begin
  CalcCRC := not CRC16(Input, Len, CRC);
  Result := ((CalcCRC and $FF) = InvertedCRC[0]) and ((CalcCRC shr 8) = InvertedCRC[1]);
end;

end.

