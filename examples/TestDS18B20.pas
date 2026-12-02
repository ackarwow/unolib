program TestDS18B20;

{$mode objfpc}

uses
  hardwareserial, onewire, float32, timer;

const
  RAW16 = $41800000; // = 16.00

var
  Addr: TOneWireAddress;
  Data: array[0..8] of UInt8;
  RawTemp: Int16;
  Celsius: TRawFloat32;
  Buff: array[0..11] of char;
  Len: UInt8;
begin
  Serial.Start(9600);
  OW.Start(2);  // 1-Wire connected to D2 (with resistor 4.7k to 5V)

  while True do
  begin
    if not OW.Search(Addr) then
    begin
      OW.Reset_Search;
      delay(250);
      Continue;
    end;

    // Checking address (CRC8)
    if OW.CRC8(@Addr, 7) <> Addr[7] then
      Continue;

    // Checking family. DS18B20 = $28
    if Addr[0] <> $28 then Continue;

    // Start conversion of temperature
    OW.Reset;
    OW.Select(Addr);
    OW.Write($44, True); // Convert T

    Delay(750); // Time of conversion for 12-bit resolution

    OW.Reset;
    OW.Select(Addr);
    OW.Write($BE); // Read Scratchpad
    OW.Read_Bytes(@Data, 9);

    if OW.CRC8(@Data, 8) = Data[8] then
    begin
      RawTemp := (Int16(Data[1]) shl 8) or Data[0];
      Celsius := Float32Div(IntToFloat32(RawTemp), RAW16);

      Len:=Float32ToStr(Buff, SizeOf(Buff), 4, Celsius);
      Serial.WriteBuff(@Buff, Len);
      Serial.WriteChar(#10); //new line
    end;
  end;
end.
