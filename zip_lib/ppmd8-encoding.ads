--  PPMd (variant I) encoder. The output is a raw stream with an end marker.

generic
  with function Read_Byte return Interfaces.Unsigned_8;
  with function More_Bytes return Boolean;
  with procedure Write_Byte (b : Interfaces.Unsigned_8);

procedure PPMd8.Encoding (m : in out Model);
