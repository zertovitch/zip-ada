--  PPMd (variant I) decoder, for a raw stream with an end marker.

generic
  with function Read_Byte return Interfaces.Unsigned_8;
  with procedure Write_Byte (b : Interfaces.Unsigned_8);

procedure PPMd8.Decoding (m : in out Model);
