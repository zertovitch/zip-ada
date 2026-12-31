--  Zstandard decompression. Dictionaries are not supported.

with Interfaces;

generic
  with function Read_Byte return Interfaces.Unsigned_8;
  with procedure Write (data : Byte_Array);  --  Decompressed data, by blocks

procedure Zstandard.Decoding
  (compressed_size : Interfaces.Unsigned_64;
   --  Exact size of the compressed data (all frames).
   size_is_known   : Boolean := True;
   --  If False, decoding stops after the first Zstandard frame.
   max_window_size : Interfaces.Unsigned_64 := 16#800_0000#);  --  128 MiB
