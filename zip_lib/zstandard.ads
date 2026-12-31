--  Zstandard (RFC 8878) compressed data format.
--
--  Legal licensing note:
--
--  MIT License, same terms as the rest of Zip-Ada.
--  Written from the specification RFC 8878.

with Interfaces;

package Zstandard is

  type Byte_Array is array (Natural range <>) of Interfaces.Unsigned_8;

  Zstandard_Error         : exception;  --  Corrupted or truncated data
  Zstandard_Not_Supported : exception;  --  Dictionary, or window too large

end Zstandard;
