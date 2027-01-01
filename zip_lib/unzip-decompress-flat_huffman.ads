--  UnZip.Decompress.Flat_Huffman
---------------------------------
--  Huffman tree as a flat structure.
--  Programmed by Claude AI Sonnet 5.6 medium

--  Legal licensing note:

--  Copyright (c) 2027 Gautier de Montmollin (maintainer)
--  SWITZERLAND

--  Permission is hereby granted, free of charge, to any person obtaining a copy
--  of this software and associated documentation files (the "Software"), to deal
--  in the Software without restriction, including without limitation the rights
--  to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
--  copies of the Software, and to permit persons to whom the Software is
--  furnished to do so, subject to the following conditions:

--  The above copyright notice and this permission notice shall be included in
--  all copies or substantial portions of the Software.

--  THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
--  IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
--  FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
--  AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
--  LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
--  OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN
--  THE SOFTWARE.

--  NB: this is the MIT License, as found on the site
--  http://www.opensource.org/licenses/mit-license.php

----------------------------------------------------------------------------------------------

--  Flat decoding tables for the Deflate and Deflate_64 formats.
--
--  A table is a single array: a root table indexed by the next "root_bits"
--  bits of the stream, followed by second-level tables for the longer codes.
--  There is no heap allocation, and nothing to free.

with Interfaces;

private package UnZip.Decompress.Flat_Huffman is

  --  Values of the field "op":
  max_extra_bits : constant := 16;  --  0 .. 16: length or distance, number of extra bits
  literal_symbol : constant := 32;  --  Also used for the code lengths' alphabet
  end_of_block   : constant := 33;
  invalid_code   : constant := 34;
  sub_table      : constant := 64;  --  64 + k: second-level table indexed by k bits

  type Table_Entry is record
    bits  : Interfaces.Unsigned_8;   --  Number of bits of the code to be dumped
    op    : Interfaces.Unsigned_8;
    value : Interfaces.Unsigned_16;  --  Literal, base value or sub-table position
  end record;

  for Table_Entry'Size use 32;

  max_code_bits : constant := 15;
  max_symbols   : constant := 288;
  table_size    : constant := 4096;  --  Enough for any set of 288 codes with 9 root bits

  type Decoding_Table is array (Natural range 0 .. table_size - 1) of Table_Entry;

  type Alphabet is (code_lengths, literals_and_lengths, distances);

  type Code_Length_Array is array (Natural range <>) of Natural;

  procedure Build
    (lengths    : in     Code_Length_Array;  --  Code length for each symbol, 0 = unused
     kind       : in     Alphabet;
     deflate_64 : in     Boolean;
     table      :    out Decoding_Table;
     root_bits  : in out Natural;            --  In: wished; out: actual
     incomplete :    out Boolean);

  table_error : exception;  --  Over-subscribed set of codes

end UnZip.Decompress.Flat_Huffman;
