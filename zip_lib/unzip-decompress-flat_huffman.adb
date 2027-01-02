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

package body UnZip.Decompress.Flat_Huffman is

  use Interfaces;

  --  Base values and extra bits for length codes 257 .. 285

  length_base : constant array (257 .. 285) of Unsigned_16 :=
    (3,  4,  5,  6,  7,  8,  9,  10,  11,  13,  15,  17,  19,  23,  27,  31,
     35, 43, 51, 59, 67, 83, 99, 115, 131, 163, 195, 227, 258);

  length_extra : constant array (257 .. 285) of Unsigned_8 :=
    (0, 0, 0, 0, 0, 0, 0, 0, 1, 1, 1, 1, 2, 2, 2, 2,
     3, 3, 3, 3, 4, 4, 4, 4, 5, 5, 5, 5, 0);

  --  Same for distance codes 0 .. 29 (30 and 31: Deflate_64 only)

  distance_base : constant array (0 .. 31) of Unsigned_16 :=
    (1,     2,     3,     4,     5,    7,    9,    13,    17,    25,   33,
     49,    65,    97,    129,   193,  257,  385,  513,   769,   1025, 1537,
     2049,  3073,  4097,  6145,  8193, 12289, 16385, 24577, 32769, 49153);

  distance_extra : constant array (0 .. 31) of Unsigned_8 :=
    (0, 0, 0, 0, 1, 1, 2, 2, 3, 3, 4, 4, 5, 5, 6, 6,
     7, 7, 8, 8, 9, 9, 10, 10, 11, 11, 12, 12, 13, 13, 14, 14);

  --  Each byte with its bits in reverse order

  reversed_byte : constant array (0 .. 255) of Unsigned_8 :=
    (0, 128,  64, 192,  32, 160,  96, 224,  16, 144,  80, 208,  48, 176, 112, 240,
     8, 136,  72, 200,  40, 168, 104, 232,  24, 152,  88, 216,  56, 184, 120, 248,
     4, 132,  68, 196,  36, 164, 100, 228,  20, 148,  84, 212,  52, 180, 116, 244,
    12, 140,  76, 204,  44, 172, 108, 236,  28, 156,  92, 220,  60, 188, 124, 252,
     2, 130,  66, 194,  34, 162,  98, 226,  18, 146,  82, 210,  50, 178, 114, 242,
    10, 138,  74, 202,  42, 170, 106, 234,  26, 154,  90, 218,  58, 186, 122, 250,
     6, 134,  70, 198,  38, 166, 102, 230,  22, 150,  86, 214,  54, 182, 118, 246,
    14, 142,  78, 206,  46, 174, 110, 238,  30, 158,  94, 222,  62, 190, 126, 254,
     1, 129,  65, 193,  33, 161,  97, 225,  17, 145,  81, 209,  49, 177, 113, 241,
     9, 137,  73, 201,  41, 169, 105, 233,  25, 153,  89, 217,  57, 185, 121, 249,
     5, 133,  69, 197,  37, 165, 101, 229,  21, 149,  85, 213,  53, 181, 117, 245,
    13, 141,  77, 205,  45, 173, 109, 237,  29, 157,  93, 221,  61, 189, 125, 253,
     3, 131,  67, 195,  35, 163,  99, 227,  19, 147,  83, 211,  51, 179, 115, 243,
    11, 139,  75, 203,  43, 171, 107, 235,  27, 155,  91, 219,  59, 187, 123, 251,
     7, 135,  71, 199,  39, 167, 103, 231,  23, 151,  87, 215,  55, 183, 119, 247,
    15, 143,  79, 207,  47, 175, 111, 239,  31, 159,  95, 223,  63, 191, 127, 255);

  procedure Build
    (lengths    : in     Code_Length_Array;
     kind       : in     Alphabet;
     deflate_64 : in     Boolean;
     table      :    out Decoding_Table;
     root_bits  : in out Natural;
     incomplete :    out Boolean)
  is
    subtype Length_Range is Natural range 0 .. max_code_bits;

    count, next_code : array (Length_Range) of Natural := (others => 0);

    --  Codes, bit-reversed since Deflate stores them starting with the MSB.
    reversed : array (0 .. max_symbols - 1) of Natural := (others => 0);

    invalid_entry : constant Table_Entry := (bits => 0, op => invalid_code, value => 0);

    min_len : Length_Range := max_code_bits;
    max_len : Length_Range := 0;
    left    : Integer := 1;  --  Number of unused codes
    code    : Natural := 0;

    function Symbol_Entry (symbol, bits : Natural) return Table_Entry is
      b : constant Unsigned_8 := Unsigned_8 (bits);
    begin
      case kind is
        when code_lengths =>
          return (b, literal_symbol, Unsigned_16 (symbol));
        when literals_and_lengths =>
          if symbol < 256 then
            return (b, literal_symbol, Unsigned_16 (symbol));
          elsif symbol = 256 then
            return (b, end_of_block, 0);
          elsif symbol > 285 then
            return (b, invalid_code, 0);
          elsif symbol = 285 and deflate_64 then
            return (b, 16, 3);
          else
            return (b, length_extra (symbol), length_base (symbol));
          end if;
        when distances =>
          if symbol > 31 or else (symbol > 29 and not deflate_64) then
            return (b, invalid_code, 0);
          else
            return (b, distance_extra (symbol), distance_base (symbol));
          end if;
      end case;
    end Symbol_Entry;

  begin
    if lengths'Length > max_symbols then
      raise table_error;
    end if;

    for len of lengths loop
      if len > max_code_bits then
        raise table_error;
      end if;
      count (len) := count (len) + 1;
    end loop;

    if count (0) = lengths'Length then
      --  No code at all. It is legal as long as the table is never used.
      root_bits  := 0;
      table (0)  := invalid_entry;
      incomplete := False;
      return;
    end if;

    for len in 1 .. max_code_bits loop
      left := left * 2 - count (len);
      if left < 0 then
        raise table_error;
      end if;
      if count (len) > 0 then
        min_len := Natural'Min (min_len, len);
        max_len := len;
      end if;
    end loop;
    incomplete := left > 0 and max_len > 1;

    root_bits := Natural'Max (min_len, Natural'Min (root_bits, max_len));

    --  First code of each length (canonical Huffman code)
    count (0) := 0;
    for len in 1 .. max_code_bits loop
      code := (code + count (len - 1)) * 2;
      next_code (len) := code;
    end loop;

    declare
      root_size : constant Natural := 2 ** root_bits;

      --  Number of index bits of the second-level table, for each root entry
      sub_bits : array (0 .. root_size - 1) of Natural := (others => 0);

      next_free : Natural := root_size;
      len, c, r, prefix, i, step, base, size : Natural;
    begin
      table (0 .. root_size - 1) := (others => invalid_entry);

      --  Pass 1: assign the codes, find the size of the second-level tables
      for s in 0 .. lengths'Length - 1 loop
        len := lengths (lengths'First + s);
        if len > 0 then
          c := next_code (len);
          next_code (len) := c + 1;
          --  Reverse the 16 bits of the code, then keep the "len" upper ones.
          r := (Natural (reversed_byte (c mod 256)) * 256 +
                Natural (reversed_byte (c / 256))) / 2 ** (16 - len);
          reversed (s) := r;
          if len > root_bits then
            prefix := r mod root_size;
            sub_bits (prefix) := Natural'Max (sub_bits (prefix), len - root_bits);
          end if;
        end if;
      end loop;

      --  Place the second-level tables after the root table
      for p in sub_bits'Range loop
        if sub_bits (p) > 0 then
          size := 2 ** sub_bits (p);
          if next_free + size > table_size then
            raise table_error;
          end if;
          table (p) :=
            (Unsigned_8 (root_bits), Unsigned_8 (sub_table + sub_bits (p)), Unsigned_16 (next_free));
          table (next_free .. next_free + size - 1) := (others => invalid_entry);
          next_free := next_free + size;
        end if;
      end loop;

      --  Pass 2: fill the entries
      for s in 0 .. lengths'Length - 1 loop
        len := lengths (lengths'First + s);
        if len > 0 then
          r := reversed (s);
          if len <= root_bits then
            i    := r;
            step := 2 ** len;
            base := 0;
            size := root_size;
          else
            prefix := r mod root_size;
            i    := r / root_size;
            step := 2 ** (len - root_bits);
            base := Natural (table (prefix).value);
            size := 2 ** sub_bits (prefix);
            len  := len - root_bits;
          end if;
          declare
            e : constant Table_Entry := Symbol_Entry (s, len);
          begin
            while i < size loop
              table (base + i) := e;
              i := i + step;
            end loop;
          end;
        end if;
      end loop;
    end;
  end Build;

end UnZip.Decompress.Flat_Huffman;
