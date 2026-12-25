--  Legal licensing note:

--  Copyright (c) 2026 Gautier de Montmollin (maintainer of the Ada version)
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

--  NB: this is the MIT License, as found 21-Aug-2016 on the site
--  http://www.opensource.org/licenses/mit-license.php

--  Port of the PPMd compression format by Claude Sonnet 5.6 medium, 22-Dec-2026.
--  All comments below are the original ones.
---------------------------------------------

--  Ada port of Ppmd8Enc.c (public domain). See PPMd for the origin of the code.

procedure PPMd8.Encoding (m : in out Model) is

  use Interfaces;

  kTop : constant U32 := 2 ** 24;
  kBot : constant U32 := 2 ** 15;

  low   : U32 := 0;
  width : U32 := 16#FFFF_FFFF#;  --  Range of the range coder

  procedure Shift_Low is
  begin
    Write_Byte (U8 (Shift_Right (low, 24)));
    low := Shift_Left (low, 8);
  end Shift_Low;

  procedure Normalize is
  begin
    loop
      if (low xor (low + width)) >= kTop then
        exit when width >= kBot;
        width := (0 - low) and (kBot - 1);
      end if;
      Shift_Low;
      width := Shift_Left (width, 8);
    end loop;
  end Normalize;

  procedure Encode_Range (start, size, total : U32) is
  begin
    width := width / total;
    low := low + start * width;
    width := width * size;
  end Encode_Range;

  --  value = -1 encodes the end marker.
  procedure Encode_Symbol (value : Integer) is
    masked : array (U32 range 0 .. 255) of Boolean;  --  Set up only in case of escape
    mc : U32 := m.min_context;
    s, sum, total, start, num_masked, esc_freq : U32;
    see : See_Choice;
    row, column : Natural;

    function Matches (state : U32) return Boolean is
      (Integer (PPMd8.Symbol (m, state)) = value);
  begin
    if Num_Stats (m, mc) /= 0 then
      s := Stats (m, mc);
      total := U32'Min (Summ_Freq (m, mc), width);
      sum := 0;
      for i in 0 .. Num_Stats (m, mc) loop
        if Matches (s) then
          Encode_Range (sum, Freq (m, s), total);
          Normalize;
          m.found_state := s;
          if i = 0 then
            Update_1_0 (m);
          else
            m.prev_success := 0;
            Update_1 (m);
          end if;
          return;
        end if;
        sum := sum + Freq (m, s);
        s := s + 6;
      end loop;
      --  Escape: exclude all symbols of this context
      masked := (others => False);
      s := Stats (m, mc);
      for i in 0 .. Num_Stats (m, mc) loop
        masked (PPMd8.Symbol (m, s)) := True;
        s := s + 6;
      end loop;
      m.prev_success := 0;
      Encode_Range (sum, total - sum, total);
    else
      s := mc + 2;
      Get_Bin_Indices (m, row, column);
      declare
        prob : U32 := m.bin_summ (row, column);
        bound : constant U32 := Shift_Right (width, 14) * prob;
      begin
        prob := prob - Shift_Right (prob + 32, 7);
        if Matches (s) then
          m.bin_summ (row, column) := prob + 128;
          width := bound;
          Normalize;
          Update_Bin (m, s);
          return;
        end if;
        m.bin_summ (row, column) := prob;
        m.init_esc := Exp_Escape (Shift_Right (prob, 10));
        low := low + bound;
        width := (width and not U32'(2 ** 14 - 1)) - bound;
      end;
      masked := (others => False);
      masked (PPMd8.Symbol (m, s)) := True;
      m.prev_success := 0;
    end if;

    --  Escape to shorter contexts until the symbol is found
    loop
      Normalize;
      mc := m.min_context;
      num_masked := Num_Stats (m, mc);
      loop
        m.order_fall := m.order_fall + 1;
        if Suffix (m, mc) = 0 then
          return;  --  End marker
        end if;
        mc := Suffix (m, mc);
        exit when Num_Stats (m, mc) /= num_masked;
      end loop;
      m.min_context := mc;
      Make_Escape_Frequency (m, num_masked, see, esc_freq);

      s := Stats (m, mc);
      sum := 0;
      start := 0;
      declare
        found : U32 := 0;
      begin
        for i in 0 .. Num_Stats (m, mc) loop
          if not masked (PPMd8.Symbol (m, s)) then
            if Matches (s) then
              found := s;
              start := sum;
            end if;
            sum := sum + Freq (m, s);
          end if;
          s := s + 6;
        end loop;
        total := sum + esc_freq;
        if found /= 0 then
          See_Success (m, see);
          m.found_state := found;
          Encode_Range (start, Freq (m, found), U32'Min (total, width));
          Normalize;
          Update_2 (m);
          return;
        end if;
      end;
      See_Escape (m, see, total);
      total := U32'Min (total, width);
      Encode_Range (sum, total - sum, total);
      s := Stats (m, mc);
      for i in 0 .. Num_Stats (m, mc) loop
        masked (PPMd8.Symbol (m, s)) := True;
        s := s + 6;
      end loop;
    end loop;
  end Encode_Symbol;

begin
  while More_Bytes loop
    Encode_Symbol (Integer (Read_Byte));
  end loop;
  Encode_Symbol (-1);
  for i in 1 .. 4 loop
    Shift_Low;
  end loop;
end PPMd8.Encoding;
