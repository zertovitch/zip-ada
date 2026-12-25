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

--  Ada port of Ppmd8Dec.c (public domain). See PPMd for the origin of the code.

procedure PPMd8.Decoding (m : in out Model) is

  use Interfaces;

  kTop : constant U32 := 2 ** 24;
  kBot : constant U32 := 2 ** 15;

  End_Marker : constant := -1;

  low, code : U32 := 0;
  width     : U32 := 16#FFFF_FFFF#;  --  Range of the range coder

  procedure Normalize is
  begin
    loop
      if (low xor (low + width)) >= kTop then
        exit when width >= kBot;
        width := (0 - low) and (kBot - 1);
      end if;
      code := Shift_Left (code, 8) or U32 (Read_Byte);
      width := Shift_Left (width, 8);
      low := Shift_Left (low, 8);
    end loop;
  end Normalize;

  procedure Remove_Range (start, size : U32) is
    base : constant U32 := start * width;
  begin
    low := low + base;
    code := code - base;
    width := width * size;
  end Remove_Range;

  procedure Data_Error is
  begin
    raise PPMd_Error with "Invalid compressed data";
  end Data_Error;

  function Threshold (total : U32) return U32 is
  begin
    if total = 0 then
      Data_Error;
    end if;
    width := width / total;
    if width = 0 then
      Data_Error;
    end if;
    return code / width;
  end Threshold;

  function Decode_Symbol return Integer is
    masked : array (U32 range 0 .. 255) of Boolean;  --  Set up only in case of escape
    mc : U32 := m.min_context;
    s, sum, total, clipped, count, num_masked, esc_freq, sym : U32;
    see : See_Choice;
    row, column : Natural;
  begin
    if Num_Stats (m, mc) /= 0 then
      s := Stats (m, mc);
      total := U32'Min (Summ_Freq (m, mc), width);
      count := Threshold (total);
      sum := 0;
      for i in 0 .. Num_Stats (m, mc) loop
        if count < sum + Freq (m, s) then
          Remove_Range (sum, Freq (m, s));
          Normalize;
          m.found_state := s;
          sym := Symbol (m, s);
          if i = 0 then
            Update_1_0 (m);
          else
            m.prev_success := 0;
            Update_1 (m);
          end if;
          return Integer (sym);
        end if;
        sum := sum + Freq (m, s);
        s := s + 6;
      end loop;
      --  Escape: exclude all symbols of this context
      masked := (others => False);
      s := Stats (m, mc);
      for i in 0 .. Num_Stats (m, mc) loop
        masked (Symbol (m, s)) := True;
        s := s + 6;
      end loop;
      m.prev_success := 0;
      if count >= total then
        Data_Error;
      end if;
      Remove_Range (sum, total - sum);
    else
      s := mc + 2;
      Get_Bin_Indices (m, row, column);
      declare
        prob : U32 := m.bin_summ (row, column);
        bound : constant U32 := Shift_Right (width, 14) * prob;
      begin
        prob := prob - Shift_Right (prob + 32, 7);
        if code < bound then
          m.bin_summ (row, column) := prob + 128;
          width := bound;
          Normalize;
          sym := Symbol (m, s);
          Update_Bin (m, s);
          return Integer (sym);
        end if;
        m.bin_summ (row, column) := prob;
        m.init_esc := Exp_Escape (Shift_Right (prob, 10));
        low := low + bound;
        code := code - bound;
        width := (width and not U32'(2 ** 14 - 1)) - bound;
      end;
      masked := (others => False);
      masked (Symbol (m, s)) := True;
      m.prev_success := 0;
    end if;

    --  Escape to shorter contexts until a symbol is found
    loop
      Normalize;
      mc := m.min_context;
      num_masked := Num_Stats (m, mc);
      loop
        m.order_fall := m.order_fall + 1;
        if Suffix (m, mc) = 0 then
          return End_Marker;
        end if;
        mc := Suffix (m, mc);
        exit when Num_Stats (m, mc) /= num_masked;
      end loop;

      s := Stats (m, mc);
      sum := 0;
      for i in 0 .. Num_Stats (m, mc) loop
        if not masked (Symbol (m, s)) then
          sum := sum + Freq (m, s);
        end if;
        s := s + 6;
      end loop;

      m.min_context := mc;
      Make_Escape_Frequency (m, num_masked, see, esc_freq);
      total := sum + esc_freq;
      clipped := U32'Min (total, width);
      count := Threshold (clipped);

      if count < sum then
        s := Stats (m, mc);
        sum := 0;
        loop
          if not masked (Symbol (m, s)) then
            exit when count < sum + Freq (m, s);
            sum := sum + Freq (m, s);
          end if;
          s := s + 6;
        end loop;
        Remove_Range (sum, Freq (m, s));
        Normalize;
        See_Success (m, see);
        m.found_state := s;
        sym := Symbol (m, s);
        Update_2 (m);
        return Integer (sym);
      end if;

      if count >= clipped then
        Data_Error;
      end if;
      See_Escape (m, see, total);
      total := clipped;
      Remove_Range (sum, total - sum);
      s := Stats (m, mc);
      for i in 0 .. Num_Stats (m, mc) loop
        masked (Symbol (m, s)) := True;
        s := s + 6;
      end loop;
    end loop;
  end Decode_Symbol;

  symbol_read : Integer;

begin
  for i in 1 .. 4 loop
    code := Shift_Left (code, 8) or U32 (Read_Byte);
  end loop;
  if code = 16#FFFF_FFFF# then
    Data_Error;
  end if;
  loop
    symbol_read := Decode_Symbol;
    exit when symbol_read = End_Marker;
    Write_Byte (U8 (symbol_read));
  end loop;
end PPMd8.Decoding;
