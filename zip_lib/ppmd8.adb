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

--  See the specification for the origin of this code.

with Ada.Unchecked_Deallocation;

package body PPMd8 is

  use Interfaces;

  MAX_FREQ      : constant := 124;
  UNIT_SIZE     : constant := 12;
  NUM_INDEXES   : constant := 38;
  EMPTY_NODE    : constant U32 := 16#FFFF_FFFF#;
  FLAG_RESCALED : constant U32 := 4;
  FLAG_PREV_HIGH : constant U32 := 16;
  INT_BITS      : constant := 7;
  PERIOD_BITS   : constant := 7;
  BIN_SCALE     : constant := 2 ** (INT_BITS + PERIOD_BITS);

  -------------------
  -- Memory access --
  -------------------

  function Get_8 (m : Model; a : U32) return U32 is
  begin
    return U32 (m.pool (a));
  end Get_8;

  function Get_16 (m : Model; a : U32) return U32 is
  begin
    return U32 (m.pool (a)) or Shift_Left (U32 (m.pool (a + 1)), 8);
  end Get_16;

  function Get_32 (m : Model; a : U32) return U32 is
  begin
    return Get_16 (m, a) or Shift_Left (Get_16 (m, a + 2), 16);
  end Get_32;

  procedure Put_8 (m : in out Model; a, v : U32) with Inline is
  begin
    m.pool (a) := U8 (v and 255);
  end Put_8;

  procedure Put_16 (m : in out Model; a, v : U32) with Inline is
  begin
    Put_8 (m, a, v);
    Put_8 (m, a + 1, Shift_Right (v, 8));
  end Put_16;

  procedure Put_32 (m : in out Model; a, v : U32) with Inline is
  begin
    Put_16 (m, a, v);
    Put_16 (m, a + 2, Shift_Right (v, 16));
  end Put_32;

  procedure Set_Num_Stats (m : in out Model; c, v : U32) is begin Put_8  (m, c, v); end Set_Num_Stats;
  procedure Set_Flags     (m : in out Model; c, v : U32) is begin Put_8  (m, c + 1, v); end Set_Flags;
  procedure Set_Summ_Freq (m : in out Model; c, v : U32) is begin Put_16 (m, c + 2, v); end Set_Summ_Freq;
  procedure Set_Stats     (m : in out Model; c, v : U32) is begin Put_32 (m, c + 4, v); end Set_Stats;
  procedure Set_Symbol    (m : in out Model; s, v : U32) is begin Put_8  (m, s, v); end Set_Symbol;
  procedure Set_Freq      (m : in out Model; s, v : U32) is begin Put_8  (m, s + 1, v); end Set_Freq;
  procedure Set_Successor (m : in out Model; s, v : U32) is begin Put_32 (m, s + 2, v); end Set_Successor;

  function Flags (m : Model; c : U32) return U32 is (Get_8 (m, c + 1));
  function Successor (m : Model; s : U32) return U32 is (Get_32 (m, s + 2));
  function One_State (c : U32) return U32 is (c + 2);

  procedure Copy_Bytes (m : in out Model; to, from, length : U32) is
  begin
    --  Source and destination never overlap.
    m.pool (to .. to + length - 1) := m.pool (from .. from + length - 1);
  end Copy_Bytes;

  procedure Copy_State (m : in out Model; to, from : U32) is
  begin
    for i in U32 range 0 .. 5 loop
      m.pool (to + i) := m.pool (from + i);
    end loop;
  end Copy_State;

  procedure Swap_States (m : in out Model; a, b : U32) is
    t : U8;
  begin
    for i in U32 range 0 .. 5 loop
      t := m.pool (a + i);
      m.pool (a + i) := m.pool (b + i);
      m.pool (b + i) := t;
    end loop;
  end Swap_States;

  --  Find the state with symbol sym in a context having several symbols.
  function Find_State (m : Model; c, sym : U32) return U32 is
    s : U32 := Stats (m, c);
  begin
    for i in 0 .. Num_Stats (m, c) loop
      if Symbol (m, s) = sym then
        return s;
      end if;
      s := s + 6;
    end loop;
    raise PPMd_Error with "Inconsistent model (corrupted data?)";
  end Find_State;

  function Hi_Bits_3 (sym : U32) return U32 is (Shift_Right (sym + 16#C0#, 5) and 8);
  function Hi_Bits_4 (sym : U32) return U32 is (Shift_Right (sym + 16#C0#, 4) and 16);

  --------------------------
  -- Creation and removal --
  --------------------------

  procedure Restart_Model (m : in out Model);

  procedure Dispose is new Ada.Unchecked_Deallocation (Pool_Array, Pool_Access);

  procedure Create
    (m           : in out Model;
     order       : in     Order_Range;
     memory_MiB  : in     Memory_Range;
     restoration : in     Restoration_Method)
  is
    k : U32 := 0;
    step, n, run : U32;
  begin
    Destroy (m);
    m.size := U32 (memory_MiB) * 2 ** 20;
    m.pool := new Pool_Array (0 .. m.size - 1);
    m.pool.all := (others => 0);
    for i in 0 .. NUM_INDEXES - 1 loop
      step := (if i >= 12 then 4 else U32 (i / 4 + 1));
      for j in 1 .. step loop
        m.units_to_index (Natural (k)) := U32 (i);
        k := k + 1;
      end loop;
      m.index_to_units (i) := k;
    end loop;
    m.ns_to_bs_index := (0 => 0, 1 => 2, 2 .. 10 => 4, others => 6);
    for i in 0 .. 4 loop
      m.ns_to_index (i) := U32 (i);
    end loop;
    n := 5;
    run := 1;
    for i in 5 .. 259 loop
      m.ns_to_index (i) := n;
      run := run - 1;
      if run = 0 then
        n := n + 1;
        run := n - 4;
      end if;
    end loop;
    m.max_order := U32 (order);
    m.init_esc := 0;
    m.restoration := restoration;
    Restart_Model (m);
  end Create;

  procedure Destroy (m : in out Model) is
  begin
    Dispose (m.pool);
  end Destroy;

  --------------------------
  -- Memory allocator     --
  --------------------------

  function Units (m : Model; indx : Natural) return U32 is (m.index_to_units (indx));
  function Index_of (m : Model; nu : U32) return Natural is
    (Natural (m.units_to_index (Natural (nu - 1))));

  procedure Insert_Node (m : in out Model; node : U32; indx : Natural) is
  begin
    Put_32 (m, node, EMPTY_NODE);
    Put_32 (m, node + 4, m.free_list (indx));
    Put_32 (m, node + 8, Units (m, indx));
    m.free_list (indx) := node;
    m.stamps (indx) := m.stamps (indx) + 1;
  end Insert_Node;

  function Remove_Node (m : in out Model; indx : Natural) return U32 is
    node : constant U32 := m.free_list (indx);
  begin
    m.free_list (indx) := Get_32 (m, node + 4);
    m.stamps (indx) := m.stamps (indx) - 1;
    return node;
  end Remove_Node;

  --  Put a block of nu units (nu <= 128) into the free lists.
  procedure Insert_Block (m : in out Model; node, nu : U32) is
    i : Natural := Index_of (m, nu);
    k : U32;
  begin
    if Units (m, i) /= nu then
      i := i - 1;
      k := Units (m, i);
      Insert_Node (m, node + k * UNIT_SIZE, Natural (nu - k - 1));
    end if;
    Insert_Node (m, node, i);
  end Insert_Block;

  procedure Split_Block (m : in out Model; ptr : U32; old_index, new_index : Natural) is
  begin
    Insert_Block
      (m, ptr + Units (m, new_index) * UNIT_SIZE, Units (m, old_index) - Units (m, new_index));
  end Split_Block;

  procedure Glue_Free_Blocks (m : in out Model) is
    head, prev, next, node, node_2, nu : U32;

    --  prev = 0 stands for the head of the list.
    procedure Link (value : U32) is
    begin
      if prev = 0 then
        head := value;
      else
        Put_32 (m, prev + 4, value);
      end if;
    end Link;
  begin
    m.glue_count := 2 ** 13;
    m.stamps := (others => 0);
    head := 0;
    prev := 0;
    if m.lo_unit /= m.hi_unit then
      Put_32 (m, m.lo_unit, 0);  --  Guard node
    end if;
    for i in 0 .. NUM_INDEXES - 1 loop
      next := m.free_list (i);
      m.free_list (i) := 0;
      while next /= 0 loop
        node := next;
        nu := Get_32 (m, node + 8);
        Link (node);
        next := Get_32 (m, node + 4);
        if nu /= 0 then
          prev := node;
          loop
            node_2 := node + nu * UNIT_SIZE;
            exit when Get_32 (m, node_2) /= EMPTY_NODE;
            nu := nu + Get_32 (m, node_2 + 8);
            Put_32 (m, node_2 + 8, 0);
            Put_32 (m, node + 8, nu);
          end loop;
        end if;
      end loop;
    end loop;
    Link (0);
    --  Fill lists of free blocks
    while head /= 0 loop
      node := head;
      nu := Get_32 (m, node + 8);
      head := Get_32 (m, node + 4);
      if nu /= 0 then
        while nu > 128 loop
          Insert_Node (m, node, NUM_INDEXES - 1);
          nu := nu - 128;
          node := node + 128 * UNIT_SIZE;
        end loop;
        Insert_Block (m, node, nu);
      end if;
    end loop;
  end Glue_Free_Blocks;

  --  Allocation functions return 0 when memory is exhausted.

  function Alloc_Units_Rare (m : in out Model; indx : Natural) return U32 is
    i : Natural := indx;
    bytes, block : U32;
  begin
    if m.glue_count = 0 then
      Glue_Free_Blocks (m);
      if m.free_list (indx) /= 0 then
        return Remove_Node (m, indx);
      end if;
    end if;
    loop
      i := i + 1;
      if i = NUM_INDEXES then
        bytes := Units (m, indx) * UNIT_SIZE;
        m.glue_count := m.glue_count - 1;
        if m.units_start - m.text > bytes then
          m.units_start := m.units_start - bytes;
          return m.units_start;
        end if;
        return 0;
      end if;
      exit when m.free_list (i) /= 0;
    end loop;
    block := Remove_Node (m, i);
    Split_Block (m, block, i, indx);
    return block;
  end Alloc_Units_Rare;

  function Alloc_Units (m : in out Model; indx : Natural) return U32 is
    bytes : constant U32 := Units (m, indx) * UNIT_SIZE;
    lo : constant U32 := m.lo_unit;
  begin
    if m.free_list (indx) /= 0 then
      return Remove_Node (m, indx);
    end if;
    if m.hi_unit - lo >= bytes then
      m.lo_unit := lo + bytes;
      return lo;
    end if;
    return Alloc_Units_Rare (m, indx);
  end Alloc_Units;

  function Shrink_Units (m : in out Model; old_ptr, old_nu, new_nu : U32) return U32 is
    i0 : constant Natural := Index_of (m, old_nu);
    i1 : constant Natural := Index_of (m, new_nu);
    ptr : U32;
  begin
    if i0 = i1 then
      return old_ptr;
    end if;
    if m.free_list (i1) /= 0 then
      ptr := Remove_Node (m, i1);
      Copy_Bytes (m, ptr, old_ptr, new_nu * UNIT_SIZE);
      Insert_Node (m, old_ptr, i0);
      return ptr;
    end if;
    Split_Block (m, old_ptr, i0, i1);
    return old_ptr;
  end Shrink_Units;

  procedure Special_Free_Unit (m : in out Model; ptr : U32) is
  begin
    if ptr /= m.units_start then
      Insert_Node (m, ptr, 0);
    else
      m.units_start := m.units_start + UNIT_SIZE;
    end if;
  end Special_Free_Unit;

  procedure Expand_Text_Area (m : in out Model) is
    count : Index_Table := (others => 0);
    node, nu, prev, n, cnt : U32;
    i : Natural;
  begin
    if m.lo_unit /= m.hi_unit then
      Put_32 (m, m.lo_unit, 0);
    end if;
    node := m.units_start;
    while Get_32 (m, node) = EMPTY_NODE loop
      nu := Get_32 (m, node + 8);
      Put_32 (m, node, 0);
      i := Index_of (m, nu);
      count (i) := count (i) + 1;
      node := node + nu * UNIT_SIZE;
    end loop;
    m.units_start := node;
    for j in 0 .. NUM_INDEXES - 1 loop
      cnt := count (j);
      if cnt /= 0 then
        m.stamps (j) := m.stamps (j) - cnt;
        prev := 0;  --  0 stands for the head of the free list
        n := m.free_list (j);
        loop
          node := n;
          n := Get_32 (m, node + 4);
          if Get_32 (m, node) /= 0 then
            prev := node;
          else
            if prev = 0 then
              m.free_list (j) := n;
            else
              Put_32 (m, prev + 4, n);
            end if;
            cnt := cnt - 1;
            exit when cnt = 0;
          end if;
        end loop;
      end if;
    end loop;
  end Expand_Text_Area;

  -----------
  -- Model --
  -----------

  procedure Restart_Model (m : in out Model) is
    Init_Bin_Esc : constant array (0 .. 7) of U32 :=
      (16#3CDD#, 16#1F3F#, 16#59BF#, 16#48F3#, 16#64A1#, 16#5ABC#, 16#6632#, 16#6051#);
    mc, s : U32;
    i : Natural;
  begin
    m.free_list := (others => 0);
    m.stamps := (others => 0);
    m.text := 0;
    m.hi_unit := m.size;
    m.units_start := m.hi_unit - m.size / 8 / UNIT_SIZE * 7 * UNIT_SIZE;
    m.lo_unit := m.units_start;
    m.glue_count := 0;
    m.order_fall := m.max_order;
    m.init_run_length := 0 - U32'Min (m.max_order, 12) - 1;
    m.run_length := m.init_run_length;
    m.prev_success := 0;
    --  Order-0 context with all 256 symbols
    m.hi_unit := m.hi_unit - UNIT_SIZE;
    mc := m.hi_unit;
    s := m.lo_unit;
    m.lo_unit := m.lo_unit + 128 * UNIT_SIZE;
    m.min_context := mc;
    m.max_context := mc;
    m.found_state := s;
    Set_Flags (m, mc, 0);
    Set_Num_Stats (m, mc, 255);
    Set_Summ_Freq (m, mc, 257);
    Set_Stats (m, mc, s);
    Put_32 (m, mc + 8, 0);
    for sym in U32 range 0 .. 255 loop
      Set_Symbol (m, s, sym);
      Set_Freq (m, s, 1);
      Set_Successor (m, s, 0);
      s := s + 6;
    end loop;

    i := 0;
    for row in 0 .. 24 loop
      while m.ns_to_index (i) = U32 (row) loop
        i := i + 1;
      end loop;
      for column in 0 .. 63 loop
        m.bin_summ (row, column) := BIN_SCALE - Init_Bin_Esc (column mod 8) / U32 (i + 1);
      end loop;
    end loop;

    i := 0;
    for row in 0 .. 23 loop
      while m.ns_to_index (i + 3) = U32 (row + 3) loop
        i := i + 1;
      end loop;
      for column in 0 .. 31 loop
        m.see (row, column) :=
          (summ => U32 (2 * i + 5) * 2 ** (PERIOD_BITS - 4), shift => PERIOD_BITS - 4, count => 7);
      end loop;
    end loop;
  end Restart_Model;

  --  Called after symbols have been removed from a context.
  --  It increases the escape frequency by the sum of the removed frequencies.
  procedure Refresh (m : in out Model; ctx, old_nu, scale_in : U32) is
    i : constant U32 := Num_Stats (m, ctx);
    s : U32 := Shrink_Units (m, Stats (m, ctx), old_nu, (i + 2) / 2);
    scale : constant Natural :=
      (if scale_in /= 0 or else Summ_Freq (m, ctx) >= 2 ** 15 then 1 else 0);
    esc_freq, sum_freq, fr, high : U32;
  begin
    Set_Stats (m, ctx, s);
    high := Symbol (m, s) + 16#C0#;
    fr := Freq (m, s);
    esc_freq := Summ_Freq (m, ctx) - fr;
    fr := Shift_Right (fr + U32 (scale), scale);
    sum_freq := fr;
    Set_Freq (m, s, fr);
    for k in 1 .. i loop
      s := s + 6;
      fr := Freq (m, s);
      esc_freq := esc_freq - fr;
      fr := Shift_Right (fr + U32 (scale), scale);
      sum_freq := sum_freq + fr;
      Set_Freq (m, s, fr);
      high := high or (Symbol (m, s) + 16#C0#);
    end loop;
    Set_Summ_Freq (m, ctx, sum_freq + Shift_Right (esc_freq + U32 (scale), scale));
    Set_Flags
      (m, ctx,
       (Flags (m, ctx) and (FLAG_PREV_HIGH + FLAG_RESCALED * U32 (scale))) +
       (Shift_Right (high, 5) and 8));
  end Refresh;

  --  Turn a context with one remaining symbol (state s) into a binary context.
  procedure Make_Binary (m : in out Model; c, s, fr : U32) is
    sym  : constant U32 := Symbol (m, s);
    succ : constant U32 := Successor (m, s);
  begin
    Set_Flags (m, c, (Flags (m, c) and FLAG_PREV_HIGH) + Hi_Bits_3 (sym));
    Set_Symbol (m, One_State (c), sym);
    Set_Freq (m, One_State (c), fr);
    Set_Successor (m, One_State (c), succ);
  end Make_Binary;

  --  Reduce the context tree in order to free memory.
  function Cut_Off_Contexts (m : in out Model; ctx, order : U32) return U32 is
    ns : Integer := Integer (Num_Stats (m, ctx));
    nu, stat, ptr, s, s2, succ : U32;
    indx : Natural;
  begin
    if ns = 0 then
      s := One_State (ctx);
      succ := Successor (m, s);
      if succ >= m.units_start then
        if order < m.max_order then
          succ := Cut_Off_Contexts (m, succ, order + 1);
        else
          succ := 0;
        end if;
        Set_Successor (m, s, succ);
        if succ /= 0 or else order <= 9 then
          return ctx;
        end if;
      end if;
      Special_Free_Unit (m, ctx);
      return 0;
    end if;

    nu := U32 (ns + 2) / 2;
    indx := Index_of (m, nu);
    stat := Stats (m, ctx);
    --  Move the statistics up if they are close to the start of the units area.
    if stat - m.units_start <= 2 ** 14 and then stat <= m.free_list (indx) then
      ptr := Remove_Node (m, indx);
      Set_Stats (m, ctx, ptr);
      Copy_Bytes (m, ptr, stat, nu * UNIT_SIZE);
      if stat /= m.units_start then
        Insert_Node (m, stat, indx);
      else
        m.units_start := m.units_start + Units (m, indx) * UNIT_SIZE;
      end if;
      stat := ptr;
    end if;

    s := stat + U32 (ns) * 6;
    loop
      succ := Successor (m, s);
      if succ < m.units_start then
        s2 := stat + U32 (ns) * 6;
        ns := ns - 1;
        if order /= 0 then
          if s /= s2 then
            Copy_State (m, s, s2);
          end if;
        else
          Swap_States (m, s, s2);
          Set_Successor (m, s2, 0);
        end if;
      elsif order < m.max_order then
        Set_Successor (m, s, Cut_Off_Contexts (m, succ, order + 1));
      else
        Set_Successor (m, s, 0);
      end if;
      exit when s = stat;
      s := s - 6;
    end loop;

    if order /= 0 and then ns /= Integer (Num_Stats (m, ctx)) then
      if ns < 0 then
        Insert_Node (m, stat, Index_of (m, nu));
        Special_Free_Unit (m, ctx);
        return 0;
      end if;
      Set_Num_Stats (m, ctx, U32 (ns));
      if ns = 0 then
        Make_Binary (m, ctx, stat, (Freq (m, stat) + 11) / 8);
        Insert_Node (m, stat, Index_of (m, nu));
      else
        Refresh (m, ctx, nu, (if Summ_Freq (m, ctx) > 16 * U32 (ns) then 1 else 0));
      end if;
    end if;
    return ctx;
  end Cut_Off_Contexts;

  function Used_Memory (m : Model) return U32 is
    v : U32 := 0;
  begin
    for i in 0 .. NUM_INDEXES - 1 loop
      v := v + m.stamps (i) * Units (m, i);
    end loop;
    return m.size - (m.hi_unit - m.lo_unit) - (m.units_start - m.text) - v * UNIT_SIZE;
  end Used_Memory;

  --  Called when the memory is full, while updating the context ctx_error .
  procedure Restore_Model (m : in out Model; ctx_error : U32) is
    c : U32 := m.max_context;
    s, sf, dummy : U32;
  begin
    m.text := 0;
    --  Remove the last symbol from the contexts [max_context .. ctx_error[
    while c /= ctx_error loop
      Set_Num_Stats (m, c, Num_Stats (m, c) - 1);
      if Num_Stats (m, c) = 0 then
        s := Stats (m, c);
        Make_Binary (m, c, s, (Freq (m, s) + 11) / 8);
        Special_Free_Unit (m, s);
      else
        Refresh (m, c, (Num_Stats (m, c) + 3) / 2, 0);
      end if;
      c := Suffix (m, c);
    end loop;
    --  Increase the escape frequency for contexts [ctx_error .. min_context[
    while c /= m.min_context loop
      if Num_Stats (m, c) = 0 then
        Set_Freq (m, One_State (c), (Freq (m, One_State (c)) + 1) / 2);
      else
        sf := (Summ_Freq (m, c) + 4) and 16#FFFF#;
        Set_Summ_Freq (m, c, sf);
        if sf > 128 + 4 * Num_Stats (m, c) then
          Refresh (m, c, (Num_Stats (m, c) + 2) / 2, 1);
        end if;
      end if;
      c := Suffix (m, c);
    end loop;

    if m.restoration = Restart or else Used_Memory (m) < m.size / 2 then
      Restart_Model (m);
    else
      while Suffix (m, m.max_context) /= 0 loop
        m.max_context := Suffix (m, m.max_context);
      end loop;
      loop
        dummy := Cut_Off_Contexts (m, m.max_context, 0);
        Expand_Text_Area (m);
        exit when Used_Memory (m) <= 3 * (m.size / 4);
      end loop;
      m.glue_count := 0;
      m.order_fall := m.max_order;
    end if;
    m.min_context := m.max_context;
  end Restore_Model;

  --  s_1 and the result are 0 when absent.
  function Create_Successors
    (m : in out Model; skip : Boolean; s_1, context : U32) return U32
  is
    up_branch : U32 := Successor (m, m.found_state);
    first : U32 := s_1;
    c : U32 := context;
    ps : array (0 .. Order_Range'Last) of U32;
    num_ps : Natural := 0;
    s, succ, sym, new_sym, new_freq, fl, cf, s0, c1, temp : U32;
  begin
    if not skip then
      ps (0) := m.found_state;
      num_ps := 1;
    end if;
    while Suffix (m, c) /= 0 loop
      c := Suffix (m, c);
      if first /= 0 then
        s := first;
        first := 0;
      elsif Num_Stats (m, c) /= 0 then
        s := Find_State (m, c, Symbol (m, m.found_state));
        if Freq (m, s) < MAX_FREQ - 9 then
          Set_Freq (m, s, Freq (m, s) + 1);
          Set_Summ_Freq (m, c, Summ_Freq (m, c) + 1);
        end if;
      else
        s := One_State (c);
        temp := (if Num_Stats (m, Suffix (m, c)) = 0 and then Freq (m, s) < 24 then 1 else 0);
        Set_Freq (m, s, Freq (m, s) + temp);
      end if;
      succ := Successor (m, s);
      if succ /= up_branch then
        c := succ;
        if num_ps = 0 then
          return c;
        end if;
        exit;
      end if;
      ps (num_ps) := s;
      num_ps := num_ps + 1;
    end loop;

    new_sym := Get_8 (m, up_branch);
    up_branch := up_branch + 1;
    fl := Hi_Bits_4 (Symbol (m, m.found_state)) + Hi_Bits_3 (new_sym);

    if Num_Stats (m, c) = 0 then
      new_freq := Freq (m, One_State (c));
    else
      sym := new_sym;
      s := Find_State (m, c, sym);
      cf := Freq (m, s) - 1;
      s0 := Summ_Freq (m, c) - Num_Stats (m, c) - cf;
      new_freq :=
        1 + (if 2 * cf <= s0 then (if 5 * cf > s0 then 1 else 0)
             else (cf + 2 * s0 - 3) / s0);
    end if;

    loop
      if m.hi_unit /= m.lo_unit then
        m.hi_unit := m.hi_unit - UNIT_SIZE;
        c1 := m.hi_unit;
      elsif m.free_list (0) /= 0 then
        c1 := Remove_Node (m, 0);
      else
        c1 := Alloc_Units_Rare (m, 0);
        if c1 = 0 then
          return 0;
        end if;
      end if;
      Set_Flags (m, c1, fl);
      Set_Num_Stats (m, c1, 0);
      Set_Symbol (m, One_State (c1), new_sym);
      Set_Freq (m, One_State (c1), new_freq);
      Set_Successor (m, One_State (c1), up_branch);
      Put_32 (m, c1 + 8, c);
      num_ps := num_ps - 1;
      Set_Successor (m, ps (num_ps), c1);
      c := c1;
      exit when num_ps = 0;
    end loop;
    return c;
  end Create_Successors;

  function Reduce_Order (m : in out Model; s_1, context : U32) return U32 is
    first : U32 := s_1;
    c : U32 := context;
    up_branch : constant U32 := m.text;
    s, s2, succ : U32;
  begin
    Set_Successor (m, m.found_state, up_branch);
    m.order_fall := m.order_fall + 1;
    loop
      if first /= 0 then
        c := Suffix (m, c);
        s := first;
        first := 0;
      else
        if Suffix (m, c) = 0 then
          return c;
        end if;
        c := Suffix (m, c);
        if Num_Stats (m, c) /= 0 then
          s := Find_State (m, c, Symbol (m, m.found_state));
          if Freq (m, s) < MAX_FREQ - 9 then
            Set_Freq (m, s, Freq (m, s) + 2);
            Set_Summ_Freq (m, c, Summ_Freq (m, c) + 2);
          end if;
        else
          s := One_State (c);
          if Freq (m, s) < 32 then
            Set_Freq (m, s, Freq (m, s) + 1);
          end if;
        end if;
      end if;
      exit when Successor (m, s) /= 0;
      Set_Successor (m, s, up_branch);
      m.order_fall := m.order_fall + 1;
    end loop;

    if Successor (m, s) <= up_branch then
      s2 := m.found_state;
      m.found_state := s;
      succ := Create_Successors (m, False, 0, c);
      Set_Successor (m, s, succ);
      m.found_state := s2;
    end if;

    succ := Successor (m, s);
    if m.order_fall = 1 and then context = m.max_context then
      Set_Successor (m, m.found_state, succ);
      m.text := m.text - 1;
    end if;
    return succ;
  end Reduce_Order;

  procedure Update_Model (m : in out Model) is
    min_successor : U32 := Successor (m, m.found_state);
    f_freq   : constant U32 := Freq (m, m.found_state);
    f_symbol : constant U32 := Symbol (m, m.found_state);
    max_successor, c, s, cs, flag, s0, ns, ns1, sum, cf, sf, fr, old_nu, ptr, old_ptr : U32;
    i : Natural;
  begin
    s := 0;
    if f_freq < MAX_FREQ / 4 and then Suffix (m, m.min_context) /= 0 then
      --  Update frequencies in the suffix context
      c := Suffix (m, m.min_context);
      if Num_Stats (m, c) = 0 then
        s := One_State (c);
        if Freq (m, s) < 32 then
          Set_Freq (m, s, Freq (m, s) + 1);
        end if;
      else
        s := Find_State (m, c, f_symbol);
        if s /= Stats (m, c) and then Freq (m, s) >= Freq (m, s - 6) then
          Swap_States (m, s, s - 6);
          s := s - 6;
        end if;
        if Freq (m, s) < MAX_FREQ - 9 then
          Set_Freq (m, s, Freq (m, s) + 2);
          Set_Summ_Freq (m, c, Summ_Freq (m, c) + 2);
        end if;
      end if;
    end if;

    c := m.max_context;
    if m.order_fall = 0 and then min_successor /= 0 then
      cs := Create_Successors (m, True, s, m.min_context);
      if cs = 0 then
        Set_Successor (m, m.found_state, 0);
        Restore_Model (m, c);
        return;
      end if;
      Set_Successor (m, m.found_state, cs);
      m.min_context := cs;
      m.max_context := cs;
      return;
    end if;

    Put_8 (m, m.text, f_symbol);
    m.text := m.text + 1;
    if m.text >= m.units_start then
      Restore_Model (m, c);
      return;
    end if;
    max_successor := m.text;

    if min_successor = 0 then
      min_successor := Reduce_Order (m, s, m.min_context);
      if min_successor = 0 then
        Restore_Model (m, c);
        return;
      end if;
    elsif min_successor < m.units_start then
      min_successor := Create_Successors (m, False, s, m.min_context);
      if min_successor = 0 then
        Restore_Model (m, c);
        return;
      end if;
    end if;

    m.order_fall := m.order_fall - 1;
    if m.order_fall = 0 then
      max_successor := min_successor;
      if m.max_context /= m.min_context then
        m.text := m.text - 1;
      end if;
    end if;

    flag := Hi_Bits_3 (f_symbol);
    ns := Num_Stats (m, m.min_context);
    s0 := Summ_Freq (m, m.min_context) - ns - f_freq;

    while c /= m.min_context loop
      ns1 := Num_Stats (m, c);
      if ns1 /= 0 then
        if (ns1 and 1) /= 0 then
          --  Expand by one unit
          old_nu := (ns1 + 1) / 2;
          i := Index_of (m, old_nu);
          if i /= Index_of (m, old_nu + 1) then
            ptr := Alloc_Units (m, i + 1);
            if ptr = 0 then
              Restore_Model (m, c);
              return;
            end if;
            old_ptr := Stats (m, c);
            Copy_Bytes (m, ptr, old_ptr, old_nu * UNIT_SIZE);
            Insert_Node (m, old_ptr, i);
            Set_Stats (m, c, ptr);
          end if;
        end if;
        sum := Summ_Freq (m, c) + (if 3 * ns1 + 1 < ns then 1 else 0);
      else
        ptr := Alloc_Units (m, 0);
        if ptr = 0 then
          Restore_Model (m, c);
          return;
        end if;
        fr := Freq (m, One_State (c));
        Set_Symbol (m, ptr, Symbol (m, One_State (c)));
        Set_Successor (m, ptr, Successor (m, One_State (c)));
        Set_Stats (m, c, ptr);
        fr := (if fr < MAX_FREQ / 4 - 1 then fr * 2 else MAX_FREQ - 4);
        Set_Freq (m, ptr, fr);
        sum := fr + m.init_esc + (if ns > 2 then 1 else 0);
      end if;

      s := Stats (m, c) + (ns1 + 1) * 6;
      cf := 2 * (sum + 6) * f_freq;
      sf := s0 + sum;
      Set_Symbol (m, s, f_symbol);
      Set_Num_Stats (m, c, ns1 + 1);
      Set_Successor (m, s, max_successor);
      Set_Flags (m, c, Flags (m, c) or flag);
      if cf < 6 * sf then
        cf := 1 + (if cf > sf then 1 else 0) + (if cf >= 4 * sf then 1 else 0);
        sum := sum + 4;
      else
        cf := 4 + (if cf > 9 * sf then 1 else 0) + (if cf > 12 * sf then 1 else 0) +
          (if cf > 15 * sf then 1 else 0);
        sum := sum + cf;
      end if;
      Set_Summ_Freq (m, c, sum);
      Set_Freq (m, s, cf);
      c := Suffix (m, c);
    end loop;
    m.min_context := min_successor;
    m.max_context := min_successor;
  end Update_Model;

  --  Halve the frequencies of the context m.min_context .
  procedure Rescale (m : in out Model) is
    mc : constant U32 := m.min_context;
    first : constant U32 := Stats (m, mc);
    s : U32 := m.found_state;
    adder : constant U32 := (if m.order_fall /= 0 then 1 else 0);
    sum_freq, esc_freq, fr, s1, i, old_count, new_count, n0, n1 : U32;
  begin
    --  Keep the list sorted by frequency: the found state goes first.
    while s /= first loop
      Swap_States (m, s, s - 6);
      s := s - 6;
    end loop;
    sum_freq := Freq (m, s);
    esc_freq := Summ_Freq (m, mc) - sum_freq;
    sum_freq := (sum_freq + 4 + adder) / 2;
    Set_Freq (m, s, sum_freq);

    for k in 1 .. Num_Stats (m, mc) loop
      s := s + 6;
      fr := Freq (m, s);
      esc_freq := esc_freq - fr;
      fr := (fr + adder) / 2;
      sum_freq := sum_freq + fr;
      Set_Freq (m, s, fr);
      s1 := s;
      while s1 /= first and then fr > Freq (m, s1 - 6) loop
        Swap_States (m, s1, s1 - 6);
        s1 := s1 - 6;
      end loop;
    end loop;

    if Freq (m, s) = 0 then
      --  Remove all symbols with a frequency of zero
      i := 0;
      loop
        i := i + 1;
        s := s - 6;
        exit when Freq (m, s) /= 0;
      end loop;
      esc_freq := esc_freq + i;
      old_count := Num_Stats (m, mc);
      new_count := old_count - i;
      Set_Num_Stats (m, mc, new_count);
      n0 := (old_count + 2) / 2;
      if new_count = 0 then
        fr := U32'Min ((2 * Freq (m, first) + esc_freq - 1) / esc_freq, MAX_FREQ / 3);
        Make_Binary (m, mc, first, fr);
        m.found_state := One_State (mc);
        Insert_Node (m, first, Index_of (m, n0));
        return;
      end if;
      n1 := (new_count + 2) / 2;
      if n0 /= n1 then
        Set_Stats (m, mc, Shrink_Units (m, first, n0, n1));
      end if;
    end if;

    Set_Summ_Freq (m, mc, sum_freq + esc_freq - esc_freq / 2);
    Set_Flags (m, mc, Flags (m, mc) or FLAG_RESCALED);
    m.found_state := Stats (m, mc);
  end Rescale;

  --------------------------------
  -- Services for the coders    --
  --------------------------------

  procedure Get_Bin_Indices (m : Model; row, column : out Natural) is
    mc : constant U32 := m.min_context;
  begin
    row := Natural (m.ns_to_index (Natural (Freq (m, One_State (mc))) - 1));
    column := Natural
      (m.prev_success +
       (Shift_Right (m.run_length, 26) and 32) +
       m.ns_to_bs_index (Natural (Num_Stats (m, Suffix (m, mc)))) +
       Flags (m, mc));
  end Get_Bin_Indices;

  procedure Next_Context (m : in out Model) is
    c : constant U32 := Successor (m, m.found_state);
  begin
    if m.order_fall = 0 and then c >= m.units_start then
      m.min_context := c;
      m.max_context := c;
    else
      Update_Model (m);
    end if;
  end Next_Context;

  procedure Update_Bin (m : in out Model; s : U32) is
  begin
    m.found_state := s;
    m.prev_success := 1;
    m.run_length := m.run_length + 1;
    if Freq (m, s) < 196 then
      Set_Freq (m, s, Freq (m, s) + 1);
    end if;
    Next_Context (m);
  end Update_Bin;

  --  Add 4 to the frequency of the found state and to the context's sum.
  function Reward (m : in out Model) return U32 is
    fr : constant U32 := Freq (m, m.found_state) + 4;
  begin
    Set_Summ_Freq (m, m.min_context, Summ_Freq (m, m.min_context) + 4);
    Set_Freq (m, m.found_state, fr);
    return fr;
  end Reward;

  procedure Update_1 (m : in out Model) is
    s : constant U32 := m.found_state;
    fr : constant U32 := Reward (m);
  begin
    if fr > Freq (m, s - 6) then
      Swap_States (m, s, s - 6);
      m.found_state := s - 6;
      if fr > MAX_FREQ then
        Rescale (m);
      end if;
    end if;
    Next_Context (m);
  end Update_1;

  procedure Update_1_0 (m : in out Model) is
  begin
    m.prev_success :=
      (if 2 * Freq (m, m.found_state) >= Summ_Freq (m, m.min_context) then 1 else 0);
    m.run_length := m.run_length + m.prev_success;
    if Reward (m) > MAX_FREQ then
      Rescale (m);
    end if;
    Next_Context (m);
  end Update_1_0;

  procedure Update_2 (m : in out Model) is
    fr : constant U32 := Reward (m);
  begin
    m.run_length := m.init_run_length;
    if fr > MAX_FREQ then
      Rescale (m);
    end if;
    Update_Model (m);
  end Update_2;

  procedure Make_Escape_Frequency
    (m          : in out Model;
     num_masked :        U32;
     see        :    out See_Choice;
     esc_freq   :    out U32)
  is
    mc : constant U32 := m.min_context;
    old_count : constant U32 := Num_Stats (m, mc);
    r : U32;
  begin
    if old_count = 255 then
      see := (False, 0, 0);
      esc_freq := 1;
      return;
    end if;
    see :=
      (used   => True,
       row    => Natural (m.ns_to_index (Natural (old_count) + 2)) - 3,
       column => Natural
         ((if Summ_Freq (m, mc) > 11 * (old_count + 1) then 1 else 0) +
          (if 2 * old_count < Num_Stats (m, Suffix (m, mc)) + num_masked then 2 else 0) +
          Flags (m, mc)));
    declare
      sc : See_Context renames m.see (see.row, see.column);
    begin
      r := Shift_Right (sc.summ, Natural (sc.shift));
      sc.summ := (sc.summ - r) and 16#FFFF#;
      esc_freq := (if r = 0 then 1 else r);
    end;
  end Make_Escape_Frequency;

  procedure See_Success (m : in out Model; see : See_Choice) is
  begin
    if see.used then
      declare
        sc : See_Context renames m.see (see.row, see.column);
      begin
        if sc.shift < PERIOD_BITS then
          sc.count := sc.count - 1;
          if sc.count = 0 then
            sc.summ := (sc.summ * 2) and 16#FFFF#;
            sc.count := Shift_Left (3, Natural (sc.shift));
            sc.shift := sc.shift + 1;
          end if;
        end if;
      end;
    end if;
  end See_Success;

  procedure See_Escape (m : in out Model; see : See_Choice; total : U32) is
  begin
    if see.used then
      m.see (see.row, see.column).summ :=
        (m.see (see.row, see.column).summ + total) and 16#FFFF#;
    end if;
  end See_Escape;

end PPMd8;
