--  BZip2.Block_Sorting
-----------------------
--  The sorting part of the Burrows-Wheeler Transform.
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

with Ada.Unchecked_Deallocation;
with Interfaces;

package body BZip2.Block_Sorting is

  use Interfaces;

  procedure Transform
    (data  : in     Buffers.Buffer_Array;
     bwt   :    out Buffers.Buffer_Array;
     index :    out Natural_32)
  is
    n : constant Natural_32 := data'Length;

    type Int_Array is array (Natural_32 range <>) of Natural_32;
    type Int_Array_Access is access Int_Array;

    procedure Unchecked_Free is new Ada.Unchecked_Deallocation (Int_Array, Int_Array_Access);

    sa     : Int_Array_Access;  --  Start positions of the rotations, being sorted.
    rank   : Int_Array_Access;  --  rank (p): last row of the group containing rotation p.
    key    : Int_Array_Access;  --  key (i): sort key of sa (i).
    bucket : Int_Array_Access;

    --  Sort sa (first .. last) and key (first .. last) along the keys.
    --  Quicksort with a 3-way partition, as equal keys are very frequent.

    procedure Sort_Group (first, last : Natural_32) is

      procedure Swap (i, j : Natural_32) with Inline is
        k : constant Natural_32 := key (i);
        s : constant Natural_32 := sa (i);
      begin
        key (i) := key (j);
        sa (i)  := sa (j);
        key (j) := k;
        sa (j)  := s;
      end Swap;

      function Median (a, b, c : Natural_32) return Natural_32 is
        (Natural_32'Max (Natural_32'Min (a, b), Natural_32'Min (Natural_32'Max (a, b), c)));

      lo : Natural_32 := first;
      hi : Integer_32 := last;
      lt, gt, i, step : Integer_32;
      pivot, k : Natural_32;
    begin
      while hi - lo >= 16 loop
        step := (hi - lo) / 8;
        pivot :=
          Median
            (Median (key (lo),            key (lo + step),     key (lo + 2 * step)),
             Median (key (lo + 3 * step), key (lo + 4 * step), key (lo + 5 * step)),
             Median (key (hi - 2 * step), key (hi - step),     key (hi)));
        lt := lo;
        gt := hi;
        i  := lo;
        while i <= gt loop
          k := key (i);
          if k < pivot then
            Swap (i, lt);
            lt := lt + 1;
            i  := i + 1;
          elsif k > pivot then
            Swap (i, gt);
            gt := gt - 1;
          else
            i := i + 1;
          end if;
        end loop;
        --  Recursion on the smaller part, loop on the larger one.
        if lt - lo < hi - gt then
          if lt > lo then
            Sort_Group (lo, lt - 1);
          end if;
          lo := gt + 1;
        else
          if gt < hi then
            Sort_Group (gt + 1, hi);
          end if;
          hi := lt - 1;
        end if;
      end loop;
      --  Insertion sort for the small parts.
      for m in lo + 1 .. hi loop
        i := m;
        while i > lo and then key (i - 1) > key (i) loop
          Swap (i - 1, i);
          i := i - 1;
        end loop;
      end loop;
    end Sort_Group;

    function Two_Bytes (p : Natural_32) return Natural_32 with Inline is
    begin
      return
        256 * Natural_32 (data (data'First + p)) +
        Natural_32 (data (data'First + (if p = n - 1 then 0 else p + 1)));
    end Two_Bytes;

    procedure Initial_Bucketing is
      b, sum, count : Natural_32;
    begin
      bucket := new Int_Array (0 .. 65_535);
      bucket.all := (others => 0);
      for p in 0 .. n - 1 loop
        b := Two_Bytes (p);
        bucket (b) := bucket (b) + 1;
      end loop;
      --  Turn counts into the end (excluded) of each bucket.
      sum := 0;
      for i in bucket'Range loop
        count := bucket (i);
        sum := sum + count;
        bucket (i) := sum;
      end loop;
      --  The group number is the last row of the bucket.
      for p in 0 .. n - 1 loop
        rank (p) := bucket (Two_Bytes (p)) - 1;
      end loop;
      for p in reverse 0 .. n - 1 loop
        b := Two_Bytes (p);
        bucket (b) := bucket (b) - 1;
        sa (bucket (b)) := p;
      end loop;
    end Initial_Bucketing;

    procedure Refine_by_Doubling is
      h : Natural_32 := 2;  --  Rotations are sorted on (at least) h bytes.
      i, j, k, last, p : Natural_32;
      unsorted, changed : Boolean;
    begin
      loop
        unsorted := False;
        changed  := False;
        i := 0;
        while i < n loop
          last := rank (sa (i));
          if last > i then
            --  Collect all keys before modifying any rank of this group.
            for m in i .. last loop
              p := sa (m) + h;
              if p >= n then
                p := p mod n;
              end if;
              key (m) := rank (p);
            end loop;
            Sort_Group (i, last);
            --  Split the group.
            j := i;
            while j <= last loop
              k := j;
              while k < last and then key (k + 1) = key (j) loop
                k := k + 1;
              end loop;
              for m in j .. k loop
                rank (sa (m)) := k;
              end loop;
              if k < last then
                changed := True;
              end if;
              if k > j then
                unsorted := True;
              end if;
              j := k + 1;
            end loop;
          end if;
          i := last + 1;
        end loop;
        --  If a whole pass has not split any group, the remaining groups
        --  contain identical rotations (the data is periodic).
        exit when not (unsorted and changed);
        h := 2 * h;
      end loop;
    end Refine_by_Doubling;

    procedure Free_All is
    begin
      Unchecked_Free (sa);
      Unchecked_Free (rank);
      Unchecked_Free (key);
      Unchecked_Free (bucket);
    end Free_All;

    p, first_row : Natural_32;

  begin
    index := 0;
    if n = 0 then
      return;
    end if;
    sa   := new Int_Array (0 .. n - 1);
    rank := new Int_Array (0 .. n - 1);
    key  := new Int_Array (0 .. n - 1);

    Initial_Bucketing;
    Refine_by_Doubling;

    for row in 0 .. n - 1 loop
      p := sa (row);
      bwt (bwt'First + row) := data (data'First + (if p = 0 then n - 1 else p - 1));
    end loop;

    --  When the data is periodic, several rows are identical to the unrotated
    --  data. We take the first one.
    first_row := rank (0);
    while first_row > 0 and then rank (sa (first_row - 1)) = rank (0) loop
      first_row := first_row - 1;
    end loop;
    index := first_row;

    Free_All;
  exception
    when others =>
      Free_All;
      raise;
  end Transform;

end BZip2.Block_Sorting;
