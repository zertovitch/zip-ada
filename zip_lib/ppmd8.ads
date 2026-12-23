--  PPMd, variant I, revision 1 ("PPMd8"): the model shared by encoder and decoder.
--  This is the format used by the Zip method 98.
--
--  Ada port of Ppmd8.c by Igor Pavlov (public domain), itself based on
--  PPMd var. I (2002) by Dmitry Shkarin (public domain) and on the
--  carryless range coder (1999) by Dmitry Subbotin (public domain).
--
--  The model lives in a single memory block. References within it are offsets,
--  and multi-byte fields are stored byte by byte, so the code is independent of
--  the machine's endianness and pointer size.

with Interfaces;

package PPMd8 is

  subtype Order_Range  is Integer range 2 .. 16;
  subtype Memory_Range is Integer range 1 .. 256;  --  in MiB

  type Restoration_Method is (Restart, Cut_Off);

  type Model is limited private;

  procedure Create
    (m           : in out Model;
     order       : in     Order_Range;
     memory_MiB  : in     Memory_Range;
     restoration : in     Restoration_Method);

  procedure Destroy (m : in out Model);

  PPMd_Error : exception;

private

  subtype U8  is Interfaces.Unsigned_8;
  subtype U32 is Interfaces.Unsigned_32;
  use type U32;

  type Pool_Array is array (U32 range <>) of U8;
  type Pool_Access is access Pool_Array;

  --  Secondary Escape Estimation context
  type See_Context is record
    summ, shift, count : U32;
  end record;

  type Index_Table is array (0 .. 37) of U32;
  type Byte_Table  is array (Natural range <>) of U32;

  type See_Table is array (0 .. 23, 0 .. 31) of See_Context;
  type Bin_Table is array (0 .. 24, 0 .. 63) of U32;

  type Model is limited record
    min_context, max_context, found_state : U32;
    order_fall, init_esc, prev_success, max_order : U32;
    run_length, init_run_length : U32;  --  two's complement
    restoration : Restoration_Method;
    size, glue_count : U32;
    lo_unit, hi_unit, text, units_start : U32;
    pool : Pool_Access;
    index_to_units, free_list, stamps : Index_Table;
    units_to_index : Byte_Table (0 .. 127);
    ns_to_bs_index : Byte_Table (0 .. 255);
    ns_to_index    : Byte_Table (0 .. 259);
    see        : See_Table;
    bin_summ   : Bin_Table;
  end record;

  --  Memory layout.
  --  Context, 12 bytes: num_stats (1), flags (1), summ_freq (2), stats (4), suffix (4).
  --  State,    6 bytes: symbol (1), freq (1), successor (4).
  --  A context with num_stats = 0 holds its single state at offset 2.

  function Get_8  (m : Model; a : U32) return U32 with Inline;
  function Get_16 (m : Model; a : U32) return U32 with Inline;
  function Get_32 (m : Model; a : U32) return U32 with Inline;

  function Num_Stats (m : Model; c : U32) return U32 is (Get_8 (m, c));
  function Summ_Freq (m : Model; c : U32) return U32 is (Get_16 (m, c + 2));
  function Stats     (m : Model; c : U32) return U32 is (Get_32 (m, c + 4));
  function Suffix    (m : Model; c : U32) return U32 is (Get_32 (m, c + 8));
  function Symbol    (m : Model; s : U32) return U32 is (Get_8 (m, s));
  function Freq      (m : Model; s : U32) return U32 is (Get_8 (m, s + 1));

  Exp_Escape : constant array (U32 range 0 .. 15) of U32 :=
    (25, 14, 9, 7, 5, 5, 4, 4, 4, 3, 3, 3, 2, 2, 2, 2);

  --  Probability of a binary context. row and column index m.bin_summ .
  procedure Get_Bin_Indices (m : Model; row, column : out Natural);

  --  Updates after a symbol is coded in the context m.min_context .
  procedure Update_Bin (m : in out Model; s : U32);
  procedure Update_1   (m : in out Model);
  procedure Update_1_0 (m : in out Model);
  procedure Update_2   (m : in out Model);

  type See_Choice is record
    used : Boolean;
    row, column : Natural;
  end record;

  procedure Make_Escape_Frequency
    (m          : in out Model;
     num_masked :        U32;
     see        :    out See_Choice;
     esc_freq   :    out U32);

  procedure See_Success (m : in out Model; see : See_Choice);
  procedure See_Escape  (m : in out Model; see : See_Choice; total : U32);

end PPMd8;
