with Ada.Unchecked_Deallocation;

procedure Zstandard.Decoding
  (compressed_size : Interfaces.Unsigned_64;
   size_is_known   : Boolean := True;
   max_window_size : Interfaces.Unsigned_64 := 16#800_0000#)
is
  use Interfaces;

  subtype U8  is Unsigned_8;
  subtype U64 is Unsigned_64;

  block_limit : constant := 2 ** 17;

  subtype Bytes is Byte_Array;
  type Bytes_Access is access Bytes;
  procedure Dispose is new Ada.Unchecked_Deallocation (Bytes, Bytes_Access);

  procedure Fail (why : String) is
  begin
    raise Zstandard_Error with why;
  end Fail;

  --------------------
  -- Input, output  --
  --------------------

  remaining : U64 := (if size_is_known then compressed_size else U64'Last);

  function Get return U8 is
  begin
    if remaining = 0 then
      Fail ("truncated data");
    end if;
    remaining := remaining - 1;
    return Read_Byte;
  end Get;

  function Get_LE (n : Natural) return U64 is
    v : U64 := 0;
  begin
    for i in 0 .. n - 1 loop
      v := v or Shift_Left (U64 (Get), 8 * i);
    end loop;
    return v;
  end Get_LE;

  --  Sliding window: the last Window_Size bytes are kept contiguous,
  --  followed by the block being decoded.
  window      : Bytes_Access;
  window_pos  : Natural := 0;
  frame_count : U64 := 0;  --  bytes produced by the finished blocks

  -----------
  -- XXH64 --
  -----------

  P1 : constant U64 := 16#9E3779B185EBCA87#;
  P2 : constant U64 := 16#C2B2AE3D27D4EB4F#;
  P3 : constant U64 := 16#165667B19E3779F9#;
  P4 : constant U64 := 16#85EBCA77C2B2AE63#;
  P5 : constant U64 := 16#27D4EB2F165667C5#;

  checksum_wanted : Boolean := False;
  acc             : array (0 .. 3) of U64;
  stripe          : Bytes (0 .. 31);
  stripe_len      : Natural := 0;

  function LE (b : Bytes) return U64 is
    v : U64 := 0;
  begin
    for i in reverse b'Range loop
      v := Shift_Left (v, 8) or U64 (b (i));
    end loop;
    return v;
  end LE;

  function XX_Round (a, lane : U64) return U64 is
  begin
    return Rotate_Left (a + lane * P2, 31) * P1;
  end XX_Round;

  procedure XX_Init is
  begin
    acc := (P1 + P2, P2, 0, 0 - P1);
    stripe_len := 0;
  end XX_Init;

  procedure XX_Update (b : U8) is
  begin
    stripe (stripe_len) := b;
    stripe_len := stripe_len + 1;
    if stripe_len = 32 then
      for i in acc'Range loop
        acc (i) := XX_Round (acc (i), LE (stripe (8 * i .. 8 * i + 7)));
      end loop;
      stripe_len := 0;
    end if;
  end XX_Update;

  function XX_Final (total : U64) return U64 is
    h : U64;
    i : Natural := 0;
  begin
    if total >= 32 then
      h := Rotate_Left (acc (0), 1) + Rotate_Left (acc (1), 7) +
           Rotate_Left (acc (2), 12) + Rotate_Left (acc (3), 18);
      for a of acc loop
        h := (h xor XX_Round (0, a)) * P1 + P4;
      end loop;
    else
      h := P5;
    end if;
    h := h + total;
    while i + 8 <= stripe_len loop
      h := h xor XX_Round (0, LE (stripe (i .. i + 7)));
      h := Rotate_Left (h, 27) * P1 + P4;
      i := i + 8;
    end loop;
    if i + 4 <= stripe_len then
      h := h xor (LE (stripe (i .. i + 3)) * P1);
      h := Rotate_Left (h, 23) * P2 + P3;
      i := i + 4;
    end if;
    while i < stripe_len loop
      h := h xor (U64 (stripe (i)) * P5);
      h := Rotate_Left (h, 11) * P1;
      i := i + 1;
    end loop;
    h := (h xor Shift_Right (h, 33)) * P2;
    h := (h xor Shift_Right (h, 29)) * P3;
    return h xor Shift_Right (h, 32);
  end XX_Final;

  ----------------
  -- Bit reader --
  ----------------

  function High_Bit (x : U64) return Natural is
    v : U64 := x;
    n : Natural := 0;
  begin
    while v > 1 loop
      v := Shift_Right (v, 1);
      n := n + 1;
    end loop;
    return n;
  end High_Bit;

  block : Bytes_Access := new Bytes (0 .. block_limit - 1);

  --  Bits [pos, pos + n) of the block, counted from the byte 'first'.
  --  Bits outside of [0, 8 * len) read as zero.
  function Peek (first, len : Natural; pos : Integer; n : Natural) return U64 is
    v     : U64 := 0;
    low   : constant Integer := Integer'Max (pos, 0);
    high  : constant Integer := Integer'Min (pos + n, 8 * len);
  begin
    if high <= low then
      return 0;
    end if;
    for i in reverse low / 8 .. (high - 1) / 8 loop
      v := Shift_Left (v, 8) or U64 (block (first + i));
    end loop;
    v := Shift_Right (v, low mod 8) and (Shift_Left (U64'(1), high - low) - 1);
    return Shift_Left (v, low - pos);
  end Peek;

  --  Backward bitstream, as used by FSE and Huffman coding
  type Backward is record
    first : Natural;
    pos   : Integer;  --  number of unread bits; negative: overflow
    cache : U64;      --  the 'cnt' lowest bits are the next ones to be read
    cnt   : Natural;
    next  : Integer;  --  next byte to be loaded into the cache
  end record;

  function Mask (n : Natural) return U64 is (Shift_Left (U64'(1), n) - 1);
  pragma Inline (Mask);

  function Open (first, len : Natural) return Backward is
    top : Natural;
  begin
    if len = 0 or else block (first + len - 1) = 0 then
      Fail ("bad bitstream end mark");
    end if;
    top := High_Bit (U64 (block (first + len - 1)));
    return (first => first,
            pos   => 8 * (len - 1) + top,
            cache => U64 (block (first + len - 1)),
            cnt   => top,
            next  => first + len - 2);
  end Open;

  --  The 8 bytes of the block ending at index i (little-endian).
  --  The caller ensures that i - 7 and i are within the block.
  function Word_Ending_At (i : Natural) return U64 is
    pragma Suppress (All_Checks);
    function B (k : Natural) return U64 is (U64 (block (i - 7 + k)));
    pragma Inline (B);
  begin
    return B (0) or Shift_Left (B (1), 8) or Shift_Left (B (2), 16) or
           Shift_Left (B (3), 24) or Shift_Left (B (4), 32) or
           Shift_Left (B (5), 40) or Shift_Left (B (6), 48) or
           Shift_Left (B (7), 56);
  end Word_Ending_At;
  pragma Inline (Word_Ending_At);

  --  Read n <= 56 bits. Bits beyond the beginning of the stream are zeros.
  function Read (s : in out Backward; n : Natural) return U64 is
    v : U64;
  begin
    s.pos := s.pos - n;
    if s.cnt < n then
      if s.next - s.first >= 7 then  --  Load several bytes at once
        declare
          k : constant Natural := (64 - s.cnt) / 8;  --  k >= 1 since cnt < n <= 56
        begin
          s.cache := Shift_Left (s.cache, 8 * k) or
                     Shift_Right (Word_Ending_At (s.next), 64 - 8 * k);
          s.next := s.next - k;
          s.cnt := s.cnt + 8 * k;
        end;
      end if;
      while s.cnt <= 56 and then s.next >= s.first loop
        s.cache := Shift_Left (s.cache, 8) or U64 (block (s.next));
        s.next := s.next - 1;
        s.cnt := s.cnt + 8;
      end loop;
      if s.cnt < n then
        v := Shift_Left (s.cache and Mask (s.cnt), n - s.cnt);
        s.cnt := 0;
        return v;
      end if;
    end if;
    s.cnt := s.cnt - n;
    return Shift_Right (s.cache, s.cnt) and Mask (n);
  end Read;
  pragma Inline (Read);

  ---------
  -- FSE --
  ---------

  type FSE_Entry is record
    symbol : U8;
    bits   : Natural;
    base   : Natural;
  end record;

  type FSE_Entries is array (0 .. 511) of FSE_Entry;

  type FSE_Table is record
    log   : Natural := 0;
    valid : Boolean := False;
    e     : FSE_Entries;
  end record;

  type Frequencies is array (Natural range <>) of Integer;

  procedure Build (t : out FSE_Table; freq : Frequencies; log : Natural) is
    size   : constant Natural := 2 ** log;
    step   : constant Natural := size / 2 + size / 8 + 3;
    high   : Natural := size;
    pos    : Natural := 0;
    nxt    : array (freq'Range) of Natural := (others => 0);
    bits   : Natural;
    s      : Natural;
  begin
    t.log := log;
    for i in freq'Range loop
      if freq (i) = -1 then
        high := high - 1;
        t.e (high).symbol := U8 (i);
        nxt (i) := 1;
      end if;
    end loop;
    for i in freq'Range loop
      if freq (i) > 0 then
        nxt (i) := freq (i);
        for k in 1 .. freq (i) loop
          t.e (pos).symbol := U8 (i);
          loop
            pos := (pos + step) mod size;
            exit when pos < high;
          end loop;
        end loop;
      end if;
    end loop;
    if pos /= 0 then
      Fail ("bad FSE distribution");
    end if;
    for i in 0 .. size - 1 loop
      s := Natural (t.e (i).symbol);
      bits := log - High_Bit (U64 (nxt (s)));
      t.e (i).bits := bits;
      t.e (i).base := nxt (s) * 2 ** bits - size;
      nxt (s) := nxt (s) + 1;
    end loop;
    t.valid := True;
  end Build;

  --  Read an FSE table description starting at block (first), at most len bytes
  procedure Read_Table
    (t        : out FSE_Table;
     first    :     Natural;
     len      :     Natural;
     max_log  :     Natural;
     max_sym  :     Natural;
     consumed : out Natural)
  is
    freq      : Frequencies (0 .. max_sym) := (others => 0);
    pos       : Natural := 0;
    symb      : Natural := 0;
    log, bits : Natural;
    left      : Integer;
    val, low_mask, threshold : Natural;
    function Take (n : Natural) return Natural is
      v : constant Natural := Natural (Peek (first, len, pos, n));
    begin
      pos := pos + n;
      return v;
    end Take;
    rep : Natural;
  begin
    log := 5 + Take (4);
    if log > max_log then
      Fail ("FSE accuracy too large");
    end if;
    left := 2 ** log;
    while left > 0 and then symb <= max_sym loop
      bits := High_Bit (U64 (left + 1)) + 1;
      val := Take (bits);
      low_mask := 2 ** (bits - 1) - 1;
      threshold := 2 ** bits - 1 - (left + 1);
      if val mod 2 ** (bits - 1) < threshold then
        pos := pos - 1;
        val := val mod 2 ** (bits - 1);
      elsif val > low_mask then
        val := val - threshold;
      end if;
      freq (symb) := val - 1;
      left := left - abs (val - 1);
      symb := symb + 1;
      if val = 1 then  --  probability 0: repeat flags follow
        loop
          rep := Take (2);
          symb := symb + rep;
          exit when rep /= 3 or else symb > max_sym + 1;
        end loop;
      end if;
    end loop;
    consumed := (pos + 7) / 8;
    if left /= 0 or else symb > max_sym + 1 or else consumed > len then
      Fail ("bad FSE table description");
    end if;
    Build (t, freq, log);
  end Read_Table;

  procedure Update (t : FSE_Table; state : in out Natural; s : in out Backward) is
  begin
    state := t.e (state).base + Natural (Read (s, t.e (state).bits));
  end Update;

  -------------
  -- Huffman --
  -------------

  type Huffman_Entry is record
    symbol : U8;
    bits   : Natural;
  end record;

  huff      : array (0 .. 2047) of Huffman_Entry;
  huff_log  : Natural := 0;  --  0: no table yet

  procedure Read_Huffman (first, len : Natural; consumed : out Natural) is
    weight : array (0 .. 255) of Natural := (others => 0);
    count  : Natural := 0;
    header : Natural;

    procedure Add (w : Natural) is
    begin
      if count > 254 or else w > 11 then
        Fail ("bad Huffman weights");
      end if;
      weight (count) := w;
      count := count + 1;
    end Add;

    total, left, idx : Natural := 0;
  begin
    if len = 0 then
      Fail ("missing Huffman tree");
    end if;
    header := Natural (block (first));
    if header >= 128 then  --  direct representation, 4 bits per weight
      consumed := 1 + (header - 127 + 1) / 2;
      if consumed > len then
        Fail ("truncated Huffman tree");
      end if;
      for i in 0 .. header - 128 loop
        Add (Natural (block (first + 1 + i / 2)) / (if i mod 2 = 0 then 16 else 1) mod 16);
      end loop;
    else  --  weights are FSE-compressed
      consumed := 1 + header;
      if consumed > len then
        Fail ("truncated Huffman tree");
      end if;
      declare
        t       : FSE_Table;
        used    : Natural;
        s       : Backward;
        state   : array (0 .. 1) of Natural;
        turn    : Natural := 0;
      begin
        Read_Table (t, first + 1, header, 6, 255, used);
        s := Open (first + 1 + used, header - used);
        state (0) := Natural (Read (s, t.log));
        state (1) := Natural (Read (s, t.log));
        loop
          Add (Natural (t.e (state (turn)).symbol));
          Update (t, state (turn), s);
          turn := 1 - turn;
          if s.pos < 0 then
            Add (Natural (t.e (state (turn)).symbol));
            exit;
          end if;
        end loop;
      end;
    end if;
    for i in 0 .. count - 1 loop
      if weight (i) > 0 then
        total := total + 2 ** (weight (i) - 1);
      end if;
    end loop;
    if total = 0 then
      Fail ("empty Huffman tree");
    end if;
    huff_log := High_Bit (U64 (total)) + 1;
    left := 2 ** huff_log - total;
    if huff_log > 11 or else left /= 2 ** High_Bit (U64 (left)) then
      Fail ("bad Huffman weight total");
    end if;
    weight (count) := High_Bit (U64 (left)) + 1;  --  implied last weight
    for w in 1 .. huff_log loop
      for sym in 0 .. count loop
        if weight (sym) = w then
          for k in 1 .. 2 ** (w - 1) loop
            huff (idx) := (U8 (sym), huff_log + 1 - w);
            idx := idx + 1;
          end loop;
        end if;
      end loop;
    end loop;
  end Read_Huffman;

  --------------
  -- Literals --
  --------------

  literals  : Bytes_Access := new Bytes (0 .. block_limit - 1);
  lit_count : Natural := 0;

  procedure Huffman_Stream (first, len, dest, amount : Natural) is
    s     : Backward := Open (first, len);
    state : Natural := Natural (Read (s, huff_log));
    bits  : Natural;
    table_mask : constant Natural := 2 ** huff_log - 1;
  begin
    for i in dest .. dest + amount - 1 loop
      literals (i) := huff (state).symbol;
      bits := huff (state).bits;
      state :=
        Natural
          ((Shift_Left (U64 (state), bits) or Read (s, bits)) and U64 (table_mask));
    end loop;
    if s.pos /= -huff_log then
      Fail ("Huffman stream not fully consumed");
    end if;
  end Huffman_Stream;

  procedure Decode_Literals (size : Natural; used : out Natural) is
    kind, format, header, comp, streams : Natural;
    v : U64;

    procedure Need (n : Natural) is
    begin
      if n > size then
        Fail ("truncated literals section");
      end if;
    end Need;

  begin
    Need (1);
    kind   := Natural (block (0)) mod 4;
    format := Natural (block (0)) / 4 mod 4;
    if kind < 2 then  --  Raw or RLE
      header := (case format is when 0 | 2 => 1, when 1 => 2, when others => 3);
      Need (header);
      v := LE (block (0 .. header - 1));
      lit_count := Natural (Shift_Right (v, (if header = 1 then 3 else 4)));
      if lit_count > block_limit then
        Fail ("too many literals");
      end if;
      if kind = 0 then
        used := header + lit_count;
        Need (used);
        literals (0 .. lit_count - 1) := block (header .. used - 1);
      else
        used := header + 1;
        Need (used);
        literals (0 .. lit_count - 1) := (others => block (header));
      end if;
    else  --  Huffman, with a new tree (2) or the previous one (3)
      header := (case format is when 0 | 1 => 3, when 2 => 4, when others => 5);
      Need (header);
      v := Shift_Right (LE (block (0 .. header - 1)), 4);
      declare
        width      : constant Natural := (case header is when 3 => 10, when 4 => 14, when others => 18);
        bit_mask   : constant U64 := Shift_Left (U64'(1), width) - 1;
        first      : Natural := header;
        tree       : Natural := 0;
        part, last : Natural;
        len        : array (1 .. 4) of Natural;
        dest       : Natural := 0;
      begin
        lit_count := Natural (v and bit_mask);
        comp      := Natural (Shift_Right (v, width) and bit_mask);
        streams   := (if format = 0 then 1 else 4);
        used := header + comp;
        Need (used);
        if lit_count > block_limit then
          Fail ("too many literals");
        end if;
        if kind = 2 then
          Read_Huffman (first, comp, tree);
        elsif huff_log = 0 then
          Fail ("no previous Huffman tree");
        end if;
        first := first + tree;
        comp  := comp - tree;
        if streams = 1 then
          Huffman_Stream (first, comp, 0, lit_count);
        else
          part := (lit_count + 3) / 4;
          if comp < 6 or else 3 * part > lit_count then
            Fail ("bad 4-stream literals");
          end if;
          last := comp - 6;
          for i in 1 .. 3 loop
            len (i) := Natural (LE (block (first + 2 * i - 2 .. first + 2 * i - 1)));
            if len (i) > last then
              Fail ("bad jump table");
            end if;
            last := last - len (i);
          end loop;
          len (4) := last;
          first := first + 6;
          for i in 1 .. 4 loop
            Huffman_Stream (first, len (i), dest, (if i < 4 then part else lit_count - 3 * part));
            first := first + len (i);
            dest  := dest + part;
          end loop;
        end if;
      end;
    end if;
  end Decode_Literals;

  ---------------
  -- Sequences --
  ---------------

  LL_default : constant Frequencies (0 .. 35) :=
    (4, 3, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 1, 1, 1, 2, 2,
     2, 2, 2, 2, 2, 2, 2, 3, 2, 1, 1, 1, 1, 1, -1, -1, -1, -1);
  ML_default : constant Frequencies (0 .. 52) :=
    (0 => 1, 1 => 4, 2 => 3, 3 .. 8 => 2, 9 .. 45 => 1, 46 .. 52 => -1);
  OF_default : constant Frequencies (0 .. 28) :=
    (0 .. 5 => 1, 6 .. 8 => 2, 9 .. 23 => 1, 24 .. 28 => -1);

  type Code_Values is array (Natural range <>) of Natural;

  LL_base : constant Code_Values (16 .. 35) :=
    (16, 18, 20, 22, 24, 28, 32, 40, 48, 64, 128, 256, 512,
     1024, 2048, 4096, 8192, 16384, 32768, 65536);
  LL_bits : constant Code_Values (16 .. 35) :=
    (1, 1, 1, 1, 2, 2, 3, 3, 4, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16);
  ML_base : constant Code_Values (32 .. 52) :=
    (35, 37, 39, 41, 43, 47, 51, 59, 67, 83, 99, 131, 259, 515,
     1027, 2051, 4099, 8195, 16387, 32771, 65539);
  ML_bits : constant Code_Values (32 .. 52) :=
    (1, 1, 1, 1, 2, 2, 3, 3, 4, 4, 5, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16);

  LL_table, OF_table, ML_table : FSE_Table;
  rep : array (1 .. 3) of U64;

  procedure Decode_Block (size, block_max : Natural; window_size : U64) is
    pos, count, modes, lit_pos, produced : Natural := 0;

    function Next return Natural is
    begin
      if pos >= size then
        Fail ("truncated block");
      end if;
      pos := pos + 1;
      return Natural (block (pos - 1));
    end Next;

    procedure Set_Table
      (t : in out FSE_Table; mode, max_log, max_sym, def_log : Natural; def : Frequencies)
    is
      used, sym : Natural;
    begin
      case mode is
        when 0 => Build (t, def, def_log);
        when 1 =>
          sym := Next;
          if sym > max_sym then
            Fail ("bad RLE symbol");
          end if;
          t.log := 0;
          t.e (0) := (U8 (sym), 0, 0);
          t.valid := True;
        when 2 =>
          Read_Table (t, pos, size - pos, max_log, max_sym, used);
          pos := pos + used;
        when others =>
          if not t.valid then
            Fail ("no table to repeat");
          end if;
      end case;
    end Set_Table;

    procedure Reserve (n : Natural) is
    begin
      if n > block_max - produced then
        Fail ("block too large");
      end if;
      produced := produced + n;
    end Reserve;

    procedure Copy_Literals (n : Natural) is
    begin
      if n > lit_count - lit_pos then
        Fail ("not enough literals");
      end if;
      Reserve (n);
      window (window_pos .. window_pos + n - 1) := literals (lit_pos .. lit_pos + n - 1);
      window_pos := window_pos + n;
      lit_pos := lit_pos + n;
    end Copy_Literals;

    procedure Copy_Match (offset, n : Natural) is
      source : constant Natural := window_pos - offset;
    begin
      Reserve (n);
      if offset >= n then
        window (window_pos .. window_pos + n - 1) := window (source .. source + n - 1);
      else  --  Overlapping copy: a repeated pattern
        for i in 0 .. n - 1 loop
          window (window_pos + i) := window (source + i);
        end loop;
      end if;
      window_pos := window_pos + n;
    end Copy_Match;

    b : Natural;
  begin
    Decode_Literals (size, pos);
    b := Next;
    if b < 128 then
      count := b;
    elsif b < 255 then
      count := (b - 128) * 256;
      count := count + Next;
    else
      count := Next;
      count := count + 256 * Next + 16#7F00#;
    end if;
    if count = 0 then
      if pos /= size then
        Fail ("extra data in block");
      end if;
    else
      modes := Next;
      if modes mod 4 /= 0 then
        Fail ("reserved bits set");
      end if;
      Set_Table (LL_table, modes / 64,       9, 35, 6, LL_default);
      Set_Table (OF_table, modes / 16 mod 4, 8, 31, 5, OF_default);
      Set_Table (ML_table, modes / 4 mod 4,  9, 52, 6, ML_default);
      declare
        s : Backward := Open (pos, size - pos);
        LL_state : Natural := Natural (Read (s, LL_table.log));
        OF_state : Natural := Natural (Read (s, OF_table.log));
        ML_state : Natural := Natural (Read (s, ML_table.log));
        LL_code, OF_code, ML_code, idx : Natural;
        value, offset : U64;
        lit_len, match_len : Natural;
      begin
        for i in 1 .. count loop
          LL_code := Natural (LL_table.e (LL_state).symbol);
          OF_code := Natural (OF_table.e (OF_state).symbol);
          ML_code := Natural (ML_table.e (ML_state).symbol);
          value := Shift_Left (U64'(1), OF_code) + Read (s, OF_code);
          match_len :=
            (if ML_code < 32 then ML_code + 3
             else ML_base (ML_code) + Natural (Read (s, ML_bits (ML_code))));
          lit_len :=
            (if LL_code < 16 then LL_code
             else LL_base (LL_code) + Natural (Read (s, LL_bits (LL_code))));
          if value > 3 then
            offset := value - 3;
            rep := (offset, rep (1), rep (2));
          else
            idx := Natural (value) - 1 + (if lit_len = 0 then 1 else 0);
            if idx = 0 then
              offset := rep (1);
            else
              offset := (if idx < 3 then rep (idx + 1) else rep (1) - 1);
              if idx > 1 then
                rep (3) := rep (2);
              end if;
              rep (2) := rep (1);
              rep (1) := offset;
            end if;
          end if;
          Copy_Literals (lit_len);
          if offset = 0 or else offset > window_size
            or else offset > frame_count + U64 (produced)
          then
            Fail ("invalid match offset");
          end if;
          Copy_Match (Natural (offset), match_len);
          if i < count then
            Update (LL_table, LL_state, s);
            Update (ML_table, ML_state, s);
            Update (OF_table, OF_state, s);
          end if;
          if s.pos < 0 then
            Fail ("sequence bitstream overflow");
          end if;
        end loop;
        if s.pos /= 0 then
          Fail ("sequence bitstream not fully consumed");
        end if;
      end;
    end if;
    Copy_Literals (lit_count - lit_pos);
  end Decode_Block;

  ------------
  -- Frames --
  ------------

  procedure Decode_Frame is
    descriptor  : constant Natural := Natural (Get);
    single      : constant Boolean := descriptor / 32 mod 2 = 1;
    fcs_flag    : constant Natural := descriptor / 64;
    fcs_bytes   : constant Natural :=
      (case fcs_flag is when 0 => Boolean'Pos (single), when 1 => 2, when 2 => 4, when others => 8);
    dict_flag   : constant Natural := descriptor mod 4;
    window_size : U64 := 0;
    content     : U64;
    header      : U64;
    size, kind, block_max, capacity, start : Natural;
    b : U8;
  begin
    if descriptor / 8 mod 2 /= 0 then
      Fail ("reserved bit set in frame header");
    end if;
    checksum_wanted := descriptor / 4 mod 2 = 1;
    if not single then
      b := Get;
      window_size := Shift_Left (U64'(1), 10 + Natural (b / 8));
      window_size := window_size + window_size / 8 * U64 (b mod 8);
    end if;
    if Get_LE ((if dict_flag = 3 then 4 else dict_flag)) /= 0 then
      raise Zstandard_Not_Supported with "dictionary required";
    end if;
    content := Get_LE (fcs_bytes);
    if fcs_flag = 1 then
      content := content + 256;
    end if;
    if single then
      window_size := content;
    end if;
    if window_size > max_window_size then
      raise Zstandard_Not_Supported with "window too large:" & window_size'Image;
    end if;
    block_max := Natural (U64'Min (window_size, block_limit));
    --  Room for the window, plus some slack in order to move it rarely
    capacity :=
      Natural (window_size) +
      Natural'Max
        (block_max,
         (if single then 0 else Natural'Max (Natural (window_size) / 4, 2 ** 20)));
    if window = null or else window'Length < capacity then
      Dispose (window);
      window := new Bytes (0 .. capacity - 1);
    end if;
    window_pos  := 0;
    frame_count := 0;
    huff_log    := 0;
    LL_table.valid := False;
    OF_table.valid := False;
    ML_table.valid := False;
    rep := (1, 4, 8);
    XX_Init;
    loop
      header := Get_LE (3);
      kind := Natural (header / 2 mod 4);
      size := Natural (header / 8);
      if kind = 3 or else size > block_max then
        Fail ("bad block header");
      end if;
      if window_pos > window'Length - block_max then
        --  Move the window back to the beginning of the buffer
        window (0 .. Natural (window_size) - 1) :=
          window (window_pos - Natural (window_size) .. window_pos - 1);
        window_pos := Natural (window_size);
      end if;
      start := window_pos;
      case kind is
        when 0 =>  --  Raw
          for i in start .. start + size - 1 loop
            window (i) := Get;
          end loop;
          window_pos := start + size;
        when 1 =>  --  RLE
          b := Get;
          window (start .. start + size - 1) := (others => b);
          window_pos := start + size;
        when others =>  --  Compressed
          for i in 0 .. size - 1 loop
            block (i) := Get;
          end loop;
          Decode_Block (size, block_max, window_size);
      end case;
      frame_count := frame_count + U64 (window_pos - start);
      if checksum_wanted then
        for i in start .. window_pos - 1 loop
          XX_Update (window (i));
        end loop;
      end if;
      Write (window (start .. window_pos - 1));
      exit when header mod 2 = 1;  --  last block
    end loop;
    if fcs_bytes > 0 and then content /= frame_count then
      Fail ("frame content size mismatch");
    end if;
    if checksum_wanted
      and then Get_LE (4) /= (XX_Final (frame_count) and 16#FFFF_FFFF#)
    then
      Fail ("content checksum mismatch");
    end if;
  end Decode_Frame;

  procedure Free is
  begin
    Dispose (window);
    Dispose (block);
    Dispose (literals);
  end Free;

  magic, skip : U64;
  frames : Natural := 0;

begin
  loop
    magic := Get_LE (4);
    if magic = 16#FD2F_B528# then
      Decode_Frame;
      frames := frames + 1;
      exit when not size_is_known;
    elsif (magic and 16#FFFF_FFF0#) = 16#184D_2A50# then  --  skippable frame
      skip := Get_LE (4);
      for i in 1 .. skip loop
        magic := U64 (Get);
      end loop;
    else
      Fail ("bad magic number");
    end if;
    exit when remaining = 0;
  end loop;
  if frames = 0 then
    Fail ("no Zstandard frame");
  end if;
  Free;
exception
  when Constraint_Error =>
    Free;
    raise Zstandard_Error with "inconsistent data";
  when others =>
    Free;
    raise;
end Zstandard.Decoding;
