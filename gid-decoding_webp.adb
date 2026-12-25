--  Implementation of the WebP image format by Claude Sonnet 5.6 medium, 24-Dec-2026.

with GID.Buffering,
     GID.Decoding_WebP.VP8;

with Ada.Finalization,
     Ada.IO_Exceptions,
     Ada.Unchecked_Deallocation;

package body GID.Decoding_WebP is
  use Interfaces;

  procedure Dispose is new Ada.Unchecked_Deallocation (Pixel_Array, Pixel_Array_Access);

  --  Holder: frees the pixels when leaving the scope, even by an exception.
  type Holder is new Ada.Finalization.Limited_Controlled with record
    p : Pixel_Array_Access;
  end record;
  overriding procedure Finalize (h : in out Holder);
  overriding procedure Finalize (h : in out Holder) is
  begin
    Dispose (h.p);
  end Finalize;

  ------------------
  -- Prefix codes --
  ------------------

  root_bits : constant := 8;
  max_bits  : constant := 15;

  type Int_Array is array (Natural range <>) of Natural;
  type p_Int_Array is access Int_Array;
  procedure Dispose is new Ada.Unchecked_Deallocation (Int_Array, p_Int_Array);

  type Entry_Type is record
    symbol : U16 := 0;
    length : U8  := 255;  --  255: code longer than root_bits
  end record;

  type Root_Table is array (0 .. 2**root_bits - 1) of Entry_Type;

  type Prefix_Code is new Ada.Finalization.Limited_Controlled with record
    root   : Root_Table;
    count  : Int_Array (0 .. max_bits);  --  Number of codes of each length
    sorted : p_Int_Array;                --  Symbols in canonical order
    single : Boolean := False;           --  Only one symbol: no bit is read
  end record;
  overriding procedure Finalize (c : in out Prefix_Code);
  overriding procedure Finalize (c : in out Prefix_Code) is
  begin
    Dispose (c.sorted);
  end Finalize;

  type Code_Kind is (green, red, blue, alpha, distance);
  type Code_Group is array (Code_Kind) of Prefix_Code;
  type Group_Array is array (Natural range <>) of Code_Group;
  type p_Group_Array is access Group_Array;
  procedure Dispose is new Ada.Unchecked_Deallocation (Group_Array, p_Group_Array);

  type Group_Holder is new Ada.Finalization.Limited_Controlled with record
    p : p_Group_Array;
  end record;
  overriding procedure Finalize (h : in out Group_Holder);
  overriding procedure Finalize (h : in out Group_Holder) is
  begin
    Dispose (h.p);
  end Finalize;

  procedure Check (condition : Boolean; message : String) is
  begin
    if not condition then
      raise error_in_image_data with "WebP: " & message;
    end if;
  end Check;

  procedure Build (code : in out Prefix_Code; lengths : Int_Array) is
    offset : Int_Array (1 .. max_bits);
    total, left, c, idx, rev, v : Natural;
  begin
    code.count := (others => 0);
    for l of lengths loop
      code.count (l) := code.count (l) + 1;
    end loop;
    total := lengths'Length - code.count (0);
    Check (total > 0, "empty prefix code");
    Dispose (code.sorted);
    code.sorted := new Int_Array (0 .. total - 1);
    code.root := (others => <>);
    code.single := total = 1;
    if total = 1 then
      --  A single symbol consumes no bit at all.
      for s in lengths'Range loop
        if lengths (s) > 0 then
          code.root := (others => (U16 (s), 0));
        end if;
      end loop;
      return;
    end if;
    left := 1;
    for l in 1 .. max_bits loop
      left := left * 2;
      Check (code.count (l) <= left, "over-subscribed prefix code");
      left := left - code.count (l);
    end loop;
    Check (left = 0, "incomplete prefix code");
    offset (1) := 0;
    for l in 2 .. max_bits loop
      offset (l) := offset (l - 1) + code.count (l - 1);
    end loop;
    for s in lengths'Range loop
      if lengths (s) > 0 then
        code.sorted (offset (lengths (s))) := s;
        offset (lengths (s)) := offset (lengths (s)) + 1;
      end if;
    end loop;
    --  Fill the root table. Codes are read most significant bit first,
    --  so the table index is the bit-reversed code.
    c := 0;
    idx := 0;
    for l in 1 .. root_bits loop
      for n in 1 .. code.count (l) loop
        rev := 0;
        v := c;
        for b in 1 .. l loop
          rev := rev * 2 + v mod 2;
          v := v / 2;
        end loop;
        while rev < 2**root_bits loop
          code.root (rev) := (U16 (code.sorted (idx)), U8 (l));
          rev := rev + 2**l;
        end loop;
        c := c + 1;
        idx := idx + 1;
      end loop;
      c := c * 2;
    end loop;
  end Build;

  --  Distance codes 1 .. 120 are short (x, y) offsets
  type Offset_2D is record
    x, y : Integer;
  end record;

  near : constant array (1 .. 120) of Offset_2D :=
    ((0, 1), (1, 0), (1, 1), (-1, 1), (0, 2), (2, 0), (1, 2), (-1, 2),
     (2, 1), (-2, 1), (2, 2), (-2, 2), (0, 3), (3, 0), (1, 3), (-1, 3),
     (3, 1), (-3, 1), (2, 3), (-2, 3), (3, 2), (-3, 2), (0, 4), (4, 0),
     (1, 4), (-1, 4), (4, 1), (-4, 1), (3, 3), (-3, 3), (2, 4), (-2, 4),
     (4, 2), (-4, 2), (0, 5), (3, 4), (-3, 4), (4, 3), (-4, 3), (5, 0),
     (1, 5), (-1, 5), (5, 1), (-5, 1), (2, 5), (-2, 5), (5, 2), (-5, 2),
     (4, 4), (-4, 4), (3, 5), (-3, 5), (5, 3), (-5, 3), (0, 6), (6, 0),
     (1, 6), (-1, 6), (6, 1), (-6, 1), (2, 6), (-2, 6), (6, 2), (-6, 2),
     (4, 5), (-4, 5), (5, 4), (-5, 4), (3, 6), (-3, 6), (6, 3), (-6, 3),
     (0, 7), (7, 0), (1, 7), (-1, 7), (5, 5), (-5, 5), (7, 1), (-7, 1),
     (4, 6), (-4, 6), (6, 4), (-6, 4), (2, 7), (-2, 7), (7, 2), (-7, 2),
     (3, 7), (-3, 7), (7, 3), (-7, 3), (5, 6), (-5, 6), (6, 5), (-6, 5),
     (8, 0), (4, 7), (-4, 7), (7, 4), (-7, 4), (8, 1), (8, 2), (6, 6),
     (-6, 6), (8, 3), (5, 7), (-5, 7), (7, 5), (-7, 5), (8, 4), (6, 7),
     (-6, 7), (7, 6), (-7, 6), (8, 5), (7, 7), (-7, 7), (8, 6), (8, 7));

  -----------------------------------------
  -- Per-channel arithmetic for filters  --
  -----------------------------------------

  function Channel (p : U32; shift : Natural) return Integer is
    (Integer (Shift_Right (p, shift) and 255))
  with Inline;

  function Add (a, b : U32) return U32 is
    ((((a and 16#FF00FF00#) + (b and 16#FF00FF00#)) and 16#FF00FF00#) or
     (((a and 16#00FF00FF#) + (b and 16#00FF00FF#)) and 16#00FF00FF#))
  with Inline;

  function Average (a, b : U32) return U32 is
    (Shift_Right ((a xor b) and 16#FEFEFEFE#, 1) + (a and b))
  with Inline;

  function Select_Pixel (l, t, tl : U32) return U32 is
    function Score (shift : Natural) return Integer is
      (abs (Channel (t, shift) - Channel (tl, shift)) -
       abs (Channel (l, shift) - Channel (tl, shift)))
    with Inline_Always;
  begin
    return (if Score (0) + Score (8) + Score (16) + Score (24) < 0 then l else t);
  end Select_Pixel;

  --  Clamp (a + b - c), per channel
  function Clamp_Full (a, b, c : U32) return U32 is
    function One (shift : Natural) return U32 is
      (Shift_Left
        (U32 (Integer'Max (0, Integer'Min (255,
           Channel (a, shift) + Channel (b, shift) - Channel (c, shift)))), shift))
    with Inline_Always;
  begin
    return One (0) or One (8) or One (16) or One (24);
  end Clamp_Full;

  --  Clamp (a + (a - c) / 2), per channel
  function Clamp_Half (a, c : U32) return U32 is
    function One (shift : Natural) return U32 is
      (Shift_Left
        (U32 (Integer'Max (0, Integer'Min (255,
           Channel (a, shift) + (Channel (a, shift) - Channel (c, shift)) / 2))), shift))
    with Inline_Always;
  begin
    return One (0) or One (8) or One (16) or One (24);
  end Clamp_Half;

  --  v / 2**n. With a variable n, "2**n" may become a slow run-time call.
  function Div_2 (v, n : Natural) return Natural is
    (Natural (Shift_Right (U32 (v), n)))
  with Inline_Always;

  function Subsampled (size, bits : Natural) return Natural is
    ((size + 2**bits - 1) / 2**bits);

  --------------------------
  -- VP8L stream decoding --
  --------------------------

  procedure Decode_VP8L
    (width, height : Positive;
     next_byte     : not null access procedure (b : out U8; available : out Boolean);
     pixels        : in out Holder)
  is
    --  Bit reader, least significant bit first

    bits    : Unsigned_64 := 0;
    n_bits  : Natural := 0;
    padding : Natural := 0;  --  Zero bits appended after the end of stream

    procedure Refill is
      b : U8;
      available : Boolean;
    begin
      while n_bits <= 56 loop
        next_byte (b, available);
        if not available then
          --  Peeking past the end is fine, consuming is not (see Skip).
          b := 0;
          padding := padding + 8;
        end if;
        bits := bits or Shift_Left (Unsigned_64 (b), n_bits);
        n_bits := n_bits + 8;
      end loop;
    end Refill;

    procedure Ensure (n : Natural) is
    pragma Inline_Always (Ensure);
    begin
      if n_bits < n then
        Refill;
      end if;
    end Ensure;

    procedure Skip (n : Natural) is
    pragma Inline_Always (Skip);
    begin
      bits := Shift_Right (bits, n);
      n_bits := n_bits - n;
      Check (n_bits >= padding, "truncated data");
    end Skip;

    function Read (n : Natural) return Natural is
      r : Natural;
    begin
      Ensure (n);
      r := Natural (bits and (Shift_Left (Unsigned_64'(1), n) - 1));
      Skip (n);
      return r;
    end Read;

    function Decode (code : Prefix_Code) return Natural
    with Inline_Always
    is
      e : Entry_Type;
      c, first, index : Natural := 0;
    begin
      if code.single then
        return Natural (code.root (0).symbol);
      end if;
      Ensure (root_bits);
      e := code.root (Natural (bits and (2**root_bits - 1)));
      if e.length /= 255 then
        Skip (Natural (e.length));
        return Natural (e.symbol);
      end if;
      --  Long code: canonical decoding, bit by bit
      for l in 1 .. max_bits loop
        c := c + Read (1);
        if c - first < code.count (l) then
          return code.sorted (index + c - first);
        end if;
        index := index + code.count (l);
        first := (first + code.count (l)) * 2;
        c := c * 2;
      end loop;
      raise error_in_image_data with "WebP: invalid prefix code";
    end Decode;

    procedure Read_Prefix_Code (code : in out Prefix_Code; alphabet : Positive) is
      order : constant array (0 .. 18) of Natural :=
        (17, 18, 0, 1, 2, 3, 4, 5, 16, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15);
      lengths : Int_Array (0 .. alphabet - 1) := (others => 0);

      procedure Set (symbol : Natural) is
      begin
        Check (symbol < alphabet, "symbol out of range");
        lengths (symbol) := 1;
      end Set;

    begin
      if Read (1) = 1 then
        --  "Simple" code with 1 or 2 symbols
        declare
          two : constant Boolean := Read (1) = 1;
        begin
          Set (Read (1 + 7 * Read (1)));
          if two then
            Set (Read (8));
          end if;
        end;
      else
        declare
          cl_lengths : Int_Array (0 .. 18) := (others => 0);
          cl_code    : Prefix_Code;
          symbol, max_symbol, s, repeat, value : Natural;
          previous   : Natural := 8;
        begin
          for i in 0 .. 3 + Read (4) loop
            cl_lengths (order (i)) := Read (3);
          end loop;
          Build (cl_code, cl_lengths);
          max_symbol := alphabet;
          if Read (1) = 1 then
            max_symbol := 2 + Read (2 + 2 * Read (3));
            Check (max_symbol <= alphabet, "too many code lengths");
          end if;
          symbol := 0;
          while symbol < alphabet and max_symbol > 0 loop
            max_symbol := max_symbol - 1;
            s := Decode (cl_code);
            if s < 16 then
              lengths (symbol) := s;
              symbol := symbol + 1;
              if s > 0 then
                previous := s;
              end if;
            else
              case s is
                when 16 => repeat := 3 + Read (2);  value := previous;
                when 17 => repeat := 3 + Read (3);  value := 0;
                when others => repeat := 11 + Read (7);  value := 0;
              end case;
              Check (symbol + repeat <= alphabet, "code length overflow");
              lengths (symbol .. symbol + repeat - 1) := (others => value);
              symbol := symbol + repeat;
            end if;
          end loop;
        end;
      end if;
      Build (code, lengths);
    end Read_Prefix_Code;

    --  Length or distance value from its prefix symbol
    function Extended (symbol : Natural) return Positive is
      extra : Natural;
    begin
      if symbol < 4 then
        return symbol + 1;
      end if;
      extra := (symbol - 2) / 2;
      return (2 + symbol mod 2) * 2**extra + Read (extra) + 1;
    end Extended;

    --  Decode one entropy-coded image of size w * h into result
    procedure Decode_Image
      (w, h    : Positive;
       is_main : Boolean;
       result  : in out Holder)
    is
      cache_bits, cache_size, meta_bits, meta_width : Natural := 0;
      n_groups : Positive := 1;
      meta     : Holder;
      cache    : Holder;
      groups   : Group_Holder;
      total    : constant Natural := w * h;
      pos, x, y, s, len, dist, d, g : Natural := 0;
      p : U32;

      procedure Emit (value : U32) is
      pragma Inline (Emit);
      begin
        result.p (pos) := value;
        if cache_size > 0 then
          cache.p (Natural (Shift_Right (value * 16#1E35A7BD#, 32 - cache_bits))) := value;
        end if;
        pos := pos + 1;
        x := x + 1;
        if x = w then
          x := 0;
          y := y + 1;
        end if;
      end Emit;

    begin
      if Read (1) = 1 then
        cache_bits := Read (4);
        Check (cache_bits in 1 .. 11, "invalid color cache size");
        cache_size := 2**cache_bits;
        cache.p := new Pixel_Array'(0 .. cache_size - 1 => 0);
      end if;
      if is_main and then Read (1) = 1 then
        meta_bits := Read (3) + 2;
        meta_width := Subsampled (w, meta_bits);
        Decode_Image (meta_width, Subsampled (h, meta_bits), False, meta);
        for m of meta.p.all loop
          m := Shift_Right (m, 8) and 16#FFFF#;
          n_groups := Positive'Max (n_groups, Natural (m) + 1);
        end loop;
      end if;
      groups.p := new Group_Array (0 .. n_groups - 1);
      for group of groups.p.all loop
        Read_Prefix_Code (group (green), 256 + 24 + cache_size);
        Read_Prefix_Code (group (red), 256);
        Read_Prefix_Code (group (blue), 256);
        Read_Prefix_Code (group (alpha), 256);
        Read_Prefix_Code (group (distance), 40);
      end loop;

      result.p := new Pixel_Array (0 .. total - 1);
      while pos < total loop
        if meta.p /= null then
          g := Natural (meta.p (Div_2 (y, meta_bits) * meta_width + Div_2 (x, meta_bits)));
        end if;
        s := Decode (groups.p (g) (green));
        if s < 256 then
          p := Shift_Left (U32 (s), 8);
          p := p or Shift_Left (U32 (Decode (groups.p (g) (red))), 16);
          p := p or U32 (Decode (groups.p (g) (blue)));
          p := p or Shift_Left (U32 (Decode (groups.p (g) (alpha))), 24);
          Emit (p);
        elsif s < 280 then
          len := Extended (s - 256);
          d := Extended (Decode (groups.p (g) (distance)));
          if d > 120 then
            dist := d - 120;
          else
            dist := Integer'Max (1, near (d).x + near (d).y * w);
          end if;
          Check (dist <= pos and len <= total - pos, "invalid back-reference");
          for i in 1 .. len loop
            Emit (result.p (pos - dist));
          end loop;
        else
          Emit (cache.p (s - 280));
        end if;
      end loop;
    end Decode_Image;

    ----------------
    -- Transforms --
    ----------------

    type Transform_Kind is (predictor, cross_color, subtract_green, color_indexing);

    type Transform is record
      kind  : Transform_Kind;
      bits  : Natural := 0;  --  Block size, or pixel bundling for color_indexing
      width : Positive;      --  Image width when the transform was read
      data  : Holder;
    end record;

    list  : array (1 .. 4) of Transform;
    count : Natural := 0;
    seen  : array (Transform_Kind) of Boolean := (others => False);

    current_width : Positive := width;

    procedure Read_Transform is
      kind : constant Transform_Kind := Transform_Kind'Val (Read (2));
      size : Positive;
    begin
      Check (not seen (kind), "repeated transform");
      seen (kind) := True;
      count := count + 1;
      declare
        t : Transform renames list (count);
      begin
        t.kind := kind;
        t.width := current_width;
        case kind is
          when predictor | cross_color =>
            t.bits := Read (3) + 2;
            Decode_Image
              (Subsampled (current_width, t.bits), Subsampled (height, t.bits), False, t.data);
          when subtract_green =>
            null;
          when color_indexing =>
            size := Read (8) + 1;
            Decode_Image (size, 1, False, t.data);
            for i in 1 .. size - 1 loop
              t.data.p (i) := Add (t.data.p (i), t.data.p (i - 1));
            end loop;
            t.bits := (if size <= 2 then 3 elsif size <= 4 then 2 elsif size <= 16 then 1 else 0);
            current_width := Subsampled (current_width, t.bits);
        end case;
      end;
    end Read_Transform;

    procedure Inverse_Predictor (t : Transform) is
      w : constant Positive := t.width;
      blocks : constant Positive := Subsampled (w, t.bits);
      block_size : constant Positive := Subsampled (2**t.bits, 0);
      data : Pixel_Array renames pixels.p.all;
      row, x, x_end : Natural;

      --  Apply one predictor to the pixels first .. last (not on a border).
      --  The mode is selected once per run, not once per pixel.
      procedure Run (mode, first, last : Natural) is
        generic
          with function Predict (l, top, tl, tr : U32) return U32;
        procedure Apply;

        procedure Apply is
        begin
          for i in first .. last loop
            --  Last column: "top right" is the first pixel of the current row
            data (i) := Add
              (data (i), Predict (data (i - 1), data (i - w), data (i - w - 1), data (i - w + 1)));
          end loop;
        end Apply;

        pragma Warnings (Off);  --  Not every predictor uses all neighbours
        function P0 (l, top, tl, tr : U32) return U32 is (16#FF000000#);
        function P1 (l, top, tl, tr : U32) return U32 is (l);
        function P2 (l, top, tl, tr : U32) return U32 is (top);
        function P3 (l, top, tl, tr : U32) return U32 is (tr);
        function P4 (l, top, tl, tr : U32) return U32 is (tl);
        function P5 (l, top, tl, tr : U32) return U32 is (Average (Average (l, tr), top));
        function P6 (l, top, tl, tr : U32) return U32 is (Average (l, tl));
        function P7 (l, top, tl, tr : U32) return U32 is (Average (l, top));
        function P8 (l, top, tl, tr : U32) return U32 is (Average (tl, top));
        function P9 (l, top, tl, tr : U32) return U32 is (Average (top, tr));
        function P10 (l, top, tl, tr : U32) return U32 is
          (Average (Average (l, tl), Average (top, tr)));
        function P11 (l, top, tl, tr : U32) return U32 is (Select_Pixel (l, top, tl));
        function P12 (l, top, tl, tr : U32) return U32 is (Clamp_Full (l, top, tl));
        function P13 (l, top, tl, tr : U32) return U32 is (Clamp_Half (Average (l, top), tl));
        pragma Warnings (On);

        procedure A0 is new Apply (P0);
        procedure A1 is new Apply (P1);
        procedure A2 is new Apply (P2);
        procedure A3 is new Apply (P3);
        procedure A4 is new Apply (P4);
        procedure A5 is new Apply (P5);
        procedure A6 is new Apply (P6);
        procedure A7 is new Apply (P7);
        procedure A8 is new Apply (P8);
        procedure A9 is new Apply (P9);
        procedure A10 is new Apply (P10);
        procedure A11 is new Apply (P11);
        procedure A12 is new Apply (P12);
        procedure A13 is new Apply (P13);
      begin
        case mode is
          when 1  => A1;
          when 2  => A2;
          when 3  => A3;
          when 4  => A4;
          when 5  => A5;
          when 6  => A6;
          when 7  => A7;
          when 8  => A8;
          when 9  => A9;
          when 10 => A10;
          when 11 => A11;
          when 12 => A12;
          when 13 => A13;
          when others => A0;
        end case;
      end Run;

    begin
      --  First row: predicted from the left
      data (0) := Add (data (0), 16#FF000000#);
      for i in 1 .. w - 1 loop
        data (i) := Add (data (i), data (i - 1));
      end loop;
      for y in 1 .. height - 1 loop
        row := y * w;
        data (row) := Add (data (row), data (row - w));  --  First column: from the top
        x := 1;
        while x < w loop
          x_end := Natural'Min (w, (x / block_size + 1) * block_size);
          Run
            (Channel (t.data.p (Div_2 (y, t.bits) * blocks + x / block_size), 8) mod 16,
             row + x, row + x_end - 1);
          x := x_end;
        end loop;
      end loop;
    end Inverse_Predictor;

    procedure Inverse_Cross_Color (t : Transform) is
      blocks : constant Positive := Subsampled (t.width, t.bits);
      i : Natural := 0;
      p, m : U32;
      g, r, b : Integer;

      function Delta_Value (factor, color : Integer) return Integer is
        --  Product of two signed bytes, arithmetic shift right by 5.
        --  The offset makes the dividend positive (|product| <= 16384).
        product : constant Integer :=
          ((factor + 128) mod 256 - 128) * ((color + 128) mod 256 - 128);
      begin
        return (product + 32 * 1024) / 32 - 1024;
      end Delta_Value;

    begin
      for y in 0 .. height - 1 loop
        for x in 0 .. t.width - 1 loop
          p := pixels.p (i);
          m := t.data.p (Div_2 (y, t.bits) * blocks + Div_2 (x, t.bits));
          g := Channel (p, 8);
          r := (Channel (p, 16) + Delta_Value (Channel (m, 0), g)) mod 256;
          b := (Channel (p, 0) + Delta_Value (Channel (m, 8), g)
                  + Delta_Value (Channel (m, 16), r)) mod 256;
          pixels.p (i) := (p and 16#FF00FF00#) or Shift_Left (U32 (r), 16) or U32 (b);
          i := i + 1;
        end loop;
      end loop;
    end Inverse_Cross_Color;

    procedure Inverse_Color_Indexing (t : Transform) is
      per_byte   : constant Positive := 2**t.bits;
      index_bits : constant Positive := 8 / per_byte;
      packed_w   : constant Positive := Subsampled (t.width, t.bits);
      expanded   : Holder;
      index      : Natural;
    begin
      expanded.p := new Pixel_Array (0 .. t.width * height - 1);
      for y in 0 .. height - 1 loop
        for x in 0 .. t.width - 1 loop
          index :=
            (Channel (pixels.p (y * packed_w + x / per_byte), 8)
               / 2**(index_bits * (x mod per_byte))) mod 2**index_bits;
          expanded.p (y * t.width + x) :=
            (if index <= t.data.p'Last then t.data.p (index) else 0);
        end loop;
      end loop;
      Dispose (pixels.p);
      pixels.p := expanded.p;
      pragma Warnings (Off);
      expanded.p := null;  --  Ownership moved to 'pixels'
      pragma Warnings (On);
    end Inverse_Color_Indexing;

  begin
    while Read (1) = 1 loop
      Read_Transform;
    end loop;
    Decode_Image (current_width, height, True, pixels);
    for i in reverse 1 .. count loop
      case list (i).kind is
        when predictor      => Inverse_Predictor (list (i));
        when cross_color    => Inverse_Cross_Color (list (i));
        when color_indexing => Inverse_Color_Indexing (list (i));
        when subtract_green =>
          for p of pixels.p.all loop
            p := Add (p, (Shift_Right (p, 8) and 255) * 16#00010001#);
          end loop;
      end case;
    end loop;
  end Decode_VP8L;

  ----------------------------
  -- Chunks of a lossy file --
  ----------------------------

  type Byte_Array_Access is access Byte_Array;
  procedure Dispose is new Ada.Unchecked_Deallocation (Byte_Array, Byte_Array_Access);

  type Byte_Holder is new Ada.Finalization.Limited_Controlled with record
    p : Byte_Array_Access;
  end record;
  overriding procedure Finalize (h : in out Byte_Holder);
  overriding procedure Finalize (h : in out Byte_Holder) is
  begin
    Dispose (h.p);
  end Finalize;

  procedure Read_Chunk (image : in out Image_Descriptor; size : U32; data : in out Byte_Holder) is
  begin
    Check (size <= 2**28, "chunk too large");
    data.p := new Byte_Array (1 .. Integer (size));
    for b of data.p.all loop
      Buffering.Get_Byte (image.buffer, b);
    end loop;
  end Read_Chunk;

  procedure Apply_Alpha
    (data : Byte_Array; width, height : Positive; pixels : Pixel_Array_Access)
  is
    method, filter : Natural;
    next : Positive := data'First + 1;
    values : Byte_Holder;
    decoded : Holder;
    left, top, top_left, prediction : Natural;
    i : Natural;

    procedure Next_Byte (b : out U8; available : out Boolean) is
    begin
      available := next <= data'Last;
      b := 0;
      if available then
        b := data (next);
        next := next + 1;
      end if;
    end Next_Byte;

  begin
    Check (data'Length > 1, "empty alpha chunk");
    method := Natural (data (data'First) and 3);
    filter := Natural (Shift_Right (data (data'First), 2) and 3);
    values.p := new Byte_Array (0 .. width * height - 1);
    case method is
      when 0 =>
        Check (data'Length - 1 >= width * height, "truncated alpha data");
        values.p.all := data (next .. next + width * height - 1);
      when 1 =>
        --  Headerless VP8L stream, alpha is in the green channel
        Decode_VP8L (width, height, Next_Byte'Access, decoded);
        for k in values.p'Range loop
          values.p (k) := U8 (Shift_Right (decoded.p (k), 8) and 255);
        end loop;
      when others =>
        Check (False, "unknown alpha compression");
    end case;
    for y in 0 .. height - 1 loop
      for x in 0 .. width - 1 loop
        i := y * width + x;
        if filter /= 0 then
          left     := (if x > 0 then Natural (values.p (i - 1)) else 0);
          top      := (if y > 0 then Natural (values.p (i - width)) else 0);
          top_left := (if x > 0 and y > 0 then Natural (values.p (i - width - 1)) else 0);
          if y = 0 then
            prediction := left;
          elsif x = 0 then
            prediction := top;
          else
            case filter is
              when 1 => prediction := left;
              when 2 => prediction := top;
              when others =>
                prediction := Integer'Max (0, Integer'Min (255, left + top - top_left));
            end case;
          end if;
          values.p (i) := values.p (i) + U8 (prediction);
        end if;
        pixels (i) := (pixels (i) and 16#00FFFFFF#) or Shift_Left (U32 (values.p (i)), 24);
      end loop;
    end loop;
  end Apply_Alpha;

  procedure Decode_Lossy (image : in out Image_Descriptor; pixels : in out Holder) is
    width  : constant Positive := Positive (image.width);
    height : constant Positive := Positive (image.height);
    size : U32 := image.WebP_stuff.chunk_size;
    alpha_data, frame : Byte_Holder;
    head : Byte_Array (1 .. 10) := image.WebP_stuff.frame_header;
    id : String (1 .. 4);
    b : U8;

    procedure Read_Tag is
    begin
      for c of id loop
        Buffering.Get_Byte (image.buffer, b);
        c := Character'Val (b);
      end loop;
      size := 0;
      for k in 0 .. 3 loop
        Buffering.Get_Byte (image.buffer, b);
        size := size or Shift_Left (U32 (b), 8 * k);
      end loop;
    end Read_Tag;

  begin
    if image.WebP_stuff.alpha_first then
      --  We are at the start of the ALPH chunk's data
      Read_Chunk (image, size, alpha_data);
      if size mod 2 = 1 then
        Buffering.Get_Byte (image.buffer, b);
      end if;
      loop
        Read_Tag;
        exit when id = "VP8 ";
        Check (size <= 2**28, "chunk too large");
        for k in 1 .. size + (size and 1) loop
          Buffering.Get_Byte (image.buffer, b);
        end loop;
      end loop;
      Check (size >= 10, "VP8 chunk too short");
      for h of head loop
        Buffering.Get_Byte (image.buffer, h);
      end loop;
    end if;
    Check
      (Natural (head (7)) + 256 * Natural (head (8) and 16#3F#) = width and
       Natural (head (9)) + 256 * Natural (head (10) and 16#3F#) = height,
       "frame and canvas dimensions differ");
    --  The frame header has already been read
    Check (size >= 10 and size <= 2**28, "wrong VP8 chunk size");
    frame.p := new Byte_Array (1 .. Integer (size));
    frame.p (1 .. 10) := head;
    for k in 11 .. frame.p'Last loop
      Buffering.Get_Byte (image.buffer, frame.p (k));
    end loop;
    pixels.p := new Pixel_Array (0 .. width * height - 1);
    VP8.Decode (frame.p.all, width, height, pixels.p);
    if alpha_data.p /= null then
      Apply_Alpha (alpha_data.p.all, width, height, pixels.p);
    end if;
  end Decode_Lossy;

  ---------------
  -- Animation --
  ---------------

  procedure Decode_Frame (image : in out Image_Descriptor; duration : out Natural) is
    canvas_width  : constant Positive := Positive (image.width);
    canvas_height : constant Positive := Positive (image.height);
    data : Byte_Holder;
    frame : Holder;
    area : WebP_Rectangle;
    size : U32 := image.WebP_stuff.chunk_size;
    flags, b : U8;
    pos, first, last, alpha_first, alpha_last : Natural := 0;
    has_alpha, key : Boolean := False;
    id : String (1 .. 4);

    procedure Consume (count : U32) is
    begin
      image.WebP_stuff.riff_remaining :=
        image.WebP_stuff.riff_remaining - U32'Min (count, image.WebP_stuff.riff_remaining);
    end Consume;

    function U24 (at_pos : Positive) return Natural is
      (Natural (data.p (at_pos)) + 256 * Natural (data.p (at_pos + 1)) +
       65536 * Natural (data.p (at_pos + 2)));

    procedure Next_Byte (byte : out U8; available : out Boolean) is
    begin
      available := pos <= last;
      byte := 0;
      if available then
        byte := data.p (pos);
        pos := pos + 1;
      end if;
    end Next_Byte;

    --  Find the data of the frame: optional "ALPH", then "VP8 " or "VP8L"
    procedure Find_Sub_Chunks is
      sub_size : U32;
    begin
      pos := 17;
      loop
        Check (data.p'Last - pos >= 7, "animation frame without image data");
        for i in id'Range loop
          id (i) := Character'Val (data.p (pos + i - 1));
        end loop;
        sub_size :=
          U32 (U24 (pos + 4)) or Shift_Left (U32 (data.p (pos + 7)), 24);
        pos := pos + 8;
        Check (sub_size <= U32 (data.p'Last - pos + 1), "wrong chunk size in a frame");
        first := pos;
        last := pos + Natural (sub_size) - 1;
        exit when id = "VP8 " or id = "VP8L";
        if id = "ALPH" then
          alpha_first := first;
          alpha_last := last;
        end if;
        pos := last + 1 + Natural (sub_size and 1);
      end loop;
    end Find_Sub_Chunks;

    procedure Decode_Lossless is
      packed : U32;
    begin
      Check (last - first >= 4 and then data.p (first) = 16#2F#, "wrong VP8L signature");
      packed :=
        U32 (U24 (first + 1)) or Shift_Left (U32 (data.p (first + 4)), 24);
      Check
        (Natural (packed and 16#3FFF#) + 1 = area.width and
         Natural (Shift_Right (packed, 14) and 16#3FFF#) + 1 = area.height and
         Shift_Right (packed, 29) = 0,
         "frame dimensions differ");
      has_alpha := (Shift_Right (packed, 28) and 1) = 1;
      pos := first + 5;
      Decode_VP8L (area.width, area.height, Next_Byte'Access, frame);
    end Decode_Lossless;

    procedure Decode_VP8_Frame is
    begin
      Check
        (last - first >= 9 and then
         (Natural (data.p (first + 6)) + 256 * Natural (data.p (first + 7) and 16#3F#)
            = area.width and
          Natural (data.p (first + 8)) + 256 * Natural (data.p (first + 9) and 16#3F#)
            = area.height),
         "frame dimensions differ");
      frame.p := new Pixel_Array (0 .. area.width * area.height - 1);
      VP8.Decode (data.p (first .. last), area.width, area.height, frame.p);
      if alpha_first > 0 then
        has_alpha := True;
        Apply_Alpha (data.p (alpha_first .. alpha_last), area.width, area.height, frame.p);
      end if;
    end Decode_VP8_Frame;

    --  Non-premultiplied "over" operator, with libwebp's rounding
    function Over (source, destination : U32) return U32 is
      source_a : constant U32 := Shift_Right (source, 24);
      factor, blend_a, scale, result : U32;
      function Channel_Blend (shift : Natural) return U32 is
        (Shift_Left
          (Shift_Right
            (((Shift_Right (source, shift) and 255) * source_a +
              (Shift_Right (destination, shift) and 255) * factor) * scale, 24),
           shift));
    begin
      if source_a = 0 then
        return destination;
      end if;
      factor := Shift_Right (Shift_Right (destination, 24) * (256 - source_a), 8);
      blend_a := source_a + factor;
      scale := 2**24 / blend_a;
      result := Shift_Left (blend_a, 24);
      return result or Channel_Blend (0) or Channel_Blend (8) or Channel_Blend (16);
    end Over;

    --  Draw the decoded frame onto the canvas
    procedure Compose (blend : Boolean) is
      canvas : Pixel_Array renames image.WebP_stuff.canvas.all;
      old : constant WebP_Rectangle := image.WebP_stuff.disposed;
      whole : constant Boolean :=
        area.width = canvas_width and area.height = canvas_height;
      cx, cy, k : Natural;
      p : U32;
    begin
      --  A "key frame" doesn't depend on the previous canvas
      key :=
        ((not has_alpha or not blend) and whole) or
        (image.WebP_stuff.previous_key and old.width > 0) or
        (old.width = canvas_width and old.height = canvas_height);
      if key then
        canvas := (others => 0);
      else
        for y in old.y .. old.y + old.height - 1 loop
          canvas (y * canvas_width + old.x .. y * canvas_width + old.x + old.width - 1) :=
            (others => 0);
        end loop;
      end if;
      for y in 0 .. area.height - 1 loop
        cy := area.y + y;
        for x in 0 .. area.width - 1 loop
          cx := area.x + x;
          k := cy * canvas_width + cx;
          p := frame.p (y * area.width + x);
          if blend and not key and Shift_Right (p, 24) /= 255
            --  Freshly cleared pixels are not blended with
            and not (cx >= old.x and cx < old.x + old.width and
                     cy >= old.y and cy < old.y + old.height)
          then
            p := Over (p, canvas (k));
          end if;
          canvas (k) := p;
        end loop;
      end loop;
    end Compose;

  begin
    --  Read the whole ANMF chunk
    Check (size > 16, "animation frame too short");
    Read_Chunk (image, size, data);
    Consume (size);
    if size mod 2 = 1 and image.WebP_stuff.riff_remaining > 0 then
      Buffering.Get_Byte (image.buffer, b);
      Consume (1);
    end if;
    area :=
      (x      => 2 * U24 (1),
       y      => 2 * U24 (4),
       width  => U24 (7) + 1,
       height => U24 (10) + 1);
    duration := U24 (13);
    flags := data.p (16);
    Check
      (area.width <= canvas_width and then area.x <= canvas_width - area.width and then
       area.height <= canvas_height and then area.y <= canvas_height - area.height,
       "frame outside of the canvas");
    Find_Sub_Chunks;
    if id = "VP8L" then
      Decode_Lossless;
    else
      Decode_VP8_Frame;
    end if;
    if image.WebP_stuff.canvas = null then
      image.WebP_stuff.canvas :=
        new Pixel_Array'(0 .. canvas_width * canvas_height - 1 => 0);
      image.WebP_stuff.disposed := (0, 0, canvas_width, canvas_height);
    end if;
    Compose (blend => (flags and 2) = 0);
    image.WebP_stuff.previous_key := key;
    image.WebP_stuff.disposed := (if (flags and 1) = 0 then (0, 0, 0, 0) else area);
    --  Look for the next frame
    image.WebP_stuff.frame_pending := False;
    while image.WebP_stuff.riff_remaining >= 8 loop
      for c of id loop
        Buffering.Get_Byte (image.buffer, b);
        c := Character'Val (b);
      end loop;
      size := 0;
      for k in 0 .. 3 loop
        Buffering.Get_Byte (image.buffer, b);
        size := size or Shift_Left (U32 (b), 8 * k);
      end loop;
      Consume (8);
      if id = "ANMF" then
        image.WebP_stuff.chunk_size := size;
        image.WebP_stuff.frame_pending := True;
        exit;
      end if;
      --  Skip metadata and unknown chunks
      Check (size <= 2**28, "chunk too large");
      for k in 1 .. size + (size and 1) loop
        exit when image.WebP_stuff.riff_remaining = 0;
        Buffering.Get_Byte (image.buffer, b);
        Consume (1);
      end loop;
    end loop;
  end Decode_Frame;

  ----------
  -- Load --
  ----------

  procedure Load
    (image      : in out Image_Descriptor;
     next_frame :    out Ada.Calendar.Day_Duration)
  is
    pixels : Holder;
    width  : constant Positive := Positive (image.width);
    height : constant Positive := Positive (image.height);
    p : U32;
    duration : Natural;

    procedure Next_Byte (b : out U8; available : out Boolean) is
    begin
      Buffering.Get_Byte (image.buffer, b);
      available := True;
    exception
      when Ada.IO_Exceptions.End_Error =>
        b := 0;
        available := False;
    end Next_Byte;

    function Convert (shift : Natural) return Primary_Color_Range is
      v : constant U32 := Shift_Right (p, shift) and 255;
    begin
      case Primary_Color_Range'Modulus is
        when 256    => return Primary_Color_Range (v);
        when 65_536 => return Primary_Color_Range (v * 257);
        when others =>
          raise invalid_primary_color_range with "Color range not supported";
      end case;
    end Convert;

    procedure Output (source : Pixel_Array) is
    begin
      for y in 0 .. height - 1 loop
        Set_X_Y (0, height - 1 - y);
        for x in 0 .. width - 1 loop
          p := source (y * width + x);
          Put_Pixel (Convert (16), Convert (8), Convert (0), Convert (24));
        end loop;
        Feedback (((y + 1) * 100) / height);
      end loop;
    end Output;

  begin
    next_frame := 0.0;
    if image.WebP_stuff.animated then
      --  After the last frame, the canvas is simply delivered again
      if image.WebP_stuff.frame_pending then
        Decode_Frame (image, duration);
        if image.WebP_stuff.frame_pending then
          --  A zero time would mean "no next frame"
          image.next_frame :=
            Ada.Calendar.Day_Duration'Max
              (0.001,
               Ada.Calendar.Day_Duration
                 (Long_Float'Min
                    (86_400.0,
                     Long_Float (image.next_frame) + Long_Float (duration) / 1000.0)));
          next_frame := image.next_frame;
        else
          image.next_frame := 0.0;
        end if;
      end if;
      Check (image.WebP_stuff.canvas /= null, "no animation frame");
      Output (image.WebP_stuff.canvas.all);
      return;
    end if;
    if image.WebP_stuff.lossy then
      Decode_Lossy (image, pixels);
    else
      Decode_VP8L (width, height, Next_Byte'Access, pixels);
    end if;
    Output (pixels.p.all);
  end Load;

end GID.Decoding_WebP;
