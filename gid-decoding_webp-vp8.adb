--  Implementation of the WebP image format by Claude Sonnet 5.6 medium, 24-Dec-2026.

with GID.Decoding_WebP.VP8_Tables;

with Ada.Finalization,
     Ada.Unchecked_Conversion,
     Ada.Unchecked_Deallocation;

package body GID.Decoding_WebP.VP8 is
  use Interfaces, VP8_Tables;

  type Plane_Data is array (Natural range <>) of U8;
  type Plane_Access is access Plane_Data;
  procedure Dispose is new Ada.Unchecked_Deallocation (Plane_Data, Plane_Access);

  --  One color plane, with dimensions multiple of the macroblock size
  type Plane is new Ada.Finalization.Limited_Controlled with record
    p             : Plane_Access;
    width, height : Natural;
  end record;
  overriding procedure Finalize (pl : in out Plane);
  overriding procedure Finalize (pl : in out Plane) is
  begin
    Dispose (pl.p);
  end Finalize;

  type Macroblock_Info is record
    segment : Natural := 0;
    i4x4    : Boolean := False;
    inner   : Boolean := False;  --  Filter the inner edges too
  end record;

  type Info_Array is array (Natural range <>) of Macroblock_Info;
  type Info_Access is access Info_Array;
  procedure Dispose is new Ada.Unchecked_Deallocation (Info_Array, Info_Access);

  type Info_Holder is new Ada.Finalization.Limited_Controlled with record
    p : Info_Access;
  end record;
  overriding procedure Finalize (h : in out Info_Holder);
  overriding procedure Finalize (h : in out Info_Holder) is
  begin
    Dispose (h.p);
  end Finalize;

  --  Intra prediction modes, in the order of the probability tables
  type Mode is (dc, tm, ve, he, rd, vr, ld, vl, hd, hu);

  procedure Check (condition : Boolean; message : String) is
  begin
    if not condition then
      raise error_in_image_data with "WebP (VP8): " & message;
    end if;
  end Check;

  --  Arithmetic shift right (= floor division by 2**n).
  --  Do not use "2**n" here: it may become a slow run-time call.
  function To_U32 is new Ada.Unchecked_Conversion (Integer_32, U32);
  function To_I32 is new Ada.Unchecked_Conversion (U32, Integer_32);

  function Shr (v : Integer; n : Natural) return Integer is
    (Integer (To_I32 (Shift_Right_Arithmetic (To_U32 (Integer_32 (v)), n))))
  with Inline_Always;

  function To_U64 is new Ada.Unchecked_Conversion (Integer_64, Unsigned_64);
  function To_I64 is new Ada.Unchecked_Conversion (Unsigned_64, Integer_64);

  --  Number of left shifts which brings a range (1 .. 255) to 128 or more
  normalization : constant array (U32 range 1 .. 255) of Natural :=
    (1 => 7, 2 .. 3 => 6, 4 .. 7 => 5, 8 .. 15 => 4, 16 .. 31 => 3,
     32 .. 63 => 2, 64 .. 127 => 1, 128 .. 255 => 0);

  function Clip (v : Integer) return U8 is
    (U8 (Integer'Max (0, Integer'Min (255, v))))
  with Inline;

  -----------------------------
  -- Boolean entropy decoder --
  -----------------------------

  type Bool_Decoder is record
    pos, last : Integer;             --  Next byte and last byte of the partition
    value     : Unsigned_64 := 0;    --  Bytes are read in advance
    bits      : Integer     := -8;   --  Number of bits below the current window
    spread    : U32         := 255;  --  "range" in RFC 6386
    overrun   : Natural     := 0;    --  Bytes added past the end
  end record;

  procedure Refill (d : in out Bool_Decoder; data : Byte_Array) is
    b : U8;
  begin
    while d.bits <= 47 loop
      if d.pos <= d.last then
        b := data (d.pos);
        d.pos := d.pos + 1;
      else
        b := 0;
        d.overrun := d.overrun + 1;
        --  At most 7 bytes are read in advance.
        Check (d.overrun <= 12, "truncated data");
      end if;
      d.value := Shift_Left (d.value, 8) or Unsigned_64 (b);
      d.bits := d.bits + 8;
    end loop;
  end Refill;

  procedure Start (d : out Bool_Decoder; data : Byte_Array; first, last : Integer) is
  begin
    d := (pos => first, last => last, others => <>);
    Refill (d, data);
  end Start;

  --------------
  -- Decoding --
  --------------

  procedure Decode
    (data          : Byte_Array;
     width, height : Positive;
     pixels        : Pixel_Array_Access)
  is
    mb_w : constant Positive := (width + 15) / 16;
    mb_h : constant Positive := (height + 15) / 16;

    function Get_Bit (d : in out Bool_Decoder; probability : Natural) return Boolean
    with Inline_Always
    is
      split  : constant U32 := 1 + Shift_Right ((d.spread - 1) * U32 (probability), 8);
      result : constant Boolean := U32 (Shift_Right (d.value, d.bits) and 511) >= split;
      shift  : Natural;
    begin
      if result then
        d.spread := d.spread - split;
        d.value := d.value - Shift_Left (Unsigned_64 (split), d.bits);
      else
        d.spread := split;
      end if;
      shift := normalization (d.spread);
      d.spread := Shift_Left (d.spread, shift);
      d.bits := d.bits - shift;
      if d.bits < 0 then
        Refill (d, data);
      end if;
      return result;
    end Get_Bit;

    function Literal (d : in out Bool_Decoder; n : Positive) return Natural is
      r : Natural := 0;
    begin
      for i in 1 .. n loop
        r := 2 * r + Boolean'Pos (Get_Bit (d, 128));
      end loop;
      return r;
    end Literal;

    function Flag (d : in out Bool_Decoder) return Boolean is (Get_Bit (d, 128));

    --  Optional signed value: flag, magnitude, sign
    function Optional (d : in out Bool_Decoder; n : Positive) return Integer is
      v : Natural;
    begin
      if not Flag (d) then
        return 0;
      end if;
      v := Literal (d, n);
      return (if Flag (d) then -v else v);
    end Optional;

    header : Bool_Decoder;                          --  First partition
    part   : array (0 .. 7) of Bool_Decoder;        --  Coefficient partitions
    n_parts : Positive := 1;

    --  Segmentation
    use_segments, update_map : Boolean := False;
    absolute_values          : Boolean := True;
    segment_quant, segment_filter : array (0 .. 3) of Integer := (others => 0);
    segment_probability : array (0 .. 2) of Natural := (others => 255);

    --  Loop filter
    simple_filter : Boolean;
    filter_level, sharpness : Natural;
    ref_delta, mode_delta : array (0 .. 3) of Integer := (others => 0);
    use_deltas : Boolean;

    type Factors is record
      y1_dc, y1_ac, y2_dc, y2_ac, uv_dc, uv_ac : Natural;
    end record;
    quant : array (0 .. 3) of Factors;

    probability : Table (default_probability'Range) := default_probability;
    use_skip : Boolean;
    skip_probability : Natural := 0;

    y_plane, u_plane, v_plane : Plane;
    info : Info_Holder;

    procedure Read_Headers is
      tag, first_size, start_2, pos : Natural;
      q0, q : Integer;
      dq : array (1 .. 5) of Integer;

      function Index (v, maximum : Integer) return Natural is
        (Integer'Max (0, Integer'Min (maximum, v)));
    begin
      Check (data'Length >= 10, "truncated header");
      tag := Natural (data (data'First)) + 256 * Natural (data (data'First + 1)) +
             65536 * Natural (data (data'First + 2));
      Check (tag mod 2 = 0, "not a key frame");
      Check
        (data (data'First + 3) = 16#9D# and
         data (data'First + 4) = 16#01# and
         data (data'First + 5) = 16#2A#, "wrong start code");
      first_size := tag / 32;
      pos := data'First + 10;
      Check (first_size <= data'Last - pos + 1, "wrong partition size");
      Start (header, data, pos, pos + first_size - 1);
      pos := pos + first_size;

      declare
        dummy : constant Natural := Literal (header, 2);  --  Color space, clamping type
        pragma Unreferenced (dummy);
      begin
        null;
      end;

      use_segments := Flag (header);
      if use_segments then
        update_map := Flag (header);
        if Flag (header) then
          absolute_values := Flag (header);
          for s of segment_quant loop
            s := Optional (header, 7);
          end loop;
          for s of segment_filter loop
            s := Optional (header, 6);
          end loop;
        end if;
        if update_map then
          for p of segment_probability loop
            p := (if Flag (header) then Literal (header, 8) else 255);
          end loop;
        end if;
      end if;

      simple_filter := Flag (header);
      filter_level := Literal (header, 6);
      sharpness := Literal (header, 3);
      use_deltas := Flag (header);
      if use_deltas and then Flag (header) then
        for d of ref_delta loop
          d := Optional (header, 6);
        end loop;
        for d of mode_delta loop
          d := Optional (header, 6);
        end loop;
      end if;

      --  Coefficient partitions
      --  The literal is stored first: GNAT with checks suppressed (-gnatp) was
      --  seen evaluating it twice in the expression 2 ** Literal (header, 2).
      declare
        log_2_parts : constant Natural := Literal (header, 2);
      begin
        n_parts := 2 ** log_2_parts;
      end;
      start_2 := pos + 3 * (n_parts - 1);
      Check (start_2 <= data'Last + 1, "missing partitions");
      for i in 0 .. n_parts - 1 loop
        declare
          available : constant Natural := data'Last - start_2 + 1;
          size : Natural := available;
        begin
          if i < n_parts - 1 then
            size := Natural'Min
              (available,
               Natural (data (pos + 3 * i)) + 256 * Natural (data (pos + 3 * i + 1)) +
               65536 * Natural (data (pos + 3 * i + 2)));
          end if;
          Start (part (i), data, start_2, start_2 + size - 1);
          start_2 := start_2 + size;
        end;
      end loop;

      --  Quantizers
      q0 := Literal (header, 7);
      for d of dq loop
        d := Optional (header, 4);
      end loop;
      for s in quant'Range loop
        q := q0;
        if use_segments then
          q := segment_quant (s) + (if absolute_values then 0 else q0);
        end if;
        quant (s) :=
          (y1_dc => dc_quantizer (Index (q + dq (1), 127)),
           y1_ac => ac_quantizer (Index (q, 127)),
           y2_dc => dc_quantizer (Index (q + dq (2), 127)) * 2,
           y2_ac => Natural'Max (8, ac_quantizer (Index (q + dq (3), 127)) * 155 / 100),
           uv_dc => dc_quantizer (Index (q + dq (4), 117)),
           uv_ac => ac_quantizer (Index (q + dq (5), 127)));
      end loop;

      declare
        dummy : constant Boolean := Flag (header);  --  "Refresh probabilities"
        pragma Unreferenced (dummy);
      begin
        null;
      end;
      for i in probability'Range loop
        if Get_Bit (header, update_probability (i)) then
          probability (i) := Literal (header, 8);
        end if;
      end loop;
      use_skip := Flag (header);
      if use_skip then
        skip_probability := Literal (header, 8);
      end if;
    end Read_Headers;

    ------------------------------
    -- Coefficients (residuals) --
    ------------------------------

    type Block is array (0 .. 15) of Integer;
    type Block_List is array (0 .. 24) of Block;  --  16 Y, 4 U, 4 V, 1 Y2

    zigzag : constant array (0 .. 15) of Natural :=
      (0, 1, 4, 8, 5, 2, 3, 6, 9, 12, 13, 10, 7, 11, 14, 15);
    band : constant array (0 .. 16) of Natural :=
      (0, 1, 2, 3, 6, 4, 5, 6, 6, 6, 6, 6, 6, 6, 6, 7, 0);

    --  Decode the tokens of one block. Returns the position after the last token.
    function Read_Block
      (d       : in out Bool_Decoder;
       kind    : Natural;
       context : Natural;
       first   : Natural;
       dc_q    : Natural;
       ac_q    : Natural;
       coeffs  : in out Block) return Natural
    is
      n : Natural := first;
      base : Natural := ((kind * 8 + band (n)) * 3 + context) * 11;
      v, category, next_context : Natural;

      function P (i : Natural) return Boolean is
      begin
        return Get_Bit (d, probability (base + i));
      end P;

      function Extra (probabilities : Table) return Natural is
        r : Natural := 0;
      begin
        for q of probabilities loop
          r := 2 * r + Boolean'Pos (Get_Bit (d, q));
        end loop;
        return r;
      end Extra;

      procedure Move (context_of_next : Natural) is
      begin
        n := n + 1;
        base := ((kind * 8 + band (n)) * 3 + context_of_next) * 11;
      end Move;

    begin
      while n < 16 loop
        if not P (0) then
          return n;  --  End of block
        end if;
        while not P (1) loop  --  Run of zeros
          Move (0);
          if n = 16 then
            return 16;
          end if;
        end loop;
        next_context := 2;
        if not P (2) then
          v := 1;
          next_context := 1;
        elsif not P (3) then
          if not P (4) then
            v := 2;
          else
            v := 3 + Boolean'Pos (P (5));
          end if;
        elsif not P (6) then
          if not P (7) then
            v := 5 + Extra ((0 => 159));
          else
            v := 7 + Extra ((165, 145));
          end if;
        else
          category := 2 * Boolean'Pos (P (8));
          category := category + Boolean'Pos (P (9 + category / 2));
          case category is
            when 0 => v := Extra ((173, 148, 140));
            when 1 => v := Extra ((176, 155, 140, 135));
            when 2 => v := Extra ((180, 157, 141, 134, 130));
            when others =>
              v := Extra ((254, 254, 243, 230, 196, 177, 153, 140, 133, 130, 129));
          end case;
          v := v + 3 + 8 * 2**category;
        end if;
        if Flag (d) then
          v := (65536 - (v * (if n = 0 then dc_q else ac_q)) mod 65536) mod 65536;
        else
          v := (v * (if n = 0 then dc_q else ac_q)) mod 65536;
        end if;
        --  Keep 16 bits, signed
        coeffs (zigzag (n)) := (if v < 32768 then v else v - 65536);
        Move (next_context);
      end loop;
      return 16;
    end Read_Block;

    --  Inverse Walsh-Hadamard transform: distributes the Y2 block to the 16 DC's
    procedure Inverse_WHT (c : in out Block_List) is
      t : Block;
      a0, a1, a2, a3 : Integer;
    begin
      for i in 0 .. 3 loop
        a0 := c (24)(i) + c (24)(12 + i);
        a1 := c (24)(4 + i) + c (24)(8 + i);
        a2 := c (24)(4 + i) - c (24)(8 + i);
        a3 := c (24)(i) - c (24)(12 + i);
        t (i)      := a0 + a1;
        t (8 + i)  := a0 - a1;
        t (4 + i)  := a3 + a2;
        t (12 + i) := a3 - a2;
      end loop;
      for i in 0 .. 3 loop
        a0 := t (4 * i) + 3 + t (4 * i + 3);
        a1 := t (4 * i + 1) + t (4 * i + 2);
        a2 := t (4 * i + 1) - t (4 * i + 2);
        a3 := t (4 * i) + 3 - t (4 * i + 3);
        c (4 * i)(0)     := Shr (a0 + a1, 3);
        c (4 * i + 1)(0) := Shr (a3 + a2, 3);
        c (4 * i + 2)(0) := Shr (a0 - a1, 3);
        c (4 * i + 3)(0) := Shr (a3 - a2, 3);
      end loop;
    end Inverse_WHT;

    --  Inverse DCT, added to the prediction at (x0, y0)
    procedure Add_Residual (pl : in out Plane; x0, y0 : Natural; c : Block) is
      t : Block;
      a, b, cc, d, i : Integer;
      samples : Plane_Data renames pl.p.all;
      stride : constant Natural := pl.width;
      origin : constant Natural := y0 * stride + x0;
      ac : Integer := 0;

      function Mul (v, factor : Integer) return Integer is
        (Integer
          (To_I64
            (Shift_Right_Arithmetic (To_U64 (Integer_64 (v) * Integer_64 (factor)), 16))))
      with Inline_Always;

      function M1 (v : Integer) return Integer is (Mul (v, 20091) + v) with Inline_Always;
      function M2 (v : Integer) return Integer is (Mul (v, 35468)) with Inline_Always;

      procedure Store (x, y : Natural; v : Integer) with Inline_Always is
        k : constant Natural := origin + y * stride + x;
      begin
        samples (k) := Clip (Integer (samples (k)) + Shr (v, 3));
      end Store;

    begin
      for k in 1 .. 15 loop
        if c (k) /= 0 then
          ac := 1;
          exit;
        end if;
      end loop;
      if ac = 0 then
        --  Frequent cases: empty block, or "DC only" block
        if c (0) /= 0 then
          for y in 0 .. 3 loop
            for x in 0 .. 3 loop
              Store (x, y, c (0) + 4);
            end loop;
          end loop;
        end if;
        return;
      end if;
      for k in 0 .. 3 loop  --  Vertical pass
        a  := c (k) + c (8 + k);
        b  := c (k) - c (8 + k);
        cc := M2 (c (4 + k)) - M1 (c (12 + k));
        d  := M1 (c (4 + k)) + M2 (c (12 + k));
        t (4 * k)     := a + d;
        t (4 * k + 1) := b + cc;
        t (4 * k + 2) := b - cc;
        t (4 * k + 3) := a - d;
      end loop;
      for y in 0 .. 3 loop  --  Horizontal pass
        i  := t (y) + 4;
        a  := i + t (8 + y);
        b  := i - t (8 + y);
        cc := M2 (t (4 + y)) - M1 (t (12 + y));
        d  := M1 (t (4 + y)) + M2 (t (12 + y));
        Store (0, y, a + d);
        Store (1, y, b + cc);
        Store (2, y, b - cc);
        Store (3, y, a - d);
      end loop;
    end Add_Residual;

    ----------------
    -- Prediction --
    ----------------

    --  Pixel used for prediction, with the conventional values outside the frame
    function Edge (pl : Plane; x, y : Integer) return Integer is
    begin
      if y < 0 then
        return 127;
      elsif x < 0 then
        return 129;
      else
        return Integer (pl.p (y * pl.width + x));
      end if;
    end Edge;

    --  Whole macroblock: 16x16 (luma) or 8x8 (chroma)
    procedure Predict_Large (pl : in out Plane; x0, y0, size : Natural; m : Mode) is
      sum, n, v : Natural := 0;
    begin
      if m = dc then
        if y0 > 0 then
          for i in 0 .. size - 1 loop
            sum := sum + Edge (pl, x0 + i, y0 - 1);
          end loop;
          n := n + size;
        end if;
        if x0 > 0 then
          for i in 0 .. size - 1 loop
            sum := sum + Edge (pl, x0 - 1, y0 + i);
          end loop;
          n := n + size;
        end if;
        v := (if n = 0 then 128 else (sum + n / 2) / n);
      end if;
      for y in y0 .. y0 + size - 1 loop
        for x in x0 .. x0 + size - 1 loop
          pl.p (y * pl.width + x) :=
            (case m is
               when ve => Clip (Edge (pl, x, y0 - 1)),
               when he => Clip (Edge (pl, x0 - 1, y)),
               when tm => Clip (Edge (pl, x0 - 1, y) + Edge (pl, x, y0 - 1)
                                  - Edge (pl, x0 - 1, y0 - 1)),
               when others => U8 (v));
        end loop;
      end loop;
    end Predict_Large;

    --  4x4 luma block. (x0, y0): block position.
    procedure Predict_Small (pl : in out Plane; x0, y0 : Natural; m : Mode) is
      top  : array (-1 .. 7) of Integer;
      left : array (0 .. 3) of Integer;
      tr_y : Integer := y0 - 1;
      tr_x : Integer;

      function A2 (a, b : Integer) return Integer is ((a + b + 1) / 2);
      function A3 (a, b, c : Integer) return Integer is ((a + 2 * b + c + 2) / 4);

      --  Left column (bottom to top), corner, top row
      function E (i : Integer) return Integer is
        (if i < 4 then left (3 - i) else top (i - 5));
    begin
      for i in -1 .. 3 loop
        top (i) := Edge (pl, x0 + i, y0 - 1);
      end loop;
      --  Above-right pixels. For the rightmost blocks of a macroblock,
      --  they are taken above the macroblock.
      if x0 mod 16 = 12 then
        tr_y := y0 - (y0 mod 16) - 1;
      end if;
      for i in 4 .. 7 loop
        tr_x := x0 + i;
        if tr_y >= 0 and then tr_x >= pl.width then
          tr_x := pl.width - 1;
        end if;
        top (i) := Edge (pl, tr_x, tr_y);
      end loop;
      for i in left'Range loop
        left (i) := Edge (pl, x0 - 1, y0 + i);
      end loop;

      declare
        samples : Plane_Data renames pl.p.all;
        k : constant Natural := y0 * pl.width + x0;

        procedure Put (x, y : Natural; v : Integer) with Inline_Always is
        begin
          samples (k + y * pl.width + x) := Clip (v);
        end Put;
      begin
        case m is
          when dc =>
            for y in 0 .. 3 loop
              for x in 0 .. 3 loop
                declare
                  v : Integer;
                begin
                  v := 4;
                  for i in 0 .. 3 loop
                    v := v + top (i) + left (i);
                  end loop;
                  v := v / 8;
                  Put (x, y, v);
                end;
              end loop;
            end loop;
          when tm =>
            for y in 0 .. 3 loop
              for x in 0 .. 3 loop
                declare
                  v : Integer;
                begin
                  v := left (y) + top (x) - top (-1);
                  Put (x, y, v);
                end;
              end loop;
            end loop;
          when ve =>
            for y in 0 .. 3 loop
              for x in 0 .. 3 loop
                declare
                  v : Integer;
                begin
                  v := A3 (top (x - 1), top (x), top (x + 1));
                  Put (x, y, v);
                end;
              end loop;
            end loop;
          when he =>
            for y in 0 .. 3 loop
              for x in 0 .. 3 loop
                declare
                  v : Integer;
                begin
                  v := A3 ((if y = 0 then top (-1) else left (y - 1)),
                           left (y),
                           left (Natural'Min (3, y + 1)));
                  Put (x, y, v);
                end;
              end loop;
            end loop;
          when rd =>
            for y in 0 .. 3 loop
              for x in 0 .. 3 loop
                declare
                  v : Integer;
                begin
                  v := A3 (E (3 - y + x), E (4 - y + x), E (5 - y + x));
                  Put (x, y, v);
                end;
              end loop;
            end loop;
          when ld =>
            for y in 0 .. 3 loop
              for x in 0 .. 3 loop
                declare
                  v : Integer;
                begin
                  v := A3 (top (x + y), top (x + y + 1), top (Natural'Min (7, x + y + 2)));
                  Put (x, y, v);
                end;
              end loop;
            end loop;
          when vr =>
            for y in 0 .. 3 loop
              for x in 0 .. 3 loop
                declare
                  v : Integer;
                begin
                  declare
                    z : constant Integer := 2 * x - y;
                    i : constant Integer := x - y / 2;
                  begin
                    if z >= 0 then
                      v := (if z mod 2 = 0 then A2 (top (i - 1), top (i))
                            else A3 (top (i - 2), top (i - 1), top (i)));
                    elsif z = -1 then
                      v := A3 (left (0), top (-1), top (0));
                    else
                      v := A3 (E (4 - y), E (5 - y), E (6 - y));
                    end if;
                  end;
                  Put (x, y, v);
                end;
              end loop;
            end loop;
          when vl =>
            for y in 0 .. 3 loop
              for x in 0 .. 3 loop
                declare
                  v : Integer;
                begin
                  declare
                    i : constant Natural := x + y / 2;
                  begin
                    if x = 3 and y >= 2 then
                      v := A3 (top (y + 2), top (y + 3), top (y + 4));
                    elsif y mod 2 = 0 then
                      v := A2 (top (i), top (i + 1));
                    else
                      v := A3 (top (i), top (i + 1), top (i + 2));
                    end if;
                  end;
                  Put (x, y, v);
                end;
              end loop;
            end loop;
          when hd =>
            for y in 0 .. 3 loop
              for x in 0 .. 3 loop
                declare
                  v : Integer;
                begin
                  declare
                    z : constant Integer := 2 * y - x;
                    i : constant Integer := y - x / 2;  --  Index in the left column
                    function L (k : Integer) return Integer is
                      (if k < 0 then top (-1) else left (k));
                  begin
                    if z >= 0 then
                      v := (if z mod 2 = 0 then A2 (L (i - 1), L (i))
                            else A3 (L (i - 2), L (i - 1), L (i)));
                    elsif z = -1 then
                      v := A3 (left (0), top (-1), top (0));
                    else
                      v := A3 (top (x - 1), top (x - 2), top (x - 3));
                    end if;
                  end;
                  Put (x, y, v);
                end;
              end loop;
            end loop;
          when hu =>
            for y in 0 .. 3 loop
              for x in 0 .. 3 loop
                declare
                  v : Integer;
                begin
                  declare
                    z : constant Natural := x + 2 * y;
                    i : constant Natural := y + x / 2;
                  begin
                    if z > 5 then
                      v := left (3);
                    elsif z = 5 then
                      v := A3 (left (2), left (3), left (3));
                    elsif z mod 2 = 0 then
                      v := A2 (left (i), left (i + 1));
                    else
                      v := A3 (left (i), left (i + 1), left (i + 2));
                    end if;
                  end;
                  Put (x, y, v);
                end;
              end loop;
            end loop;
        end case;
      end;
    end Predict_Small;

    -----------------
    -- Macroblocks --
    -----------------

    --  Contexts from the macroblocks above and on the left
    type Flags_4 is array (0 .. 3) of Natural;
    type Flags_2 is array (0 .. 1) of Natural;
    type Modes_4 is array (0 .. 3) of Mode;

    type Context is record
      y       : Flags_4 := (others => 0);
      u, v    : Flags_2 := (others => 0);
      y2      : Natural := 0;
      mode_of : Modes_4 := (others => dc);
    end record;

    type Context_Array is array (Natural range <>) of Context;
    type Context_Access is access Context_Array;
    procedure Dispose is new Ada.Unchecked_Deallocation (Context_Array, Context_Access);

    type Context_Holder is new Ada.Finalization.Limited_Controlled with record
      p : Context_Access;
    end record;
    overriding procedure Finalize (h : in out Context_Holder);
    overriding procedure Finalize (h : in out Context_Holder) is
    begin
      Dispose (h.p);
    end Finalize;

    above : Context_Holder;
    left  : Context;

    function Sub_Mode (d : in out Bool_Decoder; base : Natural) return Mode is
      function P (i : Natural) return Boolean is
      begin
        return Get_Bit (d, intra_4x4_probability (base + i));
      end P;
    begin
      if not P (0) then
        return dc;
      elsif not P (1) then
        return tm;
      elsif not P (2) then
        return ve;
      elsif not P (3) then
        if not P (4) then
          return he;
        end if;
        return (if P (5) then vr else rd);
      elsif not P (6) then
        return ld;
      elsif not P (7) then
        return vl;
      end if;
      return (if P (8) then hu else hd);
    end Sub_Mode;

    procedure Decode_Macroblock (mx, my : Natural; tokens : in out Bool_Decoder) is
      top : Context renames above.p (mx);
      mb  : Macroblock_Info renames info.p (my * mb_w + mx);
      skip : Boolean := False;
      y_mode, uv_mode : Mode := dc;
      sub : array (0 .. 15) of Mode;
      coeffs : Block_List := (others => (others => 0));
      q : Factors;
      first, kind : Natural;
      coded : Boolean := False;

      procedure Residual
        (b : Natural; above_nz, left_nz : in out Natural;
         kind_of_block, start_at, dc_q, ac_q : Natural)
      is
        last : constant Natural :=
          Read_Block
            (tokens, kind_of_block, above_nz + left_nz, start_at, dc_q, ac_q, coeffs (b));
      begin
        above_nz := Boolean'Pos (last > start_at);
        left_nz := above_nz;
        coded := coded or (b < 24 and last > 1);
      end Residual;

    begin
      --  Modes, from the first partition
      if update_map then
        if Get_Bit (header, segment_probability (0)) then
          mb.segment := 2 + Boolean'Pos (Get_Bit (header, segment_probability (2)));
        else
          mb.segment := Boolean'Pos (Get_Bit (header, segment_probability (1)));
        end if;
      end if;
      if use_skip then
        skip := Get_Bit (header, skip_probability);
      end if;
      mb.i4x4 := not Get_Bit (header, 145);
      if mb.i4x4 then
        for y in 0 .. 3 loop
          for x in 0 .. 3 loop
            left.mode_of (y) := Sub_Mode
              (header,
               (Mode'Pos (top.mode_of (x)) * 10 + Mode'Pos (left.mode_of (y))) * 9);
            top.mode_of (x) := left.mode_of (y);
            sub (4 * y + x) := left.mode_of (y);
          end loop;
        end loop;
      else
        if Get_Bit (header, 156) then
          y_mode := (if Get_Bit (header, 128) then tm else he);
        else
          y_mode := (if Get_Bit (header, 163) then ve else dc);
        end if;
        top.mode_of := (others => y_mode);
        left.mode_of := (others => y_mode);
      end if;
      if Get_Bit (header, 142) then
        if Get_Bit (header, 114) then
          uv_mode := (if Get_Bit (header, 183) then tm else he);
        else
          uv_mode := ve;
        end if;
      end if;

      --  Residuals, from a coefficient partition
      q := quant (mb.segment);
      if skip then
        top.y := (others => 0);
        left.y := (others => 0);
        top.u := (others => 0);
        left.u := (others => 0);
        top.v := (others => 0);
        left.v := (others => 0);
        if not mb.i4x4 then
          top.y2 := 0;
          left.y2 := 0;
        end if;
      else
        if mb.i4x4 then
          first := 0;
          kind := 3;
        else
          Residual (24, top.y2, left.y2, 1, 0, q.y2_dc, q.y2_ac);
          Inverse_WHT (coeffs);
          first := 1;
          kind := 0;
        end if;
        for y in 0 .. 3 loop
          for x in 0 .. 3 loop
            Residual (4 * y + x, top.y (x), left.y (y), kind, first, q.y1_dc, q.y1_ac);
          end loop;
        end loop;
        for y in 0 .. 1 loop
          for x in 0 .. 1 loop
            Residual (16 + 2 * y + x, top.u (x), left.u (y), 2, 0, q.uv_dc, q.uv_ac);
          end loop;
        end loop;
        for y in 0 .. 1 loop
          for x in 0 .. 1 loop
            Residual (20 + 2 * y + x, top.v (x), left.v (y), 2, 0, q.uv_dc, q.uv_ac);
          end loop;
        end loop;
      end if;
      for b in 0 .. 23 loop
        coded := coded or coeffs (b)(0) /= 0;
      end loop;
      mb.inner := mb.i4x4 or coded;

      --  Reconstruction
      if mb.i4x4 then
        for i in 0 .. 15 loop
          Predict_Small (y_plane, 16 * mx + 4 * (i mod 4), 16 * my + 4 * (i / 4), sub (i));
          Add_Residual (y_plane, 16 * mx + 4 * (i mod 4), 16 * my + 4 * (i / 4), coeffs (i));
        end loop;
      else
        Predict_Large (y_plane, 16 * mx, 16 * my, 16, y_mode);
        for i in 0 .. 15 loop
          Add_Residual (y_plane, 16 * mx + 4 * (i mod 4), 16 * my + 4 * (i / 4), coeffs (i));
        end loop;
      end if;
      Predict_Large (u_plane, 8 * mx, 8 * my, 8, uv_mode);
      Predict_Large (v_plane, 8 * mx, 8 * my, 8, uv_mode);
      for i in 0 .. 3 loop
        Add_Residual (u_plane, 8 * mx + 4 * (i mod 2), 8 * my + 4 * (i / 2), coeffs (16 + i));
        Add_Residual (v_plane, 8 * mx + 4 * (i mod 2), 8 * my + 4 * (i / 2), coeffs (20 + i));
      end loop;
    end Decode_Macroblock;

    -----------------
    -- Loop filter --
    -----------------

    --  Filter "size" lines crossing an edge. o: first pixel after the edge,
    --  step: across the edge, along: to the next line.
    procedure Filter_Edge
      (pl : in out Plane;
       o, step, along, size : Natural;
       limit, interior, hev : Natural;
       macroblock_edge : Boolean)
    is
      k : Natural := o;

      samples : Plane_Data renames pl.p.all;

      function P (i : Integer) return Integer is
        (Integer (samples (k + i * step)))
      with Inline_Always;

      procedure Set (i : Integer; v : Integer) with Inline_Always is
      begin
        samples (k + i * step) := Clip (v);
      end Set;

      function S1 (v : Integer) return Integer is
        (Integer'Max (-128, Integer'Min (127, v)))
      with Inline_Always;

      function S2 (v : Integer) return Integer is
        (Integer'Max (-16, Integer'Min (15, v)))
      with Inline_Always;

      p3, p2, p1, p0, q0, q1, q2, q3, a, a1, a2, a3 : Integer;
      high_variance : Boolean;
    begin
      for line in 1 .. size loop
        p1 := P (-2);
        p0 := P (-1);
        q0 := P (0);
        q1 := P (1);
        if 4 * abs (p0 - q0) + abs (p1 - q1) <= 2 * limit + 1 then
          if simple_filter then
            a := 3 * (q0 - p0) + S1 (p1 - q1);
            Set (0, q0 - S2 (Shr (a + 4, 3)));
            Set (-1, p0 + S2 (Shr (a + 3, 3)));
          else
            p3 := P (-4);
            p2 := P (-3);
            q2 := P (2);
            q3 := P (3);
            if abs (p3 - p2) <= interior and abs (p2 - p1) <= interior
              and abs (p1 - p0) <= interior and abs (q3 - q2) <= interior
              and abs (q2 - q1) <= interior and abs (q1 - q0) <= interior
            then
              high_variance := abs (p1 - p0) > hev or abs (q1 - q0) > hev;
              if high_variance then
                a := 3 * (q0 - p0) + S1 (p1 - q1);
                Set (0, q0 - S2 (Shr (a + 4, 3)));
                Set (-1, p0 + S2 (Shr (a + 3, 3)));
              elsif macroblock_edge then
                a := S1 (3 * (q0 - p0) + S1 (p1 - q1));
                a1 := Shr (27 * a + 63, 7);
                a2 := Shr (18 * a + 63, 7);
                a3 := Shr (9 * a + 63, 7);
                Set (-3, p2 + a3);
                Set (-2, p1 + a2);
                Set (-1, p0 + a1);
                Set (0, q0 - a1);
                Set (1, q1 - a2);
                Set (2, q2 - a3);
              else
                a := 3 * (q0 - p0);
                a1 := S2 (Shr (a + 4, 3));
                a2 := S2 (Shr (a + 3, 3));
                a3 := Shr (a1 + 1, 1);
                Set (-2, p1 + a3);
                Set (-1, p0 + a2);
                Set (0, q0 - a1);
                Set (1, q1 - a3);
              end if;
            end if;
          end if;
        end if;
        if line < size then
          k := k + along;
        end if;
      end loop;
    end Filter_Edge;

    procedure Loop_Filter is
      level, interior, limit, hev : Integer;

      --  All edges of one plane's macroblock, in one direction
      procedure Direction
        (pl : in out Plane; mx, my, size : Natural; vertical_edges, inner : Boolean)
      is
        origin : constant Natural := my * size * pl.width + mx * size;
        step   : constant Natural := (if vertical_edges then 1 else pl.width);
        along  : constant Natural := (if vertical_edges then pl.width else 1);
      begin
        if (vertical_edges and mx > 0) or (not vertical_edges and my > 0) then
          Filter_Edge (pl, origin, step, along, size, limit + 4, interior, hev, True);
        end if;
        if inner then
          for e in 1 .. size / 4 - 1 loop
            Filter_Edge
              (pl, origin + 4 * e * step, step, along, size, limit, interior, hev, False);
          end loop;
        end if;
      end Direction;

    begin
      if filter_level = 0 then
        return;
      end if;
      for my in 0 .. mb_h - 1 loop
        for mx in 0 .. mb_w - 1 loop
          declare
            mb : Macroblock_Info renames info.p (my * mb_w + mx);
          begin
            level := filter_level;
            if use_segments then
              level := segment_filter (mb.segment) +
                       (if absolute_values then 0 else filter_level);
            end if;
            if use_deltas then
              level := level + ref_delta (0) + (if mb.i4x4 then mode_delta (0) else 0);
            end if;
            level := Integer'Max (0, Integer'Min (63, level));
            if level > 0 then
              interior := level;
              if sharpness > 0 then
                interior := interior / (if sharpness > 4 then 4 else 2);
                interior := Integer'Min (interior, 9 - sharpness);
              end if;
              interior := Integer'Max (1, interior);
              limit := 2 * level + interior;
              hev := (if level >= 40 then 2 elsif level >= 15 then 1 else 0);
              for vertical_edges in reverse Boolean loop
                Direction (y_plane, mx, my, 16, vertical_edges, mb.inner);
                if not simple_filter then
                  Direction (u_plane, mx, my, 8, vertical_edges, mb.inner);
                  Direction (v_plane, mx, my, 8, vertical_edges, mb.inner);
                end if;
              end loop;
            end if;
          end;
        end loop;
      end loop;
    end Loop_Filter;

    ----------------------
    -- Color conversion --
    ----------------------

    --  Chroma is interpolated (9, 3, 3, 1) / 16, like libwebp's "fancy" upsampling
    procedure To_RGB is
      ch : constant Positive := (height + 1) / 2;
      y_data : Plane_Data renames y_plane.p.all;
      u_data : Plane_Data renames u_plane.p.all;
      v_data : Plane_Data renames v_plane.p.all;
      ny, fy, row, out_row, x : Natural;
      --  Chroma pairs: "a/c" are the previous column, "b/d" the current one,
      --  "a/b" the nearest row, "c/d" the other one.
      a, b, c, d, sum : U32;

      --  U and V are processed together, in the two halves of a 32-bit word
      function UV_At (k : Natural) return U32 is
        (U32 (u_data (k)) or Shift_Left (U32 (v_data (k)), 16))
      with Inline_Always;

      function Fix (w : Integer) return U32 is (U32 (Clip (Shr (w, 6)))) with Inline_Always;

      procedure Emit (column : Natural; uv : U32) with Inline_Always is
        lum : constant Integer := Integer (y_data (row + column)) * 19077 / 256;
        u : constant Integer := Integer (uv and 255);
        v : constant Integer := Integer (Shift_Right (uv, 16) and 255);
      begin
        pixels (out_row + column) :=
          16#FF000000#
          or Shift_Left (Fix (lum + v * 26149 / 256 - 14234), 16)
          or Shift_Left (Fix (lum - u * 6419 / 256 - v * 13320 / 256 + 8708), 8)
          or Fix (lum + u * 33050 / 256 - 17685);
      end Emit;

      --  Interpolation for the first and last columns
      function Border (near, far : U32) return U32 is
        (Shift_Right (3 * near + far + 16#0002_0002#, 2) and 16#00FF_00FF#)
      with Inline_Always;

    begin
      for y in 0 .. height - 1 loop
        ny := y / 2;
        fy := (if y mod 2 = 0 then Integer'Max (0, ny - 1) else Natural'Min (ch - 1, ny + 1));
        ny := ny * u_plane.width;
        fy := fy * u_plane.width;
        row := y * y_plane.width;
        out_row := y * width;
        a := UV_At (ny);
        c := UV_At (fy);
        Emit (0, Border (a, c));
        --  Two pixels (x, x + 1) lie between two chroma columns
        x := 1;
        for column in 1 .. (width - 1) / 2 loop
          b := UV_At (ny + column);
          d := UV_At (fy + column);
          sum := a + b + c + d + 16#0008_0008#;
          Emit
            (x, Shift_Right ((Shift_Right (sum + 2 * (b + c), 3) and 16#01FF_01FF#) + a, 1));
          Emit
            (x + 1,
             Shift_Right ((Shift_Right (sum + 2 * (a + d), 3) and 16#01FF_01FF#) + b, 1));
          x := x + 2;
          a := b;
          c := d;
        end loop;
        if width mod 2 = 0 then
          Emit (width - 1, Border (a, c));
        end if;
      end loop;
    end To_RGB;

    procedure Create (pl : in out Plane; macroblock_size : Positive) is
    begin
      pl.width := mb_w * macroblock_size;
      pl.height := mb_h * macroblock_size;
      pl.p := new Plane_Data (0 .. pl.width * pl.height - 1);
    end Create;

  begin
    Read_Headers;
    Create (y_plane, 16);
    Create (u_plane, 8);
    Create (v_plane, 8);
    info.p := new Info_Array (0 .. mb_w * mb_h - 1);
    above.p := new Context_Array (0 .. mb_w - 1);
    for my in 0 .. mb_h - 1 loop
      left := (others => <>);
      for mx in 0 .. mb_w - 1 loop
        Decode_Macroblock (mx, my, part (my mod n_parts));
      end loop;
    end loop;
    Loop_Filter;
    To_RGB;
  end Decode;

end GID.Decoding_WebP.VP8;
