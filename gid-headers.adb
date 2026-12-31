---------------------------------
-- GID - Generic Image Decoder --
---------------------------------
--
--  Private child of GID, with helpers for identifying
--  image formats and reading header informations.
--

with GID.Buffering,
     GID.Color_tables,
     GID.Decoding_BMP,
     GID.Decoding_JPG,
     GID.Decoding_PNG,
     GID.Decoding_PNM;

with Ada.Text_IO, Ada.Unchecked_Deallocation;

package body GID.Headers is
  use Interfaces;

  -------------------------------------------------------
  -- The very first: read signature to identify format --
  -------------------------------------------------------

  procedure Load_Signature
    (image   : in out Image_Descriptor;
     try_tga :        Boolean          := False)
  is
    use Bounded_255;
    c : Character;
    FITS_challenge : String (1 .. 5);  --  without the initial
    GIF_challenge  : String (1 .. 5);  --  without the initial
    PNG_challenge  : String (1 .. 7);  --  without the initial
    PNG_signature  : constant String := "PNG" & ASCII.CR & ASCII.LF & ASCII.SUB & ASCII.LF;
    PNM_challenge  : Character;
    QOI_challenge  : String (1 .. 3);  --  without the initial
    QOI_signature  : constant String := "oif";
    RIFF_challenge : String (1 .. 3);  --  without the initial
    RIFF_signature : constant String := "IFF";
    TIFF_challenge : String (1 .. 3);  --  without the initial
    TIFF_signature : String (1 .. 2);
    AVIF_challenge : String (1 .. 4);
    size_low       : U8;
    brand          : String (1 .. 4);
    procedure Dispose is
      new Ada.Unchecked_Deallocation (Color_Table, p_Color_Table);
  begin
    --  Some cleanup
    Dispose (image.palette);
    image.next_frame := 0.0;
    image.display_orientation := Unchanged;

    Character'Read (image.stream, c);
    image.first_byte := Character'Pos (c);

    --  Many formats begin with a human-readable signature, like
    --  "BMP", "GIF", "qoi", "RIFF". Some don't...
    --
    case c is

      when 'B' =>
        Character'Read (image.stream, c);
        if c = 'M' then
          image.detailed_format := To_Bounded_String ("BMP");
          image.format := BMP;
          return;
        end if;

      when 'S' =>
        String'Read (image.stream, FITS_challenge);
        if FITS_challenge = "IMPLE"  then
          image.detailed_format := To_Bounded_String ("FITS");
          image.format := FITS;
          return;
        end if;

      when 'G' =>
        String'Read (image.stream, GIF_challenge);
        if GIF_challenge = "IF87a" or GIF_challenge = "IF89a" then
          image.detailed_format := To_Bounded_String ('G' & GIF_challenge & ", ");
          image.format := GIF;
          return;
        end if;

      when 'I' | 'M' =>
        String'Read (image.stream, TIFF_challenge);
        if c = TIFF_challenge (1) then
          --  TIFF begins either with II (Intel) or MM (Motorola) - TIFF 6.0 Specification p.13
          if c = 'I' then
            image.detailed_format := To_Bounded_String ("TIFF, little-endian");
            image.endianess := little;
            TIFF_signature := '*' & ASCII.NUL; -- 42 (The Answer) on 16 bits
          else
            image.detailed_format := To_Bounded_String ("TIFF, big-endian");
            image.endianess := big;
            TIFF_signature := ASCII.NUL & '*'; -- 42 (The Answer) on 16 bits
          end if;
          if TIFF_challenge (2 .. 3) = TIFF_signature then
            image.format := TIFF;
            return;
          end if;
        end if;

      when Character'Val (16#FF#) =>
        Character'Read (image.stream, c);
        if c = Character'Val (16#D8#) then
          --  SOI (Start of Image) segment marker (FFD8)
          image.detailed_format := To_Bounded_String ("JPEG");
          image.format := JPEG;
          return;
        end if;

      when Character'Val (16#89#) =>
        String'Read (image.stream, PNG_challenge);
        if PNG_challenge = PNG_signature  then
          image.detailed_format := To_Bounded_String ("PNG");
          image.format := PNG;
          return;
        end if;

      when 'P' =>
        Character'Read (image.stream, PNM_challenge);
        if PNM_challenge in '1' .. '6' then
          image.detailed_format := To_Bounded_String ("PNM (PBM, PGM or PPM)");
          image.format := PNM;
          image.subformat_id := Integer'Value ((1 => PNM_challenge));
          return;
        end if;

      when 'q' =>
        String'Read (image.stream, QOI_challenge);
        if QOI_challenge = QOI_signature then
          image.format := QOI;
          image.RLE_encoded := True;
          return;
        end if;

      when 'R' =>
        String'Read (image.stream, RIFF_challenge);
        if RIFF_challenge = RIFF_signature then
          image.format := RIFF;
          return;
        end if;

      when ASCII.NUL =>
        --  Either an ISO base media file (AVIF, ...), which begins with the
        --  size of the "ftyp" box, or a TGA image without image ID.
        U8'Read (image.stream, image.TGA_ahead (1));  --  TGA: color map type
        U8'Read (image.stream, image.TGA_ahead (2));  --  TGA: image type
        if image.TGA_ahead = (0, 0) then
          --  Not a loadable TGA image (image type 0 means "no image data").
          U8'Read (image.stream, size_low);
          String'Read (image.stream, AVIF_challenge);
          if AVIF_challenge = "ftyp" and size_low >= 16 then
            String'Read (image.stream, brand);
            if brand = "avif" or brand = "avis" then
              image.detailed_format := To_Bounded_String
                (if brand = "avif" then "AVIF" else "AVIF, animated");
              image.format := AVIF;
              --  Skip the rest of the "ftyp" box.
              for i in 13 .. Natural (size_low) loop
                U8'Read (image.stream, size_low);
              end loop;
              return;
            end if;
          end if;
        elsif try_tga then
          image.detailed_format := To_Bounded_String ("TGA");
          image.format := TGA;
          return;
        end if;

      when others =>
        if try_tga then
          image.detailed_format := To_Bounded_String ("TGA");
          image.format := TGA;
          return;
        else
          raise unknown_image_format;
        end if;

    end case;

    raise unknown_image_format;

  end Load_Signature;

  --  Define reading of unsigned numbers from a byte stream

  --  Little-endian
  generic
    type Number_LE is mod <>;
  procedure Read_Intel_x86_number (
    from_le : in     Stream_Access;
    n       :    out Number_LE
  );
    pragma Inline (Read_Intel_x86_number);

  generic
    type Number_BE is mod <>;
  procedure Big_endian_number (
    from_be : in     Stream_Access;
    n       :    out Number_BE
  );
    pragma Inline (Big_endian_number);

  generic
    type Number is mod <>;
  procedure Big_endian_number_buffered (
    from : in out Input_Buffer;
    n    :    out Number
  );
    pragma Inline (Big_endian_number_buffered);

  generic
    type Number is mod <>;
  procedure Read_any_endian_number (
    from : in     Stream_Access;
    n    :    out Number;
    endi : in     Endianess_Type
  );
    pragma Inline (Read_any_endian_number);

  --  Implementations

  procedure Read_Intel_x86_number (
    from_le : in     Stream_Access;
    n       :    out Number_LE
  )
  is
    b : U8;
    m : Number_LE := 1;
  begin
    n := 0;
    for i in 1 .. Number_LE'Size / 8 loop
      U8'Read (from_le, b);
      n := n + m * Number_LE (b);
      m := m * 256;
    end loop;
  end Read_Intel_x86_number;

  procedure Big_endian_number (
    from_be : in     Stream_Access;
    n       :    out Number_BE
  )
  is
    b : U8;
  begin
    n := 0;
    for i in 1 .. Number_BE'Size / 8 loop
      U8'Read (from_be, b);
      n := n * 256 + Number_BE (b);
    end loop;
  end Big_endian_number;

  procedure Big_endian_number_buffered (
    from : in out Input_Buffer;
    n    :    out Number
  )
  is
    b : U8;
  begin
    n := 0;
    for i in 1 .. Number'Size / 8 loop
      Buffering.Get_Byte (from, b);
      n := n * 256 + Number (b);
    end loop;
  end Big_endian_number_buffered;

  procedure Read_any_endian_number (
    from : in     Stream_Access;
    n    :    out Number;
    endi : in     Endianess_Type
  )
  is
    procedure Read_Intel is new Read_Intel_x86_number (Number);
    procedure Big_endian is new Big_endian_number (Number);
  begin
    case endi is
      when little => Read_Intel (from, n);
      when big =>    Big_endian (from, n);
    end case;
  end Read_any_endian_number;

  --  Instantiations

  procedure Read_Intel is new Read_Intel_x86_number (U16);
  procedure Read_Intel is new Read_Intel_x86_number (U32);
  procedure Big_endian_buffered is new Big_endian_number_buffered (U32);
  procedure Read_any_endian is new Read_any_endian_number (U32);

  ----------------------------------------------------------
  -- Loading of various format's headers (past signature) --
  ----------------------------------------------------------

  -----------------
  -- AVIF header --
  -----------------

  --  AVIF: AV1 image in an ISO base media file (ISO/IEC 14496-12 and 23008-12).
  --  Only the header is read; the AV1 data is not decoded.

  procedure Load_AVIF_Header (image : in out Image_Descriptor) is
    max_meta_size : constant := 2**20;
    size : U32;
    id : String (1 .. 4);
    dummy : U8;

    procedure Parse_Meta (length : Positive) is
      meta : array (1 .. length) of U8;
      primary : U32 := 0;
      ipco_first, ipco_last, ipma_first, ipma_last : Natural := 0;
      depth : Natural := 0;
      channels : Natural := 3;
      found_size : Boolean := False;

      procedure Corrupt is
      begin
        raise error_in_image_data with "AVIF: corrupt header";
      end Corrupt;

      --  Big-endian number of n bytes at position p.
      function Number (p, n : Natural) return U32 is
        r : U32 := 0;
      begin
        if p + n - 1 > length then
          Corrupt;
        end if;
        for i in p .. p + n - 1 loop
          r := r * 256 + U32 (meta (i));
        end loop;
        return r;
      end Number;

      function Tag (p : Natural) return String is
        (Character'Val (Number (p, 1)) & Character'Val (Number (p + 1, 1)) &
         Character'Val (Number (p + 2, 1)) & Character'Val (Number (p + 3, 1)));

      --  Visit the boxes located in meta (first .. last).
      generic
        with procedure Visit (name : String; first, last : Natural);
      procedure Traverse (first, last : Natural);

      procedure Traverse (first, last : Natural) is
        p : Natural := first;
        s : U32;
      begin
        while p + 7 <= last loop
          s := Number (p, 4);
          if s < 8 or else s > U32 (last - p + 1) then
            Corrupt;
          end if;
          Visit (Tag (p + 4), p + 8, p + Natural (s) - 1);
          p := p + Natural (s);
        end loop;
      end Traverse;

      procedure Visit_Iprp (name : String; first, last : Natural) is
      begin
        if name = "ipco" then
          ipco_first := first;
          ipco_last  := last;
        elsif name = "ipma" and then ipma_first = 0 then
          ipma_first := first;
          ipma_last  := last;
        end if;
      end Visit_Iprp;

      procedure Traverse_Iprp is new Traverse (Visit_Iprp);

      procedure Visit_Meta (name : String; first, last : Natural) is
      begin
        if name = "pitm" then
          --  Version 0: 16-bit item ID; else 32-bit.
          primary := Number (first + 4, (if Number (first, 1) = 0 then 2 else 4));
        elsif name = "iprp" then
          Traverse_Iprp (first, last);
        end if;
      end Visit_Meta;

      procedure Traverse_Meta is new Traverse (Visit_Meta);

      --  Is property number idx associated with the primary item?
      function Is_Primary_Property (idx : Positive) return Boolean is
        p : Natural := ipma_first;
        prop_version, id_size, index_size : Natural;
        entries, item, count, value : U32;
      begin
        if p = 0 or else ipma_last < p + 7 then
          Corrupt;
        end if;
        prop_version := Natural (Number (p, 1));
        id_size := (if prop_version = 0 then 2 else 4);
        index_size := (if (Number (p + 3, 1) and 1) = 0 then 1 else 2);
        entries := Number (p + 4, 4);
        p := p + 8;
        for e in 1 .. entries loop
          item  := Number (p, id_size);
          count := Number (p + id_size, 1);
          p := p + id_size + 1;
          for a in 1 .. count loop
            value := Number (p, index_size);
            --  The top bit is the "essential" flag.
            if item = primary and then
              (value and (if index_size = 1 then 16#7F# else 16#7FFF#)) = U32 (idx)
            then
              return True;
            end if;
            p := p + index_size;
          end loop;
        end loop;
        return False;
      end Is_Primary_Property;

      property : Natural := 0;

      procedure Visit_Property (name : String; first, last : Natural) is
        alpha_urn : constant String := "urn:mpeg:mpegB:cicp:systems:auxiliary:alpha";
        flags : U32;
      begin
        property := property + 1;
        --  The alpha plane is a separate, auxiliary item.
        if name = "auxC" and then last - first >= 3 + alpha_urn'Length then
          if (for all i in alpha_urn'Range =>
                Number (first + 4 + i - alpha_urn'First, 1) = Character'Pos (alpha_urn (i)))
          then
            image.transparency := True;
          end if;
        end if;
        if not Is_Primary_Property (property) then
          return;
        end if;
        if name = "ispe" then
          declare
            w : constant U32 := Number (first + 4, 4);
            h : constant U32 := Number (first + 8, 4);
          begin
            if w = 0 or h = 0 or w > 2**30 or h > 2**30 then
              Corrupt;
            end if;
            image.width  := Positive_32 (w);
            image.height := Positive_32 (h);
            found_size := True;
          end;
        elsif name = "pixi" then
          channels := Natural (Number (first + 4, 1));
          depth := Natural (Number (first + 5, 1));
        elsif name = "av1C" then
          flags := Number (first + 2, 1);
          depth := (if (flags and 16#40#) = 0 then 8
                    elsif (flags and 16#20#) = 0 then 10
                    else 12);
          channels := (if (flags and 16#10#) = 0 then 3 else 1);
        end if;
      end Visit_Property;

      procedure Traverse_Properties is new Traverse (Visit_Property);

    begin
      for b of meta loop
        U8'Read (image.stream, b);
      end loop;
      Traverse_Meta (5, length);  --  Skip the version and flags of "meta"
      if ipco_first > 0 then
        Traverse_Properties (ipco_first, ipco_last);
      end if;
      if not found_size or depth = 0 or channels = 0 or channels > 4 or depth > 16 then
        raise error_in_image_data with "AVIF: missing image properties";
      end if;
      image.greyscale := channels = 1;
      image.bits_per_pixel := depth * (channels + Boolean'Pos (image.transparency));
    end Parse_Meta;

  begin
    image.transparency := False;
    --  Look for the "meta" box, skipping the other ones.
    loop
      Read_any_endian (image.stream, size, big);
      String'Read (image.stream, id);
      --  Sizes 0 (up to end of file) and 1 (64-bit size) are not supported.
      if size < 8 then
        raise unsupported_image_subformat with "AVIF: unsupported box size";
      end if;
      exit when id = "meta";
      for i in 1 .. size - 8 loop
        U8'Read (image.stream, dummy);
      end loop;
    end loop;
    if size < 12 or size - 8 > max_meta_size then
      raise error_in_image_data with "AVIF: invalid size of the meta box";
    end if;
    Parse_Meta (Positive (size - 8));
    raise known_but_unsupported_image_format with
      "AVIF image decoding is not supported. Info: width =" &
      Positive_32'Image (image.width) & ", height =" &
      Positive_32'Image (image.height) & ", bits per pixel =" &
      Positive'Image (image.bits_per_pixel);
  end Load_AVIF_Header;

  ----------------
  -- BMP header --
  ----------------

  procedure Load_BMP_Header (image : in out Image_Descriptor) is
    n, dummy, header_size : U32;
    w, dummy16 : U16;
    dummy8 : U8;
    use Bounded_255, Decoding_BMP;
    compression : BMP_Compression;
  begin
    --   Pos= 3, read the file size
    Read_Intel (image.stream, dummy);
    --   Pos= 7, read four bytes, unknown
    Read_Intel (image.stream, dummy);
    --   Pos= 11, read four bytes offset, file top to bitmap data.
    --            For 256 colors, this is usually 36 04 00 00
    Read_Intel (image.stream, dummy);
    --   Pos= 15. The beginning of Bitmap information header.
    --   BITMAPINFOHEADER, BITMAPV5HEADER
    --   biSize, bV5Size
    Read_Intel (image.stream, header_size);
    case header_size is
      when   0 ..  39 =>
        raise error_in_image_data
          with "BMP Bitmap Info Header is too small:" & header_size'Image;
      when  40 ..  51      => null;
      when  52 .. 107      => Append (image.detailed_format, " v2");
      when 108 .. 123      => Append (image.detailed_format, " v4");
      when 124 .. U32'Last => Append (image.detailed_format, " v5");
    end case;
    --   Pos= 19. Bitmap width, in pixels: biWidth, bV5Width
    Read_Intel (image.stream, n);
    image.width :=  Positive_32 (n);
    --   Pos= 23. Bitmap height, in pixels: biHeight, bV5Height
    Read_Intel (image.stream, n);
    image.height := Positive_32 (n);
    --   Pos= 27: Bitmap planes: biPlanes, bV5Planes
    Read_Intel (image.stream, w);
    --  "The number of planes for the target device.
    --   This value must be set to 1."
    if w /= 1 then
      raise error_in_image_data
        with "BMP: invalid number of planes:" & w'Image & "; must be 1";
    end if;
    --   Pos= 29, Number of bits per pixel: biBitCount, bV5BitCount
    Read_Intel (image.stream, w);
    case w is
      when 1 | 4 | 8 | 24 =>
        null;
      when 0 | 16 | 32 =>
        raise unsupported_image_subformat with "BMP bit depth" & w'Image;
      when others =>
        raise error_in_image_data with "BMP invalid bit depth" & w'Image;
    end case;
    image.bits_per_pixel := Integer (w);
    --   Pos= 31, Type of compression: biCompression, bV5Compression
    Read_Intel (image.stream, n);
    if n > BMP_Compression'Pos (BMP_Compression'Last) then
      raise unsupported_image_subformat
        with "BMP: unknown compression code" & n'Image;
    else
      compression := BMP_Compression'Val (n);
      case compression is
        when BI_RGB =>
          image.RLE_encoded := False;
        when BI_RLE8 =>
          image.RLE_encoded := True;
          if image.bits_per_pixel /= 8 then
            raise error_in_image_data
              with
                "BMP: for BI_RLE8 compression, invalid number of bpp:" &
                image.bits_per_pixel'Image & "; must be 8";
          end if;
        when BI_RLE4 =>
          if image.bits_per_pixel /= 4 then
            raise error_in_image_data
              with
                "BMP: for BI_RLE4 compression, invalid number of bpp:" &
                image.bits_per_pixel'Image & "; must be 4";
          end if;
        when others =>
          image.RLE_encoded := False;
      end case;
      case compression is
        when BI_RGB =>
          null;  --  Supported - TBD: support BI_RLE8, BI_RLE4.
        when others =>
          raise unsupported_image_subformat
            with "BMP: unsupported compression: " & compression'Image;
      end case;
    end if;
    --
    --   Pos= 35, Image size: biSizeImage, bV5SizeImage
    Read_Intel (image.stream, dummy);
    --   Pos= 39, horizontal resolution: biXPelsPerMeter, bV5XPelsPerMeter
    Read_Intel (image.stream, dummy);
    --   Pos= 43, vertical resolution: biYPelsPerMeter, bV5YPelsPerMeter
    Read_Intel (image.stream, dummy);
    --   Pos= 47, number of palette colors: biClrUsed, bV5ClrUsed
    Read_Intel (image.stream, n);
    if image.bits_per_pixel <= 8 then
      if n = 0 then
        image.palette := new Color_Table (0 .. 2**image.bits_per_pixel - 1);
      else
        image.palette := new Color_Table (0 .. Natural (n) - 1);
      end if;
    end if;
    --   Pos= 51, number of important colors: biClrImportant, bV5ClrImportant
    Read_Intel (image.stream, dummy);
    --   Skip the rest of the header.
    for skip in 41 .. header_size loop
      U8'Read (image.stream, dummy8);
    end loop;
    --   Start of palette
    Color_tables.Load_palette (image);
  end Load_BMP_Header;

  -----------------
  -- FITS header --
  -----------------

  procedure Load_FITS_Header (image : in out Image_Descriptor) is
  begin
    raise known_but_unsupported_image_format
      with "FITS format not yet supported";
  end Load_FITS_Header;

  ----------------
  -- GIF header --
  ----------------

  procedure Load_GIF_Header (image : in out Image_Descriptor) is
    --  GIF - logical screen descriptor
    screen_width, screen_height           : U16;
    packed, background, aspect_ratio_code : U8;
    global_palette : Boolean;
  begin
    Read_Intel (image.stream, screen_width);
    Read_Intel (image.stream, screen_height);
    if screen_width = 0 then
      raise error_in_image_data with "GIF image: zero width";
    end if;
    if screen_height = 0 then
      raise error_in_image_data with "GIF image: zero height";
    end if;
    image.width := Positive_32 (screen_width);
    image.height := Positive_32 (screen_height);
    image.transparency := True; -- cannot exclude transparency at this level.
    U8'Read (image.stream, packed);
    --  Global Color Table Flag       1 Bit
    --  Color Resolution              3 Bits
    --  Sort Flag                     1 Bit
    --  Size of Global Color Table    3 Bits
    global_palette := (packed and 16#80#) /= 0;
    image.bits_per_pixel := Natural ((packed and 16#7F#) / 16#10#) + 1;
    --  Indicative:
    --  iv) [...] This value should be set to indicate the
    --      richness of the original palette
    U8'Read (image.stream, background);
    U8'Read (image.stream, aspect_ratio_code);
    Buffering.Attach_Stream (image.buffer, image.stream);
    if global_palette then
      image.subformat_id := 1 + (Natural (packed and 16#07#));
      --  palette's bits per pixels, usually <= image's
      --
      --  if image.subformat_id > image.bits_per_pixel then
      --    raise
      --      error_in_image_data with
      --      "GIF: global palette has more colors than the image" &
      --       image.subformat_id'img & image.bits_per_pixel'img;
      --  end if;
      image.palette := new Color_Table (0 .. 2**(image.subformat_id) - 1);
      Color_tables.Load_palette (image);
    end if;
  end Load_GIF_Header;

  -----------------
  -- JPEG header --
  -----------------

  procedure Load_JPEG_Header (image : in out Image_Descriptor) is
    use Decoding_JPG, Ada.Text_IO;
    head : Segment_Head;
    b : U8;
  begin
    --  We have already passed the SOI (Start of Image) segment marker (FFD8).
    image.JPEG_stuff.restart_interval := 0;
    Buffering.Attach_Stream (image.buffer, image.stream);
    loop
      Read (image, False, 0, head);
      case head.kind is
        when DHT =>
          --  Huffman Table
          Read_DHT (image, Natural (head.length));
        when DQT =>
          Read_DQT (image, Natural (head.length));
        when DRI =>
          --  Restart Interval
          Read_DRI (image);
        when SOF_0 .. SOF_15 =>
          Read_SOF (image, head);
            --  We've got frame-header-style informations (SOF),
            --  then it's time to quit:
          exit;
        when APP_1 =>
          Read_EXIF (image, Natural (head.length));
        when COM =>
          --  B.2.4.5 Comment
          if some_trace then
            New_Line;
            Put_Line ("JPEG Comment (during Load_JPEG_Header):  --------");
            for i in 1 .. head.length loop
              Buffering.Get_Byte (image.buffer, b);
              Put (Character'Val (b));
            end loop;
            New_Line;
            Put_Line ("-------------------------------------------------");
            New_Line;
          else
            Skip_Segment_Data (image, head);
          end if;
        when others =>
          Skip_Segment_Data (image, head);
      end case;
    end loop;
  end Load_JPEG_Header;

  ----------------
  -- PNG header --
  ----------------

  procedure Load_PNG_Header (image : in out Image_Descriptor) is
    use Decoding_PNG, Buffering;
    ch : Chunk_Header;
    n, dummy : U32;
    b, color_type : U8;
    p : Natural_32  := 0;
    f : Positive_32 := 1;

    procedure Read_Palette is
    begin
      loop
        Read_Chunk_Header (image, ch);
        case ch.kind is
          when IEND =>
            raise error_in_image_data with
              "PNG: a palette (PLTE) is expected here, found IEND";
          when PLTE =>
            if ch.length rem 3 /= 0 then
              raise error_in_image_data with
                "PNG: palette chunk byte length must be a multiple of 3";
            end if;
            image.palette := new Color_Table (0 .. Integer (ch.length / 3) - 1);
            Color_tables.Load_palette (image);
            Big_endian_buffered (image.buffer, dummy); -- Chunk's CRC
            exit;
          when acTL =>
            Animation_Control_Chunk (image, f, p);
          when others =>
            --  Skip chunk data and CRC
            for i in 1 .. ch.length + 4 loop
              Get_Byte (image.buffer, b);
            end loop;
        end case;
      end loop;
    end Read_Palette;

    palette : Boolean := False;

  begin
    Buffering.Attach_Stream (image.buffer, image.stream);
    Read_Chunk_Header (image, ch);
    if ch.kind /= IHDR then
      raise error_in_image_data with "PNG: expected 'IHDR' chunk as first chunk in PNG stream";
    end if;
    Big_endian_buffered (image.buffer, n);
    if n = 0 then
      raise error_in_image_data with "PNG image with zero width";
    end if;
    if n > U32 (Positive_32'Last) then
      raise error_in_image_data with "PNG image: width value too large:" & U32'Image (n);
    end if;
    image.width :=  Positive_32 (n);
    Big_endian_buffered (image.buffer, n);
    if n = 0 then
      raise error_in_image_data with "PNG image with zero height";
    end if;
    if n > U32 (Positive_32'Last) then
      raise error_in_image_data with "PNG image: height value too large:" & U32'Image (n);
    end if;
    image.height := Positive_32 (n);
    Get_Byte (image.buffer, b);
    if b = 0 then
      raise error_in_image_data with "PNG image: zero bit-per-pixel";
    end if;
    image.bits_per_pixel := Integer (b);
    Get_Byte (image.buffer, color_type);
    image.subformat_id := Integer (color_type);
    case color_type is
      when 0 => -- Greyscale
        image.greyscale := True;
        case image.bits_per_pixel is
          when 1 | 2 | 4 | 8 | 16 =>
            null;
          when others =>
            raise error_in_image_data with
              "PNG, type 0 (greyscale): wrong bit-per-channel depth";
        end case;
      when 2 => -- RGB TrueColor
        case image.bits_per_pixel is
          when 8 | 16 =>
            image.bits_per_pixel := 3 * image.bits_per_pixel;
          when others =>
            raise error_in_image_data with
              "PNG, type 2 (RGB): wrong bit-per-channel depth";
        end case;
      when 3 => -- RGB with palette
        palette := True;
        case image.bits_per_pixel is
          when 1 | 2 | 4 | 8 =>
            null;
          when others =>
            raise error_in_image_data with
              "PNG, type 3: wrong bit-per-channel depth";
        end case;
      when 4 => -- Grey & Alpha
        image.greyscale := True;
        image.transparency := True;
        case image.bits_per_pixel is
          when 8 | 16 =>
            image.bits_per_pixel := 2 * image.bits_per_pixel;
          when others =>
            raise error_in_image_data with
              "PNG, type 4 (Greyscale & Alpha): wrong bit-per-channel depth";
        end case;
      when 6 => -- RGBA
        image.transparency := True;
        case image.bits_per_pixel is
          when 8 | 16 =>
            image.bits_per_pixel := 4 * image.bits_per_pixel;
          when others =>
            raise error_in_image_data with
              "PNG, type 6 (RGBA): wrong bit-per-channel depth";
        end case;
      when others =>
        raise error_in_image_data with "PNG: unknown color type";
    end case;
    Get_Byte (image.buffer, b);
    if b /= 0 then
      raise error_in_image_data with
        "PNG: unknown compression format; ISO/IEC 15948:2003" &
        " knows only 'method 0' (Deflate)";
    end if;
    Get_Byte (image.buffer, b);
    if b /= 0 then
      raise error_in_image_data with
        "PNG: unknown filtering; ISO/IEC 15948:2003 knows only 'method 0'";
    end if;
    Get_Byte (image.buffer, b);
    image.progressive := b = 1;  --  Adam7
    Big_endian_buffered (image.buffer, dummy);  --  Chunk's CRC
    if palette then
      Read_Palette;
    end if;
    image.PNG_stuff :=
      (frame_width  => image.width,
       frame_height => image.height,
       num_frames   => f,
       num_plays    => p,
       others       => <>);
  end Load_PNG_Header;

  --------------------------------
  -- PNM (PBM, PGM, PPM) header --
  --------------------------------

  procedure Load_PNM_Header (image : in out Image_Descriptor) is
    use Decoding_PNM;
    depth_val : Integer;
  begin
    image.width := Get_Positive_32 (image.stream);
    case image.subformat_id is
      when 1 | 4 =>
        image.height := Get_Positive_32 (image.stream, needs_EOL => True);
        image.greyscale := True;
        image.bits_per_pixel := 3;
      when 2 .. 3 | 5 .. 6 =>
        image.height := Get_Positive_32 (image.stream);
        depth_val := Get_Integer (image.stream, needs_EOL => True);
        if depth_val /= 255 then
          raise unsupported_image_subformat with
            "PNM: maximum depth value" & Integer'Image (depth_val) &
             "; only 255 is supported";
        end if;
        image.greyscale := image.subformat_id = 2 or image.subformat_id = 5;
        image.bits_per_pixel := 24;
      when others =>
        raise unsupported_image_subformat with
          "PNM: P" & Integer'Image (image.subformat_id) & " not supported";
    end case;
  exception
    when Constraint_Error =>
      raise error_in_image_data with "PNM: invalid numeric value in PNM header";
  end Load_PNM_Header;

  ----------------
  -- QOI header --
  ----------------

  procedure Load_QOI_Header (image : in out Image_Descriptor) is
    val_32 : U32;
    channels, colorspace : U8;
  begin
    Buffering.Attach_Stream (image.buffer, image.stream);
    Read_any_endian (image.stream, val_32, big);
    image.width := Positive_32 (val_32);
    Read_any_endian (image.stream, val_32, big);
    image.height := Positive_32 (val_32);
    U8'Read (image.stream, channels);
    image.bits_per_pixel := Positive (channels) * 8;
    image.transparency := channels = 4;
    U8'Read (image.stream, colorspace);
  end Load_QOI_Header;

  -----------------
  -- RIFF header --
  -----------------

  procedure Load_RIFF_Header (image : in out Image_Descriptor) is
    subtype Tag is String (1 .. 4);
    size, packed, riff_size : U32;
    id : Tag;
    b, flags : U8;
    extended : Boolean := False;  --  A VP8X chunk was found
    canvas : Byte_Array (1 .. 6);

    procedure Skip (count : U32) is
    begin
      for i in 1 .. count loop
        U8'Read (image.stream, b);
      end loop;
    end Skip;

    --  Keep track of the bytes left in the RIFF file
    procedure Consume (count : U32) is
    begin
      image.WebP_stuff.riff_remaining :=
        image.WebP_stuff.riff_remaining - U32'Min (count, image.WebP_stuff.riff_remaining);
    end Consume;

    function U24 (a : Byte_Array) return Positive_32 is
      (Positive_32 (U32 (a (a'First)) + 256 * U32 (a (a'First + 1)) +
       65536 * U32 (a (a'First + 2)) + 1));

  begin
    image.WebP_stuff := (frame_header => (others => 0), others => <>);
    image.transparency := False;
    Read_any_endian (image.stream, riff_size, little);
    String'Read (image.stream, id);
    if id /= "WEBP" then
      raise known_but_unsupported_image_format with "RIFF file which is not WebP";
    end if;
    image.WebP_stuff.riff_remaining := riff_size;
    Consume (4);  --  "WEBP"
    loop
      String'Read (image.stream, id);
      Read_any_endian (image.stream, size, little);
      Consume (8);
      if image.WebP_stuff.animated then
        exit when id = "ANMF";
        if id = "VP8L" or id = "VP8 " or id = "ALPH" then
          raise error_in_image_data with "WebP: image data outside of animation frames";
        end if;
      else
        exit when id = "VP8L" or id = "VP8 " or id = "ALPH";
        if id = "ANMF" then
          raise error_in_image_data with "WebP: unexpected animation frame";
        end if;
      end if;
      if id = "VP8X" then
        if size < 10 then
          raise error_in_image_data with "WebP: VP8X chunk too short";
        end if;
        U8'Read (image.stream, flags);
        image.WebP_stuff.animated := (flags and 2) /= 0;
        Consume (size);
        Consume (size and 1);
        Skip (3);
        Byte_Array'Read (image.stream, canvas);
        image.width := U24 (canvas (1 .. 3));
        image.height := U24 (canvas (4 .. 6));
        extended := True;
        Skip (size - 10);
        Skip (size and 1);
      else
        Consume (size);
        Consume (size and 1);
        Skip (size);
        Skip (size and 1);  --  Chunks are padded to an even size
      end if;
    end loop;

    if image.WebP_stuff.animated then
      if image.width > 2**28 / image.height then
        raise unsupported_image_subformat with "WebP: animation canvas too large";
      end if;
      image.WebP_stuff.chunk_size := size;
      image.WebP_stuff.frame_pending := True;
      --  Areas not covered by frames are transparent
      image.transparency := True;
      image.detailed_format := Bounded_255.To_Bounded_String ("WebP, animated");
      image.PNG_stuff :=  --  Frames are delivered fully composed
        (frame_width  => image.width,
         frame_height => image.height,
         others       => <>);
    elsif id = "VP8L" then
      U8'Read (image.stream, b);
      if b /= 16#2F# then
        raise error_in_image_data with "WebP: wrong VP8L signature";
      end if;
      Read_any_endian (image.stream, packed, little);
      if Shift_Right (packed, 29) /= 0 then
        raise unsupported_image_subformat with "WebP: unknown VP8L version";
      end if;
      image.width  := Positive_32 ((packed and 16#3FFF#) + 1);
      image.height := Positive_32 ((Shift_Right (packed, 14) and 16#3FFF#) + 1);
      image.transparency := (Shift_Right (packed, 28) and 1) = 1;
      image.detailed_format := Bounded_255.To_Bounded_String ("WebP, lossless");
    else
      image.WebP_stuff.lossy := True;
      image.WebP_stuff.chunk_size := size;
      image.detailed_format := Bounded_255.To_Bounded_String ("WebP, lossy");
      if id = "ALPH" then
        if not extended then
          raise error_in_image_data with "WebP: ALPH chunk without VP8X";
        end if;
        image.WebP_stuff.alpha_first := True;
        image.transparency := True;
      else
        Byte_Array'Read (image.stream, image.WebP_stuff.frame_header);
        declare
          h : Byte_Array renames image.WebP_stuff.frame_header;
          w16 : constant Natural := Natural (h (7)) + 256 * Natural (h (8) and 16#3F#);
          h16 : constant Natural := Natural (h (9)) + 256 * Natural (h (10) and 16#3F#);
        begin
          if h (4) /= 16#9D# or h (5) /= 16#01# or h (6) /= 16#2A# or
            w16 = 0 or h16 = 0
          then
            raise error_in_image_data with "WebP: wrong VP8 frame header";
          end if;
          if not extended then
            image.width := Positive_32 (w16);
            image.height := Positive_32 (h16);
          end if;
        end;
      end if;
    end if;
    image.bits_per_pixel := (if image.transparency then 32 else 24);
    Buffering.Attach_Stream (image.buffer, image.stream);
  end Load_RIFF_Header;

  ------------------------
  -- TGA (Targa) header --
  ------------------------

  procedure Load_TGA_Header (image : in out Image_Descriptor) is
    --  TGA FILE HEADER, p.6
    --
    image_ID_length : U8; -- Field 1
    color_map_type : U8; -- Field 2
    image_type     : U8; -- Field 3
    --  Color Map Specification - Field 4
    first_entry_index   : U16; -- Field 4.1
    color_map_length    : U16; -- Field 4.2
    color_map_entry_size : U8;  -- Field 4.3
    --  Image Specification - Field 5
    x_origin : U16;
    y_origin : U16;
    image_width : U16;
    image_height : U16;
    pixel_depth : U8;
    tga_image_descriptor : U8;
    --
    dummy : U8;
    base_image_type : Integer;
  begin
    --  Read the header
    image_ID_length := image.first_byte;
    if image.first_byte = 0 then
      --  Already read while checking the signature.
      color_map_type := image.TGA_ahead (1);
      image_type     := image.TGA_ahead (2);
    else
      U8'Read (image.stream, color_map_type);
      U8'Read (image.stream, image_type);
    end if;
    --   Color Map Specification - Field 4
    Read_Intel (image.stream, first_entry_index);
    Read_Intel (image.stream, color_map_length);
    U8'Read (image.stream, color_map_entry_size);
    --   Image Specification - Field 5
    Read_Intel (image.stream, x_origin);
    Read_Intel (image.stream, y_origin);
    Read_Intel (image.stream, image_width);
    Read_Intel (image.stream, image_height);
    U8'Read (image.stream, pixel_depth);
    U8'Read (image.stream, tga_image_descriptor);
    --  Done.
    --
    --  Image type:
    --      1 = 8-bit palette style
    --      2 = Direct [A]RGB image
    --      3 = grayscale
    --      9 = RLE version of Type 1
    --     10 = RLE version of Type 2
    --     11 = RLE version of Type 3
    --
    base_image_type := U8'Pos (image_type and 7);
    image.RLE_encoded := (image_type and 8) /= 0;
    --
    if color_map_type /= 0 then
      image.palette := new Color_Table
        (Integer (first_entry_index) ..
         Integer (first_entry_index) + Integer (color_map_length) - 1);
      --
      image.subformat_id := Integer (color_map_entry_size);
      case image.subformat_id is -- = palette's bit depth
        when  8 =>  --  Grey
          null;
        when 15 =>  --  RGB 3*5 bit
          null;
        when 16 =>  --  RGBA 3*5+1 bit
          image.transparency := True;
        when 24 =>  --  RGB 3*8 bit
          null;
        when 32 =>  --  RGBA 4*8 bit
          image.transparency := True;
        when others =>
          raise error_in_image_data with
            "TGA color map (palette): wrong bit depth:" &
            Integer'Image (image.subformat_id);
      end case;
    end if;
    --
    image.greyscale := False; -- ev. overridden later
    case base_image_type is
      when 1 =>
        image.greyscale := color_map_entry_size = 8;
      when 2 =>
        null;
      when 3 =>
        image.greyscale := True;
      when others =>
        raise unsupported_image_subformat with
          "TGA type =" & Integer'Image (base_image_type);
    end case;

    image.width  := U16'Pos (image_width);
    image.height := U16'Pos (image_height);
    image.bits_per_pixel := U8'Pos (pixel_depth);

    --  Make sure we are loading a supported TGA_type
    case image.bits_per_pixel is
      when 24 | 15 | 8 =>
        null;
      when 32 | 16 =>
        image.transparency := True;
      when others =>
        raise unsupported_image_subformat with
          "TGA bits per pixels =" & Integer'Image (image.bits_per_pixel) &
          "; supported bpp are: 8, 15, 16, 24, 32";
    end case;
    image.top_first := (tga_image_descriptor and 32) /= 0;
    --  *** Image and color map data
    --  * Image ID
    for i in 1 .. image_ID_length loop
      U8'Read (image.stream, dummy);
    end loop;
    --  * Color map data (palette)
    Color_tables.Load_palette (image);
    --  * Image data: Read by Load_image_contents.
  end Load_TGA_Header;

  procedure Load_TIFF_Header (image : in out Image_Descriptor) is
    first_IFD_offset : U32;
    --
    --  IFD: Image File Directory. Basically, the image header.
    --  Issue with TIFF: often the image header is stored after the image data.
    --  This would need streams with Set_Index instead of a general stream
    --  (e.g. a file, not an HTTP stream), or to store the full image data
    --  in a temp buffer. Perhaps we'll do that one day.
  begin
    Read_any_endian (image.stream, first_IFD_offset, image.endianess);
    raise known_but_unsupported_image_format with
      "TIFF is not appropriate for streaming. " &
      "Use PNG, BMP (lossless) or JPEG instead." &
      "Info: IFD Offset=" & U32'Image (first_IFD_offset);
  end Load_TIFF_Header;

end GID.Headers;
