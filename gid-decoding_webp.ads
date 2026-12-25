--  Implementation of the WebP image format by Claude Sonnet 5.6 medium, 24-Dec-2026.

--  WebP image format, RFC 9649.
--  Still images are decoded: lossless (VP8L), or lossy (VP8, see the child
--  package) with an optional alpha channel.

private package GID.Decoding_WebP is

  --  Pixels are stored as 16#AARRGGBB#
  type Pixel_Array is array (Natural range <>) of Interfaces.Unsigned_32;
  type Pixel_Array_Access is access Pixel_Array;

  --------------------
  -- Image decoding --
  --------------------

  generic
    type Primary_Color_Range is mod <>;
    with procedure Set_X_Y (x, y : Natural);
    with procedure Put_Pixel
      (red, green, blue : Primary_Color_Range;
       alpha            : Primary_Color_Range);
    with procedure Feedback (percents : Natural);
  --
  procedure Load (image : in out Image_Descriptor);

end GID.Decoding_WebP;
