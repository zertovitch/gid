--  Implementation of the WebP image format by Claude Sonnet 5.6 medium, 24-Dec-2026.

--  WebP image format, RFC 9649.
--  Images are lossless (VP8L), or lossy (VP8, see the child package) with an
--  optional alpha channel. Still images and animations are decoded.

private package GID.Decoding_WebP is

  --  Pixels are stored as 16#AARRGGBB#
  subtype Pixel_Array is WebP_Pixels;
  subtype Pixel_Array_Access is p_WebP_Pixels;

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
  procedure Load
    (image      : in out Image_Descriptor;
     next_frame :    out Ada.Calendar.Day_Duration);

end GID.Decoding_WebP;
