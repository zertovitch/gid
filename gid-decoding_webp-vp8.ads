--  Implementation of the WebP image format by Claude Sonnet 5.6 medium, 24-Dec-2026.

--  Lossy WebP: decoding of a VP8 key frame (RFC 6386).

private package GID.Decoding_WebP.VP8 is

  --  data: contents of the "VP8 " chunk. pixels: 16#FFRRGGBB#, top row first.
  procedure Decode
    (data          : Byte_Array;
     width, height : Positive;
     pixels        : Pixel_Array_Access);

end GID.Decoding_WebP.VP8;
