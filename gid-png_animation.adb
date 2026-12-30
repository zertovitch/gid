package body GID.PNG_Animation is

  function Number_Of_Frames (image : Image_Descriptor) return Positive is
  begin
    if image.format = PNG then
      return Positive (image.PNG_stuff.num_frames);
    else
      raise unsupported_operation with "Image not in PNG format";
    end if;
  end Number_Of_Frames;

  function Number_Of_Plays (image : Image_Descriptor) return Natural is
  begin
    if image.format = PNG then
      return Natural (image.PNG_stuff.num_plays);
    else
      raise unsupported_operation with "Image not in PNG format";
    end if;
  end Number_Of_Plays;

end GID.PNG_Animation;
