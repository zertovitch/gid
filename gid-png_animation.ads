package GID.PNG_Animation is

  --  All operations will raise 'unsupported_operation' if the image format is not PNG

  function Number_Of_Frames (image : Image_Descriptor) return Positive;

  function Number_Of_Plays (image : Image_Descriptor) return Natural;

end GID.PNG_Animation;
