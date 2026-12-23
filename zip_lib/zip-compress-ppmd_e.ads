--  PPMd (Zip method 98) compression, using the PPMd8 encoder.

with Zip.CRC_Crypto;

private procedure Zip.Compress.PPMd_E
  (input,
   output           : in out Zip_Streams.Root_Zipstream_Type'Class;
   input_size_known :        Boolean;
   input_size       :        Zip_64_Data_Size_Type;   --  ignored if unknown
   feedback         :        Feedback_Proc;
   method           :        PPMd_Method;
   CRC              : in out Interfaces.Unsigned_32;  --  only updated here
   crypto           : in out CRC_Crypto.Crypto_pack;
   output_size      :    out Zip_64_Data_Size_Type;
   compression_ok   :    out Boolean);  --  indicates compressed < uncompressed
