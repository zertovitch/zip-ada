------------------------------------------------------------------------------
--  File:            rezip_lib.ads
--  Description:     Recompression tool to make archives smaller.
--                   Core moved from Rezip (main)
--                     Uses brute force and pick-and-choose among compression
--                     tools and methods. Typically the optimal archive will
--                     contain some entries compressed with the LZMA format,
--                     and others with the Deflate, Deflate_64 or BZip2 formats.
--                     Compression speed doesn't matter (except extreme cases),
--                     only the final size does.
--  Author:          Gautier de Montmollin
------------------------------------------------------------------------------

with Zip;

package Rezip_Lib is

  type Zip_Format_Set is private;

  all_formats        : constant Zip_Format_Set;
  deflate_or_store   : constant Zip_Format_Set;
  fast_decompression : constant Zip_Format_Set;

  procedure Rezip
    (from_zip_file      : String;
     to_zip_file        : String;
     format_choice      : Zip_Format_Set := all_formats;  --  force output into selected format set
     touch              : Boolean        := False;        --  set time stamps to now
     lower              : Boolean        := False;        --  set full file names to lower case
     delete_comment     : Boolean        := False;        --  delete zip comment
     randomized_stable  : Positive       := 1;
     log_file           : String         := "";
     html_report        : String         := "";
     alt_tmp_file_radix : String         := "";           --  e.g. "X:\temp\rz_"
     internal_only      : Boolean        := False);       --  Zip-Ada algorithms only, no ext. call

    --  randomized_stable: on randomized approaches, stop when minimized size is stable
    --  after randomized_stable attempts.

  procedure Show_External_Packer_List;

  External_Tool_Failed : exception;

private

  type Zip_format_set is array (Zip.PKZip_Format) of Boolean;

  all_formats        : constant Zip_format_set := (others => True);
  deflate_or_store   : constant Zip_format_set :=
    (Zip.store | Zip.deflate => True, others => False);
  fast_decompression : constant Zip_format_set :=
    (Zip.store .. Zip.deflate_64 | Zip.lzma_fmt => True,
     Zip.bzip2_fmt => False,
     others => False);

end Rezip_Lib;
