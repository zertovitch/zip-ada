--  BZip2.Block_Sorting
-----------------------
--  The sorting part of the Burrows-Wheeler Transform.
--  Programmed by Claude AI Sonnet 5.6 medium

--  Legal licensing note:

--  Copyright (c) 2027 Gautier de Montmollin (maintainer)
--  SWITZERLAND

--  Permission is hereby granted, free of charge, to any person obtaining a copy
--  of this software and associated documentation files (the "Software"), to deal
--  in the Software without restriction, including without limitation the rights
--  to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
--  copies of the Software, and to permit persons to whom the Software is
--  furnished to do so, subject to the following conditions:

--  The above copyright notice and this permission notice shall be included in
--  all copies or substantial portions of the Software.

--  THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
--  IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
--  FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
--  AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
--  LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
--  OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN
--  THE SOFTWARE.

--  NB: this is the MIT License, as found on the site
--  http://www.opensource.org/licenses/mit-license.php

----------------------------------------------------------------------------------------------

--  Method: prefix doubling. The rotations are first bucketed by their first
--  two bytes. Then, each group of rotations which are equal on their first
--  h bytes is sorted using the group numbers of the rotations located h bytes
--  further, which makes them sorted on 2h bytes, and so on.
--  Reference: N. J. Larsson, K. Sadakane, "Faster Suffix Sorting".
--  The fallback sort of the original bzip2 (blocksort.c), used on very
--  redundant blocks, is based on the same doubling principle.
--
--  The running time does not depend much on the redundancy of the data.

with BZip2.Buffers;

private package BZip2.Block_Sorting is

  --  Sorts all rotations of `data` and returns the last column (`bwt`)
  --  of the sorted matrix, as well as the row (0-based) of the unrotated data.
  --  `bwt` must have the same length as `data`.

  procedure Transform
    (data  : in     Buffers.Buffer_Array;
     bwt   :    out Buffers.Buffer_Array;
     index :    out Natural_32);

end BZip2.Block_Sorting;
