------------------------------------------------------------------------------
--                                                                          --
--                     GNAT RUN-TIME LIBRARY COMPONENTS                     --
--                                                                          --
--        S Y S T E M . C O M P A R E _ A R R A Y _ S I G N E D _ 8         --
--                                                                          --
--                                 B o d y                                  --
--                                                                          --
--         Copyright (C) 2002-2026, Free Software Foundation, Inc.          --
--                                                                          --
-- GNAT is free software;  you can  redistribute it  and/or modify it under --
-- terms of the  GNU General Public License as published  by the Free Soft- --
-- ware  Foundation;  either version 3,  or (at your option) any later ver- --
-- sion.  GNAT is distributed in the hope that it will be useful, but WITH- --
-- OUT ANY WARRANTY;  without even the  implied warranty of MERCHANTABILITY --
-- or FITNESS FOR A PARTICULAR PURPOSE.                                     --
--                                                                          --
-- As a special exception under Section 7 of GPL version 3, you are granted --
-- additional permissions described in the GCC Runtime Library Exception,   --
-- version 3.1, as published by the Free Software Foundation.               --
--                                                                          --
-- You should have received a copy of the GNU General Public License and    --
-- a copy of the GCC Runtime Library Exception along with this program;     --
-- see the files COPYING3 and COPYING.RUNTIME respectively.  If not, see    --
-- <http://www.gnu.org/licenses/>.                                          --
--                                                                          --
-- GNAT was originally developed  by the GNAT team at  New York University. --
-- Extensive contributions were provided by Ada Core Technologies Inc.      --
--                                                                          --
------------------------------------------------------------------------------

with System.Address_To_Access_Conversions;
with System.Storage_Elements; use System.Storage_Elements;

package body System.Compare_Array_Signed_8 is

   type Word is mod 2 ** 32;
   for Word'Size use 32;
   --  Used to process operands by words

   type Big_Words is array (Natural) of Word;
   --  Array type used to access by words

   type Byte is range -128 .. +127;
   for Byte'Size use 8;
   --  Used to process operands by bytes

   type Big_Bytes is array (Natural) of Byte;
   --  Array type used to access by bytes

   package To_Big_Words is new Address_To_Access_Conversions (Big_Words);
   package To_Big_Bytes is new Address_To_Access_Conversions (Big_Bytes);

   pragma Annotate (Gnatcheck, Exempt_On, "Improper_Returns",
                    "early returns for performance");

   ----------------------
   -- Compare_Array_S8 --
   ----------------------

   function Compare_Array_S8
     (Left      : System.Address;
      Right     : System.Address;
      Left_Len  : Natural;
      Right_Len : Natural) return Integer
   is
      Compare_Len : constant Natural := Natural'Min (Left_Len, Right_Len);

   begin
      --  If operands are non-aligned, or length is too short, go by bytes

      if Left mod Storage_Offset (4) /= 0
        or else Right mod Storage_Offset (4) /= 0
        or else Compare_Len < 4
      then
         return Compare_Array_S8_Unaligned (Left, Right, Left_Len, Right_Len);
      end if;

      --  Here we can go by words

      declare
         LeftP                   : constant To_Big_Words.Object_Pointer :=
                                     To_Big_Words.To_Pointer (Left);
         RightP                  : constant To_Big_Words.Object_Pointer :=
                                     To_Big_Words.To_Pointer (Right);
         Words_To_Compare        : constant Natural := Compare_Len / 4;
         Bytes_Compared_As_Words : constant Natural := Words_To_Compare * 4;

      begin
         for J in 0 .. Words_To_Compare - 1 loop
            if LeftP (J) /= RightP (J) then
               return Compare_Array_S8_Unaligned
                        (Left  + Storage_Offset (4 * J),
                         Right + Storage_Offset (4 * J),
                         4, 4);
            end if;
         end loop;

         pragma Assert (Left_Len >= Bytes_Compared_As_Words);
         pragma Assert (Right_Len >= Bytes_Compared_As_Words);
         --  Left_Len and Right_Len are always greater or equal to
         --  Bytes_Compared_As_Words because:
         --    * Compare_Len is min (Left_Len, Right_Len)
         --    * Words_To_Compare = Compare_Len / 4
         --    * Bytes_Compared_As_Words = Words_To_Compare * 4
         return Compare_Array_S8_Unaligned
                        (Left  + Storage_Offset (Bytes_Compared_As_Words),
                         Right + Storage_Offset (Bytes_Compared_As_Words),
                   Left_Len  - Bytes_Compared_As_Words,
                   Right_Len - Bytes_Compared_As_Words);
      end;
   end Compare_Array_S8;

   --------------------------------
   -- Compare_Array_S8_Unaligned --
   --------------------------------

   function Compare_Array_S8_Unaligned
     (Left      : System.Address;
      Right     : System.Address;
      Left_Len  : Natural;
      Right_Len : Natural) return Integer
   is
      Compare_Len : constant Natural := Natural'Min (Left_Len, Right_Len);

      LeftP  : constant To_Big_Bytes.Object_Pointer :=
                 To_Big_Bytes.To_Pointer (Left);
      RightP : constant To_Big_Bytes.Object_Pointer :=
                 To_Big_Bytes.To_Pointer (Right);

   begin
      for J in 0 .. Compare_Len - 1 loop
         if LeftP (J) /= RightP (J) then
            if LeftP (J) > RightP (J) then
               return +1;
            else
               return -1;
            end if;
         end if;
      end loop;

      if Left_Len = Right_Len then
         return 0;
      elsif Left_Len > Right_Len then
         return +1;
      else
         return -1;
      end if;
   end Compare_Array_S8_Unaligned;

   pragma Annotate (Gnatcheck, Exempt_Off, "Improper_Returns");
end System.Compare_Array_Signed_8;
