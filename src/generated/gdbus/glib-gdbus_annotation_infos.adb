------------------------------------------------------------------------------
--                                                                          --
--      Copyright (C) 1998-2000 E. Briot, J. Brobecker and A. Charlet       --
--                     Copyright (C) 2000-2026, AdaCore                     --
--                                                                          --
-- This library is free software;  you can redistribute it and/or modify it --
-- under terms of the  GNU General Public License  as published by the Free --
-- Software  Foundation;  either version 3,  or (at your  option) any later --
-- version. This library is distributed in the hope that it will be useful, --
-- but WITHOUT ANY WARRANTY;  without even the implied warranty of MERCHAN- --
-- TABILITY or FITNESS FOR A PARTICULAR PURPOSE.                            --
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
------------------------------------------------------------------------------

pragma Style_Checks (Off);
pragma Warnings (Off, "*is already use-visible*");
pragma Warnings(Off);  --  might be unused
with Gtkada.Bindings; use Gtkada.Bindings;
pragma Warnings(On);

package body Glib.GDBus_Annotation_Infos is

   ----------------------
   -- From_Object_Free --
   ----------------------

   function From_Object_Free
     (B : not null access Gdbus_Annotation_Info) return Gdbus_Annotation_Info
   is
      Result : constant Gdbus_Annotation_Info := B.all;
   begin
      Glib.g_free (B.all'Address);
      return Result;
   end From_Object_Free;

   ------------
   -- Lookup --
   ------------

   function Lookup
      (Annotations : Gdbus_Annotation_Info_Array_Pointer;
       Name        : UTF8_String) return UTF8_String
   is
      function Internal
         (Annotations : Gdbus_Annotation_Info_Array_Pointer;
          Name        : Gtkada.Types.Chars_Ptr)
          return Gtkada.Types.Chars_Ptr;
      pragma Import (C, Internal, "g_dbus_annotation_info_lookup");
      Tmp_Name   : Gtkada.Types.Chars_Ptr := New_String (Name);
      Tmp_Return : Gtkada.Types.Chars_Ptr;
   begin
      Tmp_Return := Internal (Annotations, Tmp_Name);
      Free (Tmp_Name);
      return Gtkada.Bindings.Value_Allowing_Null (Tmp_Return);
   end Lookup;

end Glib.GDBus_Annotation_Infos;
