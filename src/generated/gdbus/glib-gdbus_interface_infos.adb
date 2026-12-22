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

package body Glib.GDBus_Interface_Infos is

   -------------------
   -- Lookup_Method --
   -------------------

   function Lookup_Method
      (Self : Gdbus_Interface_Info_Access;
       Name : UTF8_String)
       return Glib.GDBus_Method_Infos.Gdbus_Method_Info_Access
   is
      function Internal
         (Self : Gdbus_Interface_Info_Access;
          Name : Gtkada.Types.Chars_Ptr)
          return Glib.GDBus_Method_Infos.Gdbus_Method_Info_Access;
      pragma Import (C, Internal, "g_dbus_interface_info_lookup_method");
      Tmp_Name   : Gtkada.Types.Chars_Ptr := New_String (Name);
      Tmp_Return : Glib.GDBus_Method_Infos.Gdbus_Method_Info_Access;
   begin
      Tmp_Return := Internal (Self, Tmp_Name);
      Free (Tmp_Name);
      return Tmp_Return;
   end Lookup_Method;

   ---------------------
   -- Lookup_Property --
   ---------------------

   function Lookup_Property
      (Self : Gdbus_Interface_Info_Access;
       Name : UTF8_String)
       return Glib.GDBus_Property_Infos.Gdbus_Property_Info_Access
   is
      function Internal
         (Self : Gdbus_Interface_Info_Access;
          Name : Gtkada.Types.Chars_Ptr)
          return Glib.GDBus_Property_Infos.Gdbus_Property_Info_Access;
      pragma Import (C, Internal, "g_dbus_interface_info_lookup_property");
      Tmp_Name   : Gtkada.Types.Chars_Ptr := New_String (Name);
      Tmp_Return : Glib.GDBus_Property_Infos.Gdbus_Property_Info_Access;
   begin
      Tmp_Return := Internal (Self, Tmp_Name);
      Free (Tmp_Name);
      return Tmp_Return;
   end Lookup_Property;

   -------------------
   -- Lookup_Signal --
   -------------------

   function Lookup_Signal
      (Self : Gdbus_Interface_Info_Access;
       Name : UTF8_String)
       return Glib.GDBus_Signal_Infos.Gdbus_Signal_Info_Access
   is
      function Internal
         (Self : Gdbus_Interface_Info_Access;
          Name : Gtkada.Types.Chars_Ptr)
          return Glib.GDBus_Signal_Infos.Gdbus_Signal_Info_Access;
      pragma Import (C, Internal, "g_dbus_interface_info_lookup_signal");
      Tmp_Name   : Gtkada.Types.Chars_Ptr := New_String (Name);
      Tmp_Return : Glib.GDBus_Signal_Infos.Gdbus_Signal_Info_Access;
   begin
      Tmp_Return := Internal (Self, Tmp_Name);
      Free (Tmp_Name);
      return Tmp_Return;
   end Lookup_Signal;

   ----------------------
   -- From_Object_Free --
   ----------------------

   function From_Object_Free
     (B : not null access Gdbus_Interface_Info) return Gdbus_Interface_Info
   is
      Result : constant Gdbus_Interface_Info := B.all;
   begin
      Glib.g_free (B.all'Address);
      return Result;
   end From_Object_Free;

end Glib.GDBus_Interface_Infos;
