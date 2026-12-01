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

package body Glib.GDBus_Node_Infos is

   -------------------
   -- G_New_For_Xml --
   -------------------

   procedure G_New_For_Xml
     (Self     : out Gdbus_Node_Info_Access;
      Xml_Data : UTF8_String;
      Error    : out Glib.Error.GError)
   is
      function Internal
        (Xml_Data  : Gtkada.Types.Chars_Ptr;
         Acc_Error : access Glib.Error.GError) return Gdbus_Node_Info_Access;
      pragma Import (C, Internal, "g_dbus_node_info_new_for_xml");
      Acc_Error    : aliased Glib.Error.GError;
      Tmp_Xml_Data : Gtkada.Types.Chars_Ptr := New_String (Xml_Data);
   begin
      Error := null;
      Self  := Internal (Tmp_Xml_Data, Acc_Error'Access);
      Error := Acc_Error;
      Free (Tmp_Xml_Data);
   end G_New_For_Xml;

   ---------------------------------
   -- Gdbus_Node_Info_New_For_Xml --
   ---------------------------------

   function Gdbus_Node_Info_New_For_Xml
     (Xml_Data : UTF8_String;
      Error    : out Glib.Error.GError) return Gdbus_Node_Info_Access
   is
      function Internal
        (Xml_Data  : Gtkada.Types.Chars_Ptr;
         Acc_Error : access Glib.Error.GError) return Gdbus_Node_Info_Access;
      pragma Import (C, Internal, "g_dbus_node_info_new_for_xml");
      Acc_Error    : aliased Glib.Error.GError;
      Tmp_Xml_Data : Gtkada.Types.Chars_Ptr := New_String (Xml_Data);
      Tmp_Return   : Gdbus_Node_Info_Access;
   begin
      Error := null;
      Tmp_Return := Internal (Tmp_Xml_Data, Acc_Error'Access);
      Error := Acc_Error;
      Free (Tmp_Xml_Data);
      return Tmp_Return;
   end Gdbus_Node_Info_New_For_Xml;

   ----------------------
   -- Lookup_Interface --
   ----------------------

   function Lookup_Interface
      (Self : Gdbus_Node_Info_Access;
       Name : UTF8_String)
       return Glib.GDBus_Interface_Infos.Gdbus_Interface_Info_Access
   is
      function Internal
         (Self : Gdbus_Node_Info_Access;
          Name : Gtkada.Types.Chars_Ptr)
          return Glib.GDBus_Interface_Infos.Gdbus_Interface_Info_Access;
      pragma Import (C, Internal, "g_dbus_node_info_lookup_interface");
      Tmp_Name   : Gtkada.Types.Chars_Ptr := New_String (Name);
      Tmp_Return : Glib.GDBus_Interface_Infos.Gdbus_Interface_Info_Access;
   begin
      Tmp_Return := Internal (Self, Tmp_Name);
      Free (Tmp_Name);
      return Tmp_Return;
   end Lookup_Interface;

   ----------------------
   -- From_Object_Free --
   ----------------------

   function From_Object_Free
     (B : not null access Gdbus_Node_Info) return Gdbus_Node_Info
   is
      Result : constant Gdbus_Node_Info := B.all;
   begin
      Glib.g_free (B.all'Address);
      return Result;
   end From_Object_Free;

end Glib.GDBus_Node_Infos;
