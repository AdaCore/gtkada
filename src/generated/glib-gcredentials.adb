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
with Glib.Error;
with Glib.Type_Conversion_Hooks; use Glib.Type_Conversion_Hooks;
with Gtk.Arguments;              use Gtk.Arguments;
pragma Warnings(Off);  --  might be unused
with Gtkada.Bindings;            use Gtkada.Bindings;
with Gtkada.Types;               use Gtkada.Types;
pragma Warnings(On);

use type Glib.Error.GError;

package body Glib.GCredentials is

   -------------------------------
   -- Unchecked_To_Gcredentials --
   -------------------------------

   function Unchecked_To_Gcredentials
     (Args : Glib.Values.C_GValues; Num : Guint)
   return Glib.GCredentials.Gcredentials is
   begin
      return Glib.GCredentials.Gcredentials (Unchecked_To_Object (Args, Num));
   end Unchecked_To_Gcredentials;

   package Type_Conversion_Gcredentials is new Glib.Type_Conversion_Hooks.Hook_Registrator
     (Get_Type'Access, Gcredentials_Record);
   pragma Unreferenced (Type_Conversion_Gcredentials);

   -----------
   -- G_New --
   -----------

   procedure G_New (Self : out Gcredentials) is
   begin
      Self := new Gcredentials_Record;
      Glib.GCredentials.Initialize (Self);
   end G_New;

   ----------------------
   -- Gcredentials_New --
   ----------------------

   function Gcredentials_New return Gcredentials is
      Self : constant Gcredentials := new Gcredentials_Record;
   begin
      Glib.GCredentials.Initialize (Self);
      return Self;
   end Gcredentials_New;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize (Self : not null access Gcredentials_Record'Class) is
      function Internal return System.Address;
      pragma Import (C, Internal, "g_credentials_new");
   begin
      if not Self.Is_Created then
         Set_Object (Self, Internal);
      end if;
   end Initialize;

   ----------------
   -- Get_Native --
   ----------------

   function Get_Native
      (Self        : not null access Gcredentials_Record;
       Native_Type : Glib.GEnums.GCredentials_Type) return System.Address
   is
      function Internal
         (Self        : System.Address;
          Native_Type : Glib.GEnums.GCredentials_Type) return System.Address;
      pragma Import (C, Internal, "g_credentials_get_native");
   begin
      return Internal (Get_Object (Self), Native_Type);
   end Get_Native;

   ------------------
   -- Get_Unix_Pid --
   ------------------

   function Get_Unix_Pid
      (Self  : not null access Gcredentials_Record;
       Error : out Glib.Error.GError) return Gint
   is
      function Internal
         (Self      : System.Address;
          Acc_Error : access Glib.Error.GError) return Gint;
      pragma Import (C, Internal, "g_credentials_get_unix_pid");
      Acc_Error  : aliased Glib.Error.GError;
      Return_Obj : Gint := -1;
      Tmp_Return : Gint;
   begin
      Tmp_Return := Internal (Get_Object (Self), Acc_Error'Access);
      Error := Acc_Error;
      if Error = null then
         Return_Obj := Tmp_Return;
      end if;
      return Return_Obj;
   end Get_Unix_Pid;

   -------------------
   -- Get_Unix_User --
   -------------------

   function Get_Unix_User
      (Self  : not null access Gcredentials_Record;
       Error : out Glib.Error.GError) return Guint
   is
      function Internal
         (Self      : System.Address;
          Acc_Error : access Glib.Error.GError) return Guint;
      pragma Import (C, Internal, "g_credentials_get_unix_user");
      Acc_Error  : aliased Glib.Error.GError;
      Return_Obj : Guint := Guint'Last;
      Tmp_Return : Guint;
   begin
      Tmp_Return := Internal (Get_Object (Self), Acc_Error'Access);
      Error := Acc_Error;
      if Error = null then
         Return_Obj := Tmp_Return;
      end if;
      return Return_Obj;
   end Get_Unix_User;

   ------------------
   -- Is_Same_User --
   ------------------

   function Is_Same_User
      (Self              : not null access Gcredentials_Record;
       Other_Credentials : not null access Gcredentials_Record'Class;
       Error             : out Glib.Error.GError) return Boolean
   is
      function Internal
         (Self              : System.Address;
          Other_Credentials : System.Address;
          Acc_Error         : access Glib.Error.GError) return Glib.Gboolean;
      pragma Import (C, Internal, "g_credentials_is_same_user");
      Acc_Error  : aliased Glib.Error.GError;
      Tmp_Return : Glib.Gboolean;
   begin
      Tmp_Return := Internal (Get_Object (Self), Get_Object (Other_Credentials), Acc_Error'Access);
      Error := Acc_Error;
      return Tmp_Return /= 0;
   end Is_Same_User;

   ----------------
   -- Set_Native --
   ----------------

   procedure Set_Native
      (Self        : not null access Gcredentials_Record;
       Native_Type : Glib.GEnums.GCredentials_Type;
       Native      : System.Address)
   is
      procedure Internal
         (Self        : System.Address;
          Native_Type : Glib.GEnums.GCredentials_Type;
          Native      : System.Address);
      pragma Import (C, Internal, "g_credentials_set_native");
   begin
      Internal (Get_Object (Self), Native_Type, Native);
   end Set_Native;

   -------------------
   -- Set_Unix_User --
   -------------------

   function Set_Unix_User
      (Self  : not null access Gcredentials_Record;
       Uid   : Guint;
       Error : out Glib.Error.GError) return Boolean
   is
      function Internal
         (Self      : System.Address;
          Uid       : Guint;
          Acc_Error : access Glib.Error.GError) return Glib.Gboolean;
      pragma Import (C, Internal, "g_credentials_set_unix_user");
      Acc_Error  : aliased Glib.Error.GError;
      Tmp_Return : Glib.Gboolean;
   begin
      Tmp_Return := Internal (Get_Object (Self), Uid, Acc_Error'Access);
      Error := Acc_Error;
      return Tmp_Return /= 0;
   end Set_Unix_User;

   ---------------
   -- To_String --
   ---------------

   function To_String
      (Self : not null access Gcredentials_Record) return UTF8_String
   is
      function Internal
         (Self : System.Address) return Gtkada.Types.Chars_Ptr;
      pragma Import (C, Internal, "g_credentials_to_string");
   begin
      return Gtkada.Bindings.Value_And_Free (Internal (Get_Object (Self)));
   end To_String;

end Glib.GCredentials;
