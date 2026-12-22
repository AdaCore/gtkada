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
with Ada.Unchecked_Conversion;
with Glib.Error;
with Glib.Type_Conversion_Hooks; use Glib.Type_Conversion_Hooks;
with Glib.Values;                use Glib.Values;
with Gtk.Arguments;              use Gtk.Arguments;
pragma Warnings(Off);  --  might be unused
with Gtkada.Bindings;            use Gtkada.Bindings;
with Gtkada.Types;               use Gtkada.Types;
pragma Warnings(On);

use type Glib.Error.GError;

package body Glib.GDBus_Server is

   package Type_Conversion_Gdbus_Server is new Glib.Type_Conversion_Hooks.Hook_Registrator
     (Get_Type'Access, Gdbus_Server_Record);
   pragma Unreferenced (Type_Conversion_Gdbus_Server);

   ----------------
   -- G_New_Sync --
   ----------------

   procedure G_New_Sync
      (Self        : out Gdbus_Server;
       Address     : UTF8_String;
       Flags       : Glib.GEnums.GDBus_Server_Flags;
       Guid        : UTF8_String;
       Observer    : access Glib.GDBus_AuthObserver.Gdbus_Auth_Observer_Record'Class;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError)
   is
   begin
      Self := new Gdbus_Server_Record;
      Glib.GDBus_Server.Initialize_Sync (Self, Address, Flags, Guid, Observer, Cancellable, Error);
      if Error /= null then
         Self.Deallocate;
         Self := null;
      end if;
   end G_New_Sync;

   ---------------------------
   -- Gdbus_Server_New_Sync --
   ---------------------------

   function Gdbus_Server_New_Sync
      (Address     : UTF8_String;
       Flags       : Glib.GEnums.GDBus_Server_Flags;
       Guid        : UTF8_String;
       Observer    : access Glib.GDBus_AuthObserver.Gdbus_Auth_Observer_Record'Class;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError) return Gdbus_Server
   is
      Self : Gdbus_Server := new Gdbus_Server_Record;
   begin
      Glib.GDBus_Server.Initialize_Sync (Self, Address, Flags, Guid, Observer, Cancellable, Error);
      if Error /= null then
         Self.Deallocate;
         Self := null;
      end if;
      return Self;
   end Gdbus_Server_New_Sync;

   ---------------------
   -- Initialize_Sync --
   ---------------------

   procedure Initialize_Sync
      (Self        : not null access Gdbus_Server_Record'Class;
       Address     : UTF8_String;
       Flags       : Glib.GEnums.GDBus_Server_Flags;
       Guid        : UTF8_String;
       Observer    : access Glib.GDBus_AuthObserver.Gdbus_Auth_Observer_Record'Class;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError)
   is
      function Internal
         (Address     : Gtkada.Types.Chars_Ptr;
          Flags       : Glib.GEnums.GDBus_Server_Flags;
          Guid        : Gtkada.Types.Chars_Ptr;
          Observer    : System.Address;
          Cancellable : System.Address;
          Acc_Error   : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_dbus_server_new_sync");
      Acc_Error   : aliased Glib.Error.GError;
      Tmp_Address : Gtkada.Types.Chars_Ptr := New_String (Address);
      Tmp_Guid    : Gtkada.Types.Chars_Ptr := New_String (Guid);
      Tmp_Return  : System.Address;
   begin
      Error := null;
      if not Self.Is_Created then
         Tmp_Return := Internal (Tmp_Address, Flags, Tmp_Guid, Get_Object_Or_Null (GObject (Observer)), Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
         Error := Acc_Error;
         if Error = null then
            Set_Object (Self, Tmp_Return);
         end if;
      end if;
      Free (Tmp_Guid);
      Free (Tmp_Address);
   end Initialize_Sync;

   ------------------------
   -- Get_Client_Address --
   ------------------------

   function Get_Client_Address
      (Self : not null access Gdbus_Server_Record) return UTF8_String
   is
      function Internal
         (Self : System.Address) return Gtkada.Types.Chars_Ptr;
      pragma Import (C, Internal, "g_dbus_server_get_client_address");
   begin
      return Gtkada.Bindings.Value_Allowing_Null (Internal (Get_Object (Self)));
   end Get_Client_Address;

   ---------------
   -- Get_Flags --
   ---------------

   function Get_Flags
      (Self : not null access Gdbus_Server_Record)
       return Glib.GEnums.GDBus_Server_Flags
   is
      function Internal
         (Self : System.Address) return Glib.GEnums.GDBus_Server_Flags;
      pragma Import (C, Internal, "g_dbus_server_get_flags");
   begin
      return Internal (Get_Object (Self));
   end Get_Flags;

   --------------
   -- Get_Guid --
   --------------

   function Get_Guid
      (Self : not null access Gdbus_Server_Record) return UTF8_String
   is
      function Internal
         (Self : System.Address) return Gtkada.Types.Chars_Ptr;
      pragma Import (C, Internal, "g_dbus_server_get_guid");
   begin
      return Gtkada.Bindings.Value_Allowing_Null (Internal (Get_Object (Self)));
   end Get_Guid;

   ---------------
   -- Is_Active --
   ---------------

   function Is_Active
      (Self : not null access Gdbus_Server_Record) return Boolean
   is
      function Internal (Self : System.Address) return Glib.Gboolean;
      pragma Import (C, Internal, "g_dbus_server_is_active");
   begin
      return Internal (Get_Object (Self)) /= 0;
   end Is_Active;

   -----------
   -- Start --
   -----------

   procedure Start (Self : not null access Gdbus_Server_Record) is
      procedure Internal (Self : System.Address);
      pragma Import (C, Internal, "g_dbus_server_start");
   begin
      Internal (Get_Object (Self));
   end Start;

   ----------
   -- Stop --
   ----------

   procedure Stop (Self : not null access Gdbus_Server_Record) is
      procedure Internal (Self : System.Address);
      pragma Import (C, Internal, "g_dbus_server_stop");
   begin
      Internal (Get_Object (Self));
   end Stop;

   function Cb_To_Address is new Ada.Unchecked_Conversion
     (Cb_Gdbus_Server_Gdbus_Connection_Boolean, System.Address);
   function Address_To_Cb is new Ada.Unchecked_Conversion
     (System.Address, Cb_Gdbus_Server_Gdbus_Connection_Boolean);

   function Cb_To_Address is new Ada.Unchecked_Conversion
     (Cb_GObject_Gdbus_Connection_Boolean, System.Address);
   function Address_To_Cb is new Ada.Unchecked_Conversion
     (System.Address, Cb_GObject_Gdbus_Connection_Boolean);

   procedure Connect
      (Object  : access Gdbus_Server_Record'Class;
       C_Name  : Glib.Signal_Name;
       Handler : Cb_Gdbus_Server_Gdbus_Connection_Boolean;
       After   : Boolean);

   procedure Connect_Slot
      (Object  : access Gdbus_Server_Record'Class;
       C_Name  : Glib.Signal_Name;
       Handler : Cb_GObject_Gdbus_Connection_Boolean;
       After   : Boolean;
       Slot    : access Glib.Object.GObject_Record'Class := null);

   procedure Marsh_GObject_Gdbus_Connection_Boolean
      (Closure         : GClosure;
       Return_Value    : Glib.Values.GValue;
       N_Params        : Glib.Guint;
       Params          : Glib.Values.C_GValues;
       Invocation_Hint : System.Address;
       User_Data       : System.Address);
   pragma Convention (C, Marsh_GObject_Gdbus_Connection_Boolean);

   procedure Marsh_Gdbus_Server_Gdbus_Connection_Boolean
      (Closure         : GClosure;
       Return_Value    : Glib.Values.GValue;
       N_Params        : Glib.Guint;
       Params          : Glib.Values.C_GValues;
       Invocation_Hint : System.Address;
       User_Data       : System.Address);
   pragma Convention (C, Marsh_Gdbus_Server_Gdbus_Connection_Boolean);

   -------------
   -- Connect --
   -------------

   procedure Connect
      (Object  : access Gdbus_Server_Record'Class;
       C_Name  : Glib.Signal_Name;
       Handler : Cb_Gdbus_Server_Gdbus_Connection_Boolean;
       After   : Boolean)
   is
   begin
      Unchecked_Do_Signal_Connect
        (Object      => Object,
         C_Name      => C_Name,
         Marshaller  => Marsh_Gdbus_Server_Gdbus_Connection_Boolean'Access,
         Handler     => Cb_To_Address (Handler),--  Set in the closure
         After       => After);
   end Connect;

   ------------------
   -- Connect_Slot --
   ------------------

   procedure Connect_Slot
      (Object  : access Gdbus_Server_Record'Class;
       C_Name  : Glib.Signal_Name;
       Handler : Cb_GObject_Gdbus_Connection_Boolean;
       After   : Boolean;
       Slot    : access Glib.Object.GObject_Record'Class := null)
   is
   begin
      Unchecked_Do_Signal_Connect
        (Object      => Object,
         C_Name      => C_Name,
         Marshaller  => Marsh_GObject_Gdbus_Connection_Boolean'Access,
         Handler     => Cb_To_Address (Handler),--  Set in the closure
         Slot_Object => Slot,
         After       => After);
   end Connect_Slot;

   --------------------------------------------
   -- Marsh_GObject_Gdbus_Connection_Boolean --
   --------------------------------------------

   procedure Marsh_GObject_Gdbus_Connection_Boolean
      (Closure         : GClosure;
       Return_Value    : Glib.Values.GValue;
       N_Params        : Glib.Guint;
       Params          : Glib.Values.C_GValues;
       Invocation_Hint : System.Address;
       User_Data       : System.Address)
   is
      pragma Unreferenced (N_Params, Invocation_Hint, User_Data);
      H   : constant Cb_GObject_Gdbus_Connection_Boolean := Address_To_Cb (Get_Callback (Closure));
      Obj : constant Glib.Object.GObject := Glib.Object.Convert (Get_Data (Closure));
      V   : aliased Boolean;
   begin
      V := H (Obj, Unchecked_To_Gdbus_Connection (Params, 1));
      Set_Value (Return_Value, V'Address);
   exception
      when E : others =>
         Set_Value (Return_Value, System.Null_Address);
         Process_Exception (E);
   end Marsh_GObject_Gdbus_Connection_Boolean;

   -------------------------------------------------
   -- Marsh_Gdbus_Server_Gdbus_Connection_Boolean --
   -------------------------------------------------

   procedure Marsh_Gdbus_Server_Gdbus_Connection_Boolean
      (Closure         : GClosure;
       Return_Value    : Glib.Values.GValue;
       N_Params        : Glib.Guint;
       Params          : Glib.Values.C_GValues;
       Invocation_Hint : System.Address;
       User_Data       : System.Address)
   is
      pragma Unreferenced (N_Params, Invocation_Hint, User_Data);
      H   : constant Cb_Gdbus_Server_Gdbus_Connection_Boolean := Address_To_Cb (Get_Callback (Closure));
      Obj : constant Gdbus_Server := Gdbus_Server (Unchecked_To_Object (Params, 0));
      V   : aliased Boolean;
   begin
      V := H (Obj, Unchecked_To_Gdbus_Connection (Params, 1));
      Set_Value (Return_Value, V'Address);
   exception
      when E : others =>
         Set_Value (Return_Value, System.Null_Address);
         Process_Exception (E);
   end Marsh_Gdbus_Server_Gdbus_Connection_Boolean;

   -----------------------
   -- On_New_Connection --
   -----------------------

   procedure On_New_Connection
      (Self  : not null access Gdbus_Server_Record;
       Call  : Cb_Gdbus_Server_Gdbus_Connection_Boolean;
       After : Boolean := False)
   is
   begin
      Connect (Self, "new-connection" & ASCII.NUL, Call, After);
   end On_New_Connection;

   -----------------------
   -- On_New_Connection --
   -----------------------

   procedure On_New_Connection
      (Self  : not null access Gdbus_Server_Record;
       Call  : Cb_GObject_Gdbus_Connection_Boolean;
       Slot  : not null access Glib.Object.GObject_Record'Class;
       After : Boolean := False)
   is
   begin
      Connect_Slot (Self, "new-connection" & ASCII.NUL, Call, After, Slot);
   end On_New_Connection;

end Glib.GDBus_Server;
