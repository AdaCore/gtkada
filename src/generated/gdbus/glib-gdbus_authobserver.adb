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
with Glib.Type_Conversion_Hooks; use Glib.Type_Conversion_Hooks;
with Glib.Values;                use Glib.Values;
with Gtk.Arguments;              use Gtk.Arguments;
with Gtkada.Bindings;            use Gtkada.Bindings;
pragma Warnings(Off);  --  might be unused
with Gtkada.Types;               use Gtkada.Types;
pragma Warnings(On);

package body Glib.GDBus_AuthObserver is

   package Type_Conversion_Gdbus_Auth_Observer is new Glib.Type_Conversion_Hooks.Hook_Registrator
     (Get_Type'Access, Gdbus_Auth_Observer_Record);
   pragma Unreferenced (Type_Conversion_Gdbus_Auth_Observer);

   -----------
   -- G_New --
   -----------

   procedure G_New (Self : out Gdbus_Auth_Observer) is
   begin
      Self := new Gdbus_Auth_Observer_Record;
      Glib.GDBus_AuthObserver.Initialize (Self);
   end G_New;

   -----------------------------
   -- Gdbus_Auth_Observer_New --
   -----------------------------

   function Gdbus_Auth_Observer_New return Gdbus_Auth_Observer is
      Self : constant Gdbus_Auth_Observer := new Gdbus_Auth_Observer_Record;
   begin
      Glib.GDBus_AuthObserver.Initialize (Self);
      return Self;
   end Gdbus_Auth_Observer_New;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize
      (Self : not null access Gdbus_Auth_Observer_Record'Class)
   is
      function Internal return System.Address;
      pragma Import (C, Internal, "g_dbus_auth_observer_new");
   begin
      if not Self.Is_Created then
         Set_Object (Self, Internal);
      end if;
   end Initialize;

   ---------------------
   -- Allow_Mechanism --
   ---------------------

   function Allow_Mechanism
      (Self      : not null access Gdbus_Auth_Observer_Record;
       Mechanism : UTF8_String) return Boolean
   is
      function Internal
         (Self      : System.Address;
          Mechanism : Gtkada.Types.Chars_Ptr) return Glib.Gboolean;
      pragma Import (C, Internal, "g_dbus_auth_observer_allow_mechanism");
      Tmp_Mechanism : Gtkada.Types.Chars_Ptr := New_String (Mechanism);
      Tmp_Return    : Glib.Gboolean;
   begin
      Tmp_Return := Internal (Get_Object (Self), Tmp_Mechanism);
      Free (Tmp_Mechanism);
      return Tmp_Return /= 0;
   end Allow_Mechanism;

   ----------------------------------
   -- Authorize_Authenticated_Peer --
   ----------------------------------

   function Authorize_Authenticated_Peer
      (Self        : not null access Gdbus_Auth_Observer_Record;
       Stream      : not null access Glib.IO_Stream.Giostream_Record'Class;
       Credentials : access Glib.GCredentials.Gcredentials_Record'Class)
       return Boolean
   is
      function Internal
         (Self        : System.Address;
          Stream      : System.Address;
          Credentials : System.Address) return Glib.Gboolean;
      pragma Import (C, Internal, "g_dbus_auth_observer_authorize_authenticated_peer");
   begin
      return Internal (Get_Object (Self), Get_Object (Stream), Get_Object_Or_Null (GObject (Credentials))) /= 0;
   end Authorize_Authenticated_Peer;

   function Cb_To_Address is new Ada.Unchecked_Conversion
     (Cb_Gdbus_Auth_Observer_UTF8_String_Boolean, System.Address);
   function Address_To_Cb is new Ada.Unchecked_Conversion
     (System.Address, Cb_Gdbus_Auth_Observer_UTF8_String_Boolean);

   function Cb_To_Address is new Ada.Unchecked_Conversion
     (Cb_GObject_UTF8_String_Boolean, System.Address);
   function Address_To_Cb is new Ada.Unchecked_Conversion
     (System.Address, Cb_GObject_UTF8_String_Boolean);

   function Cb_To_Address is new Ada.Unchecked_Conversion
     (Cb_Gdbus_Auth_Observer_Giostream_Gcredentials_Boolean, System.Address);
   function Address_To_Cb is new Ada.Unchecked_Conversion
     (System.Address, Cb_Gdbus_Auth_Observer_Giostream_Gcredentials_Boolean);

   function Cb_To_Address is new Ada.Unchecked_Conversion
     (Cb_GObject_Giostream_Gcredentials_Boolean, System.Address);
   function Address_To_Cb is new Ada.Unchecked_Conversion
     (System.Address, Cb_GObject_Giostream_Gcredentials_Boolean);

   procedure Connect
      (Object  : access Gdbus_Auth_Observer_Record'Class;
       C_Name  : Glib.Signal_Name;
       Handler : Cb_Gdbus_Auth_Observer_UTF8_String_Boolean;
       After   : Boolean);

   procedure Connect
      (Object  : access Gdbus_Auth_Observer_Record'Class;
       C_Name  : Glib.Signal_Name;
       Handler : Cb_Gdbus_Auth_Observer_Giostream_Gcredentials_Boolean;
       After   : Boolean);

   procedure Connect_Slot
      (Object  : access Gdbus_Auth_Observer_Record'Class;
       C_Name  : Glib.Signal_Name;
       Handler : Cb_GObject_UTF8_String_Boolean;
       After   : Boolean;
       Slot    : access Glib.Object.GObject_Record'Class := null);

   procedure Connect_Slot
      (Object  : access Gdbus_Auth_Observer_Record'Class;
       C_Name  : Glib.Signal_Name;
       Handler : Cb_GObject_Giostream_Gcredentials_Boolean;
       After   : Boolean;
       Slot    : access Glib.Object.GObject_Record'Class := null);

   procedure Marsh_GObject_Giostream_Gcredentials_Boolean
      (Closure         : GClosure;
       Return_Value    : Glib.Values.GValue;
       N_Params        : Glib.Guint;
       Params          : Glib.Values.C_GValues;
       Invocation_Hint : System.Address;
       User_Data       : System.Address);
   pragma Convention (C, Marsh_GObject_Giostream_Gcredentials_Boolean);

   procedure Marsh_GObject_UTF8_String_Boolean
      (Closure         : GClosure;
       Return_Value    : Glib.Values.GValue;
       N_Params        : Glib.Guint;
       Params          : Glib.Values.C_GValues;
       Invocation_Hint : System.Address;
       User_Data       : System.Address);
   pragma Convention (C, Marsh_GObject_UTF8_String_Boolean);

   procedure Marsh_Gdbus_Auth_Observer_Giostream_Gcredentials_Boolean
      (Closure         : GClosure;
       Return_Value    : Glib.Values.GValue;
       N_Params        : Glib.Guint;
       Params          : Glib.Values.C_GValues;
       Invocation_Hint : System.Address;
       User_Data       : System.Address);
   pragma Convention (C, Marsh_Gdbus_Auth_Observer_Giostream_Gcredentials_Boolean);

   procedure Marsh_Gdbus_Auth_Observer_UTF8_String_Boolean
      (Closure         : GClosure;
       Return_Value    : Glib.Values.GValue;
       N_Params        : Glib.Guint;
       Params          : Glib.Values.C_GValues;
       Invocation_Hint : System.Address;
       User_Data       : System.Address);
   pragma Convention (C, Marsh_Gdbus_Auth_Observer_UTF8_String_Boolean);

   -------------
   -- Connect --
   -------------

   procedure Connect
      (Object  : access Gdbus_Auth_Observer_Record'Class;
       C_Name  : Glib.Signal_Name;
       Handler : Cb_Gdbus_Auth_Observer_UTF8_String_Boolean;
       After   : Boolean)
   is
   begin
      Unchecked_Do_Signal_Connect
        (Object      => Object,
         C_Name      => C_Name,
         Marshaller  => Marsh_Gdbus_Auth_Observer_UTF8_String_Boolean'Access,
         Handler     => Cb_To_Address (Handler),--  Set in the closure
         After       => After);
   end Connect;

   -------------
   -- Connect --
   -------------

   procedure Connect
      (Object  : access Gdbus_Auth_Observer_Record'Class;
       C_Name  : Glib.Signal_Name;
       Handler : Cb_Gdbus_Auth_Observer_Giostream_Gcredentials_Boolean;
       After   : Boolean)
   is
   begin
      Unchecked_Do_Signal_Connect
        (Object      => Object,
         C_Name      => C_Name,
         Marshaller  => Marsh_Gdbus_Auth_Observer_Giostream_Gcredentials_Boolean'Access,
         Handler     => Cb_To_Address (Handler),--  Set in the closure
         After       => After);
   end Connect;

   ------------------
   -- Connect_Slot --
   ------------------

   procedure Connect_Slot
      (Object  : access Gdbus_Auth_Observer_Record'Class;
       C_Name  : Glib.Signal_Name;
       Handler : Cb_GObject_UTF8_String_Boolean;
       After   : Boolean;
       Slot    : access Glib.Object.GObject_Record'Class := null)
   is
   begin
      Unchecked_Do_Signal_Connect
        (Object      => Object,
         C_Name      => C_Name,
         Marshaller  => Marsh_GObject_UTF8_String_Boolean'Access,
         Handler     => Cb_To_Address (Handler),--  Set in the closure
         Slot_Object => Slot,
         After       => After);
   end Connect_Slot;

   ------------------
   -- Connect_Slot --
   ------------------

   procedure Connect_Slot
      (Object  : access Gdbus_Auth_Observer_Record'Class;
       C_Name  : Glib.Signal_Name;
       Handler : Cb_GObject_Giostream_Gcredentials_Boolean;
       After   : Boolean;
       Slot    : access Glib.Object.GObject_Record'Class := null)
   is
   begin
      Unchecked_Do_Signal_Connect
        (Object      => Object,
         C_Name      => C_Name,
         Marshaller  => Marsh_GObject_Giostream_Gcredentials_Boolean'Access,
         Handler     => Cb_To_Address (Handler),--  Set in the closure
         Slot_Object => Slot,
         After       => After);
   end Connect_Slot;

   --------------------------------------------------
   -- Marsh_GObject_Giostream_Gcredentials_Boolean --
   --------------------------------------------------

   procedure Marsh_GObject_Giostream_Gcredentials_Boolean
      (Closure         : GClosure;
       Return_Value    : Glib.Values.GValue;
       N_Params        : Glib.Guint;
       Params          : Glib.Values.C_GValues;
       Invocation_Hint : System.Address;
       User_Data       : System.Address)
   is
      pragma Unreferenced (N_Params, Invocation_Hint, User_Data);
      H   : constant Cb_GObject_Giostream_Gcredentials_Boolean := Address_To_Cb (Get_Callback (Closure));
      Obj : constant Glib.Object.GObject := Glib.Object.Convert (Get_Data (Closure));
      V   : aliased Boolean;
   begin
      V := H (Obj, Unchecked_To_Giostream (Params, 1), Unchecked_To_Gcredentials (Params, 2));
      Set_Value (Return_Value, V'Address);
   exception
      when E : others =>
         Set_Value (Return_Value, System.Null_Address);
         Process_Exception (E);
   end Marsh_GObject_Giostream_Gcredentials_Boolean;

   ---------------------------------------
   -- Marsh_GObject_UTF8_String_Boolean --
   ---------------------------------------

   procedure Marsh_GObject_UTF8_String_Boolean
      (Closure         : GClosure;
       Return_Value    : Glib.Values.GValue;
       N_Params        : Glib.Guint;
       Params          : Glib.Values.C_GValues;
       Invocation_Hint : System.Address;
       User_Data       : System.Address)
   is
      pragma Unreferenced (N_Params, Invocation_Hint, User_Data);
      H   : constant Cb_GObject_UTF8_String_Boolean := Address_To_Cb (Get_Callback (Closure));
      Obj : constant Glib.Object.GObject := Glib.Object.Convert (Get_Data (Closure));
      V   : aliased Boolean;
   begin
      V := H (Obj, Unchecked_To_UTF8_String (Params, 1));
      Set_Value (Return_Value, V'Address);
   exception
      when E : others =>
         Set_Value (Return_Value, System.Null_Address);
         Process_Exception (E);
   end Marsh_GObject_UTF8_String_Boolean;

   --------------------------------------------------------------
   -- Marsh_Gdbus_Auth_Observer_Giostream_Gcredentials_Boolean --
   --------------------------------------------------------------

   procedure Marsh_Gdbus_Auth_Observer_Giostream_Gcredentials_Boolean
      (Closure         : GClosure;
       Return_Value    : Glib.Values.GValue;
       N_Params        : Glib.Guint;
       Params          : Glib.Values.C_GValues;
       Invocation_Hint : System.Address;
       User_Data       : System.Address)
   is
      pragma Unreferenced (N_Params, Invocation_Hint, User_Data);
      H   : constant Cb_Gdbus_Auth_Observer_Giostream_Gcredentials_Boolean := Address_To_Cb (Get_Callback (Closure));
      Obj : constant Gdbus_Auth_Observer := Gdbus_Auth_Observer (Unchecked_To_Object (Params, 0));
      V   : aliased Boolean;
   begin
      V := H (Obj, Unchecked_To_Giostream (Params, 1), Unchecked_To_Gcredentials (Params, 2));
      Set_Value (Return_Value, V'Address);
   exception
      when E : others =>
         Set_Value (Return_Value, System.Null_Address);
         Process_Exception (E);
   end Marsh_Gdbus_Auth_Observer_Giostream_Gcredentials_Boolean;

   ---------------------------------------------------
   -- Marsh_Gdbus_Auth_Observer_UTF8_String_Boolean --
   ---------------------------------------------------

   procedure Marsh_Gdbus_Auth_Observer_UTF8_String_Boolean
      (Closure         : GClosure;
       Return_Value    : Glib.Values.GValue;
       N_Params        : Glib.Guint;
       Params          : Glib.Values.C_GValues;
       Invocation_Hint : System.Address;
       User_Data       : System.Address)
   is
      pragma Unreferenced (N_Params, Invocation_Hint, User_Data);
      H   : constant Cb_Gdbus_Auth_Observer_UTF8_String_Boolean := Address_To_Cb (Get_Callback (Closure));
      Obj : constant Gdbus_Auth_Observer := Gdbus_Auth_Observer (Unchecked_To_Object (Params, 0));
      V   : aliased Boolean;
   begin
      V := H (Obj, Unchecked_To_UTF8_String (Params, 1));
      Set_Value (Return_Value, V'Address);
   exception
      when E : others =>
         Set_Value (Return_Value, System.Null_Address);
         Process_Exception (E);
   end Marsh_Gdbus_Auth_Observer_UTF8_String_Boolean;

   ------------------------
   -- On_Allow_Mechanism --
   ------------------------

   procedure On_Allow_Mechanism
      (Self  : not null access Gdbus_Auth_Observer_Record;
       Call  : Cb_Gdbus_Auth_Observer_UTF8_String_Boolean;
       After : Boolean := False)
   is
   begin
      Connect (Self, "allow-mechanism" & ASCII.NUL, Call, After);
   end On_Allow_Mechanism;

   ------------------------
   -- On_Allow_Mechanism --
   ------------------------

   procedure On_Allow_Mechanism
      (Self  : not null access Gdbus_Auth_Observer_Record;
       Call  : Cb_GObject_UTF8_String_Boolean;
       Slot  : not null access Glib.Object.GObject_Record'Class;
       After : Boolean := False)
   is
   begin
      Connect_Slot (Self, "allow-mechanism" & ASCII.NUL, Call, After, Slot);
   end On_Allow_Mechanism;

   -------------------------------------
   -- On_Authorize_Authenticated_Peer --
   -------------------------------------

   procedure On_Authorize_Authenticated_Peer
      (Self  : not null access Gdbus_Auth_Observer_Record;
       Call  : Cb_Gdbus_Auth_Observer_Giostream_Gcredentials_Boolean;
       After : Boolean := False)
   is
   begin
      Connect (Self, "authorize-authenticated-peer" & ASCII.NUL, Call, After);
   end On_Authorize_Authenticated_Peer;

   -------------------------------------
   -- On_Authorize_Authenticated_Peer --
   -------------------------------------

   procedure On_Authorize_Authenticated_Peer
      (Self  : not null access Gdbus_Auth_Observer_Record;
       Call  : Cb_GObject_Giostream_Gcredentials_Boolean;
       Slot  : not null access Glib.Object.GObject_Record'Class;
       After : Boolean := False)
   is
   begin
      Connect_Slot (Self, "authorize-authenticated-peer" & ASCII.NUL, Call, After, Slot);
   end On_Authorize_Authenticated_Peer;

end Glib.GDBus_AuthObserver;
