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
pragma Warnings(Off);  --  might be unused
with Gtkada.Bindings;            use Gtkada.Bindings;
with Gtkada.Types;               use Gtkada.Types;
pragma Warnings(On);

use type Glib.Error.GError;

package body Gtk.Color_Dialog is

   procedure C_Gtk_Color_Dialog_Choose_Rgba
      (Self          : System.Address;
       Parent        : System.Address;
       Initial_Color : System.Address;
       Cancellable   : System.Address;
       Callback      : System.Address;
       User_Data     : System.Address);
   pragma Import (C, C_Gtk_Color_Dialog_Choose_Rgba, "gtk_color_dialog_choose_rgba");
   --  Presents a color chooser dialog to the user.
   --  Since: gtk+ 4.10
   --  @param Parent the parent window
   --  @param Initial_Color the color to select initially
   --  @param Cancellable a cancellable to cancel the operation
   --  @param Callback a callback to call when the operation is complete
   --  @param User_Data data to pass to Callback

   function To_Gasync_Ready_Callback is new Ada.Unchecked_Conversion
     (System.Address, Gasync_Ready_Callback);

   function To_Address is new Ada.Unchecked_Conversion
     (Gasync_Ready_Callback, System.Address);

   procedure Internal_Gasync_Ready_Callback
      (Source_Object : System.Address;
       Res           : Glib.G_Async_Result;
       Data          : System.Address);
   pragma Convention (C, Internal_Gasync_Ready_Callback);
   --  @param Source_Object the object the asynchronous operation was started
   --  with.
   --  @param Res a Glib.G_Async_Result.
   --  @param Data user data passed to the callback.

   ------------------------------------
   -- Internal_Gasync_Ready_Callback --
   ------------------------------------

   procedure Internal_Gasync_Ready_Callback
      (Source_Object : System.Address;
       Res           : Glib.G_Async_Result;
       Data          : System.Address)
   is
      Func         : constant Gasync_Ready_Callback := To_Gasync_Ready_Callback (Data);
      Stub_GObject : Glib.Object.GObject_Record;
   begin
      Func (Get_User_Data (Source_Object, Stub_GObject), Res);
   exception when E : others => Process_Exception (E);
   end Internal_Gasync_Ready_Callback;

   package Type_Conversion_Gtk_Color_Dialog is new Glib.Type_Conversion_Hooks.Hook_Registrator
     (Get_Type'Access, Gtk_Color_Dialog_Record);
   pragma Unreferenced (Type_Conversion_Gtk_Color_Dialog);

   --------------------------
   -- Gtk_Color_Dialog_New --
   --------------------------

   function Gtk_Color_Dialog_New return Gtk_Color_Dialog is
      Self : constant Gtk_Color_Dialog := new Gtk_Color_Dialog_Record;
   begin
      Gtk.Color_Dialog.Initialize (Self);
      return Self;
   end Gtk_Color_Dialog_New;

   -------------
   -- Gtk_New --
   -------------

   procedure Gtk_New (Self : out Gtk_Color_Dialog) is
   begin
      Self := new Gtk_Color_Dialog_Record;
      Gtk.Color_Dialog.Initialize (Self);
   end Gtk_New;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize
      (Self : not null access Gtk_Color_Dialog_Record'Class)
   is
      function Internal return System.Address;
      pragma Import (C, Internal, "gtk_color_dialog_new");
   begin
      if not Self.Is_Created then
         Set_Object (Self, Internal);
      end if;
   end Initialize;

   -----------------
   -- Choose_Rgba --
   -----------------

   procedure Choose_Rgba
      (Self          : not null access Gtk_Color_Dialog_Record;
       Parent        : access Gtk.Window.Gtk_Window_Record'Class;
       Initial_Color : Gdk.RGBA.Gdk_RGBA;
       Cancellable   : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback      : Gasync_Ready_Callback)
   is
   begin
      if Callback = null then
         C_Gtk_Color_Dialog_Choose_Rgba (Get_Object (Self), Get_Object_Or_Null (GObject (Parent)), Gdk.RGBA.Gdk_RGBA_Or_Null (Initial_Color'Address), Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
      else
         C_Gtk_Color_Dialog_Choose_Rgba (Get_Object (Self), Get_Object_Or_Null (GObject (Parent)), Gdk.RGBA.Gdk_RGBA_Or_Null (Initial_Color'Address), Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
      end if;
   end Choose_Rgba;

   ------------------------
   -- Choose_Rgba_Finish --
   ------------------------

   function Choose_Rgba_Finish
      (Self   : not null access Gtk_Color_Dialog_Record;
       Result : Glib.G_Async_Result;
       Error  : out Glib.Error.GError) return Gdk.RGBA.Gdk_RGBA
   is
      function Internal
         (Self   : System.Address;
          Result : Glib.G_Async_Result;
          Error  : access Glib.Error.GError) return Gdk.RGBA.Gdk_RGBA_Access;
      pragma Import (C, Internal, "gtk_color_dialog_choose_rgba_finish");
      --  gtk_color_dialog_choose_rgba_finish returns a newly allocated
      --  GdkRGBA* (transfer full), or NULL when the dialog was dismissed,
      --  in which case it sets Error.
      Acc_Error  : aliased Glib.Error.GError := null;
      Color      : constant Gdk.RGBA.Gdk_RGBA_Access :=
        Internal (Get_Object (Self), Result, Acc_Error'Access);
   begin
      Error := Acc_Error;
      if Color = null then
         --  Dismissed (or failed): report no colour. The caller treats
         --  Null_RGBA as "no colour chosen".
         return Gdk.RGBA.Null_RGBA;
      elsif Error /= null then
         --  Failure and non-null value
         Gdk.RGBA.Free (Color);
         return Gdk.RGBA.Null_RGBA;
      end if;

      declare
         Value : constant Gdk.RGBA.Gdk_RGBA := Color.all;
      begin
         --  Release the owned copy with GDK's destructor, not g_free
         Gdk.RGBA.Free (Color);
         return Value;
      end;
   end Choose_Rgba_Finish;

   ---------------
   -- Get_Modal --
   ---------------

   function Get_Modal
      (Self : not null access Gtk_Color_Dialog_Record) return Boolean
   is
      function Internal (Self : System.Address) return Glib.Gboolean;
      pragma Import (C, Internal, "gtk_color_dialog_get_modal");
   begin
      return Internal (Get_Object (Self)) /= 0;
   end Get_Modal;

   ---------------
   -- Get_Title --
   ---------------

   function Get_Title
      (Self : not null access Gtk_Color_Dialog_Record) return UTF8_String
   is
      function Internal
         (Self : System.Address) return Gtkada.Types.Chars_Ptr;
      pragma Import (C, Internal, "gtk_color_dialog_get_title");
   begin
      return Gtkada.Bindings.Value_Allowing_Null (Internal (Get_Object (Self)));
   end Get_Title;

   --------------------
   -- Get_With_Alpha --
   --------------------

   function Get_With_Alpha
      (Self : not null access Gtk_Color_Dialog_Record) return Boolean
   is
      function Internal (Self : System.Address) return Glib.Gboolean;
      pragma Import (C, Internal, "gtk_color_dialog_get_with_alpha");
   begin
      return Internal (Get_Object (Self)) /= 0;
   end Get_With_Alpha;

   ---------------
   -- Set_Modal --
   ---------------

   procedure Set_Modal
      (Self  : not null access Gtk_Color_Dialog_Record;
       Modal : Boolean)
   is
      procedure Internal (Self : System.Address; Modal : Glib.Gboolean);
      pragma Import (C, Internal, "gtk_color_dialog_set_modal");
   begin
      Internal (Get_Object (Self), Boolean'Pos (Modal));
   end Set_Modal;

   ---------------
   -- Set_Title --
   ---------------

   procedure Set_Title
      (Self  : not null access Gtk_Color_Dialog_Record;
       Title : UTF8_String)
   is
      procedure Internal
         (Self  : System.Address;
          Title : Gtkada.Types.Chars_Ptr);
      pragma Import (C, Internal, "gtk_color_dialog_set_title");
      Tmp_Title : Gtkada.Types.Chars_Ptr := New_String (Title);
   begin
      Internal (Get_Object (Self), Tmp_Title);
      Free (Tmp_Title);
   end Set_Title;

   --------------------
   -- Set_With_Alpha --
   --------------------

   procedure Set_With_Alpha
      (Self       : not null access Gtk_Color_Dialog_Record;
       With_Alpha : Boolean)
   is
      procedure Internal (Self : System.Address; With_Alpha : Glib.Gboolean);
      pragma Import (C, Internal, "gtk_color_dialog_set_with_alpha");
   begin
      Internal (Get_Object (Self), Boolean'Pos (With_Alpha));
   end Set_With_Alpha;

end Gtk.Color_Dialog;
