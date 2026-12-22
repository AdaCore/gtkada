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
with Gtkada.Bindings;            use Gtkada.Bindings;
pragma Warnings(Off);  --  might be unused
with Gtkada.Types;               use Gtkada.Types;
pragma Warnings(On);

use type Glib.Error.GError;

package body Gdk.GLTexture is

   procedure C_G_Loadable_Icon_Load_Async
      (Self        : System.Address;
       Size        : Glib.Gint;
       Cancellable : System.Address;
       Callback    : System.Address;
       User_Data   : System.Address);
   pragma Import (C, C_G_Loadable_Icon_Load_Async, "g_loadable_icon_load_async");
   --  Loads an icon asynchronously. To finish this function, see
   --  Glib.Loadable_Icon.Load_Finish. For the synchronous, blocking version of
   --  this function, see Glib.Loadable_Icon.Load.
   --  @param Size an integer.
   --  @param Cancellable optional Glib.Cancellable.Gcancellable object, null
   --  to ignore.
   --  @param Callback a Gasync_Ready_Callback to call when the request is
   --  satisfied
   --  @param User_Data the data to pass to callback function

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

   package Type_Conversion_Gdk_Gltexture is new Glib.Type_Conversion_Hooks.Hook_Registrator
     (Get_Type'Access, Gdk_Gltexture_Record);
   pragma Unreferenced (Type_Conversion_Gdk_Gltexture);

   -----------------------
   -- Gdk_Gltexture_New --
   -----------------------

   function Gdk_Gltexture_New
      (Context : not null access Gdk.GLContext.Gdk_GLContext_Record'Class;
       Id      : Guint;
       Width   : Glib.Gint;
       Height  : Glib.Gint;
       Destroy : Glib.G_Destroy_Notify_Address;
       Data    : System.Address) return Gdk_Gltexture
   is
      Self : constant Gdk_Gltexture := new Gdk_Gltexture_Record;
   begin
      Gdk.GLTexture.Initialize (Self, Context, Id, Width, Height, Destroy, Data);
      return Self;
   end Gdk_Gltexture_New;

   -------------
   -- Gdk_New --
   -------------

   procedure Gdk_New
      (Self    : out Gdk_Gltexture;
       Context : not null access Gdk.GLContext.Gdk_GLContext_Record'Class;
       Id      : Guint;
       Width   : Glib.Gint;
       Height  : Glib.Gint;
       Destroy : Glib.G_Destroy_Notify_Address;
       Data    : System.Address)
   is
   begin
      Self := new Gdk_Gltexture_Record;
      Gdk.GLTexture.Initialize (Self, Context, Id, Width, Height, Destroy, Data);
   end Gdk_New;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize
      (Self    : not null access Gdk_Gltexture_Record'Class;
       Context : not null access Gdk.GLContext.Gdk_GLContext_Record'Class;
       Id      : Guint;
       Width   : Glib.Gint;
       Height  : Glib.Gint;
       Destroy : Glib.G_Destroy_Notify_Address;
       Data    : System.Address)
   is
      function Internal
         (Context : System.Address;
          Id      : Guint;
          Width   : Glib.Gint;
          Height  : Glib.Gint;
          Destroy : Glib.G_Destroy_Notify_Address;
          Data    : System.Address) return System.Address;
      pragma Import (C, Internal, "gdk_gl_texture_new");
   begin
      if not Self.Is_Created then
         Set_Object (Self, Internal (Get_Object (Context), Id, Width, Height, Destroy, Data));
      end if;
   end Initialize;

   ----------------
   -- Load_Async --
   ----------------

   procedure Load_Async
      (Self        : not null access Gdk_Gltexture_Record;
       Size        : Glib.Gint;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback    : Gasync_Ready_Callback)
   is
   begin
      if Callback = null then
         C_G_Loadable_Icon_Load_Async (Get_Object (Self), Size, Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
      else
         C_G_Loadable_Icon_Load_Async (Get_Object (Self), Size, Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
      end if;
   end Load_Async;

   -------------
   -- Release --
   -------------

   procedure Release (Self : not null access Gdk_Gltexture_Record) is
      procedure Internal (Self : System.Address);
      pragma Import (C, Internal, "gdk_gl_texture_release");
   begin
      Internal (Get_Object (Self));
   end Release;

   ---------------------------
   -- Compute_Concrete_Size --
   ---------------------------

   procedure Compute_Concrete_Size
      (Self             : not null access Gdk_Gltexture_Record;
       Specified_Width  : Gdouble;
       Specified_Height : Gdouble;
       Default_Width    : Gdouble;
       Default_Height   : Gdouble;
       Concrete_Width   : out Gdouble;
       Concrete_Height  : out Gdouble)
   is
      procedure Internal
         (Self             : System.Address;
          Specified_Width  : Gdouble;
          Specified_Height : Gdouble;
          Default_Width    : Gdouble;
          Default_Height   : Gdouble;
          Concrete_Width   : out Gdouble;
          Concrete_Height  : out Gdouble);
      pragma Import (C, Internal, "gdk_paintable_compute_concrete_size");
   begin
      Internal (Get_Object (Self), Specified_Width, Specified_Height, Default_Width, Default_Height, Concrete_Width, Concrete_Height);
   end Compute_Concrete_Size;

   -----------------------
   -- Get_Current_Image --
   -----------------------

   function Get_Current_Image
      (Self : not null access Gdk_Gltexture_Record)
       return Gdk.Paintable.Gdk_Paintable
   is
      function Internal
         (Self : System.Address) return Gdk.Paintable.Gdk_Paintable;
      pragma Import (C, Internal, "gdk_paintable_get_current_image");
   begin
      return Internal (Get_Object (Self));
   end Get_Current_Image;

   ---------------
   -- Get_Flags --
   ---------------

   function Get_Flags
      (Self : not null access Gdk_Gltexture_Record)
       return Gdk.Paintable.Gdk_Paintable_Flags
   is
      function Internal
         (Self : System.Address) return Gdk.Paintable.Gdk_Paintable_Flags;
      pragma Import (C, Internal, "gdk_paintable_get_flags");
   begin
      return Internal (Get_Object (Self));
   end Get_Flags;

   --------------------------------
   -- Get_Intrinsic_Aspect_Ratio --
   --------------------------------

   function Get_Intrinsic_Aspect_Ratio
      (Self : not null access Gdk_Gltexture_Record) return Gdouble
   is
      function Internal (Self : System.Address) return Gdouble;
      pragma Import (C, Internal, "gdk_paintable_get_intrinsic_aspect_ratio");
   begin
      return Internal (Get_Object (Self));
   end Get_Intrinsic_Aspect_Ratio;

   --------------------------
   -- Get_Intrinsic_Height --
   --------------------------

   function Get_Intrinsic_Height
      (Self : not null access Gdk_Gltexture_Record) return Glib.Gint
   is
      function Internal (Self : System.Address) return Glib.Gint;
      pragma Import (C, Internal, "gdk_paintable_get_intrinsic_height");
   begin
      return Internal (Get_Object (Self));
   end Get_Intrinsic_Height;

   -------------------------
   -- Get_Intrinsic_Width --
   -------------------------

   function Get_Intrinsic_Width
      (Self : not null access Gdk_Gltexture_Record) return Glib.Gint
   is
      function Internal (Self : System.Address) return Glib.Gint;
      pragma Import (C, Internal, "gdk_paintable_get_intrinsic_width");
   begin
      return Internal (Get_Object (Self));
   end Get_Intrinsic_Width;

   -------------------------
   -- Invalidate_Contents --
   -------------------------

   procedure Invalidate_Contents
      (Self : not null access Gdk_Gltexture_Record)
   is
      procedure Internal (Self : System.Address);
      pragma Import (C, Internal, "gdk_paintable_invalidate_contents");
   begin
      Internal (Get_Object (Self));
   end Invalidate_Contents;

   ---------------------
   -- Invalidate_Size --
   ---------------------

   procedure Invalidate_Size (Self : not null access Gdk_Gltexture_Record) is
      procedure Internal (Self : System.Address);
      pragma Import (C, Internal, "gdk_paintable_invalidate_size");
   begin
      Internal (Get_Object (Self));
   end Invalidate_Size;

   ----------
   -- Load --
   ----------

   function Load
      (Self        : not null access Gdk_Gltexture_Record;
       Size        : Glib.Gint;
       The_Type    : access Ada.Strings.Unbounded.Unbounded_String := null;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError)
       return Glib.Input_Stream.Ginput_Stream
   is
      function Internal
         (Self        : System.Address;
          Size        : Glib.Gint;
          The_Type    : access Gtkada.Types.Chars_Ptr;
          Cancellable : System.Address;
          Acc_Error   : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_loadable_icon_load");
      Acc_Error          : aliased Glib.Error.GError;
      Return_Obj         : Glib.Input_Stream.Ginput_Stream;
      Tmp_The_Type       : aliased Gtkada.Types.Chars_Ptr := Gtkada.Types.Null_Ptr;
      Acc_The_Type       : constant access Gtkada.Types.Chars_Ptr := (if The_Type /= null then Tmp_The_Type'Access else null);
      Stub_Ginput_Stream : Glib.Input_Stream.Ginput_Stream_Record;
      Tmp_Return         : System.Address;
   begin
      Tmp_Return := Internal (Get_Object (Self), Size, Acc_The_Type, Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
      if The_Type /= null then
         The_Type.all := Ada.Strings.Unbounded.To_Unbounded_String (Gtkada.Bindings.Value_And_Free (Tmp_The_Type));
      end if;
      Error := Acc_Error;
      if Error = null then
         Return_Obj := Glib.Input_Stream.Ginput_Stream (Get_User_Data (Tmp_Return, Stub_Ginput_Stream));
      end if;
      return Return_Obj;
   end Load;

   -----------------
   -- Load_Finish --
   -----------------

   function Load_Finish
      (Self     : not null access Gdk_Gltexture_Record;
       Res      : Glib.G_Async_Result;
       The_Type : access Ada.Strings.Unbounded.Unbounded_String := null;
       Error    : out Glib.Error.GError)
       return Glib.Input_Stream.Ginput_Stream
   is
      function Internal
         (Self      : System.Address;
          Res       : Glib.G_Async_Result;
          The_Type  : access Gtkada.Types.Chars_Ptr;
          Acc_Error : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_loadable_icon_load_finish");
      Acc_Error          : aliased Glib.Error.GError;
      Return_Obj         : Glib.Input_Stream.Ginput_Stream;
      Tmp_The_Type       : aliased Gtkada.Types.Chars_Ptr := Gtkada.Types.Null_Ptr;
      Acc_The_Type       : constant access Gtkada.Types.Chars_Ptr := (if The_Type /= null then Tmp_The_Type'Access else null);
      Stub_Ginput_Stream : Glib.Input_Stream.Ginput_Stream_Record;
      Tmp_Return         : System.Address;
   begin
      Tmp_Return := Internal (Get_Object (Self), Res, Acc_The_Type, Acc_Error'Access);
      if The_Type /= null then
         The_Type.all := Ada.Strings.Unbounded.To_Unbounded_String (Gtkada.Bindings.Value_And_Free (Tmp_The_Type));
      end if;
      Error := Acc_Error;
      if Error = null then
         Return_Obj := Glib.Input_Stream.Ginput_Stream (Get_User_Data (Tmp_Return, Stub_Ginput_Stream));
      end if;
      return Return_Obj;
   end Load_Finish;

   --------------
   -- Snapshot --
   --------------

   procedure Snapshot
      (Self     : not null access Gdk_Gltexture_Record;
       Snapshot : not null access Gdk.Snapshot.Gdk_Snapshot_Record'Class;
       Width    : Gdouble;
       Height   : Gdouble)
   is
      procedure Internal
         (Self     : System.Address;
          Snapshot : System.Address;
          Width    : Gdouble;
          Height   : Gdouble);
      pragma Import (C, Internal, "gdk_paintable_snapshot");
   begin
      Internal (Get_Object (Self), Get_Object (Snapshot), Width, Height);
   end Snapshot;

end Gdk.GLTexture;
