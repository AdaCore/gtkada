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

package body Glib.File_Input_Stream is

   procedure C_G_File_Input_Stream_Query_Info_Async
      (Self        : System.Address;
       Attributes  : Gtkada.Types.Chars_Ptr;
       Io_Priority : Glib.Gint;
       Cancellable : System.Address;
       Callback    : System.Address;
       User_Data   : System.Address);
   pragma Import (C, C_G_File_Input_Stream_Query_Info_Async, "g_file_input_stream_query_info_async");
   --  Queries the stream information asynchronously. When the operation is
   --  finished Callback will be called. You can then call
   --  Glib.File_Input_Stream.Query_Info_Finish to get the result of the
   --  operation.
   --  For the synchronous version of this function, see
   --  Glib.File_Input_Stream.Query_Info.
   --  If Cancellable is not null, then the operation can be cancelled by
   --  triggering the cancellable object from another thread. If the operation
   --  was cancelled, the error G_IO_ERROR_CANCELLED will be set
   --  @param Attributes a file attribute query string.
   --  @param Io_Priority the [I/O priority][io-priority] of the request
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

   package Type_Conversion_Gfile_Input_Stream is new Glib.Type_Conversion_Hooks.Hook_Registrator
     (Get_Type'Access, Gfile_Input_Stream_Record);
   pragma Unreferenced (Type_Conversion_Gfile_Input_Stream);

   ----------------
   -- Query_Info --
   ----------------

   function Query_Info
      (Self        : not null access Gfile_Input_Stream_Record;
       Attributes  : UTF8_String;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError) return Glib.File_Info.Gfile_Info
   is
      function Internal
         (Self        : System.Address;
          Attributes  : Gtkada.Types.Chars_Ptr;
          Cancellable : System.Address;
          Acc_Error   : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_file_input_stream_query_info");
      Acc_Error       : aliased Glib.Error.GError;
      Return_Obj      : Glib.File_Info.Gfile_Info;
      Tmp_Attributes  : Gtkada.Types.Chars_Ptr := New_String (Attributes);
      Stub_Gfile_Info : Glib.File_Info.Gfile_Info_Record;
      Tmp_Return      : System.Address;
   begin
      Tmp_Return := Internal (Get_Object (Self), Tmp_Attributes, Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
      Error := Acc_Error;
      Free (Tmp_Attributes);
      if Error = null then
         Return_Obj := Glib.File_Info.Gfile_Info (Get_User_Data (Tmp_Return, Stub_Gfile_Info));
      end if;
      return Return_Obj;
   end Query_Info;

   ----------------------
   -- Query_Info_Async --
   ----------------------

   procedure Query_Info_Async
      (Self        : not null access Gfile_Input_Stream_Record;
       Attributes  : UTF8_String;
       Io_Priority : Glib.Gint;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback    : Gasync_Ready_Callback)
   is
      Tmp_Attributes : Gtkada.Types.Chars_Ptr := New_String (Attributes);
   begin
      if Callback = null then
         C_G_File_Input_Stream_Query_Info_Async (Get_Object (Self), Tmp_Attributes, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
         Free (Tmp_Attributes);
      else
         C_G_File_Input_Stream_Query_Info_Async (Get_Object (Self), Tmp_Attributes, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
         Free (Tmp_Attributes);
      end if;
   end Query_Info_Async;

   -----------------------
   -- Query_Info_Finish --
   -----------------------

   function Query_Info_Finish
      (Self   : not null access Gfile_Input_Stream_Record;
       Result : Glib.G_Async_Result;
       Error  : out Glib.Error.GError) return Glib.File_Info.Gfile_Info
   is
      function Internal
         (Self      : System.Address;
          Result    : Glib.G_Async_Result;
          Acc_Error : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_file_input_stream_query_info_finish");
      Acc_Error       : aliased Glib.Error.GError;
      Return_Obj      : Glib.File_Info.Gfile_Info;
      Stub_Gfile_Info : Glib.File_Info.Gfile_Info_Record;
      Tmp_Return      : System.Address;
   begin
      Tmp_Return := Internal (Get_Object (Self), Result, Acc_Error'Access);
      Error := Acc_Error;
      if Error = null then
         Return_Obj := Glib.File_Info.Gfile_Info (Get_User_Data (Tmp_Return, Stub_Gfile_Info));
      end if;
      return Return_Obj;
   end Query_Info_Finish;

end Glib.File_Input_Stream;
