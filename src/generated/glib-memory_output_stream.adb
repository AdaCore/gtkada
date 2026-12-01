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
with Glib.Object;                use Glib.Object;
with Glib.Type_Conversion_Hooks; use Glib.Type_Conversion_Hooks;

package body Glib.Memory_Output_Stream is

   package Type_Conversion_Gmemory_Output_Stream is new Glib.Type_Conversion_Hooks.Hook_Registrator
     (Get_Type'Access, Gmemory_Output_Stream_Record);
   pragma Unreferenced (Type_Conversion_Gmemory_Output_Stream);

   -----------
   -- G_New --
   -----------

   procedure G_New
      (Self             : out Gmemory_Output_Stream;
       Data             : System.Address;
       Size             : Gsize;
       Realloc_Function : Grealloc_Func;
       Destroy_Function : Glib.G_Destroy_Notify_Address)
   is
   begin
      Self := new Gmemory_Output_Stream_Record;
      Glib.Memory_Output_Stream.Initialize (Self, Data, Size, Realloc_Function, Destroy_Function);
   end G_New;

   ---------------------
   -- G_New_Resizable --
   ---------------------

   procedure G_New_Resizable (Self : out Gmemory_Output_Stream) is
   begin
      Self := new Gmemory_Output_Stream_Record;
      Glib.Memory_Output_Stream.Initialize_Resizable (Self);
   end G_New_Resizable;

   -------------------------------
   -- Gmemory_Output_Stream_New --
   -------------------------------

   function Gmemory_Output_Stream_New
      (Data             : System.Address;
       Size             : Gsize;
       Realloc_Function : Grealloc_Func;
       Destroy_Function : Glib.G_Destroy_Notify_Address)
       return Gmemory_Output_Stream
   is
      Self : constant Gmemory_Output_Stream := new Gmemory_Output_Stream_Record;
   begin
      Glib.Memory_Output_Stream.Initialize (Self, Data, Size, Realloc_Function, Destroy_Function);
      return Self;
   end Gmemory_Output_Stream_New;

   -----------------------------------------
   -- Gmemory_Output_Stream_New_Resizable --
   -----------------------------------------

   function Gmemory_Output_Stream_New_Resizable return Gmemory_Output_Stream is
      Self : constant Gmemory_Output_Stream := new Gmemory_Output_Stream_Record;
   begin
      Glib.Memory_Output_Stream.Initialize_Resizable (Self);
      return Self;
   end Gmemory_Output_Stream_New_Resizable;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize
      (Self             : not null access Gmemory_Output_Stream_Record'Class;
       Data             : System.Address;
       Size             : Gsize;
       Realloc_Function : Grealloc_Func;
       Destroy_Function : Glib.G_Destroy_Notify_Address)
   is
      function Internal
         (Data             : System.Address;
          Size             : Gsize;
          Realloc_Function : Grealloc_Func;
          Destroy_Function : Glib.G_Destroy_Notify_Address)
          return System.Address;
      pragma Import (C, Internal, "g_memory_output_stream_new");
   begin
      if not Self.Is_Created then
         Set_Object (Self, Internal (Data, Size, Realloc_Function, Destroy_Function));
      end if;
   end Initialize;

   --------------------------
   -- Initialize_Resizable --
   --------------------------

   procedure Initialize_Resizable
      (Self : not null access Gmemory_Output_Stream_Record'Class)
   is
      function Internal return System.Address;
      pragma Import (C, Internal, "g_memory_output_stream_new_resizable");
   begin
      if not Self.Is_Created then
         Set_Object (Self, Internal);
      end if;
   end Initialize_Resizable;

   --------------
   -- Get_Data --
   --------------

   function Get_Data
      (Self : not null access Gmemory_Output_Stream_Record)
       return System.Address
   is
      function Internal (Self : System.Address) return System.Address;
      pragma Import (C, Internal, "g_memory_output_stream_get_data");
   begin
      return Internal (Get_Object (Self));
   end Get_Data;

   -------------------
   -- Get_Data_Size --
   -------------------

   function Get_Data_Size
      (Self : not null access Gmemory_Output_Stream_Record) return Gsize
   is
      function Internal (Self : System.Address) return Gsize;
      pragma Import (C, Internal, "g_memory_output_stream_get_data_size");
   begin
      return Internal (Get_Object (Self));
   end Get_Data_Size;

   --------------
   -- Get_Size --
   --------------

   function Get_Size
      (Self : not null access Gmemory_Output_Stream_Record) return Gsize
   is
      function Internal (Self : System.Address) return Gsize;
      pragma Import (C, Internal, "g_memory_output_stream_get_size");
   begin
      return Internal (Get_Object (Self));
   end Get_Size;

   --------------------
   -- Steal_As_Bytes --
   --------------------

   function Steal_As_Bytes
      (Self : not null access Gmemory_Output_Stream_Record)
       return Glib.Bytes.Gbytes
   is
      function Internal (Self : System.Address) return System.Address;
      pragma Import (C, Internal, "g_memory_output_stream_steal_as_bytes");
   begin
      return From_Object (Internal (Get_Object (Self)));
   end Steal_As_Bytes;

   ----------------
   -- Steal_Data --
   ----------------

   function Steal_Data
      (Self : not null access Gmemory_Output_Stream_Record)
       return System.Address
   is
      function Internal (Self : System.Address) return System.Address;
      pragma Import (C, Internal, "g_memory_output_stream_steal_data");
   begin
      return Internal (Get_Object (Self));
   end Steal_Data;

end Glib.Memory_Output_Stream;
