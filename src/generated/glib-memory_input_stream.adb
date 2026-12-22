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

package body Glib.Memory_Input_Stream is

   package Type_Conversion_Gmemory_Input_Stream is new Glib.Type_Conversion_Hooks.Hook_Registrator
     (Get_Type'Access, Gmemory_Input_Stream_Record);
   pragma Unreferenced (Type_Conversion_Gmemory_Input_Stream);

   -----------
   -- G_New --
   -----------

   procedure G_New (Self : out Gmemory_Input_Stream) is
   begin
      Self := new Gmemory_Input_Stream_Record;
      Glib.Memory_Input_Stream.Initialize (Self);
   end G_New;

   ----------------------
   -- G_New_From_Bytes --
   ----------------------

   procedure G_New_From_Bytes
      (Self  : out Gmemory_Input_Stream;
       Bytes : Glib.Bytes.Gbytes)
   is
   begin
      Self := new Gmemory_Input_Stream_Record;
      Glib.Memory_Input_Stream.Initialize_From_Bytes (Self, Bytes);
   end G_New_From_Bytes;

   ---------------------
   -- G_New_From_Data --
   ---------------------

   procedure G_New_From_Data
      (Self    : out Gmemory_Input_Stream;
       Data    : Guint8_Array;
       Len     : Gssize;
       Destroy : Glib.G_Destroy_Notify_Address)
   is
   begin
      Self := new Gmemory_Input_Stream_Record;
      Glib.Memory_Input_Stream.Initialize_From_Data (Self, Data, Len, Destroy);
   end G_New_From_Data;

   ------------------------------
   -- Gmemory_Input_Stream_New --
   ------------------------------

   function Gmemory_Input_Stream_New return Gmemory_Input_Stream is
      Self : constant Gmemory_Input_Stream := new Gmemory_Input_Stream_Record;
   begin
      Glib.Memory_Input_Stream.Initialize (Self);
      return Self;
   end Gmemory_Input_Stream_New;

   -----------------------------------------
   -- Gmemory_Input_Stream_New_From_Bytes --
   -----------------------------------------

   function Gmemory_Input_Stream_New_From_Bytes
      (Bytes : Glib.Bytes.Gbytes) return Gmemory_Input_Stream
   is
      Self : constant Gmemory_Input_Stream := new Gmemory_Input_Stream_Record;
   begin
      Glib.Memory_Input_Stream.Initialize_From_Bytes (Self, Bytes);
      return Self;
   end Gmemory_Input_Stream_New_From_Bytes;

   ----------------------------------------
   -- Gmemory_Input_Stream_New_From_Data --
   ----------------------------------------

   function Gmemory_Input_Stream_New_From_Data
      (Data    : Guint8_Array;
       Len     : Gssize;
       Destroy : Glib.G_Destroy_Notify_Address) return Gmemory_Input_Stream
   is
      Self : constant Gmemory_Input_Stream := new Gmemory_Input_Stream_Record;
   begin
      Glib.Memory_Input_Stream.Initialize_From_Data (Self, Data, Len, Destroy);
      return Self;
   end Gmemory_Input_Stream_New_From_Data;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize
      (Self : not null access Gmemory_Input_Stream_Record'Class)
   is
      function Internal return System.Address;
      pragma Import (C, Internal, "g_memory_input_stream_new");
   begin
      if not Self.Is_Created then
         Set_Object (Self, Internal);
      end if;
   end Initialize;

   ---------------------------
   -- Initialize_From_Bytes --
   ---------------------------

   procedure Initialize_From_Bytes
      (Self  : not null access Gmemory_Input_Stream_Record'Class;
       Bytes : Glib.Bytes.Gbytes)
   is
      function Internal (Bytes : System.Address) return System.Address;
      pragma Import (C, Internal, "g_memory_input_stream_new_from_bytes");
   begin
      if not Self.Is_Created then
         Set_Object (Self, Internal (Get_Object (Bytes)));
      end if;
   end Initialize_From_Bytes;

   --------------------------
   -- Initialize_From_Data --
   --------------------------

   procedure Initialize_From_Data
      (Self    : not null access Gmemory_Input_Stream_Record'Class;
       Data    : Guint8_Array;
       Len     : Gssize;
       Destroy : Glib.G_Destroy_Notify_Address)
   is
      function Internal
         (Data    : System.Address;
          Len     : Gssize;
          Destroy : Glib.G_Destroy_Notify_Address) return System.Address;
      pragma Import (C, Internal, "g_memory_input_stream_new_from_data");
   begin
      if not Self.Is_Created then
         Set_Object (Self, Internal (Data'Address, Len, Destroy));
      end if;
   end Initialize_From_Data;

   ---------------
   -- Add_Bytes --
   ---------------

   procedure Add_Bytes
      (Self  : not null access Gmemory_Input_Stream_Record;
       Bytes : Glib.Bytes.Gbytes)
   is
      procedure Internal (Self : System.Address; Bytes : System.Address);
      pragma Import (C, Internal, "g_memory_input_stream_add_bytes");
   begin
      Internal (Get_Object (Self), Get_Object (Bytes));
   end Add_Bytes;

   --------------
   -- Add_Data --
   --------------

   procedure Add_Data
      (Self    : not null access Gmemory_Input_Stream_Record;
       Data    : Guint8_Array;
       Len     : Gssize;
       Destroy : Glib.G_Destroy_Notify_Address)
   is
      procedure Internal
         (Self    : System.Address;
          Data    : System.Address;
          Len     : Gssize;
          Destroy : Glib.G_Destroy_Notify_Address);
      pragma Import (C, Internal, "g_memory_input_stream_add_data");
   begin
      Internal (Get_Object (Self), Data'Address, Len, Destroy);
   end Add_Data;

end Glib.Memory_Input_Stream;
