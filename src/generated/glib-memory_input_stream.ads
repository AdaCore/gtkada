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

--  Glib.Memory_Input_Stream.Gmemory_Input_Stream is a class for using
--  arbitrary memory chunks as input for GIO streaming input operations.
--
--  As of GLib 2.34, Glib.Memory_Input_Stream.Gmemory_Input_Stream implements
--  Gpollable.Input_Stream.Gpollable_Input_Stream.

pragma Warnings (Off, "*is already use-visible*");
with Glib.Bytes;        use Glib.Bytes;
with Glib.Input_Stream; use Glib.Input_Stream;

package Glib.Memory_Input_Stream is

   type Gmemory_Input_Stream_Record is new Ginput_Stream_Record with null record;
   type Gmemory_Input_Stream is access all Gmemory_Input_Stream_Record'Class;

   ------------------
   -- Constructors --
   ------------------

   procedure G_New (Self : out Gmemory_Input_Stream);
   --  Creates a new empty Glib.Memory_Input_Stream.Gmemory_Input_Stream.

   procedure Initialize
      (Self : not null access Gmemory_Input_Stream_Record'Class);
   --  Creates a new empty Glib.Memory_Input_Stream.Gmemory_Input_Stream.
   --  Initialize does nothing if the object was already created with another
   --  call to Initialize* or G_New.

   function Gmemory_Input_Stream_New return Gmemory_Input_Stream;
   --  Creates a new empty Glib.Memory_Input_Stream.Gmemory_Input_Stream.

   procedure G_New_From_Bytes
      (Self  : out Gmemory_Input_Stream;
       Bytes : Glib.Bytes.Gbytes);
   --  Creates a new Glib.Memory_Input_Stream.Gmemory_Input_Stream with data
   --  from the given Bytes.
   --  Since: gtk+ 2.34
   --  @param Bytes a Glib.Bytes.Gbytes

   procedure Initialize_From_Bytes
      (Self  : not null access Gmemory_Input_Stream_Record'Class;
       Bytes : Glib.Bytes.Gbytes);
   --  Creates a new Glib.Memory_Input_Stream.Gmemory_Input_Stream with data
   --  from the given Bytes.
   --  Since: gtk+ 2.34
   --  Initialize_From_Bytes does nothing if the object was already created
   --  with another call to Initialize* or G_New.
   --  @param Bytes a Glib.Bytes.Gbytes

   function Gmemory_Input_Stream_New_From_Bytes
      (Bytes : Glib.Bytes.Gbytes) return Gmemory_Input_Stream;
   --  Creates a new Glib.Memory_Input_Stream.Gmemory_Input_Stream with data
   --  from the given Bytes.
   --  Since: gtk+ 2.34
   --  @param Bytes a Glib.Bytes.Gbytes

   procedure G_New_From_Data
      (Self    : out Gmemory_Input_Stream;
       Data    : Guint8_Array;
       Len     : Gssize;
       Destroy : Glib.G_Destroy_Notify_Address);
   --  Creates a new Glib.Memory_Input_Stream.Gmemory_Input_Stream with data
   --  in memory of a given size.
   --  The method takes ownership of Data, so it cannot be backed by
   --  short-lived storage or a local array. The method automatically calls
   --  Destroy when the array is no longer needed.
   --  @param Data input data
   --  @param Len length of the data, may be -1 if Data is a nul-terminated
   --  string
   --  @param Destroy function that is called to free Data, or null

   procedure Initialize_From_Data
      (Self    : not null access Gmemory_Input_Stream_Record'Class;
       Data    : Guint8_Array;
       Len     : Gssize;
       Destroy : Glib.G_Destroy_Notify_Address);
   --  Creates a new Glib.Memory_Input_Stream.Gmemory_Input_Stream with data
   --  in memory of a given size.
   --  The method takes ownership of Data, so it cannot be backed by
   --  short-lived storage or a local array. The method automatically calls
   --  Destroy when the array is no longer needed.
   --  Initialize_From_Data does nothing if the object was already created
   --  with another call to Initialize* or G_New.
   --  @param Data input data
   --  @param Len length of the data, may be -1 if Data is a nul-terminated
   --  string
   --  @param Destroy function that is called to free Data, or null

   function Gmemory_Input_Stream_New_From_Data
      (Data    : Guint8_Array;
       Len     : Gssize;
       Destroy : Glib.G_Destroy_Notify_Address) return Gmemory_Input_Stream;
   --  Creates a new Glib.Memory_Input_Stream.Gmemory_Input_Stream with data
   --  in memory of a given size.
   --  The method takes ownership of Data, so it cannot be backed by
   --  short-lived storage or a local array. The method automatically calls
   --  Destroy when the array is no longer needed.
   --  @param Data input data
   --  @param Len length of the data, may be -1 if Data is a nul-terminated
   --  string
   --  @param Destroy function that is called to free Data, or null

   function Get_Type return Glib.GType;
   pragma Import (C, Get_Type, "g_memory_input_stream_get_type");

   -------------
   -- Methods --
   -------------

   procedure Add_Bytes
      (Self  : not null access Gmemory_Input_Stream_Record;
       Bytes : Glib.Bytes.Gbytes);
   --  Appends Bytes to data that can be read from the input stream.
   --  Since: gtk+ 2.34
   --  @param Bytes input data

   procedure Add_Data
      (Self    : not null access Gmemory_Input_Stream_Record;
       Data    : Guint8_Array;
       Len     : Gssize;
       Destroy : Glib.G_Destroy_Notify_Address);
   --  Appends Data to data that can be read from the input stream
   --  @param Data input data
   --  @param Len length of the data, may be -1 if Data is a nul-terminated
   --  string
   --  @param Destroy function that is called to free Data, or null

end Glib.Memory_Input_Stream;
