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

--  Glib.Memory_Output_Stream.Gmemory_Output_Stream is a class for using
--  arbitrary memory chunks as output for GIO streaming output operations.
--
--  As of GLib 2.34, Glib.Memory_Output_Stream.Gmemory_Output_Stream trivially
--  implements Gpollable.Output_Stream.Gpollable_Output_Stream: it always polls
--  as ready.

pragma Warnings (Off, "*is already use-visible*");
with Glib.Bytes;         use Glib.Bytes;
with Glib.Output_Stream; use Glib.Output_Stream;
with Glib.Properties;    use Glib.Properties;

package Glib.Memory_Output_Stream is

   type Gmemory_Output_Stream_Record is new Goutput_Stream_Record with null record;
   type Gmemory_Output_Stream is access all Gmemory_Output_Stream_Record'Class;

   type Grealloc_Func is access function (Data : System.Address; Size : Gsize) return System.Address
   with Convention => C;
   --  Changes the size of the memory block pointed to by Data to Size bytes.
   --  The function should have the same semantics as realloc().
   --
   --  @param Data memory block to reallocate
   --  @param Size size to reallocate Data to

   ------------------
   -- Constructors --
   ------------------

   procedure G_New
      (Self             : out Gmemory_Output_Stream;
       Data             : System.Address;
       Size             : Gsize;
       Realloc_Function : Grealloc_Func;
       Destroy_Function : Glib.G_Destroy_Notify_Address);
   --  Creates a new Glib.Memory_Output_Stream.Gmemory_Output_Stream.
   --  In most cases this is not the function you want. See
   --  Glib.Memory_Output_Stream.G_New_Resizable instead.
   --  If Data is non-null, the stream will use that for its internal storage.
   --  If Realloc_Fn is non-null, it will be used for resizing the internal
   --  storage when necessary and the stream will be considered resizable. In
   --  that case, the stream will start out being (conceptually) empty. Size is
   --  used only as a hint for how big Data is. Specifically, seeking to the
   --  end of a newly-created stream will seek to zero, not Size. Seeking past
   --  the end of the stream and then writing will introduce a zero-filled gap.
   --  If Realloc_Fn is null then the stream is fixed-sized. Seeking to the
   --  end will seek to Size exactly. Writing past the end will give an 'out of
   --  space' error. Attempting to seek past the end will fail. Unlike the
   --  resizable case, seeking to an offset within the stream and writing will
   --  preserve the bytes passed in as Data before that point and will return
   --  them as part of Glib.Memory_Output_Stream.Steal_Data. If you intend to
   --  seek you should probably therefore ensure that Data is properly
   --  initialised.
   --  It is probably only meaningful to provide Data and Size in the case
   --  that you want a fixed-sized stream. Put another way: if Realloc_Fn is
   --  non-null then it makes most sense to give Data as null and Size as 0
   --  (allowing Glib.Memory_Output_Stream.Gmemory_Output_Stream to do the
   --  initial allocation for itself).
   --
   --     // a stream that can grow
   --     stream = g_memory_output_stream_new (NULL, 0, realloc, free);
   --
   --     // another stream that can grow
   --     stream2 = g_memory_output_stream_new (NULL, 0, g_realloc, g_free);
   --
   --     // a fixed-size stream
   --     data = malloc (200);
   --     stream3 = g_memory_output_stream_new (data, 200, NULL, free);
   --
   --  @param Data pointer to a chunk of memory to use, or null
   --  @param Size the size of Data
   --  @param Realloc_Function a function with realloc semantics (like
   --  g_realloc) to be called when Data needs to be grown, or null
   --  @param Destroy_Function a function to be called on Data when the stream
   --  is finalized, or null

   procedure Initialize
      (Self             : not null access Gmemory_Output_Stream_Record'Class;
       Data             : System.Address;
       Size             : Gsize;
       Realloc_Function : Grealloc_Func;
       Destroy_Function : Glib.G_Destroy_Notify_Address);
   --  Creates a new Glib.Memory_Output_Stream.Gmemory_Output_Stream.
   --  In most cases this is not the function you want. See
   --  Glib.Memory_Output_Stream.G_New_Resizable instead.
   --  If Data is non-null, the stream will use that for its internal storage.
   --  If Realloc_Fn is non-null, it will be used for resizing the internal
   --  storage when necessary and the stream will be considered resizable. In
   --  that case, the stream will start out being (conceptually) empty. Size is
   --  used only as a hint for how big Data is. Specifically, seeking to the
   --  end of a newly-created stream will seek to zero, not Size. Seeking past
   --  the end of the stream and then writing will introduce a zero-filled gap.
   --  If Realloc_Fn is null then the stream is fixed-sized. Seeking to the
   --  end will seek to Size exactly. Writing past the end will give an 'out of
   --  space' error. Attempting to seek past the end will fail. Unlike the
   --  resizable case, seeking to an offset within the stream and writing will
   --  preserve the bytes passed in as Data before that point and will return
   --  them as part of Glib.Memory_Output_Stream.Steal_Data. If you intend to
   --  seek you should probably therefore ensure that Data is properly
   --  initialised.
   --  It is probably only meaningful to provide Data and Size in the case
   --  that you want a fixed-sized stream. Put another way: if Realloc_Fn is
   --  non-null then it makes most sense to give Data as null and Size as 0
   --  (allowing Glib.Memory_Output_Stream.Gmemory_Output_Stream to do the
   --  initial allocation for itself).
   --
   --     // a stream that can grow
   --     stream = g_memory_output_stream_new (NULL, 0, realloc, free);
   --
   --     // another stream that can grow
   --     stream2 = g_memory_output_stream_new (NULL, 0, g_realloc, g_free);
   --
   --     // a fixed-size stream
   --     data = malloc (200);
   --     stream3 = g_memory_output_stream_new (data, 200, NULL, free);
   --
   --  Initialize does nothing if the object was already created with another
   --  call to Initialize* or G_New.
   --  @param Data pointer to a chunk of memory to use, or null
   --  @param Size the size of Data
   --  @param Realloc_Function a function with realloc semantics (like
   --  g_realloc) to be called when Data needs to be grown, or null
   --  @param Destroy_Function a function to be called on Data when the stream
   --  is finalized, or null

   function Gmemory_Output_Stream_New
      (Data             : System.Address;
       Size             : Gsize;
       Realloc_Function : Grealloc_Func;
       Destroy_Function : Glib.G_Destroy_Notify_Address)
       return Gmemory_Output_Stream;
   --  Creates a new Glib.Memory_Output_Stream.Gmemory_Output_Stream.
   --  In most cases this is not the function you want. See
   --  Glib.Memory_Output_Stream.G_New_Resizable instead.
   --  If Data is non-null, the stream will use that for its internal storage.
   --  If Realloc_Fn is non-null, it will be used for resizing the internal
   --  storage when necessary and the stream will be considered resizable. In
   --  that case, the stream will start out being (conceptually) empty. Size is
   --  used only as a hint for how big Data is. Specifically, seeking to the
   --  end of a newly-created stream will seek to zero, not Size. Seeking past
   --  the end of the stream and then writing will introduce a zero-filled gap.
   --  If Realloc_Fn is null then the stream is fixed-sized. Seeking to the
   --  end will seek to Size exactly. Writing past the end will give an 'out of
   --  space' error. Attempting to seek past the end will fail. Unlike the
   --  resizable case, seeking to an offset within the stream and writing will
   --  preserve the bytes passed in as Data before that point and will return
   --  them as part of Glib.Memory_Output_Stream.Steal_Data. If you intend to
   --  seek you should probably therefore ensure that Data is properly
   --  initialised.
   --  It is probably only meaningful to provide Data and Size in the case
   --  that you want a fixed-sized stream. Put another way: if Realloc_Fn is
   --  non-null then it makes most sense to give Data as null and Size as 0
   --  (allowing Glib.Memory_Output_Stream.Gmemory_Output_Stream to do the
   --  initial allocation for itself).
   --
   --     // a stream that can grow
   --     stream = g_memory_output_stream_new (NULL, 0, realloc, free);
   --
   --     // another stream that can grow
   --     stream2 = g_memory_output_stream_new (NULL, 0, g_realloc, g_free);
   --
   --     // a fixed-size stream
   --     data = malloc (200);
   --     stream3 = g_memory_output_stream_new (data, 200, NULL, free);
   --
   --  @param Data pointer to a chunk of memory to use, or null
   --  @param Size the size of Data
   --  @param Realloc_Function a function with realloc semantics (like
   --  g_realloc) to be called when Data needs to be grown, or null
   --  @param Destroy_Function a function to be called on Data when the stream
   --  is finalized, or null

   procedure G_New_Resizable (Self : out Gmemory_Output_Stream);
   --  Creates a new Glib.Memory_Output_Stream.Gmemory_Output_Stream, using
   --  g_realloc and g_free for memory allocation.
   --  Since: gtk+ 2.36

   procedure Initialize_Resizable
      (Self : not null access Gmemory_Output_Stream_Record'Class);
   --  Creates a new Glib.Memory_Output_Stream.Gmemory_Output_Stream, using
   --  g_realloc and g_free for memory allocation.
   --  Since: gtk+ 2.36
   --  Initialize_Resizable does nothing if the object was already created
   --  with another call to Initialize* or G_New.

   function Gmemory_Output_Stream_New_Resizable return Gmemory_Output_Stream;
   --  Creates a new Glib.Memory_Output_Stream.Gmemory_Output_Stream, using
   --  g_realloc and g_free for memory allocation.
   --  Since: gtk+ 2.36

   function Get_Type return Glib.GType;
   pragma Import (C, Get_Type, "g_memory_output_stream_get_type");

   -------------
   -- Methods --
   -------------

   function Get_Data
      (Self : not null access Gmemory_Output_Stream_Record)
       return System.Address;
   --  Gets any loaded data from the Ostream.
   --  Note that the returned pointer may become invalid on the next write or
   --  truncate operation on the stream.
   --  @return pointer to the stream's data, or null if the data has been
   --  stolen

   function Get_Data_Size
      (Self : not null access Gmemory_Output_Stream_Record) return Gsize;
   --  Returns the number of bytes from the start up to including the last
   --  byte written in the stream that has not been truncated away.
   --  Since: gtk+ 2.18
   --  @return the number of bytes written to the stream

   function Get_Size
      (Self : not null access Gmemory_Output_Stream_Record) return Gsize;
   --  Gets the size of the currently allocated data area (available from
   --  Glib.Memory_Output_Stream.Get_Data).
   --  You probably don't want to use this function on resizable streams. See
   --  Glib.Memory_Output_Stream.Get_Data_Size instead. For resizable streams
   --  the size returned by this function is an implementation detail and may
   --  be change at any time in response to operations on the stream.
   --  If the stream is fixed-sized (ie: no realloc was passed to
   --  Glib.Memory_Output_Stream.G_New) then this is the maximum size of the
   --  stream and further writes will return G_IO_ERROR_NO_SPACE.
   --  In any case, if you want the number of bytes currently written to the
   --  stream, use Glib.Memory_Output_Stream.Get_Data_Size.
   --  @return the number of bytes allocated for the data buffer

   function Steal_As_Bytes
      (Self : not null access Gmemory_Output_Stream_Record)
       return Glib.Bytes.Gbytes;
   --  Returns data from the Ostream as a Glib.Bytes.Gbytes. Ostream must be
   --  closed before calling this function.
   --  Since: gtk+ 2.34
   --  @return the stream's data. Has transfer-ownership='full'.

   function Steal_Data
      (Self : not null access Gmemory_Output_Stream_Record)
       return System.Address;
   --  Gets any loaded data from the Ostream. Ownership of the data is
   --  transferred to the caller; when no longer needed it must be freed using
   --  the free function set in Ostream's
   --  Glib.Memory_Output_Stream.Gmemory_Output_Stream:destroy-function
   --  property.
   --  Ostream must be closed before calling this function.
   --  Since: gtk+ 2.26
   --  @return the stream's data, or null if it has previously been stolen

   ----------------
   -- Properties --
   ----------------
   --  The following properties are defined for this widget. See
   --  Glib.Properties for more information on properties)

   Data_Property : constant Glib.Properties.Property_Address;
   --  Type: System.Address
   --  Pointer to buffer where data will be written.

   Data_Size_Property : constant Glib.Properties.Property_Ulong;
   --  Type: Gulong
   --  Size of data written to the buffer.

   Destroy_Function_Property : constant Glib.Properties.Property_Address;
   --  Type: System.Address
   --  Function called with the buffer as argument when the stream is
   --  destroyed.

   Realloc_Function_Property : constant Glib.Properties.Property_Address;
   --  Type: System.Address
   --  Function with realloc semantics called to enlarge the buffer.

   Size_Property : constant Glib.Properties.Property_Ulong;
   --  Type: Gulong
   --  Current size of the data buffer.

private
   Size_Property : constant Glib.Properties.Property_Ulong :=
     Glib.Properties.Build ("size");
   Realloc_Function_Property : constant Glib.Properties.Property_Address :=
     Glib.Properties.Build ("realloc-function");
   Destroy_Function_Property : constant Glib.Properties.Property_Address :=
     Glib.Properties.Build ("destroy-function");
   Data_Size_Property : constant Glib.Properties.Property_Ulong :=
     Glib.Properties.Build ("data-size");
   Data_Property : constant Glib.Properties.Property_Address :=
     Glib.Properties.Build ("data");
end Glib.Memory_Output_Stream;
