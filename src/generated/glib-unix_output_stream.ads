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

--  Glib.Unix_Output_Stream.Gunix_Output_Stream implements
--  Glib.Output_Stream.Goutput_Stream for writing to a UNIX file descriptor,
--  including asynchronous operations. (If the file descriptor refers to a
--  socket or pipe, this will use poll to do asynchronous I/O. If it refers to
--  a regular file, it will fall back to doing asynchronous I/O in another
--  thread.)
--
--  Note that `<gio/gunixoutputstream.h>` belongs to the UNIX-specific GIO
--  interfaces, thus you have to use the `gio-unix-2.0.pc` pkg-config file when
--  using it.

pragma Warnings (Off, "*is already use-visible*");
with Glib.Output_Stream; use Glib.Output_Stream;
with Glib.Properties;    use Glib.Properties;

package Glib.Unix_Output_Stream is

   type Gunix_Output_Stream_Record is new Goutput_Stream_Record with null record;
   type Gunix_Output_Stream is access all Gunix_Output_Stream_Record'Class;

   ------------------
   -- Constructors --
   ------------------

   procedure G_New
      (Self     : out Gunix_Output_Stream;
       Fd       : Glib.Gint;
       Close_Fd : Boolean);
   --  Creates a new Glib.Unix_Output_Stream.Gunix_Output_Stream for the given
   --  Fd.
   --  If Close_Fd, is True, the file descriptor will be closed when the
   --  output stream is destroyed.
   --  @param Fd a UNIX file descriptor
   --  @param Close_Fd True to close the file descriptor when done

   procedure Initialize
      (Self     : not null access Gunix_Output_Stream_Record'Class;
       Fd       : Glib.Gint;
       Close_Fd : Boolean);
   --  Creates a new Glib.Unix_Output_Stream.Gunix_Output_Stream for the given
   --  Fd.
   --  If Close_Fd, is True, the file descriptor will be closed when the
   --  output stream is destroyed.
   --  Initialize does nothing if the object was already created with another
   --  call to Initialize* or G_New.
   --  @param Fd a UNIX file descriptor
   --  @param Close_Fd True to close the file descriptor when done

   function Gunix_Output_Stream_New
      (Fd       : Glib.Gint;
       Close_Fd : Boolean) return Gunix_Output_Stream;
   --  Creates a new Glib.Unix_Output_Stream.Gunix_Output_Stream for the given
   --  Fd.
   --  If Close_Fd, is True, the file descriptor will be closed when the
   --  output stream is destroyed.
   --  @param Fd a UNIX file descriptor
   --  @param Close_Fd True to close the file descriptor when done

   function Get_Type return Glib.GType;
   pragma Import (C, Get_Type, "g_unix_output_stream_get_type");

   -------------
   -- Methods --
   -------------

   function Get_Close_Fd
      (Self : not null access Gunix_Output_Stream_Record) return Boolean;
   --  Returns whether the file descriptor of Stream will be closed when the
   --  stream is closed.
   --  Since: gtk+ 2.20
   --  @return True if the file descriptor is closed when done

   procedure Set_Close_Fd
      (Self     : not null access Gunix_Output_Stream_Record;
       Close_Fd : Boolean);
   --  Sets whether the file descriptor of Stream shall be closed when the
   --  stream is closed.
   --  Since: gtk+ 2.20
   --  @param Close_Fd True to close the file descriptor when done

   function Get_Fd
      (Self : not null access Gunix_Output_Stream_Record) return Glib.Gint;
   --  Return the UNIX file descriptor that the stream writes to.
   --  Since: gtk+ 2.20
   --  @return The file descriptor of Stream

   ----------------
   -- Properties --
   ----------------
   --  The following properties are defined for this widget. See
   --  Glib.Properties for more information on properties)

   Close_Fd_Property : constant Glib.Properties.Property_Boolean;
   --  Whether to close the file descriptor when the stream is closed.

   Fd_Property : constant Glib.Properties.Property_Int;
   --  The file descriptor that the stream writes to.

private
   Fd_Property : constant Glib.Properties.Property_Int :=
     Glib.Properties.Build ("fd");
   Close_Fd_Property : constant Glib.Properties.Property_Boolean :=
     Glib.Properties.Build ("close-fd");
end Glib.Unix_Output_Stream;
