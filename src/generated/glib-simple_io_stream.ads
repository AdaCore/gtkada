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

--  GSimpleIOStream creates a Glib.IO_Stream.Giostream from an arbitrary
--  Glib.Input_Stream.Ginput_Stream and Glib.Output_Stream.Goutput_Stream. This
--  allows any pair of input and output streams to be used with
--  Glib.IO_Stream.Giostream methods.
--
--  This is useful when you obtained a Glib.Input_Stream.Ginput_Stream and a
--  Glib.Output_Stream.Goutput_Stream by other means, for instance creating
--  them with platform specific methods as Glib.Unix_Input_Stream.G_New or
--  g_win32_input_stream_new, and you want to take advantage of the methods
--  provided by Glib.IO_Stream.Giostream.

pragma Warnings (Off, "*is already use-visible*");
with Glib.IO_Stream;     use Glib.IO_Stream;
with Glib.Input_Stream;  use Glib.Input_Stream;
with Glib.Output_Stream; use Glib.Output_Stream;
with Glib.Properties;    use Glib.Properties;

package Glib.Simple_IO_Stream is

   type Gsimple_Iostream_Record is new Giostream_Record with null record;
   type Gsimple_Iostream is access all Gsimple_Iostream_Record'Class;

   ------------------
   -- Constructors --
   ------------------

   procedure G_New
      (Self          : out Gsimple_Iostream;
       Input_Stream  : not null access Glib.Input_Stream.Ginput_Stream_Record'Class;
       Output_Stream : not null access Glib.Output_Stream.Goutput_Stream_Record'Class);
   --  Creates a new Glib.Simple_IO_Stream.Gsimple_Iostream wrapping
   --  Input_Stream and Output_Stream. See also Glib.IO_Stream.Giostream.
   --  Since: gtk+ 2.44
   --  @param Input_Stream a Glib.Input_Stream.Ginput_Stream.
   --  @param Output_Stream a Glib.Output_Stream.Goutput_Stream.

   procedure Initialize
      (Self          : not null access Gsimple_Iostream_Record'Class;
       Input_Stream  : not null access Glib.Input_Stream.Ginput_Stream_Record'Class;
       Output_Stream : not null access Glib.Output_Stream.Goutput_Stream_Record'Class);
   --  Creates a new Glib.Simple_IO_Stream.Gsimple_Iostream wrapping
   --  Input_Stream and Output_Stream. See also Glib.IO_Stream.Giostream.
   --  Since: gtk+ 2.44
   --  Initialize does nothing if the object was already created with another
   --  call to Initialize* or G_New.
   --  @param Input_Stream a Glib.Input_Stream.Ginput_Stream.
   --  @param Output_Stream a Glib.Output_Stream.Goutput_Stream.

   function Gsimple_Iostream_New
      (Input_Stream  : not null access Glib.Input_Stream.Ginput_Stream_Record'Class;
       Output_Stream : not null access Glib.Output_Stream.Goutput_Stream_Record'Class)
       return Gsimple_Iostream;
   --  Creates a new Glib.Simple_IO_Stream.Gsimple_Iostream wrapping
   --  Input_Stream and Output_Stream. See also Glib.IO_Stream.Giostream.
   --  Since: gtk+ 2.44
   --  @param Input_Stream a Glib.Input_Stream.Ginput_Stream.
   --  @param Output_Stream a Glib.Output_Stream.Goutput_Stream.

   function Get_Type return Glib.GType;
   pragma Import (C, Get_Type, "g_simple_io_stream_get_type");

   ----------------
   -- Properties --
   ----------------
   --  The following properties are defined for this widget. See
   --  Glib.Properties for more information on properties)

   Input_Stream_Property : constant Glib.Properties.Property_Object;
   --  Type: Glib.Input_Stream.Ginput_Stream

   Output_Stream_Property : constant Glib.Properties.Property_Object;
   --  Type: Glib.Output_Stream.Goutput_Stream

private
   Output_Stream_Property : constant Glib.Properties.Property_Object :=
     Glib.Properties.Build ("output-stream");
   Input_Stream_Property : constant Glib.Properties.Property_Object :=
     Glib.Properties.Build ("input-stream");
end Glib.Simple_IO_Stream;
