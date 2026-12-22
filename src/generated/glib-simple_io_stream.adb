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

package body Glib.Simple_IO_Stream is

   package Type_Conversion_Gsimple_Iostream is new Glib.Type_Conversion_Hooks.Hook_Registrator
     (Get_Type'Access, Gsimple_Iostream_Record);
   pragma Unreferenced (Type_Conversion_Gsimple_Iostream);

   -----------
   -- G_New --
   -----------

   procedure G_New
      (Self          : out Gsimple_Iostream;
       Input_Stream  : not null access Glib.Input_Stream.Ginput_Stream_Record'Class;
       Output_Stream : not null access Glib.Output_Stream.Goutput_Stream_Record'Class)
   is
   begin
      Self := new Gsimple_Iostream_Record;
      Glib.Simple_IO_Stream.Initialize (Self, Input_Stream, Output_Stream);
   end G_New;

   --------------------------
   -- Gsimple_Iostream_New --
   --------------------------

   function Gsimple_Iostream_New
      (Input_Stream  : not null access Glib.Input_Stream.Ginput_Stream_Record'Class;
       Output_Stream : not null access Glib.Output_Stream.Goutput_Stream_Record'Class)
       return Gsimple_Iostream
   is
      Self : constant Gsimple_Iostream := new Gsimple_Iostream_Record;
   begin
      Glib.Simple_IO_Stream.Initialize (Self, Input_Stream, Output_Stream);
      return Self;
   end Gsimple_Iostream_New;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize
      (Self          : not null access Gsimple_Iostream_Record'Class;
       Input_Stream  : not null access Glib.Input_Stream.Ginput_Stream_Record'Class;
       Output_Stream : not null access Glib.Output_Stream.Goutput_Stream_Record'Class)
   is
      function Internal
         (Input_Stream  : System.Address;
          Output_Stream : System.Address) return System.Address;
      pragma Import (C, Internal, "g_simple_io_stream_new");
   begin
      if not Self.Is_Created then
         Set_Object (Self, Internal (Get_Object (Input_Stream), Get_Object (Output_Stream)));
      end if;
   end Initialize;

end Glib.Simple_IO_Stream;
