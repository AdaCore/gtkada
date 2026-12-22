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

package body Glib.Unix_Output_Stream is

   package Type_Conversion_Gunix_Output_Stream is new Glib.Type_Conversion_Hooks.Hook_Registrator
     (Get_Type'Access, Gunix_Output_Stream_Record);
   pragma Unreferenced (Type_Conversion_Gunix_Output_Stream);

   -----------
   -- G_New --
   -----------

   procedure G_New
      (Self     : out Gunix_Output_Stream;
       Fd       : Glib.Gint;
       Close_Fd : Boolean)
   is
   begin
      Self := new Gunix_Output_Stream_Record;
      Glib.Unix_Output_Stream.Initialize (Self, Fd, Close_Fd);
   end G_New;

   -----------------------------
   -- Gunix_Output_Stream_New --
   -----------------------------

   function Gunix_Output_Stream_New
      (Fd       : Glib.Gint;
       Close_Fd : Boolean) return Gunix_Output_Stream
   is
      Self : constant Gunix_Output_Stream := new Gunix_Output_Stream_Record;
   begin
      Glib.Unix_Output_Stream.Initialize (Self, Fd, Close_Fd);
      return Self;
   end Gunix_Output_Stream_New;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize
      (Self     : not null access Gunix_Output_Stream_Record'Class;
       Fd       : Glib.Gint;
       Close_Fd : Boolean)
   is
      function Internal
         (Fd       : Glib.Gint;
          Close_Fd : Glib.Gboolean) return System.Address;
      pragma Import (C, Internal, "g_unix_output_stream_new");
   begin
      if not Self.Is_Created then
         Set_Object (Self, Internal (Fd, Boolean'Pos (Close_Fd)));
      end if;
   end Initialize;

   ------------------
   -- Get_Close_Fd --
   ------------------

   function Get_Close_Fd
      (Self : not null access Gunix_Output_Stream_Record) return Boolean
   is
      function Internal (Self : System.Address) return Glib.Gboolean;
      pragma Import (C, Internal, "g_unix_output_stream_get_close_fd");
   begin
      return Internal (Get_Object (Self)) /= 0;
   end Get_Close_Fd;

   ------------
   -- Get_Fd --
   ------------

   function Get_Fd
      (Self : not null access Gunix_Output_Stream_Record) return Glib.Gint
   is
      function Internal (Self : System.Address) return Glib.Gint;
      pragma Import (C, Internal, "g_unix_output_stream_get_fd");
   begin
      return Internal (Get_Object (Self));
   end Get_Fd;

   ------------------
   -- Set_Close_Fd --
   ------------------

   procedure Set_Close_Fd
      (Self     : not null access Gunix_Output_Stream_Record;
       Close_Fd : Boolean)
   is
      procedure Internal (Self : System.Address; Close_Fd : Glib.Gboolean);
      pragma Import (C, Internal, "g_unix_output_stream_set_close_fd");
   begin
      Internal (Get_Object (Self), Boolean'Pos (Close_Fd));
   end Set_Close_Fd;

end Glib.Unix_Output_Stream;
