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

--  Binding to the GDBus_Utils class

pragma Warnings (Off, "*is already use-visible*");

package Glib.GDBus_Utils is

   ---------------
   -- Functions --
   ---------------

   function Dbus_Generate_Guid return UTF8_String;
   --  Generate a D-Bus GUID that can be used with e.g.
   --  Glib.GDBus_Connection.A_New.
   --  See the [D-Bus
   --  specification](https://dbus.freedesktop.org/doc/dbus-specification.htmluuids)
   --  regarding what strings are valid D-Bus GUIDs. The specification refers
   --  to these as ‘UUIDs' whereas GLib (for historical reasons) refers to them
   --  as ‘GUIDs'. The terms are interchangeable.
   --  Note that D-Bus GUIDs do not follow [RFC
   --  4122](https://datatracker.ietf.org/doc/html/rfc4122).
   --  Since: gtk+ 2.26
   --  @return A valid D-Bus GUID. Free with g_free.

end Glib.GDBus_Utils;
