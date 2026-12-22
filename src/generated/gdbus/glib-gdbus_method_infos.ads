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

--  Information about a method on a D-Bus interface.

pragma Warnings (Off, "*is already use-visible*");
with Glib.GDBus_Annotation_Infos; use Glib.GDBus_Annotation_Infos;
with Glib.GDBus_Arg_Infos;        use Glib.GDBus_Arg_Infos;
with Gtkada.Types;                use Gtkada.Types;
with Interfaces.C.Pointers;

package Glib.GDBus_Method_Infos is

   type Gdbus_Method_Info is record
      Ref_Count : Glib.Gint := 0;
      Name : Gtkada.Types.Chars_Ptr;
      In_Args : Glib.GDBus_Arg_Infos.Gdbus_Arg_Info_Array_Pointer;
      Out_Args : Glib.GDBus_Arg_Infos.Gdbus_Arg_Info_Array_Pointer;
      Annotations : Glib.GDBus_Annotation_Infos.Gdbus_Annotation_Info_Array_Pointer;
   end record;
   pragma Convention (C, Gdbus_Method_Info);
   --  Information about a method on a D-Bus interface.

   type Gdbus_Method_Info_Access is access all Gdbus_Method_Info
   with Convention => C;

   ------------------
   -- Constructors --
   ------------------

   function Get_Type return Glib.GType;
   pragma Import (C, Get_Type, "g_dbus_method_info_get_type");

   -------------
   -- Methods --
   -------------

   function Ref
      (Self : Gdbus_Method_Info_Access) return Gdbus_Method_Info_Access;
   pragma Import (C, Ref, "g_dbus_method_info_ref");
   --  If Info is statically allocated does nothing. Otherwise increases the
   --  reference count.
   --  Since: gtk+ 2.26
   --  @return The same Info.

   procedure Unref (Self : Gdbus_Method_Info_Access);
   pragma Import (C, Unref, "g_dbus_method_info_unref");
   --  If Info is statically allocated, does nothing. Otherwise decreases the
   --  reference count of Info. When its reference count drops to 0, the memory
   --  used is freed.
   --  Since: gtk+ 2.26

   ----------------------
   -- GtkAda additions --
   ----------------------

   function From_Object_Free
     (B : not null access Gdbus_Method_Info) return Gdbus_Method_Info;
   pragma Inline (From_Object_Free);
   --  Return the underlying object and free the pointer.
   --  This is meant to be used internally by GtkAda,
   --  and should not in general be called by user code.

   type Aliased_Gdbus_Method_Info_Access_Array is
      array (Positive range <>) of aliased Gdbus_Method_Info_Access
     with Convention => C;
   package Gdbus_Method_Info_Array_Pointers is new Interfaces.C.Pointers
     (Positive, Gdbus_Method_Info_Access,
      Aliased_Gdbus_Method_Info_Access_Array, null);
   subtype Gdbus_Method_Info_Array_Pointer is
     Gdbus_Method_Info_Array_Pointers.Pointer;

end Glib.GDBus_Method_Infos;
