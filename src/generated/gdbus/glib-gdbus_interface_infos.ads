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

--  Information about a D-Bus interface.

pragma Warnings (Off, "*is already use-visible*");
with Glib.GDBus_Annotation_Infos; use Glib.GDBus_Annotation_Infos;
with Glib.GDBus_Method_Infos;     use Glib.GDBus_Method_Infos;
with Glib.GDBus_Property_Infos;   use Glib.GDBus_Property_Infos;
with Glib.GDBus_Signal_Infos;     use Glib.GDBus_Signal_Infos;
with Glib.String;                 use Glib.String;
with Gtkada.Types;                use Gtkada.Types;
with Interfaces.C.Pointers;

package Glib.GDBus_Interface_Infos is

   type Gdbus_Interface_Info is record
      Ref_Count : Glib.Gint := 0;
      Name : Gtkada.Types.Chars_Ptr;
      Methods : Glib.GDBus_Method_Infos.Gdbus_Method_Info_Array_Pointer;
      Signals : Glib.GDBus_Signal_Infos.Gdbus_Signal_Info_Array_Pointer;
      Properties : Glib.GDBus_Property_Infos.Gdbus_Property_Info_Array_Pointer;
      Annotations : Glib.GDBus_Annotation_Infos.Gdbus_Annotation_Info_Array_Pointer;
   end record;
   pragma Convention (C, Gdbus_Interface_Info);
   --  Information about a D-Bus interface.

   type Gdbus_Interface_Info_Access is access all Gdbus_Interface_Info
   with Convention => C;

   ------------------
   -- Constructors --
   ------------------

   function Get_Type return Glib.GType;
   pragma Import (C, Get_Type, "g_dbus_interface_info_get_type");

   -------------
   -- Methods --
   -------------

   procedure Cache_Build (Self : Gdbus_Interface_Info_Access);
   pragma Import (C, Cache_Build, "g_dbus_interface_info_cache_build");
   --  Builds a lookup-cache to speed up
   --  Glib.GDBus_Interface_Infos.Lookup_Method,
   --  Glib.GDBus_Interface_Infos.Lookup_Signal and
   --  Glib.GDBus_Interface_Infos.Lookup_Property.
   --  If this has already been called with Info, the existing cache is used
   --  and its use count is increased.
   --  Note that Info cannot be modified until
   --  Glib.GDBus_Interface_Infos.Cache_Release is called.
   --  Since: gtk+ 2.30

   procedure Cache_Release (Self : Gdbus_Interface_Info_Access);
   pragma Import (C, Cache_Release, "g_dbus_interface_info_cache_release");
   --  Decrements the usage count for the cache for Info built by
   --  Glib.GDBus_Interface_Infos.Cache_Build (if any) and frees the resources
   --  used by the cache if the usage count drops to zero.
   --  Since: gtk+ 2.30

   procedure Generate_Xml
      (Self           : Gdbus_Interface_Info_Access;
       Indent         : Guint;
       String_Builder : Glib.String.Gstring);
   pragma Import (C, Generate_Xml, "g_dbus_interface_info_generate_xml");
   --  Appends an XML representation of Info (and its children) to
   --  String_Builder.
   --  This function is typically used for generating introspection XML
   --  documents at run-time for handling the
   --  `org.freedesktop.DBus.Introspectable.Introspect` method.
   --  Since: gtk+ 2.26
   --  @param Indent Indentation level.
   --  @param String_Builder A Glib.String.Gstring to to append XML data to.

   function Lookup_Method
      (Self : Gdbus_Interface_Info_Access;
       Name : UTF8_String)
       return Glib.GDBus_Method_Infos.Gdbus_Method_Info_Access;
   --  Looks up information about a method.
   --  The cost of this function is O(n) in number of methods unless
   --  Glib.GDBus_Interface_Infos.Cache_Build has been used on Info.
   --  Since: gtk+ 2.26
   --  @param Name A D-Bus method name (typically in CamelCase)
   --  @return A Glib.GDBus_Method_Infos.Gdbus_Method_Info or null if not
   --  found. Do not free, it is owned by Info.

   function Lookup_Property
      (Self : Gdbus_Interface_Info_Access;
       Name : UTF8_String)
       return Glib.GDBus_Property_Infos.Gdbus_Property_Info_Access;
   --  Looks up information about a property.
   --  The cost of this function is O(n) in number of properties unless
   --  Glib.GDBus_Interface_Infos.Cache_Build has been used on Info.
   --  Since: gtk+ 2.26
   --  @param Name A D-Bus property name (typically in CamelCase).
   --  @return A Glib.GDBus_Property_Infos.Gdbus_Property_Info or null if not
   --  found. Do not free, it is owned by Info.

   function Lookup_Signal
      (Self : Gdbus_Interface_Info_Access;
       Name : UTF8_String)
       return Glib.GDBus_Signal_Infos.Gdbus_Signal_Info_Access;
   --  Looks up information about a signal.
   --  The cost of this function is O(n) in number of signals unless
   --  Glib.GDBus_Interface_Infos.Cache_Build has been used on Info.
   --  Since: gtk+ 2.26
   --  @param Name A D-Bus signal name (typically in CamelCase)
   --  @return A Glib.GDBus_Signal_Infos.Gdbus_Signal_Info or null if not
   --  found. Do not free, it is owned by Info.

   function Ref
      (Self : Gdbus_Interface_Info_Access)
       return Gdbus_Interface_Info_Access;
   pragma Import (C, Ref, "g_dbus_interface_info_ref");
   --  If Info is statically allocated does nothing. Otherwise increases the
   --  reference count.
   --  Since: gtk+ 2.26
   --  @return The same Info.

   procedure Unref (Self : Gdbus_Interface_Info_Access);
   pragma Import (C, Unref, "g_dbus_interface_info_unref");
   --  If Info is statically allocated, does nothing. Otherwise decreases the
   --  reference count of Info. When its reference count drops to 0, the memory
   --  used is freed.
   --  Since: gtk+ 2.26

   ----------------------
   -- GtkAda additions --
   ----------------------

   function From_Object_Free
     (B : not null access Gdbus_Interface_Info) return Gdbus_Interface_Info;
   pragma Inline (From_Object_Free);
   --  Return the underlying object and free the pointer.
   --  This is meant to be used internally by GtkAda,
   --  and should not in general be called by user code.

   type Aliased_Gdbus_Interface_Info_Access_Array is
      array (Positive range <>) of aliased Gdbus_Interface_Info_Access
     with Convention => C;
   package Gdbus_Interface_Info_Array_Pointers is new Interfaces.C.Pointers
     (Positive, Gdbus_Interface_Info_Access,
      Aliased_Gdbus_Interface_Info_Access_Array, null);
   subtype Gdbus_Interface_Info_Array_Pointer is
     Gdbus_Interface_Info_Array_Pointers.Pointer;

end Glib.GDBus_Interface_Infos;
