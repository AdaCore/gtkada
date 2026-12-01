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

--  Information about nodes in a remote object hierarchy.

pragma Warnings (Off, "*is already use-visible*");
with Glib.Error;                  use Glib.Error;
with Glib.GDBus_Annotation_Infos; use Glib.GDBus_Annotation_Infos;
with Glib.GDBus_Interface_Infos;  use Glib.GDBus_Interface_Infos;
with Glib.String;                 use Glib.String;
with Gtkada.Types;                use Gtkada.Types;
with Interfaces.C.Pointers;

package Glib.GDBus_Node_Infos is

   type Gdbus_Node_Info;
   type Gdbus_Node_Info_Access is access all Gdbus_Node_Info
     with Convention => C;
   type Aliased_Gdbus_Node_Info_Access_Array is
      array (Positive range <>) of aliased Gdbus_Node_Info_Access
     with Convention => C;
   package Gdbus_Node_Info_Array_Pointers is new Interfaces.C.Pointers
     (Positive, Gdbus_Node_Info_Access,
      Aliased_Gdbus_Node_Info_Access_Array, null);
   subtype Gdbus_Node_Info_Array_Pointer is
     Gdbus_Node_Info_Array_Pointers.Pointer;

   type Gdbus_Node_Info is record
      Ref_Count : Glib.Gint := 0;
      Path : Gtkada.Types.Chars_Ptr;
      Interfaces : Glib.GDBus_Interface_Infos.Gdbus_Interface_Info_Array_Pointer;
      Nodes : Gdbus_Node_Info_Array_Pointer;
      Annotations : Glib.GDBus_Annotation_Infos.Gdbus_Annotation_Info_Array_Pointer;
   end record;
   pragma Convention (C, Gdbus_Node_Info);
   --  Information about nodes in a remote object hierarchy.

   ------------------
   -- Constructors --
   ------------------

   function Get_Type return Glib.GType;
   pragma Import (C, Get_Type, "g_dbus_node_info_get_type");

   -------------
   -- Methods --
   -------------

   procedure Generate_Xml
      (Self           : Gdbus_Node_Info_Access;
       Indent         : Guint;
       String_Builder : Glib.String.Gstring);
   pragma Import (C, Generate_Xml, "g_dbus_node_info_generate_xml");
   --  Appends an XML representation of Info (and its children) to
   --  String_Builder.
   --  This function is typically used for generating introspection XML
   --  documents at run-time for handling the
   --  `org.freedesktop.DBus.Introspectable.Introspect` method.
   --  Since: gtk+ 2.26
   --  @param Indent Indentation level.
   --  @param String_Builder A Glib.String.Gstring to to append XML data to.

   function Lookup_Interface
      (Self : Gdbus_Node_Info_Access;
       Name : UTF8_String)
       return Glib.GDBus_Interface_Infos.Gdbus_Interface_Info_Access;
   --  Looks up information about an interface.
   --  The cost of this function is O(n) in number of interfaces.
   --  Since: gtk+ 2.26
   --  @param Name A D-Bus interface name.
   --  @return A Glib.GDBus_Interface_Infos.Gdbus_Interface_Info or null if
   --  not found. Do not free, it is owned by Info.

   function Ref
      (Self : Gdbus_Node_Info_Access) return Gdbus_Node_Info_Access;
   pragma Import (C, Ref, "g_dbus_node_info_ref");
   --  If Info is statically allocated does nothing. Otherwise increases the
   --  reference count.
   --  Since: gtk+ 2.26
   --  @return The same Info.

   procedure Unref (Self : Gdbus_Node_Info_Access);
   pragma Import (C, Unref, "g_dbus_node_info_unref");
   --  If Info is statically allocated, does nothing. Otherwise decreases the
   --  reference count of Info. When its reference count drops to 0, the memory
   --  used is freed.
   --  Since: gtk+ 2.26

   ----------------------
   -- GtkAda additions --
   ----------------------

   function From_Object_Free
     (B : not null access Gdbus_Node_Info) return Gdbus_Node_Info;
   pragma Inline (From_Object_Free);
   --  Return the underlying object and free the pointer.
   --  This is meant to be used internally by GtkAda,
   --  and should not in general be called by user code.

      procedure G_New_For_Xml
      (Self     : out Gdbus_Node_Info_Access;
       Xml_Data : UTF8_String;
       Error    : out Glib.Error.GError);
   --  Parses Xml_Data and returns a Glib.GDBus_Node_Infos.Gdbus_Node_Info
   --  representing the data.
   --  The introspection XML must contain exactly one top-level <node>
   --  element.
   --  Note that this routine is using a
   --  [GMarkup][glib-Simple-XML-Subset-Parser.description]-based parser that
   --  only accepts a subset of valid XML documents.
   --  Since: gtk+ 2.26
   --  @param Xml_Data Valid D-Bus introspection XML.
   --  @param Error the return location for a recoverable error

   function Gdbus_Node_Info_New_For_Xml
      (Xml_Data : UTF8_String;
       Error    : out Glib.Error.GError) return Gdbus_Node_Info_Access;
   --  Parses Xml_Data and returns a Glib.GDBus_Node_Infos.Gdbus_Node_Info
   --  representing the data.
   --  The introspection XML must contain exactly one top-level <node>
   --  element.
   --  Note that this routine is using a
   --  [GMarkup][glib-Simple-XML-Subset-Parser.description]-based parser that
   --  only accepts a subset of valid XML documents.
   --  Since: gtk+ 2.26
   --  @param Xml_Data Valid D-Bus introspection XML.
   --  @param Error the return location for a recoverable error

end Glib.GDBus_Node_Infos;
