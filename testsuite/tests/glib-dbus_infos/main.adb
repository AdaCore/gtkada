--  Simple test of the Glib.GDBus_AuthObserver
with Ada.Command_Line;
with Ada.Unchecked_Conversion;

with Interfaces.C;
with Glib;                      use Glib;
with Glib.Test;
with Gtkada.Types;

with Glib.Object;                 use Glib.Object;
with Glib.GDBus_Node_Infos;       use Glib.GDBus_Node_Infos;
with Glib.GDBus_Annotation_Infos; use Glib.GDBus_Annotation_Infos;
with Glib.GDBus_Arg_Infos;
with Glib.GDBus_Interface_Infos;  use Glib.GDBus_Interface_Infos;
with Glib.GDBus_Method_Infos;     use Glib.GDBus_Method_Infos;
with Glib.GDBus_Signal_Infos;     use Glib.GDBus_Signal_Infos;
with Glib.GDBus_Property_Infos;   use Glib.GDBus_Property_Infos;
with Glib.GDBus_Arg_Infos;        use Glib.GDBus_Arg_Infos;

with GLib.Error;                  use GLib.Error;
with Glib.String;                 use Glib.String;

with System;

procedure Main is
   use Glib.Test;

   procedure Base_Test
   with Convention => C;

   procedure Base_Test is
      use Gdbus_Annotation_Info_Array_Pointers;

      XML_Str : constant UTF8_String :=
        "<node>" &
        "  <annotation name='org.example.NodeAnnotation' value='true'/>" &
        "  <interface name='org.example.TestInterface'>" &
        "    <annotation name='org.example.InterfaceAnnotation' value='1'/>" &
        "    <method name='Echo'>" &
        "      <arg name='input' type='s' direction='in'/>" &
        "      <arg name='output' type='s' direction='out'/>" &
        "    </method>" &
        "    <signal name='Updated'>" &
        "      <arg name='value' type='i'/>" &
        "    </signal>" &
        "    <property name='Status' type='s' access='read'/>" &
        "    <property name='Count' type='i' access='readwrite'>" &
        "      <annotation name='org.freedesktop.DBus.Property.EmitsChangedSignal' value='true'/>" &
        "    </property>" &
        "  </interface>" &
        "</node>";

      Node_Info       : Gdbus_Node_Info_Access;
      Interface_Info  : Gdbus_Interface_Info_Access;
      Method_Info     : Gdbus_Method_Info_Access;
      Arg_Info        : Gdbus_Arg_Info_Access;
      Signal_Info     : Gdbus_Signal_Info_Access;
      Property_Info   : Gdbus_Property_Info_Access;

      Error           : aliased GLib.Error.GError := null;
      String_Builder1 : Glib.String.Gstring;
      String_Builder2 : Glib.String.Gstring;
   begin
      Assert_True (Glib.GDBus_Annotation_Infos.Get_Type /= 0);
      Assert_True (Glib.GDBus_Arg_Infos.Get_Type /= 0);

      G_New_For_Xml (Node_Info, XML_Str, Error);
      Assert_True (Node_Info /= null);
      Node_Info := Ref (Node_Info);

      G_New (String_Builder1, "");
      Generate_Xml (Node_Info, 0, String_Builder1);
      Assert_True (Hash (String_Builder1) /= 0);

      Assert_True (Node_Info.Annotations /= null);
      Assert_True (Lookup (Node_Info.Annotations, "org.example.NodeAnnotation") /= "");
      Assert_True (Lookup_Interface (Node_Info, "org.example.TestInterface") /= null);
      Unref (Node_Info);

      declare
         A : constant Aliased_Gdbus_Interface_Info_Access_Array :=
            Gdbus_Interface_Info_Array_Pointers.Value
            (Node_Info.Interfaces);
      begin
         Assert_True (A'Length >= 1);
         Interface_Info := A (A'First);
      end;
      Assert_True (Interface_Info /= null);
      Interface_Info := Ref (Interface_Info);

      Cache_Build (Interface_Info);

      G_New (String_Builder2, "");
      Generate_Xml (Interface_Info, 0, String_Builder2);
      Assert_True (Hash (String_Builder2) /= 0);

      Method_Info := Lookup_Method (Interface_Info, "Echo");
      Assert_True (Method_Info /= null);
      Method_Info := Ref (Method_Info);

      declare
         A : constant Aliased_Gdbus_Arg_Info_Access_Array :=
            Gdbus_Arg_Info_Array_Pointers.Value
            (Method_Info.In_Args);
      begin
         Assert_True (A'Length >= 1);
         Arg_Info := A (A'First);
      end;
      Assert_True (Arg_Info /= null);
      Arg_Info := Ref (Arg_Info);
      Unref (Arg_Info);

      Unref (Method_Info);

      Property_Info := Lookup_Property (Interface_Info, "Status");
      Assert_True (Property_Info /= null);
      Property_Info := Ref (Property_Info);
      Unref (Property_Info);

      Signal_Info := Lookup_Signal (Interface_Info, "Updated");
      Assert_True (Signal_Info /= null);
      Signal_Info := Ref (Signal_Info);
      Unref (Signal_Info);

      Cache_Release (Interface_Info);

      Unref (Interface_Info);
      Unref (Node_Info);

      Node_Info := Gdbus_Node_Info_New_For_Xml (XML_Str, Error);
      Assert_True (Node_Info /= null);
      Unref (Node_Info);
   end Base_Test;

begin
   --  Initialize GLib before registering the ordinary and data-backed cases.
   Glib.Test.Init;
   Add_Func ("/glib-test/base", Base_Test'Unrestricted_Access);

   --  Return GLib's result so an unexpected test failure fails this test.
   Ada.Command_Line.Set_Exit_Status (Glib.Test.Run);
end Main;
