--  Simple test of the Glib.GCredentials
with Ada.Command_Line;
with Ada.Unchecked_Conversion;

with Interfaces.C;
with Glib;                      use Glib;
with Glib.Test;
with Gtkada.Types;

with Glib.GEnums;
with Glib.GCredentials;         use Glib.GCredentials;
with Glib.Error;

with System;

procedure Main is
   use Glib.Test;
   use type System.Address;

   procedure Base_Test
   with Convention => C;

   Credentials  : Glib.GCredentials.Gcredentials;
   Credentials1 : Glib.GCredentials.Gcredentials;
   Error        : Glib.Error.GError;

   procedure Base_Test is
      Native : System.Address;
   begin
      Assert_True (Glib.GCredentials.Get_Type /= 0);

      Credentials1 := Gcredentials_New;
      G_New (Credentials);
      Native := Credentials.Get_Native (Glib.GEnums.Linux_Ucred);
      Assert_True (Native /= System.Null_Address);

      Assert_True (Credentials.Get_Unix_Pid (Error) /= 0);
      Assert_True (Credentials.Get_Unix_User (Error) /= 0);
      Assert_True (Credentials.Set_Unix_User (1, Error));
      Assert_False (Is_Same_User (Credentials, Credentials1, Error));
      Assert_True (Credentials.To_String /= "");

      Credentials.Set_Native (Glib.GEnums.Linux_Ucred, Native);
   end Base_Test;

begin
   --  Initialize GLib before registering the ordinary and data-backed cases.
   Glib.Test.Init;
   Add_Func ("/glib-test/base", Base_Test'Unrestricted_Access);

   --  Return GLib's result so an unexpected test failure fails this test.
   Ada.Command_Line.Set_Exit_Status (Glib.Test.Run);
end Main;
