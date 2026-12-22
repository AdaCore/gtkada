--  Simple test of the Glib.GDBus_AuthObserver
with Ada.Command_Line;
with Ada.Unchecked_Conversion;

with Interfaces.C;
with Glib;                      use Glib;
with Glib.Test;
with Gtkada.Types;

with Glib.Object;
with Glib.GDBus_AuthObserver;   use Glib.GDBus_AuthObserver;
with Glib.GCredentials;         use Glib.GCredentials;
with Glib.Memory_Input_Stream;  use Glib.Memory_Input_Stream;
with Glib.Memory_Output_Stream; use Glib.Memory_Output_Stream;
with Glib.Simple_IO_Stream;     use Glib.Simple_IO_Stream;
with Glib.IO_Stream;
with Glib.Menu;

with System;

procedure Main is
   use Glib.Test;

   procedure Base_Test
   with Convention => C;

   Observer    : Gdbus_Auth_Observer;
   Credentials : Glib.GCredentials.Gcredentials;
   In_Stream   : Gmemory_Input_Stream;
   Out_Stream  : Gmemory_Output_Stream;
   IO_Stream   : Gsimple_Iostream;
   Data        : Guchar_Array_Access;
   Slot        : Glib.Menu.Gmenu;
   Do_Raise    : Boolean := False;

   Observer2   : Gdbus_Auth_Observer;

   --  Grealloc_Func for Gmemory_Output_Stream
   function Realloc (D : System.Address; Size : Gsize) return System.Address
     with Convention => C;
     
   function Realloc (D : System.Address; Size : Gsize) return System.Address
   is
      pragma Unreferenced (D);
   begin
     Free (Data);
     Data := new Guchar_Array(1 .. Natural (Size));
     return Data(Data'First)'Address;
   end Realloc;

   --  Signal callback for "allow-mechanism"
   function On_Allow_Mechanism_Cb
     (Self      : access Gdbus_Auth_Observer_Record'Class;
      Mechanism : UTF8_String) return Boolean
   is
      pragma Unreferenced (Self);
   begin
      if Do_Raise then
         raise Constraint_Error;
      else
         return Mechanism = "EXTERNAL";
      end if;
   end On_Allow_Mechanism_Cb;

   function On_Allow_Mechanism_Slot_Cb
     (Self      : access Glib.Object.GObject_Record'Class;
      Mechanism : UTF8_String) return Boolean
   is
      pragma Unreferenced (Self);
   begin
      if Do_Raise then
         raise Constraint_Error;
      else
         return Mechanism = "EXTERNAL";
      end if;
   end On_Allow_Mechanism_Slot_Cb;

   --  Signal callback for "authorize-authenticated-peer"
   function On_Authorize_Peer_Cb
     (Self        : access Gdbus_Auth_Observer_Record'Class;
      Stream      : Glib.IO_Stream.Giostream;
      Credentials : Glib.GCredentials.Gcredentials)
      return Boolean
   is
      pragma Unreferenced (Self, Stream, Credentials);
   begin
      if Do_Raise then
         raise Constraint_Error;
      else
         --  Reject peer to verify signal return value marshaling
         return False;
      end if;
   end On_Authorize_Peer_Cb;

   function On_Authorize_Peer_Slot_Cb
     (Self        : access Glib.Object.GObject_Record'Class;
      Stream      : Glib.IO_Stream.Giostream;
      Credentials : Glib.GCredentials.Gcredentials)
      return Boolean
   is
      pragma Unreferenced (Self, Stream, Credentials);
   begin
      if Do_Raise then
         raise Constraint_Error;
      else
         --  Reject peer to verify signal return value marshaling
         return False;
      end if;
   end On_Authorize_Peer_Slot_Cb;

   procedure Base_Test is
   begin
      Assert_True (Glib.GDBus_AuthObserver.Get_Type /= 0);

      G_New (Observer);

      Credentials := Gcredentials_New;
      In_Stream   := Gmemory_Input_Stream_New;
      Data        := new Guchar_Array(1 .. 100);
      Out_Stream  := Gmemory_Output_Stream_New
        (Data(Data'First)'Address, 100, Realloc'Unrestricted_Access, null);

      G_New (IO_Stream, In_Stream, Out_Stream);

      --  1. Test default behavior (no signal handlers connected)
      Assert_True (Observer.Allow_Mechanism("EXTERNAL"));
      Assert_True (Observer.Allow_Mechanism("ANONYMOUS"));
      Assert_True
        (Observer.Authorize_Authenticated_Peer (IO_Stream, Credentials));

      --  2. Connect signal handlers
      Observer.On_Allow_Mechanism
        (On_Allow_Mechanism_Cb'Unrestricted_Access);
      Observer.On_Authorize_Authenticated_Peer
        (On_Authorize_Peer_Cb'Unrestricted_Access);

      --  3. Verify signals filter mechanisms and reject peer
      --    allowed
      Assert_True (Observer.Allow_Mechanism ("EXTERNAL"));
      --    disabled
      Assert_False (Observer.Allow_Mechanism ("ANONYMOUS"));
      --    callback always return False so the check should return
      --    False too
      Assert_False
        (Observer.Authorize_Authenticated_Peer (IO_Stream, Credentials));

      --  4. Cover other signal handlers setters
      Observer2 := Gdbus_Auth_Observer_New;
      Slot      := Glib.Menu.Gmenu_New;

      Observer2.On_Allow_Mechanism
        (On_Allow_Mechanism_Slot_Cb'Unrestricted_Access, Slot);
      Observer2.On_Authorize_Authenticated_Peer
        (On_Authorize_Peer_Slot_Cb'Unrestricted_Access, Slot);
      Assert_True (Observer2.Allow_Mechanism ("EXTERNAL"));
      Assert_False (Observer2.Allow_Mechanism ("ANONYMOUS"));
      Assert_False
        (Observer2.Authorize_Authenticated_Peer (IO_Stream, Credentials));

      -- cover exception handlers
      Do_Raise := True;
      Assert_False
        (Observer.Authorize_Authenticated_Peer (IO_Stream, Credentials));
      Assert_False
        (Observer2.Authorize_Authenticated_Peer (IO_Stream, Credentials));

      Assert_False (Observer.Allow_Mechanism ("ANONYMOUS"));
      Assert_False (Observer2.Allow_Mechanism ("ANONYMOUS"));
   end Base_Test;

begin
   --  Initialize GLib before registering the ordinary and data-backed cases.
   Glib.Test.Init;
   Add_Func ("/glib-test/base", Base_Test'Unrestricted_Access);

   --  Return GLib's result so an unexpected test failure fails this test.
   Ada.Command_Line.Set_Exit_Status (Glib.Test.Run);
end Main;
