--  Simple test of the Glib.GDBus_Connection
with Ada.Synchronous_Task_Control; use Ada.Synchronous_Task_Control;
with Ada.Command_Line;
with Ada.Text_IO;
with Ada.Unchecked_Conversion;

with Glib.Menu;
with Interfaces.C;              use Interfaces.C;
with Interfaces.C.Strings;      use Interfaces.C.Strings;
with Glib;                      use Glib;
with Glib.Main;
with Glib.Test;
with Gtkada.Types;

with Glib.Object;
with Glib.GEnums;               use Glib.GEnums;
with Glib.GDBus_Connection;     use Glib.GDBus_Connection;
with Glib.GDBus_AuthObserver;   use Glib.GDBus_AuthObserver;
with Glib.GDBus_Utils;
with Glib.GDBus_Message;        use Glib.GDBus_Message;
with Glib.GDBus_Interfaces;     use Glib.GDBus_Interfaces;
with Glib.GDBus_Server;         use Glib.GDBus_Server;
with Glib.GUnixFDList;          use Glib.GUnixFDList;
with Glib.Memory_Input_Stream;  use Glib.Memory_Input_Stream;
with Glib.Memory_Output_Stream; use Glib.Memory_Output_Stream;
with Glib.Unix_Input_Stream;    use Glib.Unix_Input_Stream;
with Glib.Unix_Output_Stream;   use Glib.Unix_Output_Stream;
with Glib.Simple_IO_Stream;     use Glib.Simple_IO_Stream;
with Glib.IO_Stream;            use Glib.IO_Stream;
with Glib.GCredentials;         use Glib.GCredentials;
with Glib.Simple_Action_Group;  use Glib.Simple_Action_Group;
with Glib.Simple_Action;        use Glib.Simple_Action;
with Glib.Action_Map;
with Glib.Variant;
with Glib.Error;

with System;                    use System;

procedure Main is
   use Glib.Test;
   use Interfaces.C.Strings;

   procedure Base_Test
   with Convention => C;

   ----------------------------------------------------
   --  C Imports & Low-Level Socket / Memory Helpers --
   ----------------------------------------------------

   type FD_Array is array (0 .. 1) of int
     with Convention => C;

   type UTF8_String_Access is access all UTF8_String;

   AF_UNIX     : constant int := 1;
   SOCK_STREAM : constant int := 1;

   function C_Malloc (Size : Gsize) return System.Address
     with Import => True, Convention => C, External_Name => "malloc";

   function C_Realloc
     (Ptr  : System.Address;
      Size : Gsize) return System.Address
     with Import => True, Convention => C, External_Name => "realloc";

   function Realloc
     (Ptr  : System.Address;
      Size : Gsize) return System.Address
   is (C_Realloc (Ptr, Size));

   function C_Socketpair
     (Domain   : int;
      SockType : int;
      Protocol : int;
      SV       : out FD_Array) return int
     with Import => True, Convention => C, External_Name => "socketpair";

   ------------------------
   --  Shared Test State --
   ------------------------

   type GObject_Access is access all Glib.Object.GObject_Record'Class;

   Client      : Glib.GDBus_Connection.Gdbus_Connection;
   Error       : Glib.Error.GError;
   Ok          : Boolean;
   Async       : Ada.Synchronous_Task_Control.Suspension_Object;
   Do_Raise    : Boolean := False;
   DBus_Server : Glib.GDBus_Server.Gdbus_Server;

   -------------------------------------------------------------------------
   --  Peer Server Task (handles server-side SASL handshake concurrently) --
   -------------------------------------------------------------------------

   task type Server_Task
     (Stream : Gsimple_Iostream;
      Guid   : UTF8_String_Access)
   is
      entry Wait_Connect (Success : out Boolean);
      entry Stop;
   end Server_Task;

   task body Server_Task is
      Srv_Error         : Glib.Error.GError;
      Server_Connection : Glib.GDBus_Connection.Gdbus_Connection;
      Result            : Boolean;
   begin
      --  Covers function constructor Gdbus_Connection_New_Sync and non-empty Guid
      Server_Connection := Gdbus_Connection_New_Sync
        (Stream,
         Guid.all,
         (G_Dbus_Connection_Flags_Authentication_Server or
          G_Dbus_Connection_Flags_Authentication_Allow_Anonymous),
         null,
         null,
         Srv_Error);

      accept Wait_Connect (Success : out Boolean) do
         Success :=
           (Server_Connection /= null
            and then Server_Connection.Is_Closed = False
            and then To_Address (C_Proxy (Srv_Error)) = System.Null_Address
            and then Server_Connection.Get_Peer_Credentials = null);
      end Wait_Connect;

      --  Keep Server_Connection alive while the main task runs Call / Call_Sync
      accept Stop;
      Result := Server_Connection.Close_Sync (null, Srv_Error);
      Glib.Object.Unref (GObject_Access (Server_Connection));
   end Server_Task;

   ---------------------------------------------------------
   --  Stream, Async Callback, and Message Filter Helpers --
   ---------------------------------------------------------

   function Make_Stream_From_FD (FD : int) return Gsimple_Iostream is
      --  Input stream owns and closes FD on disposal; output stream shares it
      In_S  : constant Gunix_Input_Stream :=
        Gunix_Input_Stream_New (Glib.Gint (FD), True);
      Out_S : constant Gunix_Output_Stream :=
        Gunix_Output_Stream_New (Glib.Gint (FD), False);
   begin
      return Gsimple_Iostream_New (In_S, Out_S);
   end Make_Stream_From_FD;

   -- On_Closed_Callback --
   Close_Finish_Reply : Boolean := False;

   procedure On_Closed_Callback
     (Source_Object : access Glib.Object.GObject_Record'Class;
      Res           : Glib.G_Async_Result)
   is
      pragma Unreferenced (Source_Object);
   begin
      Close_Finish_Reply :=
        Client.Close_Finish
          (Res   => Res,
           Error => Error);
      Set_True (Async);
   end On_Closed_Callback;

   -- On_Created_Callback --
   Created_Callback_Error : Boolean := False;
   procedure On_Created_Callback
     (Source_Object : access Glib.Object.GObject_Record'Class;
      Res           : Glib.G_Async_Result)
   is
      pragma Unreferenced (Source_Object);
   begin
      G_New_Finish
        (Self  => Client,
         Res   => Res,
         Error => Error);
      Created_Callback_Error := To_Address (C_Proxy (Error)) /= System.Null_Address;
      Set_True (Async);
   end On_Created_Callback;

   -- On_Created_Callback1 --
   Created_Callback_Error1 : Boolean := False;
   procedure On_Created_Callback1
     (Source_Object : access Glib.Object.GObject_Record'Class;
      Res           : Glib.G_Async_Result)
   is
      pragma Unreferenced (Source_Object);
   begin
      Client := Gdbus_Connection_New_Finish
        (Res   => Res,
         Error => Error);
      Created_Callback_Error1 := To_Address (C_Proxy (Error)) /= System.Null_Address;
      Set_True (Async);
   end On_Created_Callback1;

   -- On_Created_For_Address --
   procedure On_Created_For_Address
     (Source_Object : access Glib.Object.GObject_Record'Class;
      Res           : Glib.G_Async_Result)
   is
      pragma Unreferenced (Source_Object);
   begin
      G_New_For_Address_Finish
        (Self  => Client,
         Res   => Res,
         Error => Error);
      Set_True (Async);
   end On_Created_For_Address;

   -- On_Created_For_Address1 --
   procedure On_Created_For_Address1
     (Source_Object : access Glib.Object.GObject_Record'Class;
      Res           : Glib.G_Async_Result)
   is
      pragma Unreferenced (Source_Object);
   begin
      Client := Gdbus_Connection_New_For_Address_Finish
        (Res   => Res,
         Error => Error);
      Set_True (Async);
   end On_Created_For_Address1;

   -- On_Created_For_Address_User --
   procedure On_Created_For_Address_User
     (Source_Object : access Glib.Object.GObject_Record'Class;
      Res           : Glib.G_Async_Result;
      Data          : Boolean)
   is
      pragma Unreferenced (Source_Object, Data);
   begin
      Client := Gdbus_Connection_New_For_Address_Finish
        (Res   => Res,
         Error => Error);
      Set_True (Async);
      if Do_Raise then
         raise Constraint_Error;
      end if;
   end On_Created_For_Address_User;

   -- On_Close --
   Closed : Boolean := False;

   procedure On_Close
     (Self                 : access Gdbus_Connection_Record'Class;
      Remote_Peer_Vanished : Boolean;
      Error                : Glib.Error.GError)
   is
      pragma Unreferenced (Self, Remote_Peer_Vanished, Error);
   begin
      Closed := True;
   end On_Close;

   -- On_Close1 --
   Closed1 : Boolean := False;

   procedure On_Close1
     (Self                 : access Glib.Object.GObject_Record'Class;
      Remote_Peer_Vanished : Boolean;
      Error                : Glib.Error.GError)
   is
      pragma Unreferenced (Self, Remote_Peer_Vanished, Error);
   begin
      Closed1 := True;
   end On_Close1;

   -- Pump --
   procedure Pump is
      Dummy : Boolean;
   begin
      --  Pump the default GMainContext until callback completion
      while not Current_State (Async) loop
         Dummy := Glib.Main.Main_Context_Iteration
           (Glib.Main.Main_Context_Default, May_Block => True);
      end loop;

      --  Reset suspension state so Pump can be reused for subsequent async calls
      Set_False (Async);
   end Pump;

   task type Pump_Task is
      entry Start;
      entry Done;
   end Pump_Task;

   task body Pump_Task is
   begin
      accept Start;
      Pump; --  Runs Main_Context_Iteration until main task calls Set_True (Async)
      accept Done;
   end Pump_Task;

   Count : Natural := 0;
   New_Connection_Cb1 : Boolean := False;
   New_Connection_Cb2 : Boolean := False;

   function On_New_Connection_Cb1
     (Self       : access Gdbus_Server_Record'Class;
      Connection : Glib.GDBus_Connection.Gdbus_Connection)
   return Boolean is
   begin
      Assert_True (DBus_Server.Get_Guid /= "");
      New_Connection_Cb1 := True;
      if Count = 1 then
         return False;
      else
         raise Constraint_Error;
      end if;
   end On_New_Connection_Cb1;

   function On_New_Connection_Cb2
     (Self       : access Glib.Object.GObject_Record'Class;
      Connection : Glib.GDBus_Connection.Gdbus_Connection)
   return Boolean is
   begin
      Assert_True (DBus_Server.Get_Guid /= "");
      New_Connection_Cb2 := True;
      if Count = 1 then
         return True;
      else
         raise Constraint_Error;
      end if;
   end On_New_Connection_Cb2;

   function Create_Server (Guid : UTF8_String) return String is
      use type GLib.Error.GError;
      Addr       : UTF8_String := "unix:tmpdir=/tmp";
      Srv_Error  : aliased GLib.Error.GError := null;
      Slot       : Glib.Menu.Gmenu;
   begin
      Count := Count + 1;
      --  Create the server on unix:tmpdir=/tmp
      if Count = 1 then
         G_New_Sync
           (DBus_Server,
            Addr,
            G_Dbus_Server_Flags_Authentication_Allow_Anonymous,
            Guid,
            null,
            null,
            Srv_Error);

      else
         DBus_Server := Gdbus_Server_New_Sync      
           (Addr,
            G_Dbus_Server_Flags_Authentication_Allow_Anonymous,
            Guid,
            null,
            null,
            Srv_Error);
      end if;

      Assert_True (DBus_Server /= null);
      Assert_True (To_Address (C_Proxy (Srv_Error)) = System.Null_Address);
      Assert_True (DBus_Server.Get_Flags = G_Dbus_Server_Flags_Authentication_Allow_Anonymous);
      Assert_True (DBus_Server.Get_Guid /= "");
      Assert_True (not DBus_Server.Is_Active);

      if Count in 1 .. 2 then
         Slot := Glib.Menu.Gmenu_New;
         DBus_Server.On_New_Connection (On_New_Connection_Cb1'Unrestricted_Access);
         DBus_Server.On_New_Connection (On_New_Connection_Cb2'Unrestricted_Access, Slot);
      end if;
      DBus_Server.Start;
      delay 0.1;
      return DBus_Server.Get_Client_Address;
   end Create_Server;

   -- Stop_Server --
   procedure Stop_Server is
   begin
      Assert_True (New_Connection_Cb1);
      Assert_True (New_Connection_Cb2);

      Ok := Client.Close_Sync (null, Error);
      Unref (Client);
      DBus_Server.Stop;
      Unref (DBus_Server);
   end Stop_Server;

   ---------------
   -- Base_Test --
   ---------------

   procedure Base_Test is
      Guid : aliased UTF8_String := Glib.GDBus_Utils.Dbus_Generate_Guid;
      FDs  : FD_Array;
   begin
      --  Create a connected Unix socket pair for peer-to-peer D-Bus I/O
      if C_Socketpair (AF_UNIX, SOCK_STREAM, 0, FDs) /= 0 then
         raise Program_Error with "socketpair failed";
      end if;

      declare
         use Glib.Variant;

         Server_Stream : Gsimple_Iostream := Make_Stream_From_FD (FDs (0));
         Client_Stream : Gsimple_Iostream := Make_Stream_From_FD (FDs (1));
         Srv           : Server_Task (Server_Stream, Guid'Unrestricted_Access);
         Slot          : Glib.Menu.Gmenu := Glib.Menu.Gmenu_New;
         Param         : constant Gvariant := Null_Gvariant;
         Reply_Type    : Gvariant_Type;

      begin
         --  Client handshake on main task (covers procedure constructor G_New_Sync
         --     and empty Guid => Null_Ptr conversion)
         Client := Gdbus_Connection_New_Sync
           (Client_Stream,
            "",
            G_Dbus_Connection_Flags_Authentication_Client,
            null,
            null,
            Error);

         Srv.Wait_Connect (Ok);

         Assert_True (Ok);
         Assert_True (Client /= null);

         Client.On_Closed (On_Close'Unrestricted_Access);
         Client.On_Closed (On_Close1'Unrestricted_Access, Slot);
         Client.Close (null, On_Closed_Callback'Unrestricted_Access);
         Pump;
         Assert_True (Closed);
         Assert_True (Closed1);
         Assert_True (Close_Finish_Reply);

         --  Clean shutdown of server task
         Srv.Stop;

         Client.Call
           (Bus_Name       => "",
            Object_Path    => "/",
            Interface_Name => "org.freedesktop.DBus.Peer",
            Method_Name    => "Ping",
            Parameters     => Param,
            Reply_Type     => Reply_Type,
            Flags          => G_Dbus_Call_Flags_None,
            Timeout_Msec   => 2000,
            Cancellable    => null,
            Callback       => null);

         Client.Call_With_Unix_Fd_List
            (Bus_Name       => "",
            Object_Path    => "/",
            Interface_Name => "org.freedesktop.DBus.Peer",
            Method_Name    => "Ping",
            Parameters     => Param,
            Reply_Type     => Reply_Type,
            Flags          => G_Dbus_Call_Flags_None,
            Timeout_Msec   => 2000,
            Fd_List        => null,
            Cancellable    => null,
            Callback       => null);

         declare
            Msg        : Glib.GDBus_Message.Gdbus_Message;
            Out_Serial : Guint32 := 0;
         begin
            Msg := Glib.GDBus_Message.Gdbus_Message_New_Method_Call
              (Name   => "",
               Path   => "/",
               Iface  => "org.freedesktop.DBus.Peer",
               Method => "Ping");

            Client.Send_Message_With_Reply
              (Message      => Msg,
               Flags        => G_Dbus_Send_Message_Flags_None,
               Timeout_Msec => 2000,
               Out_Serial   => Out_Serial,
               Cancellable  => null,
               Callback     => null);

            Assert_True (Out_Serial = 0);
            Glib.GDBus_Message.Unref (Msg);
         end;

         Client.Flush (null, null);
         Client.Close (null, null);

         Glib.Object.Unref (GObject_Access (Client));
      end;

      if C_Socketpair (AF_UNIX, SOCK_STREAM, 0, FDs) /= 0 then
         raise Program_Error with "socketpair failed";
      end if;

      declare
         Server_Stream : Gsimple_Iostream := Make_Stream_From_FD (FDs (0));
         Client_Stream : Gsimple_Iostream := Make_Stream_From_FD (FDs (1));
         Srv           : Server_Task (Server_Stream, Guid'Unrestricted_Access);
      begin
         A_New
           (Client_Stream,
            "",
            G_Dbus_Connection_Flags_Authentication_Client,
            null,
            null,
            On_Created_Callback'Unrestricted_Access);
         Pump;

         Srv.Wait_Connect (Ok);

         Assert_True (Client /= null);
         Assert_True (Client.Close_Sync (null, Error));
         Assert_False (Created_Callback_Error);

         Srv.Stop;
         Glib.Object.Unref (GObject_Access (Client));
      end;

      if C_Socketpair (AF_UNIX, SOCK_STREAM, 0, FDs) /= 0 then
         raise Program_Error with "socketpair failed";
      end if;

      declare
         Server_Stream : Gsimple_Iostream := Make_Stream_From_FD (FDs (0));
         Client_Stream : Gsimple_Iostream := Make_Stream_From_FD (FDs (1));
         Srv           : Server_Task (Server_Stream, Guid'Unrestricted_Access);
      begin
         A_New
           (Client_Stream,
            "",
            G_Dbus_Connection_Flags_Authentication_Client,
            null,
            null,
            On_Created_Callback1'Unrestricted_Access);
         Pump;

         Srv.Wait_Connect (Ok);

         Assert_True (Client /= null);
         Assert_True (Client.Close_Sync (null, Error));
         Assert_False (Created_Callback_Error1);

         Srv.Stop;
         Glib.Object.Unref (GObject_Access (Client));
      end;

      declare
         Client_Stream : Gsimple_Iostream := Make_Stream_From_FD (FDs (1));
      begin
         A_New
           (Client_Stream,
            "",
            G_Dbus_Connection_Flags_Authentication_Client,
            null,
            null,
            On_Created_Callback'Unrestricted_Access);
         Pump;

         Assert_True (Client = null);
         Assert_True (Created_Callback_Error);
      end;

      declare
         Client_Stream : Gsimple_Iostream := Make_Stream_From_FD (FDs (1));
      begin
         A_New
           (Client_Stream,
            "",
            G_Dbus_Connection_Flags_Authentication_Client,
            null,
            null,
            On_Created_Callback1'Unrestricted_Access);
         Pump;

         Assert_True (Client = null);
         Assert_True (Created_Callback_Error1);
      end;

      declare
         Client_Stream : Gsimple_Iostream := Make_Stream_From_FD (FDs (1));
      begin
         A_New
           (Client_Stream,
            "",
            G_Dbus_Connection_Flags_Authentication_Client,
            null,
            null,
            null);

         Assert_True (Client = null);
         Assert_True (Created_Callback_Error1);
      end;

      declare
         Client_Addr : constant String := Create_Server (Guid);
         P           : Pump_Task;
      begin
         P.Start;

         --  Connect Client using Server's generated connectable address
         G_New_For_Address_Sync
            (Self        => Client,
            Address     => Client_Addr,
            Flags       => G_Dbus_Connection_Flags_Authentication_Client,
            Observer    => null,
            Cancellable => null,
            Error       => Error);
         Set_True (Async);
         P.Done;

         Assert_True (Client /= null);
         Assert_True (To_Address (C_Proxy (Error)) = System.Null_Address);
         Assert_True (Client.Get_Unique_Name = "");

         Stop_Server;

         --  Error branch: invalid D-Bus address fails and populates Error
         G_New_For_Address_Sync
           (Self        => Client,
            Address     => "invalid:address",
            Flags       => G_Dbus_Connection_Flags_Authentication_Client,
            Observer    => null,
            Cancellable => null,
            Error       => Error);

         Assert_True (Client = null);
         Assert_True (To_Address (C_Proxy (Error)) /= System.Null_Address);
      end;

      declare
         Client_Addr : constant String := Create_Server (Guid);
         P           : Pump_Task;
      begin
         P.Start;

         --  Connect Client using Server's generated connectable address
         Client := Gdbus_Connection_New_For_Address_Sync
           (Address     => Client_Addr,
            Flags       => G_Dbus_Connection_Flags_Authentication_Client,
            Observer    => null,
            Cancellable => null,
            Error       => Error);
         Set_True (Async);
         P.Done;

         Assert_True (Client /= null);
         Assert_True (To_Address (C_Proxy (Error)) = System.Null_Address);

         Stop_Server;

         --  Error branch
         Client := Gdbus_Connection_New_For_Address_Sync
           (Address     => "invalid:address",
            Flags       => G_Dbus_Connection_Flags_Authentication_Client,
            Observer    => null,
            Cancellable => null,
            Error       => Error);

         Assert_True (Client = null);
         Assert_True (To_Address (C_Proxy (Error)) /= System.Null_Address);
      end;

      declare
         Client_Addr : constant String := Create_Server (Guid);
      begin
         --  Connect Client using Server's generated connectable address
         New_For_Address
            (Address     => Client_Addr,
            Flags       => G_Dbus_Connection_Flags_Authentication_Client,
            Observer    => null,
            Cancellable => null,
            Callback    => On_Created_For_Address'Unrestricted_Access);
         Pump;

         Assert_True (Client /= null);
         Assert_True (To_Address (C_Proxy (Error)) = System.Null_Address);

         Stop_Server;

         New_For_Address
           (Address     => "invalid:address",
            Flags       => (G_Dbus_Connection_Flags_Authentication_Client or
                            G_Dbus_Connection_Flags_Message_Bus_Connection),
            Observer    => null,
            Cancellable => null,
            Callback    => On_Created_For_Address'Unrestricted_Access);

         Pump;

         Assert_True (Client = null);

         -- cover without callback branch
         New_For_Address
           (Address     => "invalid:address",
            Flags       => (G_Dbus_Connection_Flags_Authentication_Client or
                            G_Dbus_Connection_Flags_Message_Bus_Connection),
            Observer    => null,
            Cancellable => null,
            Callback    => null);
      end;

      declare
         Client_Addr : constant String := Create_Server (Guid);
      begin
         --  Connect Client using Server's generated connectable address
         New_For_Address
           (Address     => Client_Addr,
            Flags       => G_Dbus_Connection_Flags_Authentication_Client,
            Observer    => null,
            Cancellable => null,
            Callback    => On_Created_For_Address1'Unrestricted_Access);
         Pump;

         Assert_True (Client /= null);
         Assert_True (To_Address (C_Proxy (Error)) = System.Null_Address);

         Stop_Server;

         New_For_Address
           (Address     => "invalid:address",
            Flags       => (G_Dbus_Connection_Flags_Authentication_Client or
                            G_Dbus_Connection_Flags_Message_Bus_Connection),
            Observer    => null,
            Cancellable => null,
            Callback    => On_Created_For_Address1'Unrestricted_Access);

         Pump;

         Assert_True (Client = null);
      end;

      declare
         package Pkg is new New_For_Address_User_Data(Boolean);
         Client_Addr : constant String := Create_Server (Guid);
      begin
         --  Success branch: connect directly to the system D-Bus daemon
         Pkg.New_For_Address
           (Address     => Client_Addr,
            Flags       => G_Dbus_Connection_Flags_Authentication_Client,
            Observer    => null,
            Cancellable => null,
            Callback    => On_Created_For_Address_User'Unrestricted_Access,
            User_Data   => True);

         Pump;

         Assert_True (Client /= null);
         Assert_True (To_Address (C_Proxy (Error)) = System.Null_Address);

         Stop_Server;

         Pkg.New_For_Address
           (Address     => "invalid:address",
            Flags       => (G_Dbus_Connection_Flags_Authentication_Client or
                            G_Dbus_Connection_Flags_Message_Bus_Connection),
            Observer    => null,
            Cancellable => null,
            Callback    => On_Created_For_Address_User'Unrestricted_Access,
            User_Data   => True);

         Pump;

         Assert_True (Client = null);

         -- cover without callback branch
         Pkg.New_For_Address
           (Address     => "invalid:address",
            Flags       => (G_Dbus_Connection_Flags_Authentication_Client or
                            G_Dbus_Connection_Flags_Message_Bus_Connection),
            Observer    => null,
            Cancellable => null,
            Callback    => null,
            User_Data   => True);
      end;

      declare
         package Pkg is new New_For_Address_User_Data(Boolean);
         Client_Addr : constant String := Create_Server (Guid);
      begin
         --  Success branch: connect directly to the system D-Bus daemon
         Do_Raise := True;
         Pkg.New_For_Address
           (Address     => Client_Addr,
            Flags       => G_Dbus_Connection_Flags_Authentication_Client,
            Observer    => null,
            Cancellable => null,
            Callback    => On_Created_For_Address_User'Unrestricted_Access,
            User_Data   => True);

         Pump;

         Assert_True (Client /= null);

         Stop_Server;
      end;

      --  Some tests for Gunix_*_Stream
      if C_Socketpair (AF_UNIX, SOCK_STREAM, 0, FDs) /= 0 then
         raise Program_Error with "socketpair failed";
      end if;

      declare
         In_S0  : Gunix_Input_Stream;
         Out_S0 : Gunix_Output_Stream;
      begin
         Glib.Unix_Input_Stream.G_New (In_S0, Gint(FDs(0)), True);
         Assert_True (In_S0.Get_Close_Fd);
         Assert_True (In_S0.Get_Fd = Gint(FDs(0)));

         In_S0.Set_Close_Fd (False);
         Assert_False (In_S0.Get_Close_Fd);
         In_S0.Set_Close_Fd (True);

         Glib.Unix_Output_Stream.G_New (Out_S0, Gint(FDs(0)), False);
         Assert_False (Out_S0.Get_Close_Fd);
         Assert_True (Out_S0.Get_Fd = Gint(FDs(0)));

         Out_S0.Set_Close_Fd (True);
         Assert_True (Out_S0.Get_Close_Fd);
         Out_S0.Set_Close_Fd (False);
      end;

      -- some tests for GDBus_Server
      declare
         use type GLib.Error.GError;
         Addr       : UTF8_String := "unix:tmpdir=/notexist";
         Srv_Error  : aliased GLib.Error.GError := null;
      begin
         G_New_Sync
           (DBus_Server,
            Addr,
            G_Dbus_Server_Flags_Authentication_Allow_Anonymous,
            Guid,
            null,
            null,
            Srv_Error);
         Assert_True (DBus_Server = null);

         DBus_Server := Gdbus_Server_New_Sync      
           (Addr,
            G_Dbus_Server_Flags_Authentication_Allow_Anonymous,
            Guid,
            null,
            null,
            Srv_Error);
         Assert_True (DBus_Server = null);
      end;
   end Base_Test;

begin
   --  Initialize GLib before registering the ordinary and data-backed cases.
   Glib.Test.Init;
   Add_Func ("/glib-test/base", Base_Test'Unrestricted_Access);

   --  Return GLib's result so an unexpected test failure fails this test.
   Ada.Command_Line.Set_Exit_Status (Glib.Test.Run);
end Main;
