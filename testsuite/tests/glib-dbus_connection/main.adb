--  Simple test of the Glib.GDBus_Connection
with Ada.Synchronous_Task_Control; use Ada.Synchronous_Task_Control;
with Ada.Command_Line;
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
with Glib.GDBus_Types;          use Glib.GDBus_Types;
with Glib.GDBus_Connection;     use Glib.GDBus_Connection;
with Glib.GDBus_AuthObserver;   use Glib.GDBus_AuthObserver;
with Glib.GDBus_Utils;
with Glib.GDBus_Message;        use Glib.GDBus_Message;
with Glib.GDBus_Interfaces;     use Glib.GDBus_Interfaces;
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
   is (C_Realloc (Ptr, Size)) with Convention => C;

   function C_Socketpair
     (Domain   : int;
      SockType : int;
      Protocol : int;
      SV       : out FD_Array) return int
     with Import => True, Convention => C, External_Name => "socketpair";

   ------------------------
   --  Shared Test State --
   ------------------------

   Client_Connection  : Glib.GDBus_Connection.Gdbus_Connection;
   FDs                : FD_Array;
   Server_Stream      : Gsimple_Iostream;
   Client_Stream      : Gsimple_Iostream;
   Error              : Glib.Error.GError;
   Ok                 : Boolean;
   Async_Reply        : Glib.Variant.Gvariant;
   Async              : Ada.Synchronous_Task_Control.Suspension_Object;
   Filter_Called      : Boolean := False;
   User_Filter_Called : Boolean := False;
   Do_Raise           : Boolean := False;
   Flush_Reply        : Boolean := False;

   -------------------------------------------------------------------------
   --  Peer Server Task (handles server-side SASL handshake concurrently) --
   -------------------------------------------------------------------------

   task type Server_Task
     (Stream : Gsimple_Iostream;
      Guid   : UTF8_String_Access)
   is
      entry Wait_Connect (Success : out Boolean);
      entry Send_Signal;
      entry Send_Signal1;
      entry Send_Signal_User;
      entry Send_Signal_User1;
      entry Stop;
   end Server_Task;

   task body Server_Task is
      Srv_Error         : Glib.Error.GError;
      Server_Connection : Glib.GDBus_Connection.Gdbus_Connection;
      Param             : Glib.Variant.Gvariant := Glib.Variant.Null_Gvariant;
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

      --  Wait for main task to subscribe, then emit a test signal to the client
      accept Send_Signal do
         declare
            Sig_Ok : Boolean;
         begin
            Sig_Ok := Server_Connection.Emit_Signal
              (Destination_Bus_Name => "",
               Object_Path          => "/org/example/Object",
               Interface_Name       => "org.example.Interface",
               Signal_Name          => "TestSignal",
               Parameters           => Param,
               Error                => Srv_Error);
            pragma Assert (Sig_Ok);
         end;
      end Send_Signal;

      --  Wait for main task to subscribe, then emit a test signal to the client
      accept Send_Signal1 do
         declare
            Sig_Ok : Boolean;
         begin
            Sig_Ok := Server_Connection.Emit_Signal
              (Destination_Bus_Name => "",
               Object_Path          => "/org/example/Object",
               Interface_Name       => "org.example.Interface",
               Signal_Name          => "TestSignal",
               Parameters           => Param,
               Error                => Srv_Error);
            pragma Assert (Sig_Ok);
         end;
      end Send_Signal1;

      --  Wait for main task to subscribe, then emit a test signal to the client
      accept Send_Signal_User do
         declare
            Sig_Ok : Boolean;
         begin
            Sig_Ok := Server_Connection.Emit_Signal
              (Destination_Bus_Name => "",
               Object_Path          => "/org/example/Object",
               Interface_Name       => "org.example.Interface",
               Signal_Name          => "TestSignal",
               Parameters           => Param,
               Error                => Srv_Error);
            pragma Assert (Sig_Ok);
         end;
      end Send_Signal_User;

      --  Wait for main task to subscribe, then emit a test signal to the client
      accept Send_Signal_User1 do
         declare
            Sig_Ok : Boolean;
         begin
            Sig_Ok := Server_Connection.Emit_Signal
              (Destination_Bus_Name => "",
               Object_Path          => "/org/example/Object",
               Interface_Name       => "org.example.Interface",
               Signal_Name          => "TestSignal",
               Parameters           => Param,
               Error                => Srv_Error);
            pragma Assert (Sig_Ok);
         end;
      end Send_Signal_User1;

      --  Keep Server_Connection alive while the main task runs Call / Call_Sync
      accept Stop;
      Result := Server_Connection.Close_Sync (null, Srv_Error);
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

   -- On_Call_Ready --
   procedure On_Call_Ready
     (Source_Object : access Glib.Object.GObject_Record'Class;
      Res           : Glib.G_Async_Result)
   is
      pragma Unreferenced (Source_Object);
   begin
      Async_Reply :=
        Client_Connection.Call_Finish
          (Res   => Res,
           Error => Error);
      Set_True (Async);
      
      if Do_Raise then
         raise Constraint_Error;
      end if;
   end On_Call_Ready;

   -- On_Signal_Received --
   procedure On_Signal_Received
     (Connection     : not null access Gdbus_Connection_Record'Class;
      Sender_Name    : UTF8_String := "";
      Object_Path    : UTF8_String;
      Interface_Name : UTF8_String;
      Signal_Name    : UTF8_String;
      Parameters     : Glib.Variant.Gvariant)
   is
      pragma Unreferenced
        (Connection, Sender_Name, Object_Path,
         Interface_Name, Signal_Name, Parameters);
   begin
      Set_True (Async);
      if Do_Raise then
         raise Constraint_Error;
      end if;
   end On_Signal_Received;

   -- On_Signal_Received_User --
   procedure On_Signal_Received_User
      (Connection     : not null access Glib.GDBus_Connection.Gdbus_Connection_Record'Class;
      Sender_Name    : UTF8_String := "";
      Object_Path    : UTF8_String;
      Interface_Name : UTF8_String;
      Signal_Name    : UTF8_String;
      Parameters     : Glib.Variant.Gvariant;
      User_Data      : Boolean)
   is
      pragma Unreferenced
        (Connection, Sender_Name, Object_Path,
         Interface_Name, Signal_Name, Parameters, User_Data);
   begin
      Set_True (Async);
      if Do_Raise then
         raise Constraint_Error;
      end if;
   end On_Signal_Received_User;

   -- On_Flush_Ready --
   procedure On_Flush_Ready
     (Source_Object : access Glib.Object.GObject_Record'Class;
      Res           : Glib.G_Async_Result)
   is
      pragma Unreferenced (Source_Object);
   begin
      Flush_Reply :=
        Client_Connection.Flush_Finish
          (Res   => Res,
           Error => Error);
      Set_True (Async);
   end On_Flush_Ready;

   -- On_Send_Message_Ready --
   Async_Reply_Msg : Glib.GDBus_Message.Gdbus_Message;

   procedure On_Send_Message_Ready
     (Source_Object : access Glib.Object.GObject_Record'Class;
      Res           : Glib.G_Async_Result)
   is
      pragma Unreferenced (Source_Object);
   begin
      Async_Reply_Msg :=
        Client_Connection.Send_Message_With_Reply_Finish
          (Res   => Res,
           Error => Error);
      Set_True (Async);
   end On_Send_Message_Ready;

   -- On_Fd_List --
   Fd_List_Out : Boolean := False;
   procedure On_Fd_List
     (Source_Object : access Glib.Object.GObject_Record'Class;
      Res           : Glib.G_Async_Result)
   is
      pragma Unreferenced (Source_Object);
      Fd_List : aliased Gunix_Fdlist := Gunix_Fdlist_New;
   begin
      if Fd_List_Out then
         Async_Reply :=
           Client_Connection.Call_With_Unix_Fd_List_Finish
             (Out_Fd_List => Fd_List'Access,
              Res          => Res,
              Error        => Error);
      else
         Async_Reply :=
           Client_Connection.Call_With_Unix_Fd_List_Finish
             (Out_Fd_List => null,
              Res         => Res,
              Error       => Error);
      end if;
      Set_True (Async);
   end On_Fd_List;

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

   -- Filter_Cb --
   function Filter_Cb
     (Connection : not null access Gdbus_Connection_Record'Class;
      Message    : not null access Glib.GDBus_Message.Gdbus_Message_Record'Class;
      Incoming   : Boolean) return Glib.GDBus_Message.Gdbus_Message
   is
      pragma Unreferenced (Connection, Incoming);
   begin
      Filter_Called := True;
      if Do_Raise then
         raise Constraint_Error;
      else
         return Glib.GDBus_Message.Gdbus_Message (Message);
      end if;
   end Filter_Cb;

   package User_Filters is new Add_Filter_User_Data (Boolean);

   -- User_Filter_Cb --
   function User_Filter_Cb
     (Connection : not null access Glib.GDBus_Connection.Gdbus_Connection_Record'Class;
      Message    : not null access Glib.GDBus_Message.Gdbus_Message_Record'Class;
      Incoming   : Boolean;
      User_Data  : Boolean) return Glib.GDBus_Message.Gdbus_Message
   is
      pragma Unreferenced (Connection, Incoming, User_Data);
   begin
      User_Filter_Called := True;
      if Do_Raise then
         raise Constraint_Error;
      else
         return Glib.GDBus_Message.Gdbus_Message (Message);
      end if;
   end User_Filter_Cb;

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

   ---------------
   -- Base_Test --
   ---------------

   procedure Base_Test is
      Guid : aliased UTF8_String := Glib.GDBus_Utils.Dbus_Generate_Guid;
   begin
      --  Verify GType registration for all stream and connection types
      Assert_True (Glib.Unix_Input_Stream.Get_Type /= 0);
      Assert_True (Glib.Unix_Output_Stream.Get_Type /= 0);
      Assert_True (Glib.GDBus_Connection.Get_Type /= 0);

      --  Create a connected Unix socket pair for peer-to-peer D-Bus I/O
      if C_Socketpair (AF_UNIX, SOCK_STREAM, 0, FDs) /= 0 then
         raise Program_Error with "socketpair failed";
      end if;

      Server_Stream := Make_Stream_From_FD (FDs (0));
      Client_Stream := Make_Stream_From_FD (FDs (1));

      declare
         use Glib.Variant;

         Srv        : Server_Task (Server_Stream, Guid'Access);
         Param      : constant Gvariant := Null_Gvariant;
         Reply_Type : Gvariant_Type;
         Reply      : Gvariant;
         FID        : Guint;
         Msg        : Glib.GDBus_Message.Gdbus_Message;
         Out_Serial : Guint32;
         Reply_Msg  : Glib.GDBus_Message.Gdbus_Message;
         Sub_Id     : Guint;
      begin
         --  1. Client handshake on main task (covers procedure constructor G_New_Sync
         --     and empty Guid => Null_Ptr conversion)
         G_New_Sync
           (Client_Connection,
            Client_Stream,
            "",
            G_Dbus_Connection_Flags_Authentication_Client,
            null,
            null,
            Error);

         Srv.Wait_Connect (Ok);
         Assert_True (Ok);
         Assert_True (Client_Connection /= null);
         Assert_True (To_Address (C_Proxy (Error)) = System.Null_Address);
         Assert_True (Client_Connection.Get_Unique_Name = "");
         Assert_False (Client_Connection.Get_Stream = null);
         Assert_True (Client_Connection.Get_Flags = G_Dbus_Connection_Flags_Authentication_Client);

         Client_Connection.Set_Exit_On_Close (True);
         Assert_True (Client_Connection.Get_Exit_On_Close);
         Client_Connection.Set_Exit_On_Close (False);

         Assert_True (Client_Connection.Get_Capabilities = G_Dbus_Capability_Flags_None);

         --  2. Call_Sync (Success branch): built-in org.freedesktop.DBus.Peer.Ping
         --     Note: Bus_Name => "" maps to NULL for peer-to-peer connections
         Reply := Call_Sync
           (Self           => Client_Connection,
            Bus_Name       => "",
            Object_Path    => "/",
            Interface_Name => "org.freedesktop.DBus.Peer",
            Method_Name    => "Ping",
            Parameters     => Param,
            Reply_Type     => Reply_Type,
            Flags          => G_Dbus_Call_Flags_None,
            Timeout_Msec   => 2000,
            Cancellable    => null,
            Error          => Error);

         Assert_True (To_Address (C_Proxy (Error)) = System.Null_Address);
         Assert_True (Reply /= Null_Gvariant);
         Assert_False (Client_Connection.Get_Last_Serial = 0);
         Assert_True (Client_Connection.Get_Guid = Guid);
         Glib.Variant.Unref (Reply);

         --  3a. Asynchronous Call + Call_Finish (Success branch)
         Async_Reply := Null_Gvariant;

         Client_Connection.Call
           (Bus_Name       => "",
            Object_Path    => "/",
            Interface_Name => "org.freedesktop.DBus.Peer",
            Method_Name    => "Ping",
            Parameters     => Param,
            Reply_Type     => Reply_Type,
            Flags          => G_Dbus_Call_Flags_None,
            Timeout_Msec   => 2000,
            Cancellable    => null,
            Callback       => On_Call_Ready'Unrestricted_Access);

         --  Pump the default GMainContext until On_Call_Ready completes
         Pump;

         Assert_True (To_Address (C_Proxy (Error)) = System.Null_Address);
         Assert_True (Async_Reply /= Null_Gvariant);
         Glib.Variant.Unref (Async_Reply);

         --  cover exception handler
         Do_Raise := True;
         Client_Connection.Call
           (Bus_Name       => "",
            Object_Path    => "/",
            Interface_Name => "org.freedesktop.DBus.Peer",
            Method_Name    => "Ping",
            Parameters     => Param,
            Reply_Type     => Reply_Type,
            Flags          => G_Dbus_Call_Flags_None,
            Timeout_Msec   => 2000,
            Cancellable    => null,
            Callback       => On_Call_Ready'Unrestricted_Access);

         --  Pump the default GMainContext until On_Call_Ready completes
         Pump;
         Do_Raise := False;

         --  Cover Flush
         Assert_True (Client_Connection.Flush_Sync (null, Error));

         --  3b. Emit_Signal (Success branch): emit signal with no parameters
         Assert_True
           (Client_Connection.Emit_Signal
              (Destination_Bus_Name => "",
               Object_Path          => "/org/example/Object",
               Interface_Name       => "org.example.Interface",
               Signal_Name          => "TestSignal",
               Parameters           => Param,
               Error                => Error));
         Assert_True (To_Address (C_Proxy (Error)) = System.Null_Address);

         --  cover exception handler
         Do_Raise := True;
         Assert_True
           (Client_Connection.Emit_Signal
              (Destination_Bus_Name => "",
               Object_Path          => "/org/example/Object",
               Interface_Name       => "org.example.Interface",
               Signal_Name          => "TestSignal",
               Parameters           => Param,
               Error                => Error));
         Assert_True (To_Address (C_Proxy (Error)) = System.Null_Address);
         Do_Raise := False;

         --  3c. Send_Message (Success branch): construct a well-formed signal
         --      message and queue it on the active connection
         Msg := Glib.GDBus_Message.Gdbus_Message_New_Signal
           (Path   => "/org/example/Object",
            Iface  => "org.example.Interface",
            Signal => "RawSignal");

         Assert_True
           (Client_Connection.Send_Message
              (Message    => Msg,
               Flags      => G_Dbus_Send_Message_Flags_None,
               Out_Serial => Out_Serial,
               Error      => Error));
         Assert_True (To_Address (C_Proxy (Error)) = System.Null_Address);
         Assert_True (Out_Serial /= 0);
         Glib.GDBus_Message.Unref (Msg);

         Client_Connection.Start_Message_Processing;

         --  3d. Send_Message_With_Reply_Sync (Success branch): send a low-level
         --      Peer.Ping method-call message and receive the reply message
         Msg := Glib.GDBus_Message.Gdbus_Message_New_Method_Call
           (Name   => "",
            Path   => "/",
            Iface  => "org.freedesktop.DBus.Peer",
            Method => "Ping");

         Out_Serial := 0;
         Reply_Msg := Client_Connection.Send_Message_With_Reply_Sync
           (Message      => Msg,
            Flags        => G_Dbus_Send_Message_Flags_None,
            Timeout_Msec => 2000,
            Out_Serial   => Out_Serial,
            Cancellable  => null,
            Error        => Error);

         Assert_True (To_Address (C_Proxy (Error)) = System.Null_Address);
         Assert_True (Reply_Msg /= null);
         Assert_True (Out_Serial /= 0);
         Glib.GDBus_Message.Unref (Reply_Msg);
         Glib.GDBus_Message.Unref (Msg);

         --  Call_With_Unix_Fd_List_Sync (Success & Error branches)
         declare
            use Glib.GUnixFDList;

            Fd_List     : constant Gunix_Fdlist := Gunix_Fdlist_New;
            Out_Fd_List : aliased Gunix_Fdlist  := null;
            Fd_Reply    : Gvariant;
         begin
            --  Success branch (with null Fd_List / Out_Fd_List)
            Fd_Reply := Client_Connection.Call_With_Unix_Fd_List_Sync
              (Bus_Name       => "",
               Object_Path    => "/",
               Interface_Name => "org.freedesktop.DBus.Peer",
               Method_Name    => "Ping",
               Parameters     => Param,
               Reply_Type     => Reply_Type,
               Flags          => G_Dbus_Call_Flags_None,
               Timeout_Msec   => 2000,
               Fd_List        => null,
               Out_Fd_List    => null,
               Cancellable    => null,
               Error          => Error);

            Assert_True (To_Address (C_Proxy (Error)) = System.Null_Address);
            Assert_True (Fd_Reply /= Null_Gvariant);
            Glib.Variant.Unref (Fd_Reply);

            --  Error branch: invoke missing method to cover Error /= null
            Fd_Reply := Client_Connection.Call_With_Unix_Fd_List_Sync
              (Bus_Name       => "",
               Object_Path    => "/",
               Interface_Name => "org.example.Missing",
               Method_Name    => "DoesNotExist",
               Parameters     => Param,
               Reply_Type     => Reply_Type,
               Flags          => G_Dbus_Call_Flags_None,
               Timeout_Msec   => 2000,
               Fd_List        => null,
               Out_Fd_List    => Out_Fd_List'Access,
               Cancellable    => null,
               Error          => Error);

            Assert_True (To_Address (C_Proxy (Error)) /= System.Null_Address);
            Assert_True (Fd_Reply = Null_Gvariant);
            Glib.Error.Error_Free (Error);
         end;

         --  Call_With_Unix_Fd_List/Finish (Success & Error branches)
         begin
            Client_Connection.Call_With_Unix_Fd_List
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
               Callback       => On_Fd_List'Unrestricted_Access);

            Pump;

            Fd_List_Out := True;
            Client_Connection.Call_With_Unix_Fd_List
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
               Callback       => On_Fd_List'Unrestricted_Access);

            Pump;

            Client_Connection.Call_With_Unix_Fd_List
              (Bus_Name       => "",
               Object_Path    => "/",
               Interface_Name => "org.example.Missing",
               Method_Name    => "DoesNotExist",
               Parameters     => Param,
               Reply_Type     => Reply_Type,
               Flags          => G_Dbus_Call_Flags_None,
               Timeout_Msec   => 2000,
               Fd_List        => null,
               Cancellable    => null,
               Callback       => On_Fd_List'Unrestricted_Access);

            Pump;
         end;

         --  3e. Signal_Subscribe + Signal_Unsubscribe coverage
         Sub_Id := Client_Connection.Signal_Subscribe
           (Sender         => "",
            Interface_Name => "org.example.Interface",
            Member         => "TestSignal",
            Object_Path    => "/org/example/Object",
            Arg0           => "",
            Flags          => G_Dbus_Signal_Flags_None,
            Callback       => On_Signal_Received'Unrestricted_Access);
         Assert_True (Sub_Id /= 0);

         --  Tell Server_Task to emit the signal over the socketpair
         Srv.Send_Signal;

         --  Pump the default GMainContext until On_Signal_Received fires
         Pump;
         Client_Connection.Signal_Unsubscribe (Sub_Id);

         -- cover exception handler
         Do_Raise := True;
         Sub_Id := Client_Connection.Signal_Subscribe
           (Sender         => "",
            Interface_Name => "org.example.Interface",
            Member         => "TestSignal",
            Object_Path    => "/org/example/Object",
            Arg0           => "",
            Flags          => G_Dbus_Signal_Flags_None,
            Callback       => On_Signal_Received'Unrestricted_Access);
         Assert_True (Sub_Id /= 0);

         --  Tell Server_Task to emit the signal over the socketpair
         Srv.Send_Signal1;

         --  Pump the default GMainContext until On_Signal_Received fires
         Pump;
         Do_Raise := False;
         Client_Connection.Signal_Unsubscribe (Sub_Id);

         --  3f. Flush + Flush_Finish coverage
         Client_Connection.Flush (null, On_Flush_Ready'Unrestricted_Access);
         --  Pump the default GMainContext until On_Flush_Ready fires
         Pump;
         Assert_True (Flush_Reply);

         --  3g. Export_Action_Group (Success & Error branches)
         declare
            Actions   : Glib.Simple_Action_Group.Gsimple_Action_Group;
            Action    : Glib.Simple_Action.Gsimple_Action;
            T         : Glib.Variant.Gvariant_Type;
            Export_Id : Guint;
         begin
            Actions := Glib.Simple_Action_Group.Gsimple_Action_Group_New;
            Action  := Glib.Simple_Action.Gsimple_Action_New
              (Name           => "quit",
               Parameter_Type => T);
            Glib.Action_Map.Add_Action (+Actions, +Action);

            --  Success branch: export action group at /org/example/Actions
            Export_Id := Client_Connection.Export_Action_Group
            (Object_Path  => "/org/example/Actions",
               Action_Group => +Actions,
               Error        => Error);

            Assert_True (Export_Id /= 0);
            Assert_True (To_Address (C_Proxy (Error)) = System.Null_Address);

            --  Error branch: exporting again at the same Object_Path fails
            Assert_True
              (Client_Connection.Export_Action_Group
                (Object_Path  => "/org/example/Actions",
                 Action_Group => +Actions,
                 Error        => Error) = 0);
            Assert_True (To_Address (C_Proxy (Error)) /= System.Null_Address);
            Glib.Error.Error_Free (Error);

            --  Optional: if Unexport_Action_Group is bound, unexport and clean up
            Client_Connection.Unexport_Action_Group (Export_Id);
         end;

         --  3h. Export_Menu_Model (Success & Error branches)
         declare
            Menu           : Glib.Menu.Gmenu;
            Menu_Export_Id : Guint;
         begin
            Menu := Glib.Menu.Gmenu_New;
            Menu.Append ("Quit", "app.quit");

            --  Success branch: export menu model at /org/example/Menus
            Menu_Export_Id := Client_Connection.Export_Menu_Model
            (Object_Path => "/org/example/Menus",
               Menu        => Menu,
               Error       => Error);

            Assert_True (Menu_Export_Id /= 0);
            Assert_True (To_Address (C_Proxy (Error)) = System.Null_Address);

            --  Error branch: exporting again at the same Object_Path fails
            Assert_True
            (Client_Connection.Export_Menu_Model
               (Object_Path => "/org/example/Menus",
                  Menu        => Menu,
                  Error       => Error) = 0);
            Assert_True (To_Address (C_Proxy (Error)) /= System.Null_Address);
            Glib.Error.Error_Free (Error);

            --  Optional: if Unexport_Menu_Model is bound, unexport and clean up
            Client_Connection.Unexport_Menu_Model (Menu_Export_Id);
         end;

         --  3i. Register_Object_*
         declare
            use Glib.GDBus_Types;
            use Interfaces.C.Strings;

            --  Minimal mirror of the top of C struct _GDBusNodeInfo
            --  Can be changed when we have binding for it
            type C_GDBus_Node_Info is record
               Ref_Count  : Glib.Gint;
               Path       : chars_ptr;
               Interfaces : System.Address;
            end record
              with Convention => C;
            type C_GDBus_Node_Info_Ptr is access all C_GDBus_Node_Info
              with Convention => C;
            function To_Node_Info is
              new Ada.Unchecked_Conversion (System.Address, C_GDBus_Node_Info_Ptr);

            type Gdbus_Interface_Info_Access is access all Gdbus_Interface_Info
              with Convention => C;

            type C_Info_Array is array (0 .. 0) of aliased Gdbus_Interface_Info_Access
              with Convention => C;
            type C_Info_Array_Ptr is access all C_Info_Array
              with Convention => C;
            function To_Info_Array is
              new Ada.Unchecked_Conversion (System.Address, C_Info_Array_Ptr);

            function C_Node_Info_New_For_Xml
              (Xml_Data : chars_ptr;
               Error    : System.Address) return System.Address
              with Import => True, Convention => C,
                   External_Name => "g_dbus_node_info_new_for_xml";

            procedure C_Node_Info_Unref (Info : System.Address)
              with Import => True, Convention => C,
                   External_Name => "g_dbus_node_info_unref";

            XML_Str          : chars_ptr := New_String
              ("<node><interface name='org.example.TestInterface'/></node>");
            Closure_XML_Str  : chars_ptr := New_String
              ("<node><interface name='org.example.TestClosuresInterface'/></node>");
            Closure2_XML_Str : chars_ptr := New_String
              ("<node><interface name='org.example.TestClosures2Interface'/></node>");
            Node_Info        : System.Address;
            Iface            : Gdbus_Interface_Info_Access;
            Vtable           : aliased GDBus_Interface_VTable :=
              (Padding => (others => System.Null_Address),
               others  => System.Null_Address);
            Reg_Id           : Guint;
         begin
            --  3i1. Register_Object (Success & Error branches)
            Node_Info := C_Node_Info_New_For_Xml (XML_Str, System.Null_Address);
            Free (XML_Str);
            Assert_True (Node_Info /= System.Null_Address);

            Iface := To_Info_Array (To_Node_Info (Node_Info).Interfaces)(0);

            --  Success branch: register object at /org/example/TestObject
            Reg_Id := Client_Connection.Register_Object
              (Object_Path         => "/org/example/TestObject",
               Interface_Info      => Iface.all,
               Vtable              => Vtable'Access,
               User_Data           => System.Null_Address,
               User_Data_Free_Func => null,
               Error               => Error);

            Assert_True (Reg_Id /= 0);
            Assert_True (To_Address (C_Proxy (Error)) = System.Null_Address);

            --  Error branch: registering the same interface on the same path fails
            Assert_True
              (Client_Connection.Register_Object
                 (Object_Path         => "/org/example/TestObject",
                  Interface_Info      => Iface.all,
                  Vtable              => Vtable'Access,
                  User_Data           => System.Null_Address,
                  User_Data_Free_Func => null,
                  Error               => Error) = 0);
            Assert_True (To_Address (C_Proxy (Error)) /= System.Null_Address);
            Glib.Error.Error_Free (Error);

            --  Clean up registration and node info
            Assert_True (Client_Connection.Unregister_Object (Reg_Id));
            C_Node_Info_Unref (Node_Info);

            --  3i2. Register_Object_With_Closures (Success & Error branches)
            Node_Info := C_Node_Info_New_For_Xml (Closure_XML_Str, System.Null_Address);
            Free (Closure_XML_Str);
            Assert_True (Node_Info /= System.Null_Address);

            Iface := To_Info_Array (To_Node_Info (Node_Info).Interfaces)(0);

            --  Success branch: register object with null closures
            Reg_Id := Client_Connection.Register_Object_With_Closures
              (Object_Path          => "/org/example/TestObjectClosures",
               Interface_Info       => Iface.all,
               Method_Call_Closure  => System.Null_Address,
               Get_Property_Closure => System.Null_Address,
               Set_Property_Closure => System.Null_Address,
               Error                => Error);

            Assert_True (Reg_Id /= 0);
            Assert_True (To_Address (C_Proxy (Error)) = System.Null_Address);

            --  Error branch: registering the same interface on the same path fails
            Assert_True
              (Client_Connection.Register_Object_With_Closures
                 (Object_Path          => "/org/example/TestObjectClosures",
                  Interface_Info       => Iface.all,
                  Method_Call_Closure  => System.Null_Address,
                  Get_Property_Closure => System.Null_Address,
                  Set_Property_Closure => System.Null_Address,
                  Error                => Error) = 0);
            Assert_True (To_Address (C_Proxy (Error)) /= System.Null_Address);
            Glib.Error.Error_Free (Error);

            --  Clean up registration and node info
            Assert_True (Client_Connection.Unregister_Object (Reg_Id));
            C_Node_Info_Unref (Node_Info);

            --  3i3. Register_Object_With_Closures2 (Success & Error branches)
            Node_Info := C_Node_Info_New_For_Xml (Closure2_XML_Str, System.Null_Address);
            Free (Closure2_XML_Str);
            Assert_True (Node_Info /= System.Null_Address);

            Iface := To_Info_Array (To_Node_Info (Node_Info).Interfaces)(0);

            --  Success branch: register object with null closures
            Reg_Id := Client_Connection.Register_Object_With_Closures2
              (Object_Path          => "/org/example/TestObjectClosures2",
               Interface_Info       => Iface.all,
               Method_Call_Closure  => System.Null_Address,
               Get_Property_Closure => System.Null_Address,
               Set_Property_Closure => System.Null_Address,
               Error                => Error);

            Assert_True (Reg_Id /= 0);
            Assert_True (To_Address (C_Proxy (Error)) = System.Null_Address);

            --  Error branch: registering the same interface on the same path fails
            Assert_True
              (Client_Connection.Register_Object_With_Closures2
                 (Object_Path          => "/org/example/TestObjectClosures2",
                  Interface_Info       => Iface.all,
                  Method_Call_Closure  => System.Null_Address,
                  Get_Property_Closure => System.Null_Address,
                  Set_Property_Closure => System.Null_Address,
                  Error                => Error) = 0);
            Assert_True (To_Address (C_Proxy (Error)) /= System.Null_Address);
            Glib.Error.Error_Free (Error);

            --  Clean up registration and node info
            Assert_True (Client_Connection.Unregister_Object (Reg_Id));
            C_Node_Info_Unref (Node_Info);
         end;

         --  3j. Register_Subtree (Success & Error branches)
         declare
            use Glib.GDBus_Types;

            Vtable     : aliased GDBus_Subtree_VTable :=
              (Padding => (others => System.Null_Address),
               others  => System.Null_Address);
            Subtree_Id : Guint;
         begin
            --  Success branch: register subtree at /org/example/Subtree
            Subtree_Id := Client_Connection.Register_Subtree
              (Object_Path         => "/org/example/Subtree",
               Vtable              => Vtable'Access,
               Flags               => G_Dbus_Subtree_Flags_None,
               User_Data           => System.Null_Address,
               User_Data_Free_Func => null,
               Error               => Error);

            Assert_True (Subtree_Id /= 0);
            Assert_True (To_Address (C_Proxy (Error)) = System.Null_Address);

            --  Error branch: registering a second subtree at the same path fails
            Assert_True
              (Client_Connection.Register_Subtree
                 (Object_Path         => "/org/example/Subtree",
                  Vtable              => Vtable'Access,
                  Flags               => G_Dbus_Subtree_Flags_None,
                  User_Data           => System.Null_Address,
                  User_Data_Free_Func => null,
                  Error               => Error) = 0);
            Assert_True (To_Address (C_Proxy (Error)) /= System.Null_Address);
            Glib.Error.Error_Free (Error);

            --  Clean up subtree registration
            Assert_True (Client_Connection.Unregister_Subtree (Subtree_Id));
         end;

         --  3k. Send_Message_With_Reply + Send_Message_With_Reply_Finish (Success branch)
         declare
            Msg        : Glib.GDBus_Message.Gdbus_Message;
            Out_Serial : Guint32 := 0;
         begin
            Async_Reply_Msg := null;
            Msg := Glib.GDBus_Message.Gdbus_Message_New_Method_Call
              (Name   => "",
               Path   => "/",
               Iface  => "org.freedesktop.DBus.Peer",
               Method => "Ping");

            Client_Connection.Send_Message_With_Reply
              (Message      => Msg,
               Flags        => G_Dbus_Send_Message_Flags_None,
               Timeout_Msec => 2000,
               Out_Serial   => Out_Serial,
               Cancellable  => null,
               Callback     => On_Send_Message_Ready'Unrestricted_Access);

            Pump;

            Assert_True (To_Address (C_Proxy (Error)) = System.Null_Address);
            Assert_True (Async_Reply_Msg /= null);
            Assert_True (Out_Serial /= 0);
            Glib.GDBus_Message.Unref (Async_Reply_Msg);
            Glib.GDBus_Message.Unref (Msg);
         end;

         declare
            package Pkg is new Signal_Subscribe_User_Data(Boolean);
         begin
            --  3l. Signal_Subscribe + Signal_Unsubscribe coverage with user data
            Sub_Id := Pkg.Signal_Subscribe
              (Client_Connection,
               Sender         => "",
               Interface_Name => "org.example.Interface",
               Member         => "TestSignal",
               Object_Path    => "/org/example/Object",
               Arg0           => "",
               Flags          => G_Dbus_Signal_Flags_None,
               Callback       => On_Signal_Received_User'Unrestricted_Access,
               User_Data      => True);
            Assert_True (Sub_Id /= 0);

            --  Tell Server_Task to emit the signal over the socketpair
            Srv.Send_Signal_User;

            --  Pump the default GMainContext until On_Signal_Received_User fires
            Pump;
            Client_Connection.Signal_Unsubscribe (Sub_Id);

            -- cover exception handler
            Do_Raise := True;
            Sub_Id := Pkg.Signal_Subscribe
              (Client_Connection,
               Sender         => "",
               Interface_Name => "org.example.Interface",
               Member         => "TestSignal",
               Object_Path    => "/org/example/Object",
               Arg0           => "",
               Flags          => G_Dbus_Signal_Flags_None,
               Callback       => On_Signal_Received_User'Unrestricted_Access,
               User_Data      => True);
            Assert_True (Sub_Id /= 0);

            --  Tell Server_Task to emit the signal over the socketpair
            Srv.Send_Signal_User1;

            --  Pump the default GMainContext until On_Signal_Received fires
            Pump;
            Do_Raise := False;
            Client_Connection.Signal_Unsubscribe (Sub_Id);
         end;

         --  4. Register both plain and user-data message filters
         Assert_True
           (Client_Connection.Add_Filter (Filter_Cb'Unrestricted_Access) /= 0);
         FID := User_Filters.Add_Filter
           (Client_Connection, User_Filter_Cb'Unrestricted_Access, True);
         Assert_True (FID /= 0);

         --  5. Call_Sync (Error branch): invoke missing method to cover
         --     Error /= null marshaling and verify both filters fire
         Reply := Call_Sync
           (Self           => Client_Connection,
            Bus_Name       => "",
            Object_Path    => "/",
            Interface_Name => "org.example.Missing",
            Method_Name    => "DoesNotExist",
            Parameters     => Param,
            Reply_Type     => Reply_Type,
            Flags          => G_Dbus_Call_Flags_None,
            Timeout_Msec   => 2000,
            Cancellable    => null,
            Error          => Error);

         Assert_True (To_Address (C_Proxy (Error)) /= System.Null_Address);
         Assert_True (Reply = Null_Gvariant);
         Assert_True (Filter_Called);
         Assert_True (User_Filter_Called);
         Glib.Error.Error_Free (Error);

         Do_Raise := True;
         Filter_Called := False;
         User_Filter_Called := False;

         Reply := Call_Sync
           (Self           => Client_Connection,
            Bus_Name       => "",
            Object_Path    => "/",
            Interface_Name => "org.example.Missing",
            Method_Name    => "DoesNotExist",
            Parameters     => Param,
            Reply_Type     => Reply_Type,
            Flags          => G_Dbus_Call_Flags_None,
            Timeout_Msec   => 2000,
            Cancellable    => null,
            Error          => Error);
         Assert_True (Filter_Called);
         Assert_True (User_Filter_Called);
         Do_Raise := False;

         --  Remove user-data filter and verify only the plain filter remains active
         Client_Connection.Remove_Filter (FID);

         Filter_Called := False;
         User_Filter_Called := False;

         Reply := Call_Sync
           (Self           => Client_Connection,
            Bus_Name       => "",
            Object_Path    => "/",
            Interface_Name => "org.example.Missing",
            Method_Name    => "DoesNotExist",
            Parameters     => Param,
            Reply_Type     => Reply_Type,
            Flags          => G_Dbus_Call_Flags_None,
            Timeout_Msec   => 2000,
            Cancellable    => null,
            Error          => Error);

         Assert_True (To_Address (C_Proxy (Error)) /= System.Null_Address);
         Assert_True (Reply = Null_Gvariant);
         Assert_True (Filter_Called);
         Assert_False (User_Filter_Called);
         Glib.Error.Error_Free (Error);

         --  6. Close connection and cover Emit_Signal (Error branch: G_IO_ERROR_CLOSED)
         Assert_True (Client_Connection.Close_Sync (null, Error));
         Assert_True (Client_Connection.Is_Closed);

         Assert_False
           (Client_Connection.Emit_Signal
              (Destination_Bus_Name => "",
               Object_Path          => "/org/example/Object",
               Interface_Name       => "org.example.Interface",
               Signal_Name          => "TestSignal",
               Parameters           => Param,
               Error                => Error));
         Assert_True (To_Address (C_Proxy (Error)) /= System.Null_Address);
         Glib.Error.Error_Free (Error);

         --  7. Clean shutdown of server task
         Srv.Stop;
      end;

      --  8. Error-branch coverage for Gdbus_Connection_New_Sync (function form):
      --     An empty GMemoryInputStream immediately returns EOF during SASL
      --     authentication, triggering `if Tmp_Error /= null` in the wrapper
      declare
         In_S       : constant Glib.Memory_Input_Stream.Gmemory_Input_Stream :=
           Gmemory_Input_Stream_New;
         Out_S      : constant Glib.Memory_Output_Stream.Gmemory_Output_Stream :=
           Gmemory_Output_Stream_New
             (C_Malloc (10), 10, Realloc'Unrestricted_Access, null);
         IOStream   : constant Glib.Simple_IO_Stream.Gsimple_Iostream :=
           Gsimple_Iostream_New (In_S, Out_S);
         Connection : Glib.GDBus_Connection.Gdbus_Connection;
         Srv_Guid   : constant UTF8_String :=
           Glib.GDBus_Utils.Dbus_Generate_Guid;
      begin
         Connection := Gdbus_Connection_New_Sync
           (IOStream,
            Srv_Guid,
            (G_Dbus_Connection_Flags_Authentication_Server or
             G_Dbus_Connection_Flags_Authentication_Allow_Anonymous),
            null,
            null,
            Error);

         Assert_True (Connection = null);
         Assert_True (To_Address (C_Proxy (Error)) /= System.Null_Address);
         Glib.Error.Error_Free (Error);
         Error := null;
      end;

      --  9. Error-branch coverage for G_New_Sync (procedure form)
      declare
         In_S       : constant Glib.Memory_Input_Stream.Gmemory_Input_Stream :=
           Gmemory_Input_Stream_New;
         Out_S      : constant Glib.Memory_Output_Stream.Gmemory_Output_Stream :=
           Gmemory_Output_Stream_New
             (C_Malloc (10), 10, Realloc'Unrestricted_Access, null);
         Connection : Glib.GDBus_Connection.Gdbus_Connection;
         Srv_Guid   : constant UTF8_String :=
           Glib.GDBus_Utils.Dbus_Generate_Guid;
      begin
         G_New_Sync
           (Connection,
            Gsimple_Iostream_New (In_S, Out_S),
            Srv_Guid,
            (G_Dbus_Connection_Flags_Authentication_Server or
             G_Dbus_Connection_Flags_Authentication_Allow_Anonymous),
            null,
            null,
            Error);

         Assert_True (Connection = null);
         Assert_True (To_Address (C_Proxy (Error)) /= System.Null_Address);
         Glib.Error.Error_Free (Error);
         Error := null;
      end;
   end Base_Test;

begin
   --  Initialize GLib before registering the ordinary and data-backed cases.
   Glib.Test.Init;
   Add_Func ("/glib-test/base", Base_Test'Unrestricted_Access);

   --  Return GLib's result so an unexpected test failure fails this test.
   Ada.Command_Line.Set_Exit_Status (Glib.Test.Run);
end Main;
