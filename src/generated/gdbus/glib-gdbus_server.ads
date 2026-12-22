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

--  Glib.GDBus_Server.Gdbus_Server is a helper for listening to and accepting
--  D-Bus connections. This can be used to create a new D-Bus server, allowing
--  two peers to use the D-Bus protocol for their own specialized
--  communication. A server instance provided in this way will not perform
--  message routing or implement the org.freedesktop.DBus interface.
--
--  To just export an object on a well-known name on a message bus, such as
--  the session or system bus, you should instead use g_bus_own_name.
--
--  An example of peer-to-peer communication with GDBus can be found in
--  [gdbus-example-peer.c](https://gitlab.gnome.org/GNOME/glib/-/blob/HEAD/gio/tests/gdbus-example-peer.c).
--
--  Note that a minimal Glib.GDBus_Server.Gdbus_Server will accept connections
--  from any peer. In many use-cases it will be necessary to add a
--  Glib.GDBus_AuthObserver.Gdbus_Auth_Observer that only accepts connections
--  that have successfully authenticated as the same user that is running the
--  Glib.GDBus_Server.Gdbus_Server. Since GLib 2.68 this can be achieved more
--  simply by passing the
--  Glib.GEnums.G_Dbus_Server_Flags_Authentication_Require_Same_User flag to
--  the server.

pragma Warnings (Off, "*is already use-visible*");
with Glib.Cancellable;        use Glib.Cancellable;
with Glib.Error;              use Glib.Error;
with Glib.GDBus_AuthObserver; use Glib.GDBus_AuthObserver;
with Glib.GDBus_Connection;   use Glib.GDBus_Connection;
with Glib.GEnums;             use Glib.GEnums;
with Glib.Object;             use Glib.Object;
with Glib.Properties;         use Glib.Properties;

package Glib.GDBus_Server is

   type Gdbus_Server_Record is new GObject_Record with null record;
   type Gdbus_Server is access all Gdbus_Server_Record'Class;

   ------------------
   -- Constructors --
   ------------------

   procedure G_New_Sync
      (Self        : out Gdbus_Server;
       Address     : UTF8_String;
       Flags       : Glib.GEnums.GDBus_Server_Flags;
       Guid        : UTF8_String;
       Observer    : access Glib.GDBus_AuthObserver.Gdbus_Auth_Observer_Record'Class;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError);
   --  Creates a new D-Bus server that listens on the first address in Address
   --  that works.
   --  Once constructed, you can use Glib.GDBus_Server.Get_Client_Address to
   --  get a D-Bus address string that clients can use to connect.
   --  To have control over the available authentication mechanisms and the
   --  users that are authorized to connect, it is strongly recommended to
   --  provide a non-null Glib.GDBus_AuthObserver.Gdbus_Auth_Observer.
   --  Connect to the Glib.GDBus_Server.Gdbus_Server::new-connection signal to
   --  handle incoming connections.
   --  The returned Glib.GDBus_Server.Gdbus_Server isn't active - you have to
   --  start it with Glib.GDBus_Server.Start.
   --  Glib.GDBus_Server.Gdbus_Server is used in this
   --  [example][gdbus-peer-to-peer].
   --  This is a synchronous failable constructor. There is currently no
   --  asynchronous version.
   --  Since: gtk+ 2.26
   --  @param Address A D-Bus address.
   --  @param Flags Flags from the Glib.GEnums.GDBus_Server_Flags enumeration.
   --  @param Guid A D-Bus GUID.
   --  @param Observer A Glib.GDBus_AuthObserver.Gdbus_Auth_Observer or null.
   --  @param Cancellable A Glib.Cancellable.Gcancellable or null.
   --  @param Error the return location for a recoverable error

   procedure Initialize_Sync
      (Self        : not null access Gdbus_Server_Record'Class;
       Address     : UTF8_String;
       Flags       : Glib.GEnums.GDBus_Server_Flags;
       Guid        : UTF8_String;
       Observer    : access Glib.GDBus_AuthObserver.Gdbus_Auth_Observer_Record'Class;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError);
   --  Creates a new D-Bus server that listens on the first address in Address
   --  that works.
   --  Once constructed, you can use Glib.GDBus_Server.Get_Client_Address to
   --  get a D-Bus address string that clients can use to connect.
   --  To have control over the available authentication mechanisms and the
   --  users that are authorized to connect, it is strongly recommended to
   --  provide a non-null Glib.GDBus_AuthObserver.Gdbus_Auth_Observer.
   --  Connect to the Glib.GDBus_Server.Gdbus_Server::new-connection signal to
   --  handle incoming connections.
   --  The returned Glib.GDBus_Server.Gdbus_Server isn't active - you have to
   --  start it with Glib.GDBus_Server.Start.
   --  Glib.GDBus_Server.Gdbus_Server is used in this
   --  [example][gdbus-peer-to-peer].
   --  This is a synchronous failable constructor. There is currently no
   --  asynchronous version.
   --  Since: gtk+ 2.26
   --  Initialize_Sync does nothing if the object was already created with
   --  another call to Initialize* or G_New.
   --  @param Address A D-Bus address.
   --  @param Flags Flags from the Glib.GEnums.GDBus_Server_Flags enumeration.
   --  @param Guid A D-Bus GUID.
   --  @param Observer A Glib.GDBus_AuthObserver.Gdbus_Auth_Observer or null.
   --  @param Cancellable A Glib.Cancellable.Gcancellable or null.
   --  @param Error the return location for a recoverable error

   function Gdbus_Server_New_Sync
      (Address     : UTF8_String;
       Flags       : Glib.GEnums.GDBus_Server_Flags;
       Guid        : UTF8_String;
       Observer    : access Glib.GDBus_AuthObserver.Gdbus_Auth_Observer_Record'Class;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError) return Gdbus_Server;
   --  Creates a new D-Bus server that listens on the first address in Address
   --  that works.
   --  Once constructed, you can use Glib.GDBus_Server.Get_Client_Address to
   --  get a D-Bus address string that clients can use to connect.
   --  To have control over the available authentication mechanisms and the
   --  users that are authorized to connect, it is strongly recommended to
   --  provide a non-null Glib.GDBus_AuthObserver.Gdbus_Auth_Observer.
   --  Connect to the Glib.GDBus_Server.Gdbus_Server::new-connection signal to
   --  handle incoming connections.
   --  The returned Glib.GDBus_Server.Gdbus_Server isn't active - you have to
   --  start it with Glib.GDBus_Server.Start.
   --  Glib.GDBus_Server.Gdbus_Server is used in this
   --  [example][gdbus-peer-to-peer].
   --  This is a synchronous failable constructor. There is currently no
   --  asynchronous version.
   --  Since: gtk+ 2.26
   --  @param Address A D-Bus address.
   --  @param Flags Flags from the Glib.GEnums.GDBus_Server_Flags enumeration.
   --  @param Guid A D-Bus GUID.
   --  @param Observer A Glib.GDBus_AuthObserver.Gdbus_Auth_Observer or null.
   --  @param Cancellable A Glib.Cancellable.Gcancellable or null.
   --  @param Error the return location for a recoverable error

   function Get_Type return Glib.GType;
   pragma Import (C, Get_Type, "g_dbus_server_get_type");

   -------------
   -- Methods --
   -------------

   function Get_Client_Address
      (Self : not null access Gdbus_Server_Record) return UTF8_String;
   --  Gets a [D-Bus
   --  address](https://dbus.freedesktop.org/doc/dbus-specification.htmladdresses)
   --  string that can be used by clients to connect to Server.
   --  This is valid and non-empty if initializing the
   --  Glib.GDBus_Server.Gdbus_Server succeeded.
   --  Since: gtk+ 2.26
   --  @return A D-Bus address string. Do not free, the string is owned by
   --  Server.

   function Get_Flags
      (Self : not null access Gdbus_Server_Record)
       return Glib.GEnums.GDBus_Server_Flags;
   --  Gets the flags for Server.
   --  Since: gtk+ 2.26
   --  @return A set of flags from the Glib.GEnums.GDBus_Server_Flags
   --  enumeration.

   function Get_Guid
      (Self : not null access Gdbus_Server_Record) return UTF8_String;
   --  Gets the GUID for Server, as provided to Glib.GDBus_Server.G_New_Sync.
   --  Since: gtk+ 2.26
   --  @return A D-Bus GUID. Do not free this string, it is owned by Server.

   function Is_Active
      (Self : not null access Gdbus_Server_Record) return Boolean;
   --  Gets whether Server is active.
   --  Since: gtk+ 2.26
   --  @return True if server is active, False otherwise.

   procedure Start (Self : not null access Gdbus_Server_Record);
   --  Starts Server.
   --  Since: gtk+ 2.26

   procedure Stop (Self : not null access Gdbus_Server_Record);
   --  Stops Server.
   --  Since: gtk+ 2.26

   ----------------------
   -- GtkAda additions --
   ----------------------

   Authentication_Observer_Property : constant Glib.Properties.Property_Object :=
   Glib.Properties.Build ("authentication-observer");
   --  Type: DBus_Auth_Observer
   --  A Glib.GDBus_AuthObserver.Gdbus_Auth_Observer object to assist in the
   --  authentication process or null.

   Flags_Property : constant Glib.GEnums.Property_GDBus_Server_Flags :=
   Glib.GEnums.Build ("flags");
   --  Type: DBus_Server_Flags
   --  Flags from the Glib.GEnums.GDBus_Server_Flags enumeration.

   ----------------
   -- Properties --
   ----------------
   --  The following properties are defined for this widget. See
   --  Glib.Properties for more information on properties)

   Active_Property : constant Glib.Properties.Property_Boolean;
   --  Whether the server is currently active.

   Address_Property : constant Glib.Properties.Property_String;
   --  The D-Bus address to listen on.

   Client_Address_Property : constant Glib.Properties.Property_String;
   --  The D-Bus address that clients can use.

   Guid_Property : constant Glib.Properties.Property_String;
   --  The GUID of the server.
   --
   --  See Glib.GDBus_Connection.Gdbus_Connection:guid for more details.

   -------------
   -- Signals --
   -------------

   type Cb_Gdbus_Server_Gdbus_Connection_Boolean is not null access function
     (Self       : access Gdbus_Server_Record'Class;
      Connection : Glib.GDBus_Connection.Gdbus_Connection)
   return Boolean;

   type Cb_GObject_Gdbus_Connection_Boolean is not null access function
     (Self       : access Glib.Object.GObject_Record'Class;
      Connection : Glib.GDBus_Connection.Gdbus_Connection)
   return Boolean;

   Signal_New_Connection : constant Glib.Signal_Name := "new-connection";
   procedure On_New_Connection
      (Self  : not null access Gdbus_Server_Record;
       Call  : Cb_Gdbus_Server_Gdbus_Connection_Boolean;
       After : Boolean := False);
   procedure On_New_Connection
      (Self  : not null access Gdbus_Server_Record;
       Call  : Cb_GObject_Gdbus_Connection_Boolean;
       Slot  : not null access Glib.Object.GObject_Record'Class;
       After : Boolean := False);
   --  Emitted when a new authenticated connection has been made. Use
   --  Glib.GDBus_Connection.Get_Peer_Credentials to figure out what identity
   --  (if any), was authenticated.
   --
   --  If you want to accept the connection, take a reference to the
   --  Connection object and return True. When you are done with the connection
   --  call Glib.GDBus_Connection.Close and give up your reference. Note that
   --  the other peer may disconnect at any time - a typical thing to do when
   --  accepting a connection is to listen to the
   --  Glib.GDBus_Connection.Gdbus_Connection::closed signal.
   --
   --  If Glib.GDBus_Server.Gdbus_Server:flags contains
   --  Glib.GEnums.G_Dbus_Server_Flags_Run_In_Thread then the signal is emitted
   --  in a new thread dedicated to the connection. Otherwise the signal is
   --  emitted in the [thread-default main
   --  context][g-main-context-push-thread-default] of the thread that Server
   --  was constructed in.
   --
   --  You are guaranteed that signal handlers for this signal runs before
   --  incoming messages on Connection are processed. This means that it's
   --  suitable to call Glib.GDBus_Connection.Register_Object or similar from
   --  the signal handler.
   -- 
   --  Callback parameters:
   --    --  @param Connection A Glib.GDBus_Connection.Gdbus_Connection for the new
   --    --  connection.

private
   Guid_Property : constant Glib.Properties.Property_String :=
     Glib.Properties.Build ("guid");
   Client_Address_Property : constant Glib.Properties.Property_String :=
     Glib.Properties.Build ("client-address");
   Address_Property : constant Glib.Properties.Property_String :=
     Glib.Properties.Build ("address");
   Active_Property : constant Glib.Properties.Property_Boolean :=
     Glib.Properties.Build ("active");
end Glib.GDBus_Server;
