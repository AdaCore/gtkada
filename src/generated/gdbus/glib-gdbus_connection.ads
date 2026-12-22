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

--  The Glib.GDBus_Connection.Gdbus_Connection type is used for D-Bus
--  connections to remote peers such as a message buses. It is a low-level API
--  that offers a lot of flexibility. For instance, it lets you establish a
--  connection over any transport that can by represented as a
--  Glib.IO_Stream.Giostream.
--
--  This class is rarely used directly in D-Bus clients. If you are writing a
--  D-Bus client, it is often easier to use the g_bus_own_name,
--  g_bus_watch_name or g_dbus_proxy_new_for_bus APIs.
--
--  As an exception to the usual GLib rule that a particular object must not
--  be used by two threads at the same time,
--  Glib.GDBus_Connection.Gdbus_Connection's methods may be called from any
--  thread. This is so that g_bus_get and g_bus_get_sync can safely return the
--  same Glib.GDBus_Connection.Gdbus_Connection when called from any thread.
--
--  Most of the ways to obtain a Glib.GDBus_Connection.Gdbus_Connection
--  automatically initialize it (i.e. connect to D-Bus): for instance,
--  Glib.GDBus_Connection.A_New and g_bus_get, and the synchronous versions of
--  those methods, give you an initialized connection. Language bindings for
--  GIO should use g_initable_new or g_async_initable_new_async, which also
--  initialize the connection.
--
--  If you construct an uninitialized Glib.GDBus_Connection.Gdbus_Connection,
--  such as via g_object_new, you must initialize it via g_initable_init or
--  g_async_initable_init_async before using its methods or properties. Calling
--  methods or accessing properties on a Glib.GDBus_Connection.Gdbus_Connection
--  that has not completed initialization successfully is considered to be
--  invalid, and leads to undefined behaviour. In particular, if initialization
--  fails with a Gerror.Gerror, the only valid thing you can do with that
--  Glib.GDBus_Connection.Gdbus_Connection is to free it with g_object_unref.
--
--  ## An example D-Bus server # {gdbus-server}
--
--  Here is an example for a D-Bus server:
--  [gdbus-example-server.c](https://gitlab.gnome.org/GNOME/glib/-/blob/HEAD/gio/tests/gdbus-example-server.c)
--
--  ## An example for exporting a subtree # {gdbus-subtree-server}
--
--  Here is an example for exporting a subtree:
--  [gdbus-example-subtree.c](https://gitlab.gnome.org/GNOME/glib/-/blob/HEAD/gio/tests/gdbus-example-subtree.c)
--
--  ## An example for file descriptor passing # {gdbus-unix-fd-client}
--
--  Here is an example for passing UNIX file descriptors:
--  [gdbus-unix-fd-client.c](https://gitlab.gnome.org/GNOME/glib/-/blob/HEAD/gio/tests/gdbus-example-unix-fd-client.c)
--
--  ## An example for exporting a GObject # {gdbus-export}
--
--  Here is an example for exporting a Glib.Object.GObject:
--  [gdbus-example-export.c](https://gitlab.gnome.org/GNOME/glib/-/blob/HEAD/gio/tests/gdbus-example-export.c)

pragma Warnings (Off, "*is already use-visible*");
with Glib.Action_Group;          use Glib.Action_Group;
with Glib.Cancellable;           use Glib.Cancellable;
with Glib.Error;                 use Glib.Error;
with Glib.GCredentials;          use Glib.GCredentials;
with Glib.GDBus_AuthObserver;    use Glib.GDBus_AuthObserver;
with Glib.GDBus_Interface_Infos; use Glib.GDBus_Interface_Infos;
with Glib.GDBus_Message;         use Glib.GDBus_Message;
with Glib.GEnums;                use Glib.GEnums;
with Glib.GUnixFDList;           use Glib.GUnixFDList;
with Glib.IO_Stream;             use Glib.IO_Stream;
with Glib.Menu_Model;            use Glib.Menu_Model;
with Glib.Object;                use Glib.Object;
with Glib.Properties;            use Glib.Properties;
with Glib.Values;                use Glib.Values;
with Glib.Variant;               use Glib.Variant;

package Glib.GDBus_Connection is

   type Gdbus_Connection_Record is new GObject_Record with null record;
   type Gdbus_Connection is access all Gdbus_Connection_Record'Class;

   type GDBus_Interface_VTable is record
      Method_Call : System.Address;
      Get_Property : System.Address;
      Set_Property : System.Address;
      Padding : Glib.Gpointer_Array (1 .. 8);
   end record;
   pragma Convention (C, GDBus_Interface_VTable);
   --  Virtual table for handling properties and method calls for a D-Bus
   --  interface.
   --
   --  Since 2.38, if you want to handle getting/setting D-Bus properties
   --  asynchronously, give null as your get_property or set_property function.
   --  The D-Bus call will be directed to your Method_Call function, with the
   --  provided Interface_Name set to "org.freedesktop.DBus.Properties".
   --
   --  Ownership of the Gdbus.Method_Invocation.Gdbus_Method_Invocation object
   --  passed to the method_call function is transferred to your handler; you
   --  must call one of the methods of
   --  Gdbus.Method_Invocation.Gdbus_Method_Invocation to return a reply
   --  (possibly empty), or an error. These functions also take ownership of
   --  the passed-in invocation object, so unless the invocation object has
   --  otherwise been referenced, it will be then be freed. Calling one of
   --  these functions may be done within your method_call implementation but
   --  it also can be done at a later point to handle the method
   --  asynchronously.
   --
   --  The usual checks on the validity of the calls is performed. For `Get`
   --  calls, an error is automatically returned if the property does not exist
   --  or the permissions do not allow access. The same checks are performed
   --  for `Set` calls, and the provided value is also checked for being the
   --  correct type.
   --
   --  For both `Get` and `Set` calls, the
   --  Gdbus.Method_Invocation.Gdbus_Method_Invocation passed to the
   --  Method_Call handler can be queried with
   --  g_dbus_method_invocation_get_property_info to get a pointer to the
   --  Glib.GDBus_Property_Infos.Gdbus_Property_Info of the property.
   --
   --  If you have readable properties specified in your interface info, you
   --  must ensure that you either provide a non-null Get_Property function or
   --  provide implementations of both the `Get` and `GetAll` methods on
   --  org.freedesktop.DBus.Properties interface in your Method_Call function.
   --  Note that the required return type of the `Get` call is `(v)`, not the
   --  type of the property. `GetAll` expects a return value of type `a{sv}`.
   --
   --  If you have writable properties specified in your interface info, you
   --  must ensure that you either provide a non-null Set_Property function or
   --  provide an implementation of the `Set` call. If implementing the call,
   --  you must return the value of type G_VARIANT_TYPE_UNIT.

   type GDBus_Subtree_VTable is record
      Enumerate : System.Address;
      Introspect : System.Address;
      Dispatch : System.Address;
      Padding : Glib.Gpointer_Array (1 .. 8);
   end record;
   pragma Convention (C, GDBus_Subtree_VTable);
   --  Virtual table for handling subtrees registered with
   --  Glib.GDBus_Connection.Register_Subtree.

   ---------------
   -- Callbacks --
   ---------------

   type Gdbus_Message_Filter_Function is access function
     (Connection : not null access Gdbus_Connection_Record'Class;
      Message    : not null access Glib.GDBus_Message.Gdbus_Message_Record'Class;
      Incoming   : Boolean) return Glib.GDBus_Message.Gdbus_Message;
   --  Signature for function used in Glib.GDBus_Connection.Add_Filter.
   --  A filter function is passed a Glib.GDBus_Message.Gdbus_Message and
   --  expected to return a Glib.GDBus_Message.Gdbus_Message too. Passive
   --  filter functions that don't modify the message can simply return the
   --  Message object:
   --
   --     static GDBusMessage *
   --     passive_filter (GDBusConnection *connection
   --                     GDBusMessage    *message,
   --                     gboolean         incoming,
   --                     gpointer         user_data)
   --     {
   --       // inspect Message
   --       return message;
   --     }
   --
   --  Filter functions that wants to drop a message can simply return null:
   --
   --     static GDBusMessage *
   --     drop_filter (GDBusConnection *connection
   --                  GDBusMessage    *message,
   --                  gboolean         incoming,
   --                  gpointer         user_data)
   --     {
   --       if (should_drop_message)
   --         {
   --           g_object_unref (message);
   --           message = NULL;
   --         }
   --       return message;
   --     }
   --
   --  Finally, a filter function may modify a message by copying it:
   --
   --     static GDBusMessage *
   --     modifying_filter (GDBusConnection *connection
   --                       GDBusMessage    *message,
   --                       gboolean         incoming,
   --                       gpointer         user_data)
   --     {
   --       GDBusMessage *copy;
   --       GError *error;
   --
   --       error = NULL;
   --       copy = g_dbus_message_copy (message, &error);
   --       // handle Error being set
   --       g_object_unref (message);
   --
   --       // modify Copy
   --
   --       return copy;
   --     }
   --
   --  If the returned Glib.GDBus_Message.Gdbus_Message is different from
   --  Message and cannot be sent on Connection (it could use features, such as
   --  file descriptors, not compatible with Connection), then a warning is
   --  logged to standard error. Applications can check this ahead of time
   --  using g_dbus_message_to_blob passing a
   --  Glib.GEnums.GDBus_Capability_Flags value obtained from Connection.
   --  Since: gtk+ 2.26
   --  @param Connection A Glib.GDBus_Connection.Gdbus_Connection.
   --  @param Message A locked Glib.GDBus_Message.Gdbus_Message that the
   --  filter function takes ownership of. Has transfer-ownership='full'.
   --  @param Incoming True if it is a message received from the other peer,
   --  False if it is a message to be sent to the other peer.
   --  @return A Glib.GDBus_Message.Gdbus_Message that will be freed with
   --  g_object_unref or null to drop the message. Passive filter functions can
   --  simply return the passed Message object. Has transfer-ownership='full'.

   type Gasync_Ready_Callback is access procedure
     (Source_Object : access Glib.Object.GObject_Record'Class;
      Res           : Glib.G_Async_Result);
   --  Type definition for a function that will be called back when an
   --  asynchronous operation within GIO has been completed.
   --  Gasync_Ready_Callback callbacks from Gtask.Gtask are guaranteed to be
   --  invoked in a later iteration of the thread-default main context (see
   --  [methodGlib.MainContext.push_thread_default]) where the Gtask.Gtask was
   --  created. All other users of Gasync_Ready_Callback must likewise call it
   --  asynchronously in a later iteration of the main context.
   --  The asynchronous operation is guaranteed to have held a reference to
   --  Source_Object from the time when the `*_async` function was called,
   --  until after this callback returns.
   --  @param Source_Object the object the asynchronous operation was started
   --  with.
   --  @param Res a Glib.G_Async_Result.

   type Gdbus_Signal_Callback is access procedure
     (Connection     : not null access Gdbus_Connection_Record'Class;
      Sender_Name    : UTF8_String := "";
      Object_Path    : UTF8_String;
      Interface_Name : UTF8_String;
      Signal_Name    : UTF8_String;
      Parameters     : Glib.Variant.Gvariant);
   --  Signature for callback function used in
   --  Glib.GDBus_Connection.Signal_Subscribe.
   --  Since: gtk+ 2.26
   --  @param Connection A Glib.GDBus_Connection.Gdbus_Connection.
   --  @param Sender_Name The unique bus name of the sender of the signal, or
   --  null on a peer-to-peer D-Bus connection.
   --  @param Object_Path The object path that the signal was emitted on.
   --  @param Interface_Name The name of the interface.
   --  @param Signal_Name The name of the signal.
   --  @param Parameters A Glib.Variant.Gvariant tuple with parameters for the
   --  signal.

   ------------------
   -- Constructors --
   ------------------

   procedure G_New_Finish
      (Self  : out Gdbus_Connection;
       Res   : Glib.G_Async_Result;
       Error : out Glib.Error.GError);
   --  Finishes an operation started with Glib.GDBus_Connection.A_New.
   --  Since: gtk+ 2.26
   --  @param Res a Glib.G_Async_Result obtained from the
   --  Gasync_Ready_Callback passed to Glib.GDBus_Connection.A_New.
   --  @param Error the return location for a recoverable error

   procedure Initialize_Finish
      (Self  : not null access Gdbus_Connection_Record'Class;
       Res   : Glib.G_Async_Result;
       Error : out Glib.Error.GError);
   --  Finishes an operation started with Glib.GDBus_Connection.A_New.
   --  Since: gtk+ 2.26
   --  Initialize_Finish does nothing if the object was already created with
   --  another call to Initialize* or G_New.
   --  @param Res a Glib.G_Async_Result obtained from the
   --  Gasync_Ready_Callback passed to Glib.GDBus_Connection.A_New.
   --  @param Error the return location for a recoverable error

   function Gdbus_Connection_New_Finish
      (Res   : Glib.G_Async_Result;
       Error : out Glib.Error.GError) return Gdbus_Connection;
   --  Finishes an operation started with Glib.GDBus_Connection.A_New.
   --  Since: gtk+ 2.26
   --  @param Res a Glib.G_Async_Result obtained from the
   --  Gasync_Ready_Callback passed to Glib.GDBus_Connection.A_New.
   --  @param Error the return location for a recoverable error

   procedure G_New_For_Address_Finish
      (Self  : out Gdbus_Connection;
       Res   : Glib.G_Async_Result;
       Error : out Glib.Error.GError);
   --  Finishes an operation started with
   --  Glib.GDBus_Connection.New_For_Address.
   --  Since: gtk+ 2.26
   --  @param Res a Glib.G_Async_Result obtained from the
   --  Gasync_Ready_Callback passed to Glib.GDBus_Connection.A_New
   --  @param Error the return location for a recoverable error

   procedure Initialize_For_Address_Finish
      (Self  : not null access Gdbus_Connection_Record'Class;
       Res   : Glib.G_Async_Result;
       Error : out Glib.Error.GError);
   --  Finishes an operation started with
   --  Glib.GDBus_Connection.New_For_Address.
   --  Since: gtk+ 2.26
   --  Initialize_For_Address_Finish does nothing if the object was already
   --  created with another call to Initialize* or G_New.
   --  @param Res a Glib.G_Async_Result obtained from the
   --  Gasync_Ready_Callback passed to Glib.GDBus_Connection.A_New
   --  @param Error the return location for a recoverable error

   function Gdbus_Connection_New_For_Address_Finish
      (Res   : Glib.G_Async_Result;
       Error : out Glib.Error.GError) return Gdbus_Connection;
   --  Finishes an operation started with
   --  Glib.GDBus_Connection.New_For_Address.
   --  Since: gtk+ 2.26
   --  @param Res a Glib.G_Async_Result obtained from the
   --  Gasync_Ready_Callback passed to Glib.GDBus_Connection.A_New
   --  @param Error the return location for a recoverable error

   procedure G_New_For_Address_Sync
      (Self        : out Gdbus_Connection;
       Address     : UTF8_String;
       Flags       : Glib.GEnums.GDBus_Connection_Flags;
       Observer    : access Glib.GDBus_AuthObserver.Gdbus_Auth_Observer_Record'Class;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError);
   --  Synchronously connects and sets up a D-Bus client connection for
   --  exchanging D-Bus messages with an endpoint specified by Address which
   --  must be in the [D-Bus address
   --  format](https://dbus.freedesktop.org/doc/dbus-specification.htmladdresses).
   --  This constructor can only be used to initiate client-side connections -
   --  use Glib.GDBus_Connection.G_New_Sync if you need to act as the server.
   --  In particular, Flags cannot contain the
   --  Glib.GEnums.G_Dbus_Connection_Flags_Authentication_Server,
   --  Glib.GEnums.G_Dbus_Connection_Flags_Authentication_Allow_Anonymous or
   --  Glib.GEnums.G_Dbus_Connection_Flags_Authentication_Require_Same_User
   --  flags.
   --  This is a synchronous failable constructor. See
   --  Glib.GDBus_Connection.New_For_Address for the asynchronous version.
   --  If Observer is not null it may be used to control the authentication
   --  process.
   --  Since: gtk+ 2.26
   --  @param Address a D-Bus address
   --  @param Flags flags describing how to make the connection
   --  @param Observer a Glib.GDBus_AuthObserver.Gdbus_Auth_Observer or null
   --  @param Cancellable a Glib.Cancellable.Gcancellable or null
   --  @param Error the return location for a recoverable error

   procedure Initialize_For_Address_Sync
      (Self        : not null access Gdbus_Connection_Record'Class;
       Address     : UTF8_String;
       Flags       : Glib.GEnums.GDBus_Connection_Flags;
       Observer    : access Glib.GDBus_AuthObserver.Gdbus_Auth_Observer_Record'Class;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError);
   --  Synchronously connects and sets up a D-Bus client connection for
   --  exchanging D-Bus messages with an endpoint specified by Address which
   --  must be in the [D-Bus address
   --  format](https://dbus.freedesktop.org/doc/dbus-specification.htmladdresses).
   --  This constructor can only be used to initiate client-side connections -
   --  use Glib.GDBus_Connection.G_New_Sync if you need to act as the server.
   --  In particular, Flags cannot contain the
   --  Glib.GEnums.G_Dbus_Connection_Flags_Authentication_Server,
   --  Glib.GEnums.G_Dbus_Connection_Flags_Authentication_Allow_Anonymous or
   --  Glib.GEnums.G_Dbus_Connection_Flags_Authentication_Require_Same_User
   --  flags.
   --  This is a synchronous failable constructor. See
   --  Glib.GDBus_Connection.New_For_Address for the asynchronous version.
   --  If Observer is not null it may be used to control the authentication
   --  process.
   --  Since: gtk+ 2.26
   --  Initialize_For_Address_Sync does nothing if the object was already
   --  created with another call to Initialize* or G_New.
   --  @param Address a D-Bus address
   --  @param Flags flags describing how to make the connection
   --  @param Observer a Glib.GDBus_AuthObserver.Gdbus_Auth_Observer or null
   --  @param Cancellable a Glib.Cancellable.Gcancellable or null
   --  @param Error the return location for a recoverable error

   function Gdbus_Connection_New_For_Address_Sync
      (Address     : UTF8_String;
       Flags       : Glib.GEnums.GDBus_Connection_Flags;
       Observer    : access Glib.GDBus_AuthObserver.Gdbus_Auth_Observer_Record'Class;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError) return Gdbus_Connection;
   --  Synchronously connects and sets up a D-Bus client connection for
   --  exchanging D-Bus messages with an endpoint specified by Address which
   --  must be in the [D-Bus address
   --  format](https://dbus.freedesktop.org/doc/dbus-specification.htmladdresses).
   --  This constructor can only be used to initiate client-side connections -
   --  use Glib.GDBus_Connection.G_New_Sync if you need to act as the server.
   --  In particular, Flags cannot contain the
   --  Glib.GEnums.G_Dbus_Connection_Flags_Authentication_Server,
   --  Glib.GEnums.G_Dbus_Connection_Flags_Authentication_Allow_Anonymous or
   --  Glib.GEnums.G_Dbus_Connection_Flags_Authentication_Require_Same_User
   --  flags.
   --  This is a synchronous failable constructor. See
   --  Glib.GDBus_Connection.New_For_Address for the asynchronous version.
   --  If Observer is not null it may be used to control the authentication
   --  process.
   --  Since: gtk+ 2.26
   --  @param Address a D-Bus address
   --  @param Flags flags describing how to make the connection
   --  @param Observer a Glib.GDBus_AuthObserver.Gdbus_Auth_Observer or null
   --  @param Cancellable a Glib.Cancellable.Gcancellable or null
   --  @param Error the return location for a recoverable error

   procedure G_New_Sync
      (Self        : out Gdbus_Connection;
       Stream      : not null access Glib.IO_Stream.Giostream_Record'Class;
       Guid        : UTF8_String := "";
       Flags       : Glib.GEnums.GDBus_Connection_Flags;
       Observer    : access Glib.GDBus_AuthObserver.Gdbus_Auth_Observer_Record'Class;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError);
   --  Synchronously sets up a D-Bus connection for exchanging D-Bus messages
   --  with the end represented by Stream.
   --  If Stream is a Gsocket.Connection.Gsocket_Connection, then the
   --  corresponding Gsocket.Gsocket will be put into non-blocking mode.
   --  The D-Bus connection will interact with Stream from a worker thread. As
   --  a result, the caller should not interact with Stream after this method
   --  has been called, except by calling g_object_unref on it.
   --  If Observer is not null it may be used to control the authentication
   --  process.
   --  This is a synchronous failable constructor. See
   --  Glib.GDBus_Connection.A_New for the asynchronous version.
   --  Since: gtk+ 2.26
   --  @param Stream a Glib.IO_Stream.Giostream
   --  @param Guid the GUID to use if authenticating as a server or null
   --  @param Flags flags describing how to make the connection
   --  @param Observer a Glib.GDBus_AuthObserver.Gdbus_Auth_Observer or null
   --  @param Cancellable a Glib.Cancellable.Gcancellable or null
   --  @param Error the return location for a recoverable error

   procedure Initialize_Sync
      (Self        : not null access Gdbus_Connection_Record'Class;
       Stream      : not null access Glib.IO_Stream.Giostream_Record'Class;
       Guid        : UTF8_String := "";
       Flags       : Glib.GEnums.GDBus_Connection_Flags;
       Observer    : access Glib.GDBus_AuthObserver.Gdbus_Auth_Observer_Record'Class;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError);
   --  Synchronously sets up a D-Bus connection for exchanging D-Bus messages
   --  with the end represented by Stream.
   --  If Stream is a Gsocket.Connection.Gsocket_Connection, then the
   --  corresponding Gsocket.Gsocket will be put into non-blocking mode.
   --  The D-Bus connection will interact with Stream from a worker thread. As
   --  a result, the caller should not interact with Stream after this method
   --  has been called, except by calling g_object_unref on it.
   --  If Observer is not null it may be used to control the authentication
   --  process.
   --  This is a synchronous failable constructor. See
   --  Glib.GDBus_Connection.A_New for the asynchronous version.
   --  Since: gtk+ 2.26
   --  Initialize_Sync does nothing if the object was already created with
   --  another call to Initialize* or G_New.
   --  @param Stream a Glib.IO_Stream.Giostream
   --  @param Guid the GUID to use if authenticating as a server or null
   --  @param Flags flags describing how to make the connection
   --  @param Observer a Glib.GDBus_AuthObserver.Gdbus_Auth_Observer or null
   --  @param Cancellable a Glib.Cancellable.Gcancellable or null
   --  @param Error the return location for a recoverable error

   function Gdbus_Connection_New_Sync
      (Stream      : not null access Glib.IO_Stream.Giostream_Record'Class;
       Guid        : UTF8_String := "";
       Flags       : Glib.GEnums.GDBus_Connection_Flags;
       Observer    : access Glib.GDBus_AuthObserver.Gdbus_Auth_Observer_Record'Class;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError) return Gdbus_Connection;
   --  Synchronously sets up a D-Bus connection for exchanging D-Bus messages
   --  with the end represented by Stream.
   --  If Stream is a Gsocket.Connection.Gsocket_Connection, then the
   --  corresponding Gsocket.Gsocket will be put into non-blocking mode.
   --  The D-Bus connection will interact with Stream from a worker thread. As
   --  a result, the caller should not interact with Stream after this method
   --  has been called, except by calling g_object_unref on it.
   --  If Observer is not null it may be used to control the authentication
   --  process.
   --  This is a synchronous failable constructor. See
   --  Glib.GDBus_Connection.A_New for the asynchronous version.
   --  Since: gtk+ 2.26
   --  @param Stream a Glib.IO_Stream.Giostream
   --  @param Guid the GUID to use if authenticating as a server or null
   --  @param Flags flags describing how to make the connection
   --  @param Observer a Glib.GDBus_AuthObserver.Gdbus_Auth_Observer or null
   --  @param Cancellable a Glib.Cancellable.Gcancellable or null
   --  @param Error the return location for a recoverable error

   function Get_Type return Glib.GType;
   pragma Import (C, Get_Type, "g_dbus_connection_get_type");

   -------------
   -- Methods --
   -------------

   function Add_Filter
      (Self            : not null access Gdbus_Connection_Record;
       Filter_Function : not null Gdbus_Message_Filter_Function)
       return Guint;
   --  Adds a message filter. Filters are handlers that are run on all
   --  incoming and outgoing messages, prior to standard dispatch. Filters are
   --  run in the order that they were added. The same handler can be added as
   --  a filter more than once, in which case it will be run more than once.
   --  Filters added during a filter callback won't be run on the message being
   --  processed. Filter functions are allowed to modify and even drop
   --  messages.
   --  Note that filters are run in a dedicated message handling thread so
   --  they can't block and, generally, can't do anything but signal a worker
   --  thread. Also note that filters are rarely needed - use API such as
   --  Glib.GDBus_Connection.Send_Message_With_Reply,
   --  Glib.GDBus_Connection.Signal_Subscribe or Glib.GDBus_Connection.Call
   --  instead.
   --  If a filter consumes an incoming message the message is not dispatched
   --  anywhere else - not even the standard dispatch machinery (that API such
   --  as Glib.GDBus_Connection.Signal_Subscribe and
   --  Glib.GDBus_Connection.Send_Message_With_Reply relies on) will see the
   --  message. Similarly, if a filter consumes an outgoing message, the
   --  message will not be sent to the other peer.
   --  If User_Data_Free_Func is non-null, it will be called (in the
   --  thread-default main context of the thread you are calling this method
   --  from) at some point after User_Data is no longer needed. (It is not
   --  guaranteed to be called synchronously when the filter is removed, and
   --  may be called after Connection has been destroyed.)
   --  Since: gtk+ 2.26
   --  @param Filter_Function a filter function
   --  @return a filter identifier that can be used with
   --  Glib.GDBus_Connection.Remove_Filter

   generic
      type User_Data_Type (<>) is private;
      with procedure Destroy (Data : in out User_Data_Type) is null;
   package Add_Filter_User_Data is

      type Gdbus_Message_Filter_Function is access function
        (Connection : not null access Glib.GDBus_Connection.Gdbus_Connection_Record'Class;
         Message    : not null access Glib.GDBus_Message.Gdbus_Message_Record'Class;
         Incoming   : Boolean;
         User_Data  : User_Data_Type) return Glib.GDBus_Message.Gdbus_Message;
      --  Signature for function used in Glib.GDBus_Connection.Add_Filter.
      --  A filter function is passed a Glib.GDBus_Message.Gdbus_Message and
      --  expected to return a Glib.GDBus_Message.Gdbus_Message too. Passive
      --  filter functions that don't modify the message can simply return the
      --  Message object:
      --
      --     static GDBusMessage *
      --     passive_filter (GDBusConnection *connection
      --                     GDBusMessage    *message,
      --                     gboolean         incoming,
      --                     gpointer         user_data)
      --     {
      --       // inspect Message
      --       return message;
      --     }
      --
      --  Filter functions that wants to drop a message can simply return null:
      --
      --     static GDBusMessage *
      --     drop_filter (GDBusConnection *connection
      --                  GDBusMessage    *message,
      --                  gboolean         incoming,
      --                  gpointer         user_data)
      --     {
      --       if (should_drop_message)
      --         {
      --           g_object_unref (message);
      --           message = NULL;
      --         }
      --       return message;
      --     }
      --
      --  Finally, a filter function may modify a message by copying it:
      --
      --     static GDBusMessage *
      --     modifying_filter (GDBusConnection *connection
      --                       GDBusMessage    *message,
      --                       gboolean         incoming,
      --                       gpointer         user_data)
      --     {
      --       GDBusMessage *copy;
      --       GError *error;
      --
      --       error = NULL;
      --       copy = g_dbus_message_copy (message, &error);
      --       // handle Error being set
      --       g_object_unref (message);
      --
      --       // modify Copy
      --
      --       return copy;
      --     }
      --
      --  If the returned Glib.GDBus_Message.Gdbus_Message is different from
      --  Message and cannot be sent on Connection (it could use features, such as
      --  file descriptors, not compatible with Connection), then a warning is
      --  logged to standard error. Applications can check this ahead of time
      --  using g_dbus_message_to_blob passing a
      --  Glib.GEnums.GDBus_Capability_Flags value obtained from Connection.
      --  Since: gtk+ 2.26
      --  @param Connection A Glib.GDBus_Connection.Gdbus_Connection.
      --  @param Message A locked Glib.GDBus_Message.Gdbus_Message that the
      --  filter function takes ownership of. Has transfer-ownership='full'.
      --  @param Incoming True if it is a message received from the other peer,
      --  False if it is a message to be sent to the other peer.
      --  @param User_Data User data passed when adding the filter.
      --  @return A Glib.GDBus_Message.Gdbus_Message that will be freed with
      --  g_object_unref or null to drop the message. Passive filter functions can
      --  simply return the passed Message object. Has transfer-ownership='full'.

      function Add_Filter
         (Self            : not null access Glib.GDBus_Connection.Gdbus_Connection_Record'Class;
          Filter_Function : not null Gdbus_Message_Filter_Function;
          User_Data       : User_Data_Type) return Guint;
      --  Adds a message filter. Filters are handlers that are run on all
      --  incoming and outgoing messages, prior to standard dispatch. Filters
      --  are run in the order that they were added. The same handler can be
      --  added as a filter more than once, in which case it will be run more
      --  than once. Filters added during a filter callback won't be run on the
      --  message being processed. Filter functions are allowed to modify and
      --  even drop messages.
      --  Note that filters are run in a dedicated message handling thread so
      --  they can't block and, generally, can't do anything but signal a
      --  worker thread. Also note that filters are rarely needed - use API
      --  such as Glib.GDBus_Connection.Send_Message_With_Reply,
      --  Glib.GDBus_Connection.Signal_Subscribe or Glib.GDBus_Connection.Call
      --  instead.
      --  If a filter consumes an incoming message the message is not
      --  dispatched anywhere else - not even the standard dispatch machinery
      --  (that API such as Glib.GDBus_Connection.Signal_Subscribe and
      --  Glib.GDBus_Connection.Send_Message_With_Reply relies on) will see the
      --  message. Similarly, if a filter consumes an outgoing message, the
      --  message will not be sent to the other peer.
      --  If User_Data_Free_Func is non-null, it will be called (in the
      --  thread-default main context of the thread you are calling this method
      --  from) at some point after User_Data is no longer needed. (It is not
      --  guaranteed to be called synchronously when the filter is removed, and
      --  may be called after Connection has been destroyed.)
      --  Since: gtk+ 2.26
      --  @param Filter_Function a filter function
      --  @param User_Data user data to pass to Filter_Function
      --  @return a filter identifier that can be used with
      --  Glib.GDBus_Connection.Remove_Filter

   end Add_Filter_User_Data;

   procedure Call
      (Self           : not null access Gdbus_Connection_Record;
       Bus_Name       : UTF8_String := "";
       Object_Path    : UTF8_String;
       Interface_Name : UTF8_String;
       Method_Name    : UTF8_String;
       Parameters     : Glib.Variant.Gvariant;
       Reply_Type     : Glib.Variant.Gvariant_Type;
       Flags          : Glib.GEnums.GDBus_Call_Flags;
       Timeout_Msec   : Glib.Gint;
       Cancellable    : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback       : Gasync_Ready_Callback);
   --  Asynchronously invokes the Method_Name method on the Interface_Name
   --  D-Bus interface on the remote object at Object_Path owned by Bus_Name.
   --  If Connection is closed then the operation will fail with
   --  G_IO_ERROR_CLOSED. If Cancellable is canceled, the operation will fail
   --  with G_IO_ERROR_CANCELLED. If Parameters contains a value not compatible
   --  with the D-Bus protocol, the operation fails with
   --  G_IO_ERROR_INVALID_ARGUMENT.
   --  If Reply_Type is non-null then the reply will be checked for having
   --  this type and an error will be raised if it does not match. Said another
   --  way, if you give a Reply_Type then any non-null return value will be of
   --  this type. Unless it's G_VARIANT_TYPE_UNIT, the Reply_Type will be a
   --  tuple containing one or more values.
   --  If the Parameters Glib.Variant.Gvariant is floating, it is consumed.
   --  This allows convenient 'inline' use of g_variant_new, e.g.:
   --
   --     g_dbus_connection_call (connection,
   --                             "org.freedesktop.StringThings",
   --                             "/org/freedesktop/StringThings",
   --                             "org.freedesktop.StringThings",
   --                             "TwoStrings",
   --                             g_variant_new ("(ss)",
   --                                            "Thing One",
   --                                            "Thing Two"),
   --                             NULL,
   --                             G_DBUS_CALL_FLAGS_NONE,
   --                             -1,
   --                             NULL,
   --                             (GAsyncReadyCallback) two_strings_done,
   --                             NULL);
   --
   --  This is an asynchronous method. When the operation is finished,
   --  Callback will be invoked in the [thread-default main
   --  context][g-main-context-push-thread-default] of the thread you are
   --  calling this method from. You can then call
   --  Glib.GDBus_Connection.Call_Finish to get the result of the operation.
   --  See Glib.GDBus_Connection.Call_Sync for the synchronous version of this
   --  function.
   --  If Callback is null then the D-Bus method call message will be sent
   --  with the Glib.GEnums.G_Dbus_Message_Flags_No_Reply_Expected flag set.
   --  Since: gtk+ 2.26
   --  @param Bus_Name a unique or well-known bus name or null if Connection
   --  is not a message bus connection
   --  @param Object_Path path of remote object
   --  @param Interface_Name D-Bus interface to invoke method on
   --  @param Method_Name the name of the method to invoke
   --  @param Parameters a Glib.Variant.Gvariant tuple with parameters for the
   --  method or null if not passing parameters
   --  @param Reply_Type the expected type of the reply (which will be a
   --  tuple), or null
   --  @param Flags flags from the Glib.GEnums.GDBus_Call_Flags enumeration
   --  @param Timeout_Msec the timeout in milliseconds, -1 to use the default
   --  timeout or G_MAXINT for no timeout
   --  @param Cancellable a Glib.Cancellable.Gcancellable or null
   --  @param Callback a Gasync_Ready_Callback to call when the request is
   --  satisfied or null if you don't care about the result of the method
   --  invocation

   function Call_Finish
      (Self  : not null access Gdbus_Connection_Record;
       Res   : Glib.G_Async_Result;
       Error : out Glib.Error.GError) return Glib.Variant.Gvariant;
   --  Finishes an operation started with Glib.GDBus_Connection.Call.
   --  Since: gtk+ 2.26
   --  @param Res a Glib.G_Async_Result obtained from the
   --  Gasync_Ready_Callback passed to Glib.GDBus_Connection.Call
   --  @param Error the return location for a recoverable error
   --  @return null if Error is set. Otherwise a non-floating
   --  Glib.Variant.Gvariant tuple with return values. Free with
   --  Glib.Variant.Unref. Has transfer-ownership='full'.

   function Call_Sync
      (Self           : not null access Gdbus_Connection_Record;
       Bus_Name       : UTF8_String := "";
       Object_Path    : UTF8_String;
       Interface_Name : UTF8_String;
       Method_Name    : UTF8_String;
       Parameters     : Glib.Variant.Gvariant;
       Reply_Type     : Glib.Variant.Gvariant_Type;
       Flags          : Glib.GEnums.GDBus_Call_Flags;
       Timeout_Msec   : Glib.Gint;
       Cancellable    : access Glib.Cancellable.Gcancellable_Record'Class;
       Error          : out Glib.Error.GError) return Glib.Variant.Gvariant;
   --  Synchronously invokes the Method_Name method on the Interface_Name
   --  D-Bus interface on the remote object at Object_Path owned by Bus_Name.
   --  If Connection is closed then the operation will fail with
   --  G_IO_ERROR_CLOSED. If Cancellable is canceled, the operation will fail
   --  with G_IO_ERROR_CANCELLED. If Parameters contains a value not compatible
   --  with the D-Bus protocol, the operation fails with
   --  G_IO_ERROR_INVALID_ARGUMENT.
   --  If Reply_Type is non-null then the reply will be checked for having
   --  this type and an error will be raised if it does not match. Said another
   --  way, if you give a Reply_Type then any non-null return value will be of
   --  this type.
   --  If the Parameters Glib.Variant.Gvariant is floating, it is consumed.
   --  This allows convenient 'inline' use of g_variant_new, e.g.:
   --
   --     g_dbus_connection_call_sync (connection,
   --                                  "org.freedesktop.StringThings",
   --                                  "/org/freedesktop/StringThings",
   --                                  "org.freedesktop.StringThings",
   --                                  "TwoStrings",
   --                                  g_variant_new ("(ss)",
   --                                                 "Thing One",
   --                                                 "Thing Two"),
   --                                  NULL,
   --                                  G_DBUS_CALL_FLAGS_NONE,
   --                                  -1,
   --                                  NULL,
   --                                  &error);
   --
   --  The calling thread is blocked until a reply is received. See
   --  Glib.GDBus_Connection.Call for the asynchronous version of this method.
   --  Since: gtk+ 2.26
   --  @param Bus_Name a unique or well-known bus name or null if Connection
   --  is not a message bus connection
   --  @param Object_Path path of remote object
   --  @param Interface_Name D-Bus interface to invoke method on
   --  @param Method_Name the name of the method to invoke
   --  @param Parameters a Glib.Variant.Gvariant tuple with parameters for the
   --  method or null if not passing parameters
   --  @param Reply_Type the expected type of the reply, or null
   --  @param Flags flags from the Glib.GEnums.GDBus_Call_Flags enumeration
   --  @param Timeout_Msec the timeout in milliseconds, -1 to use the default
   --  timeout or G_MAXINT for no timeout
   --  @param Cancellable a Glib.Cancellable.Gcancellable or null
   --  @param Error the return location for a recoverable error
   --  @return null if Error is set. Otherwise a non-floating
   --  Glib.Variant.Gvariant tuple with return values. Free with
   --  Glib.Variant.Unref. Has transfer-ownership='full'.

   procedure Call_With_Unix_Fd_List
      (Self           : not null access Gdbus_Connection_Record;
       Bus_Name       : UTF8_String := "";
       Object_Path    : UTF8_String;
       Interface_Name : UTF8_String;
       Method_Name    : UTF8_String;
       Parameters     : Glib.Variant.Gvariant;
       Reply_Type     : Glib.Variant.Gvariant_Type;
       Flags          : Glib.GEnums.GDBus_Call_Flags;
       Timeout_Msec   : Glib.Gint;
       Fd_List        : access Glib.GUnixFDList.Gunix_Fdlist_Record'Class;
       Cancellable    : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback       : Gasync_Ready_Callback);
   --  Like Glib.GDBus_Connection.Call but also takes a
   --  Glib.GUnixFDList.Gunix_Fdlist object.
   --  The file descriptors normally correspond to G_VARIANT_TYPE_HANDLE
   --  values in the body of the message. For example, if a message contains
   --  two file descriptors, Fd_List would have length 2, and
   --  `g_variant_new_handle (0)` and `g_variant_new_handle (1)` would appear
   --  somewhere in the body of the message (not necessarily in that order!) to
   --  represent the file descriptors at indexes 0 and 1 respectively.
   --  When designing D-Bus APIs that are intended to be interoperable, please
   --  note that non-GDBus implementations of D-Bus can usually only access
   --  file descriptors if they are referenced in this way by a value of type
   --  G_VARIANT_TYPE_HANDLE in the body of the message.
   --  This method is only available on UNIX.
   --  Since: gtk+ 2.30
   --  @param Bus_Name a unique or well-known bus name or null if Connection
   --  is not a message bus connection
   --  @param Object_Path path of remote object
   --  @param Interface_Name D-Bus interface to invoke method on
   --  @param Method_Name the name of the method to invoke
   --  @param Parameters a Glib.Variant.Gvariant tuple with parameters for the
   --  method or null if not passing parameters
   --  @param Reply_Type the expected type of the reply, or null
   --  @param Flags flags from the Glib.GEnums.GDBus_Call_Flags enumeration
   --  @param Timeout_Msec the timeout in milliseconds, -1 to use the default
   --  timeout or G_MAXINT for no timeout
   --  @param Fd_List a Glib.GUnixFDList.Gunix_Fdlist or null
   --  @param Cancellable a Glib.Cancellable.Gcancellable or null
   --  @param Callback a Gasync_Ready_Callback to call when the request is
   --  satisfied or null if you don't * care about the result of the method
   --  invocation

   function Call_With_Unix_Fd_List_Finish
      (Self        : not null access Gdbus_Connection_Record;
       Out_Fd_List : access Glib.GUnixFDList.Gunix_Fdlist := null;
       Res         : Glib.G_Async_Result;
       Error       : out Glib.Error.GError) return Glib.Variant.Gvariant;
   --  Finishes an operation started with
   --  Glib.GDBus_Connection.Call_With_Unix_Fd_List.
   --  The file descriptors normally correspond to G_VARIANT_TYPE_HANDLE
   --  values in the body of the message. For example, if
   --  Glib.Variant.Get_Handle returns 5, that is intended to be a reference to
   --  the file descriptor that can be accessed by `g_unix_fd_list_get
   --  (*out_fd_list, 5, ...)`.
   --  When designing D-Bus APIs that are intended to be interoperable, please
   --  note that non-GDBus implementations of D-Bus can usually only access
   --  file descriptors if they are referenced in this way by a value of type
   --  G_VARIANT_TYPE_HANDLE in the body of the message.
   --  Since: gtk+ 2.30
   --  @param Out_Fd_List return location for a Glib.GUnixFDList.Gunix_Fdlist
   --  or null. Has transfer-ownership='full'.
   --  @param Res a Glib.G_Async_Result obtained from the
   --  Gasync_Ready_Callback passed to
   --  Glib.GDBus_Connection.Call_With_Unix_Fd_List
   --  @param Error the return location for a recoverable error
   --  @return null if Error is set. Otherwise a non-floating
   --  Glib.Variant.Gvariant tuple with return values. Free with
   --  Glib.Variant.Unref. Has transfer-ownership='full'.

   function Call_With_Unix_Fd_List_Sync
      (Self           : not null access Gdbus_Connection_Record;
       Bus_Name       : UTF8_String := "";
       Object_Path    : UTF8_String;
       Interface_Name : UTF8_String;
       Method_Name    : UTF8_String;
       Parameters     : Glib.Variant.Gvariant;
       Reply_Type     : Glib.Variant.Gvariant_Type;
       Flags          : Glib.GEnums.GDBus_Call_Flags;
       Timeout_Msec   : Glib.Gint;
       Fd_List        : access Glib.GUnixFDList.Gunix_Fdlist_Record'Class;
       Out_Fd_List    : access Glib.GUnixFDList.Gunix_Fdlist := null;
       Cancellable    : access Glib.Cancellable.Gcancellable_Record'Class;
       Error          : out Glib.Error.GError) return Glib.Variant.Gvariant;
   --  Like Glib.GDBus_Connection.Call_Sync but also takes and returns
   --  Glib.GUnixFDList.Gunix_Fdlist objects. See
   --  Glib.GDBus_Connection.Call_With_Unix_Fd_List and
   --  Glib.GDBus_Connection.Call_With_Unix_Fd_List_Finish for more details.
   --  This method is only available on UNIX.
   --  Since: gtk+ 2.30
   --  @param Bus_Name a unique or well-known bus name or null if Connection
   --  is not a message bus connection
   --  @param Object_Path path of remote object
   --  @param Interface_Name D-Bus interface to invoke method on
   --  @param Method_Name the name of the method to invoke
   --  @param Parameters a Glib.Variant.Gvariant tuple with parameters for the
   --  method or null if not passing parameters
   --  @param Reply_Type the expected type of the reply, or null
   --  @param Flags flags from the Glib.GEnums.GDBus_Call_Flags enumeration
   --  @param Timeout_Msec the timeout in milliseconds, -1 to use the default
   --  timeout or G_MAXINT for no timeout
   --  @param Fd_List a Glib.GUnixFDList.Gunix_Fdlist or null
   --  @param Out_Fd_List return location for a Glib.GUnixFDList.Gunix_Fdlist
   --  or null. Has transfer-ownership='full'.
   --  @param Cancellable a Glib.Cancellable.Gcancellable or null
   --  @param Error the return location for a recoverable error
   --  @return null if Error is set. Otherwise a non-floating
   --  Glib.Variant.Gvariant tuple with return values. Free with
   --  Glib.Variant.Unref. Has transfer-ownership='full'.

   procedure Close
      (Self        : not null access Gdbus_Connection_Record;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback    : Gasync_Ready_Callback);
   --  Closes Connection. Note that this never causes the process to exit
   --  (this might only happen if the other end of a shared message bus
   --  connection disconnects, see
   --  Glib.GDBus_Connection.Gdbus_Connection:exit-on-close).
   --  Once the connection is closed, operations such as sending a message
   --  will return with the error G_IO_ERROR_CLOSED. Closing a connection will
   --  not automatically flush the connection so queued messages may be lost.
   --  Use Glib.GDBus_Connection.Flush if you need such guarantees.
   --  If Connection is already closed, this method fails with
   --  G_IO_ERROR_CLOSED.
   --  When Connection has been closed, the
   --  Glib.GDBus_Connection.Gdbus_Connection::closed signal is emitted in the
   --  [thread-default main context][g-main-context-push-thread-default] of the
   --  thread that Connection was constructed in.
   --  This is an asynchronous method. When the operation is finished,
   --  Callback will be invoked in the [thread-default main
   --  context][g-main-context-push-thread-default] of the thread you are
   --  calling this method from. You can then call
   --  Glib.GDBus_Connection.Close_Finish to get the result of the operation.
   --  See Glib.GDBus_Connection.Close_Sync for the synchronous version.
   --  Since: gtk+ 2.26
   --  @param Cancellable a Glib.Cancellable.Gcancellable or null
   --  @param Callback a Gasync_Ready_Callback to call when the request is
   --  satisfied or null if you don't care about the result

   function Close_Finish
      (Self  : not null access Gdbus_Connection_Record;
       Res   : Glib.G_Async_Result;
       Error : out Glib.Error.GError) return Boolean;
   --  Finishes an operation started with Glib.GDBus_Connection.Close.
   --  Since: gtk+ 2.26
   --  @param Res a Glib.G_Async_Result obtained from the
   --  Gasync_Ready_Callback passed to Glib.GDBus_Connection.Close
   --  @param Error the return location for a recoverable error
   --  @return True if the operation succeeded, False if Error is set

   function Close_Sync
      (Self        : not null access Gdbus_Connection_Record;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError) return Boolean;
   --  Synchronously closes Connection. The calling thread is blocked until
   --  this is done. See Glib.GDBus_Connection.Close for the asynchronous
   --  version of this method and more details about what it does.
   --  Since: gtk+ 2.26
   --  @param Cancellable a Glib.Cancellable.Gcancellable or null
   --  @param Error the return location for a recoverable error
   --  @return True if the operation succeeded, False if Error is set

   function Emit_Signal
      (Self                 : not null access Gdbus_Connection_Record;
       Destination_Bus_Name : UTF8_String := "";
       Object_Path          : UTF8_String;
       Interface_Name       : UTF8_String;
       Signal_Name          : UTF8_String;
       Parameters           : Glib.Variant.Gvariant;
       Error                : out Glib.Error.GError) return Boolean;
   --  Emits a signal.
   --  If the parameters GVariant is floating, it is consumed.
   --  This can only fail if Parameters is not compatible with the D-Bus
   --  protocol (G_IO_ERROR_INVALID_ARGUMENT), or if Connection has been closed
   --  (G_IO_ERROR_CLOSED).
   --  Since: gtk+ 2.26
   --  @param Destination_Bus_Name the unique bus name for the destination for
   --  the signal or null to emit to all listeners
   --  @param Object_Path path of remote object
   --  @param Interface_Name D-Bus interface to emit a signal on
   --  @param Signal_Name the name of the signal to emit
   --  @param Parameters a Glib.Variant.Gvariant tuple with parameters for the
   --  signal or null if not passing parameters
   --  @param Error the return location for a recoverable error
   --  @return True unless Error is set

   function Export_Action_Group
      (Self         : not null access Gdbus_Connection_Record;
       Object_Path  : UTF8_String;
       Action_Group : Glib.Action_Group.Gaction_Group;
       Error        : out Glib.Error.GError) return Guint;
   --  Exports Action_Group on Connection at Object_Path.
   --  The implemented D-Bus API should be considered private. It is subject
   --  to change in the future.
   --  A given object path can only have one action group exported on it. If
   --  this constraint is violated, the export will fail and 0 will be returned
   --  (with Error set accordingly).
   --  You can unexport the action group using
   --  Glib.GDBus_Connection.Unexport_Action_Group with the return value of
   --  this function.
   --  The thread default main context is taken at the time of this call. All
   --  incoming action activations and state change requests are reported from
   --  this context. Any changes on the action group that cause it to emit
   --  signals must also come from this same context. Since incoming action
   --  activations and state change requests are rather likely to cause changes
   --  on the action group, this effectively limits a given action group to
   --  being exported from only one main context.
   --  Since: gtk+ 2.32
   --  @param Object_Path a D-Bus object path
   --  @param Action_Group a Glib.Action_Group.Gaction_Group
   --  @param Error the return location for a recoverable error
   --  @return the ID of the export (never zero), or 0 in case of failure

   function Export_Menu_Model
      (Self        : not null access Gdbus_Connection_Record;
       Object_Path : UTF8_String;
       Menu        : not null access Glib.Menu_Model.Gmenu_Model_Record'Class;
       Error       : out Glib.Error.GError) return Guint;
   --  Exports Menu on Connection at Object_Path.
   --  The implemented D-Bus API should be considered private. It is subject
   --  to change in the future.
   --  An object path can only have one menu model exported on it. If this
   --  constraint is violated, the export will fail and 0 will be returned
   --  (with Error set accordingly).
   --  Exporting menus with sections containing more than
   --  G_MENU_EXPORTER_MAX_SECTION_SIZE items is not supported and results in
   --  undefined behavior.
   --  You can unexport the menu model using
   --  Glib.GDBus_Connection.Unexport_Menu_Model with the return value of this
   --  function.
   --  Since: gtk+ 2.32
   --  @param Object_Path a D-Bus object path
   --  @param Menu a Glib.Menu_Model.Gmenu_Model
   --  @param Error the return location for a recoverable error
   --  @return the ID of the export (never zero), or 0 in case of failure

   procedure Flush
      (Self        : not null access Gdbus_Connection_Record;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback    : Gasync_Ready_Callback);
   --  Asynchronously flushes Connection, that is, writes all queued outgoing
   --  message to the transport and then flushes the transport (using
   --  Glib.Output_Stream.Flush_Async). This is useful in programs that wants
   --  to emit a D-Bus signal and then exit immediately. Without flushing the
   --  connection, there is no guaranteed that the message has been sent to the
   --  networking buffers in the OS kernel.
   --  This is an asynchronous method. When the operation is finished,
   --  Callback will be invoked in the [thread-default main
   --  context][g-main-context-push-thread-default] of the thread you are
   --  calling this method from. You can then call
   --  Glib.GDBus_Connection.Flush_Finish to get the result of the operation.
   --  See Glib.GDBus_Connection.Flush_Sync for the synchronous version.
   --  Since: gtk+ 2.26
   --  @param Cancellable a Glib.Cancellable.Gcancellable or null
   --  @param Callback a Gasync_Ready_Callback to call when the request is
   --  satisfied or null if you don't care about the result

   function Flush_Finish
      (Self  : not null access Gdbus_Connection_Record;
       Res   : Glib.G_Async_Result;
       Error : out Glib.Error.GError) return Boolean;
   --  Finishes an operation started with Glib.GDBus_Connection.Flush.
   --  Since: gtk+ 2.26
   --  @param Res a Glib.G_Async_Result obtained from the
   --  Gasync_Ready_Callback passed to Glib.GDBus_Connection.Flush
   --  @param Error the return location for a recoverable error
   --  @return True if the operation succeeded, False if Error is set

   function Flush_Sync
      (Self        : not null access Gdbus_Connection_Record;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError) return Boolean;
   --  Synchronously flushes Connection. The calling thread is blocked until
   --  this is done. See Glib.GDBus_Connection.Flush for the asynchronous
   --  version of this method and more details about what it does.
   --  Since: gtk+ 2.26
   --  @param Cancellable a Glib.Cancellable.Gcancellable or null
   --  @param Error the return location for a recoverable error
   --  @return True if the operation succeeded, False if Error is set

   function Get_Capabilities
      (Self : not null access Gdbus_Connection_Record)
       return Glib.GEnums.GDBus_Capability_Flags;
   --  Gets the capabilities negotiated with the remote peer
   --  Since: gtk+ 2.26
   --  @return zero or more flags from the Glib.GEnums.GDBus_Capability_Flags
   --  enumeration

   function Get_Exit_On_Close
      (Self : not null access Gdbus_Connection_Record) return Boolean;
   --  Gets whether the process is terminated when Connection is closed by the
   --  remote peer. See Glib.GDBus_Connection.Gdbus_Connection:exit-on-close
   --  for more details.
   --  Since: gtk+ 2.26
   --  @return whether the process is terminated when Connection is closed by
   --  the remote peer

   procedure Set_Exit_On_Close
      (Self          : not null access Gdbus_Connection_Record;
       Exit_On_Close : Boolean);
   --  Sets whether the process should be terminated when Connection is closed
   --  by the remote peer. See
   --  Glib.GDBus_Connection.Gdbus_Connection:exit-on-close for more details.
   --  Note that this function should be used with care. Most modern UNIX
   --  desktops tie the notion of a user session with the session bus, and
   --  expect all of a user's applications to quit when their bus connection
   --  goes away. If you are setting Exit_On_Close to False for the shared
   --  session bus connection, you should make sure that your application exits
   --  when the user session ends.
   --  Since: gtk+ 2.26
   --  @param Exit_On_Close whether the process should be terminated when
   --  Connection is closed by the remote peer

   function Get_Flags
      (Self : not null access Gdbus_Connection_Record)
       return Glib.GEnums.GDBus_Connection_Flags;
   --  Gets the flags used to construct this connection
   --  Since: gtk+ 2.60
   --  @return zero or more flags from the Glib.GEnums.GDBus_Connection_Flags
   --  enumeration

   function Get_Guid
      (Self : not null access Gdbus_Connection_Record) return UTF8_String;
   --  The GUID of the peer performing the role of server when authenticating.
   --  See Glib.GDBus_Connection.Gdbus_Connection:guid for more details.
   --  Since: gtk+ 2.26
   --  @return The GUID. Do not free this string, it is owned by Connection.

   function Get_Last_Serial
      (Self : not null access Gdbus_Connection_Record) return Guint32;
   --  Retrieves the last serial number assigned to a
   --  Glib.GDBus_Message.Gdbus_Message on the current thread. This includes
   --  messages sent via both low-level API such as
   --  Glib.GDBus_Connection.Send_Message as well as high-level API such as
   --  Glib.GDBus_Connection.Emit_Signal, Glib.GDBus_Connection.Call or
   --  g_dbus_proxy_call.
   --  Since: gtk+ 2.34
   --  @return the last used serial or zero when no message has been sent
   --  within the current thread

   function Get_Peer_Credentials
      (Self : not null access Gdbus_Connection_Record)
       return Glib.GCredentials.Gcredentials;
   --  Gets the credentials of the authenticated peer. This will always return
   --  null unless Connection acted as a server (e.g.
   --  Glib.GEnums.G_Dbus_Connection_Flags_Authentication_Server was passed)
   --  when set up and the client passed credentials as part of the
   --  authentication process.
   --  In a message bus setup, the message bus is always the server and each
   --  application is a client. So this method will always return null for
   --  message bus clients.
   --  Since: gtk+ 2.26
   --  @return a Glib.GCredentials.Gcredentials or null if not available. Do
   --  not free this object, it is owned by Connection. Has
   --  transfer-ownership='none'.

   function Get_Stream
      (Self : not null access Gdbus_Connection_Record)
       return Glib.IO_Stream.Giostream;
   --  Gets the underlying stream used for IO.
   --  While the Glib.GDBus_Connection.Gdbus_Connection is active, it will
   --  interact with this stream from a worker thread, so it is not safe to
   --  interact with the stream directly.
   --  Since: gtk+ 2.26
   --  @return the stream used for IO. Has transfer-ownership='none'.

   function Get_Unique_Name
      (Self : not null access Gdbus_Connection_Record) return UTF8_String;
   --  Gets the unique name of Connection as assigned by the message bus. This
   --  can also be used to figure out if Connection is a message bus
   --  connection.
   --  Since: gtk+ 2.26
   --  @return the unique name or null if Connection is not a message bus
   --  connection. Do not free this string, it is owned by Connection.

   function Is_Closed
      (Self : not null access Gdbus_Connection_Record) return Boolean;
   --  Gets whether Connection is closed.
   --  Since: gtk+ 2.26
   --  @return True if the connection is closed, False otherwise

   function Register_Object
      (Self                : not null access Gdbus_Connection_Record;
       Object_Path         : UTF8_String;
       Interface_Info      : Glib.GDBus_Interface_Infos.Gdbus_Interface_Info_Access;
       Vtable              : access GDBus_Interface_VTable;
       User_Data           : System.Address;
       User_Data_Free_Func : Glib.G_Destroy_Notify_Address;
       Error               : out Glib.Error.GError) return Guint;
   --  Registers callbacks for exported objects at Object_Path with the D-Bus
   --  interface that is described in Interface_Info.
   --  Calls to functions in Vtable (and User_Data_Free_Func) will happen in
   --  the [thread-default main context][g-main-context-push-thread-default] of
   --  the thread you are calling this method from.
   --  Note that all Glib.Variant.Gvariant values passed to functions in
   --  Vtable will match the signature given in Interface_Info - if a remote
   --  caller passes incorrect values, the
   --  `org.freedesktop.DBus.Error.InvalidArgs` is returned to the remote
   --  caller.
   --  Additionally, if the remote caller attempts to invoke methods or access
   --  properties not mentioned in Interface_Info the
   --  `org.freedesktop.DBus.Error.UnknownMethod` resp.
   --  `org.freedesktop.DBus.Error.InvalidArgs` errors are returned to the
   --  caller.
   --  It is considered a programming error if the
   --  Gdbus_Interface_Get_Property_Func function in Vtable returns a
   --  Glib.Variant.Gvariant of incorrect type.
   --  If an existing callback is already registered at Object_Path and
   --  Interface_Name, then Error is set to G_IO_ERROR_EXISTS.
   --  GDBus automatically implements the standard D-Bus interfaces
   --  org.freedesktop.DBus.Properties, org.freedesktop.DBus.Introspectable and
   --  org.freedesktop.Peer, so you don't have to implement those for the
   --  objects you export. You can implement org.freedesktop.DBus.Properties
   --  yourself, e.g. to handle getting and setting of properties
   --  asynchronously.
   --  Note that the reference count on Interface_Info will be incremented by
   --  1 (unless allocated statically, e.g. if the reference count is -1, see
   --  Glib.GDBus_Interface_Infos.Ref) for as long as the object is exported.
   --  Also note that Vtable will be copied.
   --  See this [server][gdbus-server] for an example of how to use this
   --  method.
   --  Since: gtk+ 2.26
   --  @param Object_Path the object path to register at
   --  @param Interface_Info introspection data for the interface
   --  @param Vtable a Glib.GDBus_Connection.GDBus_Interface_VTable to call
   --  into or null
   --  @param User_Data data to pass to functions in Vtable
   --  @param User_Data_Free_Func function to call when the object path is
   --  unregistered
   --  @param Error the return location for a recoverable error
   --  @return 0 if Error is set, otherwise a registration id (never 0) that
   --  can be used with Glib.GDBus_Connection.Unregister_Object

   function Register_Object_With_Closures
      (Self                 : not null access Gdbus_Connection_Record;
       Object_Path          : UTF8_String;
       Interface_Info       : Glib.GDBus_Interface_Infos.Gdbus_Interface_Info_Access;
       Method_Call_Closure  : System.Address;
       Get_Property_Closure : System.Address;
       Set_Property_Closure : System.Address;
       Error                : out Glib.Error.GError) return Guint;
   --  Version of Glib.GDBus_Connection.Register_Object using closures instead
   --  of a Glib.GDBus_Connection.GDBus_Interface_VTable for easier binding in
   --  other languages.
   --  Since: gtk+ 2.46
   --  @param Object_Path The object path to register at.
   --  @param Interface_Info Introspection data for the interface.
   --  @param Method_Call_Closure GClosure for handling incoming method calls.
   --  @param Get_Property_Closure GClosure for getting a property.
   --  @param Set_Property_Closure GClosure for setting a property.
   --  @param Error the return location for a recoverable error
   --  @return 0 if Error is set, otherwise a registration ID (never 0) that
   --  can be used with Glib.GDBus_Connection.Unregister_Object .

   function Register_Object_With_Closures2
      (Self                 : not null access Gdbus_Connection_Record;
       Object_Path          : UTF8_String;
       Interface_Info       : Glib.GDBus_Interface_Infos.Gdbus_Interface_Info_Access;
       Method_Call_Closure  : System.Address;
       Get_Property_Closure : System.Address;
       Set_Property_Closure : System.Address;
       Error                : out Glib.Error.GError) return Guint;
   --  @param Error the return location for a recoverable error

   function Register_Subtree
      (Self                : not null access Gdbus_Connection_Record;
       Object_Path         : UTF8_String;
       Vtable              : access GDBus_Subtree_VTable;
       Flags               : Glib.GEnums.GDBus_Subtree_Flags;
       User_Data           : System.Address;
       User_Data_Free_Func : Glib.G_Destroy_Notify_Address;
       Error               : out Glib.Error.GError) return Guint;
   --  Registers a whole subtree of dynamic objects.
   --  The Enumerate and Introspection functions in Vtable are used to convey,
   --  to remote callers, what nodes exist in the subtree rooted by
   --  Object_Path.
   --  When handling remote calls into any node in the subtree, first the
   --  Enumerate function is used to check if the node exists. If the node
   --  exists or the
   --  Glib.GEnums.G_Dbus_Subtree_Flags_Dispatch_To_Unenumerated_Nodes flag is
   --  set the Introspection function is used to check if the node supports the
   --  requested method. If so, the Dispatch function is used to determine
   --  where to dispatch the call. The collected
   --  Glib.GDBus_Connection.GDBus_Interface_VTable and System.Address will be
   --  used to call into the interface vtable for processing the request.
   --  All calls into user-provided code will be invoked in the
   --  [thread-default main context][g-main-context-push-thread-default] of the
   --  thread you are calling this method from.
   --  If an existing subtree is already registered at Object_Path or then
   --  Error is set to G_IO_ERROR_EXISTS.
   --  Note that it is valid to register regular objects (using
   --  Glib.GDBus_Connection.Register_Object) in a subtree registered with
   --  Glib.GDBus_Connection.Register_Subtree - if so, the subtree handler is
   --  tried as the last resort. One way to think about a subtree handler is to
   --  consider it a fallback handler for object paths not registered via
   --  Glib.GDBus_Connection.Register_Object or other bindings.
   --  Note that Vtable will be copied so you cannot change it after
   --  registration.
   --  See this [server][gdbus-subtree-server] for an example of how to use
   --  this method.
   --  Since: gtk+ 2.26
   --  @param Object_Path the object path to register the subtree at
   --  @param Vtable a Glib.GDBus_Connection.GDBus_Subtree_VTable to
   --  enumerate, introspect and dispatch nodes in the subtree
   --  @param Flags flags used to fine tune the behavior of the subtree
   --  @param User_Data data to pass to functions in Vtable
   --  @param User_Data_Free_Func function to call when the subtree is
   --  unregistered
   --  @param Error the return location for a recoverable error
   --  @return 0 if Error is set, otherwise a subtree registration ID (never
   --  0) that can be used with Glib.GDBus_Connection.Unregister_Subtree

   procedure Remove_Filter
      (Self      : not null access Gdbus_Connection_Record;
       Filter_Id : Guint);
   --  Removes a filter.
   --  Note that since filters run in a different thread, there is a race
   --  condition where it is possible that the filter will be running even
   --  after calling Glib.GDBus_Connection.Remove_Filter, so you cannot just
   --  free data that the filter might be using. Instead, you should pass a
   --  Glib.G_Destroy_Notify_Address to Glib.GDBus_Connection.Add_Filter, which
   --  will be called when it is guaranteed that the data is no longer needed.
   --  Since: gtk+ 2.26
   --  @param Filter_Id an identifier obtained from
   --  Glib.GDBus_Connection.Add_Filter

   function Send_Message
      (Self       : not null access Gdbus_Connection_Record;
       Message    : not null access Glib.GDBus_Message.Gdbus_Message_Record'Class;
       Flags      : Glib.GEnums.GDBus_Send_Message_Flags;
       Out_Serial : out Guint32;
       Error      : out Glib.Error.GError) return Boolean;
   --  Asynchronously sends Message to the peer represented by Connection.
   --  Unless Flags contain the
   --  Glib.GEnums.G_Dbus_Send_Message_Flags_Preserve_Serial flag, the serial
   --  number will be assigned by Connection and set on Message via
   --  Glib.GDBus_Message.Set_Serial. If Out_Serial is not null, then the
   --  serial number used will be written to this location prior to submitting
   --  the message to the underlying transport. While it has a `volatile`
   --  qualifier, this is a historical artifact and the argument passed to it
   --  should not be `volatile`.
   --  If Connection is closed then the operation will fail with
   --  G_IO_ERROR_CLOSED. If Message is not well-formed, the operation fails
   --  with G_IO_ERROR_INVALID_ARGUMENT.
   --  See this [server][gdbus-server] and [client][gdbus-unix-fd-client] for
   --  an example of how to use this low-level API to send and receive UNIX
   --  file descriptors.
   --  Note that Message must be unlocked, unless Flags contain the
   --  Glib.GEnums.G_Dbus_Send_Message_Flags_Preserve_Serial flag.
   --  Since: gtk+ 2.26
   --  @param Message a Glib.GDBus_Message.Gdbus_Message
   --  @param Flags flags affecting how the message is sent
   --  @param Out_Serial return location for serial number assigned to Message
   --  when sending it or null
   --  @param Error the return location for a recoverable error
   --  @return True if the message was well-formed and queued for
   --  transmission, False if Error is set

   procedure Send_Message_With_Reply
      (Self         : not null access Gdbus_Connection_Record;
       Message      : not null access Glib.GDBus_Message.Gdbus_Message_Record'Class;
       Flags        : Glib.GEnums.GDBus_Send_Message_Flags;
       Timeout_Msec : Glib.Gint;
       Out_Serial   : out Guint32;
       Cancellable  : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback     : Gasync_Ready_Callback);
   --  Asynchronously sends Message to the peer represented by Connection.
   --  Unless Flags contain the
   --  Glib.GEnums.G_Dbus_Send_Message_Flags_Preserve_Serial flag, the serial
   --  number will be assigned by Connection and set on Message via
   --  Glib.GDBus_Message.Set_Serial. If Out_Serial is not null, then the
   --  serial number used will be written to this location prior to submitting
   --  the message to the underlying transport. While it has a `volatile`
   --  qualifier, this is a historical artifact and the argument passed to it
   --  should not be `volatile`.
   --  If Connection is closed then the operation will fail with
   --  G_IO_ERROR_CLOSED. If Cancellable is canceled, the operation will fail
   --  with G_IO_ERROR_CANCELLED. If Message is not well-formed, the operation
   --  fails with G_IO_ERROR_INVALID_ARGUMENT.
   --  This is an asynchronous method. When the operation is finished,
   --  Callback will be invoked in the [thread-default main
   --  context][g-main-context-push-thread-default] of the thread you are
   --  calling this method from. You can then call
   --  Glib.GDBus_Connection.Send_Message_With_Reply_Finish to get the result
   --  of the operation. See Glib.GDBus_Connection.Send_Message_With_Reply_Sync
   --  for the synchronous version.
   --  Note that Message must be unlocked, unless Flags contain the
   --  Glib.GEnums.G_Dbus_Send_Message_Flags_Preserve_Serial flag.
   --  See this [server][gdbus-server] and [client][gdbus-unix-fd-client] for
   --  an example of how to use this low-level API to send and receive UNIX
   --  file descriptors.
   --  Since: gtk+ 2.26
   --  @param Message a Glib.GDBus_Message.Gdbus_Message
   --  @param Flags flags affecting how the message is sent
   --  @param Timeout_Msec the timeout in milliseconds, -1 to use the default
   --  timeout or G_MAXINT for no timeout
   --  @param Out_Serial return location for serial number assigned to Message
   --  when sending it or null
   --  @param Cancellable a Glib.Cancellable.Gcancellable or null
   --  @param Callback a Gasync_Ready_Callback to call when the request is
   --  satisfied or null if you don't care about the result

   function Send_Message_With_Reply_Finish
      (Self  : not null access Gdbus_Connection_Record;
       Res   : Glib.G_Async_Result;
       Error : out Glib.Error.GError)
       return Glib.GDBus_Message.Gdbus_Message;
   --  Finishes an operation started with
   --  Glib.GDBus_Connection.Send_Message_With_Reply.
   --  Note that Error is only set if a local in-process error occurred. That
   --  is to say that the returned Glib.GDBus_Message.Gdbus_Message object may
   --  be of type Glib.GEnums.Error. Use Glib.GDBus_Message.To_Gerror to
   --  transcode this to a Gerror.Gerror.
   --  See this [server][gdbus-server] and [client][gdbus-unix-fd-client] for
   --  an example of how to use this low-level API to send and receive UNIX
   --  file descriptors.
   --  Since: gtk+ 2.26
   --  @param Res a Glib.G_Async_Result obtained from the
   --  Gasync_Ready_Callback passed to
   --  Glib.GDBus_Connection.Send_Message_With_Reply
   --  @param Error the return location for a recoverable error
   --  @return a locked Glib.GDBus_Message.Gdbus_Message or null if Error is
   --  set. Has transfer-ownership='full'.

   function Send_Message_With_Reply_Sync
      (Self         : not null access Gdbus_Connection_Record;
       Message      : not null access Glib.GDBus_Message.Gdbus_Message_Record'Class;
       Flags        : Glib.GEnums.GDBus_Send_Message_Flags;
       Timeout_Msec : Glib.Gint;
       Out_Serial   : out Guint32;
       Cancellable  : access Glib.Cancellable.Gcancellable_Record'Class;
       Error        : out Glib.Error.GError)
       return Glib.GDBus_Message.Gdbus_Message;
   --  Synchronously sends Message to the peer represented by Connection and
   --  blocks the calling thread until a reply is received or the timeout is
   --  reached. See Glib.GDBus_Connection.Send_Message_With_Reply for the
   --  asynchronous version of this method.
   --  Unless Flags contain the
   --  Glib.GEnums.G_Dbus_Send_Message_Flags_Preserve_Serial flag, the serial
   --  number will be assigned by Connection and set on Message via
   --  Glib.GDBus_Message.Set_Serial. If Out_Serial is not null, then the
   --  serial number used will be written to this location prior to submitting
   --  the message to the underlying transport. While it has a `volatile`
   --  qualifier, this is a historical artifact and the argument passed to it
   --  should not be `volatile`.
   --  If Connection is closed then the operation will fail with
   --  G_IO_ERROR_CLOSED. If Cancellable is canceled, the operation will fail
   --  with G_IO_ERROR_CANCELLED. If Message is not well-formed, the operation
   --  fails with G_IO_ERROR_INVALID_ARGUMENT.
   --  Note that Error is only set if a local in-process error occurred. That
   --  is to say that the returned Glib.GDBus_Message.Gdbus_Message object may
   --  be of type Glib.GEnums.Error. Use Glib.GDBus_Message.To_Gerror to
   --  transcode this to a Gerror.Gerror.
   --  See this [server][gdbus-server] and [client][gdbus-unix-fd-client] for
   --  an example of how to use this low-level API to send and receive UNIX
   --  file descriptors.
   --  Note that Message must be unlocked, unless Flags contain the
   --  Glib.GEnums.G_Dbus_Send_Message_Flags_Preserve_Serial flag.
   --  Since: gtk+ 2.26
   --  @param Message a Glib.GDBus_Message.Gdbus_Message
   --  @param Flags flags affecting how the message is sent.
   --  @param Timeout_Msec the timeout in milliseconds, -1 to use the default
   --  timeout or G_MAXINT for no timeout
   --  @param Out_Serial return location for serial number assigned to Message
   --  when sending it or null
   --  @param Cancellable a Glib.Cancellable.Gcancellable or null
   --  @param Error the return location for a recoverable error
   --  @return a locked Glib.GDBus_Message.Gdbus_Message that is the reply to
   --  Message or null if Error is set. Has transfer-ownership='full'.

   function Signal_Subscribe
      (Self           : not null access Gdbus_Connection_Record;
       Sender         : UTF8_String := "";
       Interface_Name : UTF8_String := "";
       Member         : UTF8_String := "";
       Object_Path    : UTF8_String := "";
       Arg0           : UTF8_String := "";
       Flags          : Glib.GEnums.GDBus_Signal_Flags;
       Callback       : not null Gdbus_Signal_Callback) return Guint;
   --  Subscribes to signals on Connection and invokes Callback whenever the
   --  signal is received. Note that Callback will be invoked in the
   --  [thread-default main context][g-main-context-push-thread-default] of the
   --  thread you are calling this method from.
   --  If Connection is not a message bus connection, Sender must be null.
   --  If Sender is a well-known name note that Callback is invoked with the
   --  unique name for the owner of Sender, not the well-known name as one
   --  would expect. This is because the message bus rewrites the name. As
   --  such, to avoid certain race conditions, users should be tracking the
   --  name owner of the well-known name and use that when processing the
   --  received signal.
   --  If one of Glib.GEnums.G_Dbus_Signal_Flags_Match_Arg0_Namespace or
   --  Glib.GEnums.G_Dbus_Signal_Flags_Match_Arg0_Path are given, Arg0 is
   --  interpreted as part of a namespace or path. The first argument of a
   --  signal is matched against that part as specified by D-Bus.
   --  If User_Data_Free_Func is non-null, it will be called (in the
   --  thread-default main context of the thread you are calling this method
   --  from) at some point after User_Data is no longer needed. (It is not
   --  guaranteed to be called synchronously when the signal is unsubscribed
   --  from, and may be called after Connection has been destroyed.)
   --  As Callback is potentially invoked in a different thread from where
   --  it's emitted, it's possible for this to happen after
   --  Glib.GDBus_Connection.Signal_Unsubscribe has been called in another
   --  thread. Due to this, User_Data should have a strong reference which is
   --  freed with User_Data_Free_Func, rather than pointing to data whose
   --  lifecycle is tied to the signal subscription. For example, if a
   --  Glib.Object.GObject is used to store the subscription ID from
   --  Glib.GDBus_Connection.Signal_Subscribe, a strong reference to that
   --  Glib.Object.GObject must be passed to User_Data, and g_object_unref
   --  passed to User_Data_Free_Func. You are responsible for breaking the
   --  resulting reference count cycle by explicitly unsubscribing from the
   --  signal when dropping the last external reference to the
   --  Glib.Object.GObject. Alternatively, a weak reference may be used.
   --  It is guaranteed that if you unsubscribe from a signal using
   --  Glib.GDBus_Connection.Signal_Unsubscribe from the same thread which made
   --  the corresponding Glib.GDBus_Connection.Signal_Subscribe call, Callback
   --  will not be invoked after Glib.GDBus_Connection.Signal_Unsubscribe
   --  returns.
   --  The returned subscription identifier is an opaque value which is
   --  guaranteed to never be zero.
   --  This function can never fail.
   --  Since: gtk+ 2.26
   --  @param Sender sender name to match on (unique or well-known name) or
   --  null to listen from all senders
   --  @param Interface_Name D-Bus interface name to match on or null to match
   --  on all interfaces
   --  @param Member D-Bus signal name to match on or null to match on all
   --  signals
   --  @param Object_Path object path to match on or null to match on all
   --  object paths
   --  @param Arg0 contents of first string argument to match on or null to
   --  match on all kinds of arguments
   --  @param Flags Glib.GEnums.GDBus_Signal_Flags describing how arg0 is used
   --  in subscribing to the signal
   --  @param Callback callback to invoke when there is a signal matching the
   --  requested data
   --  @return a subscription identifier that can be used with
   --  Glib.GDBus_Connection.Signal_Unsubscribe

   generic
      type User_Data_Type (<>) is private;
      with procedure Destroy (Data : in out User_Data_Type) is null;
   package Signal_Subscribe_User_Data is

      type Gdbus_Signal_Callback is access procedure
        (Connection     : not null access Glib.GDBus_Connection.Gdbus_Connection_Record'Class;
         Sender_Name    : UTF8_String := "";
         Object_Path    : UTF8_String;
         Interface_Name : UTF8_String;
         Signal_Name    : UTF8_String;
         Parameters     : Glib.Variant.Gvariant;
         User_Data      : User_Data_Type);
      --  Signature for callback function used in
      --  Glib.GDBus_Connection.Signal_Subscribe.
      --  Since: gtk+ 2.26
      --  @param Connection A Glib.GDBus_Connection.Gdbus_Connection.
      --  @param Sender_Name The unique bus name of the sender of the signal, or
      --  null on a peer-to-peer D-Bus connection.
      --  @param Object_Path The object path that the signal was emitted on.
      --  @param Interface_Name The name of the interface.
      --  @param Signal_Name The name of the signal.
      --  @param Parameters A Glib.Variant.Gvariant tuple with parameters for the
      --  signal.
      --  @param User_Data User data passed when subscribing to the signal.

      function Signal_Subscribe
         (Self           : not null access Glib.GDBus_Connection.Gdbus_Connection_Record'Class;
          Sender         : UTF8_String := "";
          Interface_Name : UTF8_String := "";
          Member         : UTF8_String := "";
          Object_Path    : UTF8_String := "";
          Arg0           : UTF8_String := "";
          Flags          : Glib.GEnums.GDBus_Signal_Flags;
          Callback       : not null Gdbus_Signal_Callback;
          User_Data      : User_Data_Type) return Guint;
      --  Subscribes to signals on Connection and invokes Callback whenever
      --  the signal is received. Note that Callback will be invoked in the
      --  [thread-default main context][g-main-context-push-thread-default] of
      --  the thread you are calling this method from.
      --  If Connection is not a message bus connection, Sender must be null.
      --  If Sender is a well-known name note that Callback is invoked with
      --  the unique name for the owner of Sender, not the well-known name as
      --  one would expect. This is because the message bus rewrites the name.
      --  As such, to avoid certain race conditions, users should be tracking
      --  the name owner of the well-known name and use that when processing
      --  the received signal.
      --  If one of Glib.GEnums.G_Dbus_Signal_Flags_Match_Arg0_Namespace or
      --  Glib.GEnums.G_Dbus_Signal_Flags_Match_Arg0_Path are given, Arg0 is
      --  interpreted as part of a namespace or path. The first argument of a
      --  signal is matched against that part as specified by D-Bus.
      --  If User_Data_Free_Func is non-null, it will be called (in the
      --  thread-default main context of the thread you are calling this method
      --  from) at some point after User_Data is no longer needed. (It is not
      --  guaranteed to be called synchronously when the signal is unsubscribed
      --  from, and may be called after Connection has been destroyed.)
      --  As Callback is potentially invoked in a different thread from where
      --  it's emitted, it's possible for this to happen after
      --  Glib.GDBus_Connection.Signal_Unsubscribe has been called in another
      --  thread. Due to this, User_Data should have a strong reference which
      --  is freed with User_Data_Free_Func, rather than pointing to data whose
      --  lifecycle is tied to the signal subscription. For example, if a
      --  Glib.Object.GObject is used to store the subscription ID from
      --  Glib.GDBus_Connection.Signal_Subscribe, a strong reference to that
      --  Glib.Object.GObject must be passed to User_Data, and g_object_unref
      --  passed to User_Data_Free_Func. You are responsible for breaking the
      --  resulting reference count cycle by explicitly unsubscribing from the
      --  signal when dropping the last external reference to the
      --  Glib.Object.GObject. Alternatively, a weak reference may be used.
      --  It is guaranteed that if you unsubscribe from a signal using
      --  Glib.GDBus_Connection.Signal_Unsubscribe from the same thread which
      --  made the corresponding Glib.GDBus_Connection.Signal_Subscribe call,
      --  Callback will not be invoked after
      --  Glib.GDBus_Connection.Signal_Unsubscribe returns.
      --  The returned subscription identifier is an opaque value which is
      --  guaranteed to never be zero.
      --  This function can never fail.
      --  Since: gtk+ 2.26
      --  @param Sender sender name to match on (unique or well-known name) or
      --  null to listen from all senders
      --  @param Interface_Name D-Bus interface name to match on or null to
      --  match on all interfaces
      --  @param Member D-Bus signal name to match on or null to match on all
      --  signals
      --  @param Object_Path object path to match on or null to match on all
      --  object paths
      --  @param Arg0 contents of first string argument to match on or null to
      --  match on all kinds of arguments
      --  @param Flags Glib.GEnums.GDBus_Signal_Flags describing how arg0 is
      --  used in subscribing to the signal
      --  @param Callback callback to invoke when there is a signal matching
      --  the requested data
      --  @param User_Data user data to pass to Callback
      --  @return a subscription identifier that can be used with
      --  Glib.GDBus_Connection.Signal_Unsubscribe

   end Signal_Subscribe_User_Data;

   procedure Signal_Unsubscribe
      (Self            : not null access Gdbus_Connection_Record;
       Subscription_Id : Guint);
   --  Unsubscribes from signals.
   --  Note that there may still be D-Bus traffic to process (relating to this
   --  signal subscription) in the current thread-default
   --  Gmain.Context.Gmain_Context after this function has returned. You should
   --  continue to iterate the Gmain.Context.Gmain_Context until the
   --  Glib.G_Destroy_Notify_Address function passed to
   --  Glib.GDBus_Connection.Signal_Subscribe is called, in order to avoid
   --  memory leaks through callbacks queued on the Gmain.Context.Gmain_Context
   --  after it's stopped being iterated. Alternatively, any idle source with a
   --  priority lower than G_PRIORITY_DEFAULT that was scheduled after
   --  unsubscription, also indicates that all resources of this subscription
   --  are released.
   --  Since: gtk+ 2.26
   --  @param Subscription_Id a subscription id obtained from
   --  Glib.GDBus_Connection.Signal_Subscribe

   procedure Start_Message_Processing
      (Self : not null access Gdbus_Connection_Record);
   --  If Connection was created with
   --  Glib.GEnums.G_Dbus_Connection_Flags_Delay_Message_Processing, this
   --  method starts processing messages. Does nothing on if Connection wasn't
   --  created with this flag or if the method has already been called.
   --  Since: gtk+ 2.26

   procedure Unexport_Action_Group
      (Self      : not null access Gdbus_Connection_Record;
       Export_Id : Guint);
   --  Reverses the effect of a previous call to
   --  Glib.GDBus_Connection.Export_Action_Group.
   --  It is an error to call this function with an ID that wasn't returned
   --  from Glib.GDBus_Connection.Export_Action_Group or to call it with the
   --  same ID more than once.
   --  Since: gtk+ 2.32
   --  @param Export_Id the ID from Glib.GDBus_Connection.Export_Action_Group

   procedure Unexport_Menu_Model
      (Self      : not null access Gdbus_Connection_Record;
       Export_Id : Guint);
   --  Reverses the effect of a previous call to
   --  Glib.GDBus_Connection.Export_Menu_Model.
   --  It is an error to call this function with an ID that wasn't returned
   --  from Glib.GDBus_Connection.Export_Menu_Model or to call it with the same
   --  ID more than once.
   --  Since: gtk+ 2.32
   --  @param Export_Id the ID from Glib.GDBus_Connection.Export_Menu_Model

   function Unregister_Object
      (Self            : not null access Gdbus_Connection_Record;
       Registration_Id : Guint) return Boolean;
   --  Unregisters an object.
   --  Since: gtk+ 2.26
   --  @param Registration_Id a registration id obtained from
   --  Glib.GDBus_Connection.Register_Object
   --  @return True if the object was unregistered, False otherwise

   function Unregister_Subtree
      (Self            : not null access Gdbus_Connection_Record;
       Registration_Id : Guint) return Boolean;
   --  Unregisters a subtree.
   --  Since: gtk+ 2.26
   --  @param Registration_Id a subtree registration id obtained from
   --  Glib.GDBus_Connection.Register_Subtree
   --  @return True if the subtree was unregistered, False otherwise

   procedure A_New
      (Stream      : not null access Glib.IO_Stream.Giostream_Record'Class;
       Guid        : UTF8_String := "";
       Flags       : Glib.GEnums.GDBus_Connection_Flags;
       Observer    : access Glib.GDBus_AuthObserver.Gdbus_Auth_Observer_Record'Class;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback    : Gasync_Ready_Callback);
   --  Asynchronously sets up a D-Bus connection for exchanging D-Bus messages
   --  with the end represented by Stream.
   --  If Stream is a Gsocket.Connection.Gsocket_Connection, then the
   --  corresponding Gsocket.Gsocket will be put into non-blocking mode.
   --  The D-Bus connection will interact with Stream from a worker thread. As
   --  a result, the caller should not interact with Stream after this method
   --  has been called, except by calling g_object_unref on it.
   --  If Observer is not null it may be used to control the authentication
   --  process.
   --  When the operation is finished, Callback will be invoked. You can then
   --  call Glib.GDBus_Connection.G_New_Finish to get the result of the
   --  operation.
   --  This is an asynchronous failable constructor. See
   --  Glib.GDBus_Connection.G_New_Sync for the synchronous version.
   --  Since: gtk+ 2.26
   --  @param Stream a Glib.IO_Stream.Giostream
   --  @param Guid the GUID to use if authenticating as a server or null
   --  @param Flags flags describing how to make the connection
   --  @param Observer a Glib.GDBus_AuthObserver.Gdbus_Auth_Observer or null
   --  @param Cancellable a Glib.Cancellable.Gcancellable or null
   --  @param Callback a Gasync_Ready_Callback to call when the request is
   --  satisfied

   procedure New_For_Address
      (Address     : UTF8_String;
       Flags       : Glib.GEnums.GDBus_Connection_Flags;
       Observer    : access Glib.GDBus_AuthObserver.Gdbus_Auth_Observer_Record'Class;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback    : Gasync_Ready_Callback);
   --  Asynchronously connects and sets up a D-Bus client connection for
   --  exchanging D-Bus messages with an endpoint specified by Address which
   --  must be in the [D-Bus address
   --  format](https://dbus.freedesktop.org/doc/dbus-specification.htmladdresses).
   --  This constructor can only be used to initiate client-side connections -
   --  use Glib.GDBus_Connection.A_New if you need to act as the server. In
   --  particular, Flags cannot contain the
   --  Glib.GEnums.G_Dbus_Connection_Flags_Authentication_Server,
   --  Glib.GEnums.G_Dbus_Connection_Flags_Authentication_Allow_Anonymous or
   --  Glib.GEnums.G_Dbus_Connection_Flags_Authentication_Require_Same_User
   --  flags.
   --  When the operation is finished, Callback will be invoked. You can then
   --  call Glib.GDBus_Connection.G_New_For_Address_Finish to get the result of
   --  the operation.
   --  If Observer is not null it may be used to control the authentication
   --  process.
   --  This is an asynchronous failable constructor. See
   --  Glib.GDBus_Connection.G_New_For_Address_Sync for the synchronous
   --  version.
   --  Since: gtk+ 2.26
   --  @param Address a D-Bus address
   --  @param Flags flags describing how to make the connection
   --  @param Observer a Glib.GDBus_AuthObserver.Gdbus_Auth_Observer or null
   --  @param Cancellable a Glib.Cancellable.Gcancellable or null
   --  @param Callback a Gasync_Ready_Callback to call when the request is
   --  satisfied

   generic
      type User_Data_Type (<>) is private;
      with procedure Destroy (Data : in out User_Data_Type) is null;
   package New_For_Address_User_Data is

      type Gasync_Ready_Callback is access procedure
        (Source_Object : access Glib.Object.GObject_Record'Class;
         Res           : Glib.G_Async_Result;
         Data          : User_Data_Type);
      --  Type definition for a function that will be called back when an
      --  asynchronous operation within GIO has been completed.
      --  Gasync_Ready_Callback callbacks from Gtask.Gtask are guaranteed to be
      --  invoked in a later iteration of the thread-default main context (see
      --  [methodGlib.MainContext.push_thread_default]) where the Gtask.Gtask was
      --  created. All other users of Gasync_Ready_Callback must likewise call it
      --  asynchronously in a later iteration of the main context.
      --  The asynchronous operation is guaranteed to have held a reference to
      --  Source_Object from the time when the `*_async` function was called,
      --  until after this callback returns.
      --  @param Source_Object the object the asynchronous operation was started
      --  with.
      --  @param Res a Glib.G_Async_Result.
      --  @param Data user data passed to the callback.

      procedure New_For_Address
         (Address     : UTF8_String;
          Flags       : Glib.GEnums.GDBus_Connection_Flags;
          Observer    : access Glib.GDBus_AuthObserver.Gdbus_Auth_Observer_Record'Class;
          Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
          Callback    : Gasync_Ready_Callback;
          User_Data   : User_Data_Type);
      --  Asynchronously connects and sets up a D-Bus client connection for
      --  exchanging D-Bus messages with an endpoint specified by Address which
      --  must be in the [D-Bus address
      --  format](https://dbus.freedesktop.org/doc/dbus-specification.htmladdresses).
      --  This constructor can only be used to initiate client-side
      --  connections - use Glib.GDBus_Connection.A_New if you need to act as
      --  the server. In particular, Flags cannot contain the
      --  Glib.GEnums.G_Dbus_Connection_Flags_Authentication_Server,
      --  Glib.GEnums.G_Dbus_Connection_Flags_Authentication_Allow_Anonymous or
      --  Glib.GEnums.G_Dbus_Connection_Flags_Authentication_Require_Same_User
      --  flags.
      --  When the operation is finished, Callback will be invoked. You can
      --  then call Glib.GDBus_Connection.G_New_For_Address_Finish to get the
      --  result of the operation.
      --  If Observer is not null it may be used to control the authentication
      --  process.
      --  This is an asynchronous failable constructor. See
      --  Glib.GDBus_Connection.G_New_For_Address_Sync for the synchronous
      --  version.
      --  Since: gtk+ 2.26
      --  @param Address a D-Bus address
      --  @param Flags flags describing how to make the connection
      --  @param Observer a Glib.GDBus_AuthObserver.Gdbus_Auth_Observer or
      --  null
      --  @param Cancellable a Glib.Cancellable.Gcancellable or null
      --  @param Callback a Gasync_Ready_Callback to call when the request is
      --  satisfied
      --  @param User_Data the data to pass to Callback

   end New_For_Address_User_Data;

   ----------------------
   -- GtkAda additions --
   ----------------------

   function From_Object_Free
     (B : not null access GDBus_Interface_VTable) return GDBus_Interface_VTable;
   pragma Inline (From_Object_Free);
   --  Return the underlying object and free the pointer.
   --  This is meant to be used internally by GtkAda,
   --  and should not in general be called by user code.

   function From_Object_Free
     (B : not null access GDBus_Subtree_VTable) return GDBus_Subtree_VTable;
   pragma Inline (From_Object_Free);
   --  Return the underlying object and free the pointer.
   --  This is meant to be used internally by GtkAda,
   --  and should not in general be called by user code.

   Authentication_Observer_Property : constant Glib.Properties.Property_Object :=
   Glib.Properties.Build ("authentication-observer");
   --  Type: DBus_Auth_Observer
   --  Flags: write
   --  A Glib.GDBus_AuthObserver.Gdbus_Auth_Observer object to assist in the
   --  authentication process or null.

   Stream_Property : constant Glib.Properties.Property_Object :=
   Glib.Properties.Build ("stream");
   --  Type: IOStream
   --  The underlying Glib.IO_Stream.Giostream used for I/O.
   --
   --  If this is passed on construction and is a
   --  Gsocket.Connection.Gsocket_Connection, then the corresponding
   --  Gsocket.Gsocket will be put into non-blocking mode.
   --
   --  While the Glib.GDBus_Connection.Gdbus_Connection is active, it will
   --  interact with this stream from a worker thread, so it is not safe to
   --  interact with the stream directly.

   Capabilities_Property : constant Glib.GEnums.Property_GDBus_Capability_Flags :=
   Glib.GEnums.Build ("capabilities");
   --  Type: DBus_Capability_Flags
   --  Flags from the Glib.GEnums.GDBus_Capability_Flags enumeration
   --  representing connection features negotiated with the other peer.

   Flags_Property : constant Glib.GEnums.Property_GDBus_Connection_Flags :=
   Glib.GEnums.Build ("flags");
   --  Type: DBus_Connection_Flags
   --  Flags from the Glib.GEnums.GDBus_Connection_Flags enumeration.

   function Unchecked_To_Gdbus_Connection
     (Args : Glib.Values.C_GValues; Num : Guint)
   return Gdbus_Connection;

   ----------------
   -- Properties --
   ----------------
   --  The following properties are defined for this widget. See
   --  Glib.Properties for more information on properties)

   Address_Property : constant Glib.Properties.Property_String;
   --  Flags: write
   --  A D-Bus address specifying potential endpoints that can be used when
   --  establishing the connection.

   Closed_Property : constant Glib.Properties.Property_Boolean;
   --  A boolean specifying whether the connection has been closed.

   Exit_On_Close_Property : constant Glib.Properties.Property_Boolean;
   --  A boolean specifying whether the process will be terminated (by calling
   --  `raise(SIGTERM)`) if the connection is closed by the remote peer.
   --
   --  Note that Glib.GDBus_Connection.Gdbus_Connection objects returned by
   --  g_bus_get_finish and g_bus_get_sync will (usually) have this property
   --  set to True.

   Guid_Property : constant Glib.Properties.Property_String;
   --  The GUID of the peer performing the role of server when authenticating.
   --
   --  If you are constructing a Glib.GDBus_Connection.Gdbus_Connection and
   --  pass Glib.GEnums.G_Dbus_Connection_Flags_Authentication_Server in the
   --  Glib.GDBus_Connection.Gdbus_Connection:flags property then you **must**
   --  also set this property to a valid guid.
   --
   --  If you are constructing a Glib.GDBus_Connection.Gdbus_Connection and
   --  pass Glib.GEnums.G_Dbus_Connection_Flags_Authentication_Client in the
   --  Glib.GDBus_Connection.Gdbus_Connection:flags property you will be able
   --  to read the GUID of the other peer here after the connection has been
   --  successfully initialized.
   --
   --  Note that the [D-Bus
   --  specification](https://dbus.freedesktop.org/doc/dbus-specification.htmladdresses)
   --  uses the term ‘UUID' to refer to this, whereas GLib consistently uses
   --  the term ‘GUID' for historical reasons.
   --
   --  Despite its name, the format of
   --  Glib.GDBus_Connection.Gdbus_Connection:guid does not follow [RFC
   --  4122](https://datatracker.ietf.org/doc/html/rfc4122) or the Microsoft
   --  GUID format.

   Unique_Name_Property : constant Glib.Properties.Property_String;
   --  The unique name as assigned by the message bus or null if the
   --  connection is not open or not a message bus connection.

   -------------
   -- Signals --
   -------------

   type Cb_Gdbus_Connection_Boolean_GError_Void is not null access procedure
     (Self                 : access Gdbus_Connection_Record'Class;
      Remote_Peer_Vanished : Boolean;
      Error                : GError);

   type Cb_GObject_Boolean_GError_Void is not null access procedure
     (Self                 : access Glib.Object.GObject_Record'Class;
      Remote_Peer_Vanished : Boolean;
      Error                : GError);

   Signal_Closed : constant Glib.Signal_Name := "closed";
   procedure On_Closed
      (Self  : not null access Gdbus_Connection_Record;
       Call  : Cb_Gdbus_Connection_Boolean_GError_Void;
       After : Boolean := False);
   procedure On_Closed
      (Self  : not null access Gdbus_Connection_Record;
       Call  : Cb_GObject_Boolean_GError_Void;
       Slot  : not null access Glib.Object.GObject_Record'Class;
       After : Boolean := False);
   --  Emitted when the connection is closed.
   --
   --  The cause of this event can be
   --
   --  - If Glib.GDBus_Connection.Close is called. In this case
   --  Remote_Peer_Vanished is set to False and Error is null.
   --
   --  - If the remote peer closes the connection. In this case
   --  Remote_Peer_Vanished is set to True and Error is set.
   --
   --  - If the remote peer sends invalid or malformed data. In this case
   --  Remote_Peer_Vanished is set to False and Error is set.
   --
   --  Upon receiving this signal, you should give up your reference to
   --  Connection. You are guaranteed that this signal is emitted only once.
   -- 
   --  Callback parameters:
   --    --  @param Remote_Peer_Vanished True if Connection is closed because the
   --    --  remote peer closed its end of the connection
   --    --  @param Error a Gerror.Gerror with more details about the event or null

private
   Unique_Name_Property : constant Glib.Properties.Property_String :=
     Glib.Properties.Build ("unique-name");
   Guid_Property : constant Glib.Properties.Property_String :=
     Glib.Properties.Build ("guid");
   Exit_On_Close_Property : constant Glib.Properties.Property_Boolean :=
     Glib.Properties.Build ("exit-on-close");
   Closed_Property : constant Glib.Properties.Property_Boolean :=
     Glib.Properties.Build ("closed");
   Address_Property : constant Glib.Properties.Property_String :=
     Glib.Properties.Build ("address");
end Glib.GDBus_Connection;
