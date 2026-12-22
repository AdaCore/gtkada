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

pragma Style_Checks (Off);
pragma Warnings (Off, "*is already use-visible*");
with Ada.Unchecked_Conversion;
with Glib.Error;
with Glib.Type_Conversion_Hooks; use Glib.Type_Conversion_Hooks;
with Gtk.Arguments;              use Gtk.Arguments;
pragma Warnings(Off);  --  might be unused
with Gtkada.Bindings;            use Gtkada.Bindings;
with Gtkada.Types;               use Gtkada.Types;
pragma Warnings(On);

use type Glib.Error.GError;

package body Glib.GDBus_Connection is

   -----------------------------------
   -- Unchecked_To_Gdbus_Connection --
   -----------------------------------

   function Unchecked_To_Gdbus_Connection
     (Args : Glib.Values.C_GValues; Num : Guint)
   return Gdbus_Connection is
   begin
      return Gdbus_Connection (Unchecked_To_Object (Args, Num));
   end Unchecked_To_Gdbus_Connection;

   function C_G_Dbus_Connection_Add_Filter
      (Self                : System.Address;
       Filter_Function     : System.Address;
       User_Data           : System.Address;
       User_Data_Free_Func : System.Address) return Guint;
   pragma Import (C, C_G_Dbus_Connection_Add_Filter, "g_dbus_connection_add_filter");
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
   --  @param User_Data user data to pass to Filter_Function
   --  @param User_Data_Free_Func function to free User_Data with when filter
   --  is removed or null
   --  @return a filter identifier that can be used with
   --  Glib.GDBus_Connection.Remove_Filter

   procedure C_G_Dbus_Connection_Call
      (Self           : System.Address;
       Bus_Name       : Gtkada.Types.Chars_Ptr;
       Object_Path    : Gtkada.Types.Chars_Ptr;
       Interface_Name : Gtkada.Types.Chars_Ptr;
       Method_Name    : Gtkada.Types.Chars_Ptr;
       Parameters     : System.Address;
       Reply_Type     : Glib.Variant.Gvariant_Type;
       Flags          : Glib.GEnums.GDBus_Call_Flags;
       Timeout_Msec   : Glib.Gint;
       Cancellable    : System.Address;
       Callback       : System.Address;
       User_Data      : System.Address);
   pragma Import (C, C_G_Dbus_Connection_Call, "g_dbus_connection_call");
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
   --  @param User_Data the data to pass to Callback

   procedure C_G_Dbus_Connection_Call_With_Unix_Fd_List
      (Self           : System.Address;
       Bus_Name       : Gtkada.Types.Chars_Ptr;
       Object_Path    : Gtkada.Types.Chars_Ptr;
       Interface_Name : Gtkada.Types.Chars_Ptr;
       Method_Name    : Gtkada.Types.Chars_Ptr;
       Parameters     : System.Address;
       Reply_Type     : Glib.Variant.Gvariant_Type;
       Flags          : Glib.GEnums.GDBus_Call_Flags;
       Timeout_Msec   : Glib.Gint;
       Fd_List        : System.Address;
       Cancellable    : System.Address;
       Callback       : System.Address;
       User_Data      : System.Address);
   pragma Import (C, C_G_Dbus_Connection_Call_With_Unix_Fd_List, "g_dbus_connection_call_with_unix_fd_list");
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
   --  @param User_Data The data to pass to Callback.

   procedure C_G_Dbus_Connection_Close
      (Self        : System.Address;
       Cancellable : System.Address;
       Callback    : System.Address;
       User_Data   : System.Address);
   pragma Import (C, C_G_Dbus_Connection_Close, "g_dbus_connection_close");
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
   --  @param User_Data The data to pass to Callback

   procedure C_G_Dbus_Connection_Flush
      (Self        : System.Address;
       Cancellable : System.Address;
       Callback    : System.Address;
       User_Data   : System.Address);
   pragma Import (C, C_G_Dbus_Connection_Flush, "g_dbus_connection_flush");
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
   --  @param User_Data The data to pass to Callback

   procedure C_G_Dbus_Connection_New
      (Stream      : System.Address;
       Guid        : Gtkada.Types.Chars_Ptr;
       Flags       : Glib.GEnums.GDBus_Connection_Flags;
       Observer    : System.Address;
       Cancellable : System.Address;
       Callback    : System.Address;
       User_Data   : System.Address);
   pragma Import (C, C_G_Dbus_Connection_New, "g_dbus_connection_new");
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
   --  @param User_Data the data to pass to Callback

   procedure C_G_Dbus_Connection_New_For_Address
      (Address     : Gtkada.Types.Chars_Ptr;
       Flags       : Glib.GEnums.GDBus_Connection_Flags;
       Observer    : System.Address;
       Cancellable : System.Address;
       Callback    : System.Address;
       User_Data   : System.Address);
   pragma Import (C, C_G_Dbus_Connection_New_For_Address, "g_dbus_connection_new_for_address");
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
   --  @param User_Data the data to pass to Callback

   function C_G_Dbus_Connection_Signal_Subscribe
      (Self                : System.Address;
       Sender              : Gtkada.Types.Chars_Ptr;
       Interface_Name      : Gtkada.Types.Chars_Ptr;
       Member              : Gtkada.Types.Chars_Ptr;
       Object_Path         : Gtkada.Types.Chars_Ptr;
       Arg0                : Gtkada.Types.Chars_Ptr;
       Flags               : Glib.GEnums.GDBus_Signal_Flags;
       Callback            : System.Address;
       User_Data           : System.Address;
       User_Data_Free_Func : System.Address) return Guint;
   pragma Import (C, C_G_Dbus_Connection_Signal_Subscribe, "g_dbus_connection_signal_subscribe");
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
   --  @param User_Data user data to pass to Callback
   --  @param User_Data_Free_Func function to free User_Data with when
   --  subscription is removed or null
   --  @return a subscription identifier that can be used with
   --  Glib.GDBus_Connection.Signal_Unsubscribe

   function To_Gdbus_Message_Filter_Function is new Ada.Unchecked_Conversion
     (System.Address, Gdbus_Message_Filter_Function);

   function To_Address is new Ada.Unchecked_Conversion
     (Gdbus_Message_Filter_Function, System.Address);

   function To_Gasync_Ready_Callback is new Ada.Unchecked_Conversion
     (System.Address, Gasync_Ready_Callback);

   function To_Address is new Ada.Unchecked_Conversion
     (Gasync_Ready_Callback, System.Address);

   function To_Gdbus_Signal_Callback is new Ada.Unchecked_Conversion
     (System.Address, Gdbus_Signal_Callback);

   function To_Address is new Ada.Unchecked_Conversion
     (Gdbus_Signal_Callback, System.Address);

   procedure Internal_Gasync_Ready_Callback
      (Source_Object : System.Address;
       Res           : Glib.G_Async_Result;
       Data          : System.Address);
   pragma Convention (C, Internal_Gasync_Ready_Callback);
   --  @param Source_Object the object the asynchronous operation was started
   --  with.
   --  @param Res a Glib.G_Async_Result.
   --  @param Data user data passed to the callback.

   function Internal_Gdbus_Message_Filter_Function
      (Connection : System.Address;
       Message    : System.Address;
       Incoming   : Glib.Gboolean;
       User_Data  : System.Address) return System.Address;
   pragma Convention (C, Internal_Gdbus_Message_Filter_Function);
   --  @param Connection A Glib.GDBus_Connection.Gdbus_Connection.
   --  @param Message A locked Glib.GDBus_Message.Gdbus_Message that the
   --  filter function takes ownership of.
   --  @param Incoming True if it is a message received from the other peer,
   --  False if it is a message to be sent to the other peer.
   --  @param User_Data User data passed when adding the filter.

   procedure Internal_Gdbus_Signal_Callback
      (Connection     : System.Address;
       Sender_Name    : Gtkada.Types.Chars_Ptr;
       Object_Path    : Gtkada.Types.Chars_Ptr;
       Interface_Name : Gtkada.Types.Chars_Ptr;
       Signal_Name    : Gtkada.Types.Chars_Ptr;
       Parameters     : System.Address;
       User_Data      : System.Address);
   pragma Convention (C, Internal_Gdbus_Signal_Callback);
   --  @param Connection A Glib.GDBus_Connection.Gdbus_Connection.
   --  @param Sender_Name The unique bus name of the sender of the signal, or
   --  null on a peer-to-peer D-Bus connection.
   --  @param Object_Path The object path that the signal was emitted on.
   --  @param Interface_Name The name of the interface.
   --  @param Signal_Name The name of the signal.
   --  @param Parameters A Glib.Variant.Gvariant tuple with parameters for the
   --  signal.
   --  @param User_Data User data passed when subscribing to the signal.

   ------------------------------------
   -- Internal_Gasync_Ready_Callback --
   ------------------------------------

   procedure Internal_Gasync_Ready_Callback
      (Source_Object : System.Address;
       Res           : Glib.G_Async_Result;
       Data          : System.Address)
   is
      Func         : constant Gasync_Ready_Callback := To_Gasync_Ready_Callback (Data);
      Stub_GObject : Glib.Object.GObject_Record;
   begin
      Func (Get_User_Data (Source_Object, Stub_GObject), Res);
   exception when E : others => Process_Exception (E);
   end Internal_Gasync_Ready_Callback;

   --------------------------------------------
   -- Internal_Gdbus_Message_Filter_Function --
   --------------------------------------------

   function Internal_Gdbus_Message_Filter_Function
      (Connection : System.Address;
       Message    : System.Address;
       Incoming   : Glib.Gboolean;
       User_Data  : System.Address) return System.Address
   is
      Func                  : constant Gdbus_Message_Filter_Function :=
        To_Gdbus_Message_Filter_Function (User_Data);
      Stub_Gdbus_Connection : Gdbus_Connection_Record;
      Stub_Gdbus_Message    : Glib.GDBus_Message.Gdbus_Message_Record;
   begin
      return Get_Object_Or_Null
        (Func (Glib.GDBus_Connection.Gdbus_Connection
           (Get_User_Data (Connection, Stub_Gdbus_Connection)),
         Glib.GDBus_Message.Gdbus_Message
           (Get_User_Data (Message, Stub_Gdbus_Message)),
         Incoming /= 0));
   exception
     when E : others =>
       Process_Exception (E);
       return Message;
   end Internal_Gdbus_Message_Filter_Function;

   ------------------------------------
   -- Internal_Gdbus_Signal_Callback --
   ------------------------------------

   procedure Internal_Gdbus_Signal_Callback
      (Connection     : System.Address;
       Sender_Name    : Gtkada.Types.Chars_Ptr;
       Object_Path    : Gtkada.Types.Chars_Ptr;
       Interface_Name : Gtkada.Types.Chars_Ptr;
       Signal_Name    : Gtkada.Types.Chars_Ptr;
       Parameters     : System.Address;
       User_Data      : System.Address)
   is
      Func                  : constant Gdbus_Signal_Callback := To_Gdbus_Signal_Callback (User_Data);
      Stub_Gdbus_Connection : Gdbus_Connection_Record;
   begin
      Func (Glib.GDBus_Connection.Gdbus_Connection (Get_User_Data (Connection, Stub_Gdbus_Connection)), Gtkada.Bindings.Value_Allowing_Null (Sender_Name), Gtkada.Bindings.Value_Allowing_Null (Object_Path), Gtkada.Bindings.Value_Allowing_Null (Interface_Name), Gtkada.Bindings.Value_Allowing_Null (Signal_Name), From_Object (Parameters));
   exception when E : others => Process_Exception (E);
   end Internal_Gdbus_Signal_Callback;

   package Type_Conversion_Gdbus_Connection is new Glib.Type_Conversion_Hooks.Hook_Registrator
     (Get_Type'Access, Gdbus_Connection_Record);
   pragma Unreferenced (Type_Conversion_Gdbus_Connection);

   ------------------
   -- G_New_Finish --
   ------------------

   procedure G_New_Finish
      (Self  : out Gdbus_Connection;
       Res   : Glib.G_Async_Result;
       Error : out Glib.Error.GError)
   is
   begin
      Self := new Gdbus_Connection_Record;
      Glib.GDBus_Connection.Initialize_Finish (Self, Res, Error);
      if Error /= null then
         Self.Deallocate;
         Self := null;
      end if;
   end G_New_Finish;

   ------------------------------
   -- G_New_For_Address_Finish --
   ------------------------------

   procedure G_New_For_Address_Finish
      (Self  : out Gdbus_Connection;
       Res   : Glib.G_Async_Result;
       Error : out Glib.Error.GError)
   is
   begin
      Self := new Gdbus_Connection_Record;
      Glib.GDBus_Connection.Initialize_For_Address_Finish (Self, Res, Error);
      if Error /= null then
         Self.Deallocate;
         Self := null;
      end if;
   end G_New_For_Address_Finish;

   ----------------------------
   -- G_New_For_Address_Sync --
   ----------------------------

   procedure G_New_For_Address_Sync
      (Self        : out Gdbus_Connection;
       Address     : UTF8_String;
       Flags       : Glib.GEnums.GDBus_Connection_Flags;
       Observer    : access Glib.GDBus_AuthObserver.Gdbus_Auth_Observer_Record'Class;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError)
   is
   begin
      Self := new Gdbus_Connection_Record;
      Glib.GDBus_Connection.Initialize_For_Address_Sync (Self, Address, Flags, Observer, Cancellable, Error);
      if Error /= null then
         Self.Deallocate;
         Self := null;
      end if;
   end G_New_For_Address_Sync;

   ----------------
   -- G_New_Sync --
   ----------------

   procedure G_New_Sync
      (Self        : out Gdbus_Connection;
       Stream      : not null access Glib.IO_Stream.Giostream_Record'Class;
       Guid        : UTF8_String := "";
       Flags       : Glib.GEnums.GDBus_Connection_Flags;
       Observer    : access Glib.GDBus_AuthObserver.Gdbus_Auth_Observer_Record'Class;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError)
   is
   begin
      Self := new Gdbus_Connection_Record;
      Glib.GDBus_Connection.Initialize_Sync (Self, Stream, Guid, Flags, Observer, Cancellable, Error);
      if Error /= null then
         Self.Deallocate;
         Self := null;
      end if;
   end G_New_Sync;

   ---------------------------------
   -- Gdbus_Connection_New_Finish --
   ---------------------------------

   function Gdbus_Connection_New_Finish
      (Res   : Glib.G_Async_Result;
       Error : out Glib.Error.GError) return Gdbus_Connection
   is
      Self : Gdbus_Connection := new Gdbus_Connection_Record;
   begin
      Glib.GDBus_Connection.Initialize_Finish (Self, Res, Error);
      if Error /= null then
         Self.Deallocate;
         Self := null;
      end if;
      return Self;
   end Gdbus_Connection_New_Finish;

   ---------------------------------------------
   -- Gdbus_Connection_New_For_Address_Finish --
   ---------------------------------------------

   function Gdbus_Connection_New_For_Address_Finish
      (Res   : Glib.G_Async_Result;
       Error : out Glib.Error.GError) return Gdbus_Connection
   is
      Self : Gdbus_Connection := new Gdbus_Connection_Record;
   begin
      Glib.GDBus_Connection.Initialize_For_Address_Finish (Self, Res, Error);
      if Error /= null then
         Self.Deallocate;
         Self := null;
      end if;
      return Self;
   end Gdbus_Connection_New_For_Address_Finish;

   -------------------------------------------
   -- Gdbus_Connection_New_For_Address_Sync --
   -------------------------------------------

   function Gdbus_Connection_New_For_Address_Sync
      (Address     : UTF8_String;
       Flags       : Glib.GEnums.GDBus_Connection_Flags;
       Observer    : access Glib.GDBus_AuthObserver.Gdbus_Auth_Observer_Record'Class;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError) return Gdbus_Connection
   is
      Self : Gdbus_Connection := new Gdbus_Connection_Record;
   begin
      Glib.GDBus_Connection.Initialize_For_Address_Sync (Self, Address, Flags, Observer, Cancellable, Error);
      if Error /= null then
         Self.Deallocate;
         Self := null;
      end if;
      return Self;
   end Gdbus_Connection_New_For_Address_Sync;

   -------------------------------
   -- Gdbus_Connection_New_Sync --
   -------------------------------

   function Gdbus_Connection_New_Sync
      (Stream      : not null access Glib.IO_Stream.Giostream_Record'Class;
       Guid        : UTF8_String := "";
       Flags       : Glib.GEnums.GDBus_Connection_Flags;
       Observer    : access Glib.GDBus_AuthObserver.Gdbus_Auth_Observer_Record'Class;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError) return Gdbus_Connection
   is
      Self : Gdbus_Connection := new Gdbus_Connection_Record;
   begin
      Glib.GDBus_Connection.Initialize_Sync (Self, Stream, Guid, Flags, Observer, Cancellable, Error);
      if Error /= null then
         Self.Deallocate;
         Self := null;
      end if;
      return Self;
   end Gdbus_Connection_New_Sync;

   -----------------------
   -- Initialize_Finish --
   -----------------------

   procedure Initialize_Finish
      (Self  : not null access Gdbus_Connection_Record'Class;
       Res   : Glib.G_Async_Result;
       Error : out Glib.Error.GError)
   is
      function Internal
         (Res       : Glib.G_Async_Result;
          Acc_Error : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_dbus_connection_new_finish");
      Acc_Error  : aliased Glib.Error.GError;
      Tmp_Return : System.Address;
   begin
      Error := null;
      if not Self.Is_Created then
         Tmp_Return := Internal (Res, Acc_Error'Access);
         Error := Acc_Error;
         if Error = null then
            Set_Object (Self, Tmp_Return);
         end if;
      end if;
   end Initialize_Finish;

   -----------------------------------
   -- Initialize_For_Address_Finish --
   -----------------------------------

   procedure Initialize_For_Address_Finish
      (Self  : not null access Gdbus_Connection_Record'Class;
       Res   : Glib.G_Async_Result;
       Error : out Glib.Error.GError)
   is
      function Internal
         (Res       : Glib.G_Async_Result;
          Acc_Error : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_dbus_connection_new_for_address_finish");
      Acc_Error  : aliased Glib.Error.GError;
      Tmp_Return : System.Address;
   begin
      Error := null;
      if not Self.Is_Created then
         Tmp_Return := Internal (Res, Acc_Error'Access);
         Error := Acc_Error;
         if Error = null then
            Set_Object (Self, Tmp_Return);
         end if;
      end if;
   end Initialize_For_Address_Finish;

   ---------------------------------
   -- Initialize_For_Address_Sync --
   ---------------------------------

   procedure Initialize_For_Address_Sync
      (Self        : not null access Gdbus_Connection_Record'Class;
       Address     : UTF8_String;
       Flags       : Glib.GEnums.GDBus_Connection_Flags;
       Observer    : access Glib.GDBus_AuthObserver.Gdbus_Auth_Observer_Record'Class;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError)
   is
      function Internal
         (Address     : Gtkada.Types.Chars_Ptr;
          Flags       : Glib.GEnums.GDBus_Connection_Flags;
          Observer    : System.Address;
          Cancellable : System.Address;
          Acc_Error   : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_dbus_connection_new_for_address_sync");
      Acc_Error   : aliased Glib.Error.GError;
      Tmp_Address : Gtkada.Types.Chars_Ptr := New_String (Address);
      Tmp_Return  : System.Address;
   begin
      Error := null;
      if not Self.Is_Created then
         Tmp_Return := Internal (Tmp_Address, Flags, Get_Object_Or_Null (GObject (Observer)), Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
         Error := Acc_Error;
         if Error = null then
            Set_Object (Self, Tmp_Return);
         end if;
      end if;
      Free (Tmp_Address);
   end Initialize_For_Address_Sync;

   ---------------------
   -- Initialize_Sync --
   ---------------------

   procedure Initialize_Sync
      (Self        : not null access Gdbus_Connection_Record'Class;
       Stream      : not null access Glib.IO_Stream.Giostream_Record'Class;
       Guid        : UTF8_String := "";
       Flags       : Glib.GEnums.GDBus_Connection_Flags;
       Observer    : access Glib.GDBus_AuthObserver.Gdbus_Auth_Observer_Record'Class;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError)
   is
      function Internal
         (Stream      : System.Address;
          Guid        : Gtkada.Types.Chars_Ptr;
          Flags       : Glib.GEnums.GDBus_Connection_Flags;
          Observer    : System.Address;
          Cancellable : System.Address;
          Acc_Error   : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_dbus_connection_new_sync");
      Acc_Error  : aliased Glib.Error.GError;
      Tmp_Guid   : Gtkada.Types.Chars_Ptr;
      Tmp_Return : System.Address;
   begin
      Error := null;
      if not Self.Is_Created then
         Tmp_Guid :=
           (if Guid = ""
            then Gtkada.Types.Null_Ptr
            else New_String (Guid));
         Tmp_Return := Internal (Get_Object (Stream), Tmp_Guid, Flags, Get_Object_Or_Null (GObject (Observer)), Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
         Error := Acc_Error;
         if Error = null then
            Set_Object (Self, Tmp_Return);
         end if;
      end if;
      Free (Tmp_Guid);
   end Initialize_Sync;

   -----------
   -- A_New --
   -----------

   procedure A_New
      (Stream      : not null access Glib.IO_Stream.Giostream_Record'Class;
       Guid        : UTF8_String := "";
       Flags       : Glib.GEnums.GDBus_Connection_Flags;
       Observer    : access Glib.GDBus_AuthObserver.Gdbus_Auth_Observer_Record'Class;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback    : Gasync_Ready_Callback)
   is
      Tmp_Guid : Gtkada.Types.Chars_Ptr;
   begin
      if Callback = null then
         Tmp_Guid :=
           (if Guid = ""
            then Gtkada.Types.Null_Ptr
            else New_String (Guid));
         C_G_Dbus_Connection_New (Get_Object (Stream), Tmp_Guid, Flags, Get_Object_Or_Null (GObject (Observer)), Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
         Free (Tmp_Guid);
      else
         Tmp_Guid :=
           (if Guid = ""
            then Gtkada.Types.Null_Ptr
            else New_String (Guid));
         C_G_Dbus_Connection_New (Get_Object (Stream), Tmp_Guid, Flags, Get_Object_Or_Null (GObject (Observer)), Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
         Free (Tmp_Guid);
      end if;
   end A_New;

   ----------------
   -- Add_Filter --
   ----------------

   function Add_Filter
      (Self            : not null access Gdbus_Connection_Record;
       Filter_Function : not null Gdbus_Message_Filter_Function)
       return Guint
   is
   begin
      return C_G_Dbus_Connection_Add_Filter (Get_Object (Self), Internal_Gdbus_Message_Filter_Function'Address, To_Address (Filter_Function), System.Null_Address);
   end Add_Filter;

   package body Add_Filter_User_Data is

      package Users is new Glib.Object.User_Data_Closure
        (User_Data_Type, Destroy);

      function To_Gdbus_Message_Filter_Function is new Ada.Unchecked_Conversion
        (System.Address, Gdbus_Message_Filter_Function);

      function To_Address is new Ada.Unchecked_Conversion
        (Gdbus_Message_Filter_Function, System.Address);

      function Internal_Cb
         (Connection : System.Address;
          Message    : System.Address;
          Incoming   : Glib.Gboolean;
          User_Data  : System.Address) return System.Address;
      pragma Convention (C, Internal_Cb);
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
      --  Filter functions that wants to drop a message can simply return
      --  null:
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
      --  Message and cannot be sent on Connection (it could use features, such
      --  as file descriptors, not compatible with Connection), then a warning
      --  is logged to standard error. Applications can check this ahead of
      --  time using Glib.GDBus_Message.To_Blob passing a
      --  Glib.GEnums.GDBus_Capability_Flags value obtained from Connection.
      --  Since: gtk+ 2.26
      --  @param Connection A Glib.GDBus_Connection.Gdbus_Connection.
      --  @param Message A locked Glib.GDBus_Message.Gdbus_Message that the
      --  filter function takes ownership of.
      --  @param Incoming True if it is a message received from the other
      --  peer, False if it is a message to be sent to the other peer.
      --  @param User_Data User data passed when adding the filter.
      --  @return A Glib.GDBus_Message.Gdbus_Message that will be freed with
      --  g_object_unref or null to drop the message. Passive filter functions
      --  can simply return the passed Message object. Has
      --  transfer-ownership='full'.

      ----------------
      -- Add_Filter --
      ----------------

      function Add_Filter
         (Self            : not null access Glib.GDBus_Connection.Gdbus_Connection_Record'Class;
          Filter_Function : not null Gdbus_Message_Filter_Function;
          User_Data       : User_Data_Type) return Guint
      is
         D : System.Address;
      begin
         D := Users.Build (To_Address (Filter_Function), User_Data);
         return C_G_Dbus_Connection_Add_Filter (Get_Object (Self), Internal_Cb'Address, D, Users.Free_Data'Address);
      end Add_Filter;

      -----------------
      -- Internal_Cb --
      -----------------

      function Internal_Cb
         (Connection : System.Address;
          Message    : System.Address;
          Incoming   : Glib.Gboolean;
          User_Data  : System.Address) return System.Address
      is
         D                     : constant Users.Internal_Data_Access :=
           Users.Convert (User_Data);
         Stub_Gdbus_Connection : Glib.GDBus_Connection.Gdbus_Connection_Record;
         Stub_Gdbus_Message    : Glib.GDBus_Message.Gdbus_Message_Record;
      begin
         return Get_Object_Or_Null
           (To_Gdbus_Message_Filter_Function (D.Func)
              (Glib.GDBus_Connection.Gdbus_Connection
                 (Get_User_Data (Connection, Stub_Gdbus_Connection)),
               Glib.GDBus_Message.Gdbus_Message
                 (Get_User_Data (Message, Stub_Gdbus_Message)),
               Incoming /= 0,
               D.Data.all));
   exception
     when E : others => 
       Process_Exception (E);
       return Message;
      end Internal_Cb;

   end Add_Filter_User_Data;

   ----------
   -- Call --
   ----------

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
       Callback       : Gasync_Ready_Callback)
   is
      Tmp_Bus_Name       : Gtkada.Types.Chars_Ptr;
      Tmp_Object_Path    : Gtkada.Types.Chars_Ptr := New_String (Object_Path);
      Tmp_Interface_Name : Gtkada.Types.Chars_Ptr := New_String (Interface_Name);
      Tmp_Method_Name    : Gtkada.Types.Chars_Ptr := New_String (Method_Name);
   begin
      if Callback = null then
         Tmp_Bus_Name :=
           (if Bus_Name = ""
            then Gtkada.Types.Null_Ptr
            else New_String (Bus_Name));
         C_G_Dbus_Connection_Call (Get_Object (Self), Tmp_Bus_Name, Tmp_Object_Path, Tmp_Interface_Name, Tmp_Method_Name, Get_Object (Parameters), Reply_Type, Flags, Timeout_Msec, Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
         Free (Tmp_Method_Name);
         Free (Tmp_Interface_Name);
         Free (Tmp_Object_Path);
         Free (Tmp_Bus_Name);
      else
         Tmp_Bus_Name :=
           (if Bus_Name = ""
            then Gtkada.Types.Null_Ptr
            else New_String (Bus_Name));
         C_G_Dbus_Connection_Call (Get_Object (Self), Tmp_Bus_Name, Tmp_Object_Path, Tmp_Interface_Name, Tmp_Method_Name, Get_Object (Parameters), Reply_Type, Flags, Timeout_Msec, Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
         Free (Tmp_Method_Name);
         Free (Tmp_Interface_Name);
         Free (Tmp_Object_Path);
         Free (Tmp_Bus_Name);
      end if;
   end Call;

   -----------------
   -- Call_Finish --
   -----------------

   function Call_Finish
      (Self  : not null access Gdbus_Connection_Record;
       Res   : Glib.G_Async_Result;
       Error : out Glib.Error.GError) return Glib.Variant.Gvariant
   is
      function Internal
         (Self      : System.Address;
          Res       : Glib.G_Async_Result;
          Acc_Error : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_dbus_connection_call_finish");
      Acc_Error  : aliased Glib.Error.GError;
      Tmp_Return : System.Address;
   begin
      Tmp_Return := Internal (Get_Object (Self), Res, Acc_Error'Access);
      Error := Acc_Error;
      return
        (if Error = null
         then From_Object (Tmp_Return)
         else Null_Gvariant);
   end Call_Finish;

   ---------------
   -- Call_Sync --
   ---------------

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
       Error          : out Glib.Error.GError) return Glib.Variant.Gvariant
   is
      function Internal
         (Self           : System.Address;
          Bus_Name       : Gtkada.Types.Chars_Ptr;
          Object_Path    : Gtkada.Types.Chars_Ptr;
          Interface_Name : Gtkada.Types.Chars_Ptr;
          Method_Name    : Gtkada.Types.Chars_Ptr;
          Parameters     : System.Address;
          Reply_Type     : Glib.Variant.Gvariant_Type;
          Flags          : Glib.GEnums.GDBus_Call_Flags;
          Timeout_Msec   : Glib.Gint;
          Cancellable    : System.Address;
          Acc_Error      : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_dbus_connection_call_sync");
      Acc_Error          : aliased Glib.Error.GError;
      Tmp_Bus_Name       : Gtkada.Types.Chars_Ptr;
      Tmp_Object_Path    : Gtkada.Types.Chars_Ptr := New_String (Object_Path);
      Tmp_Interface_Name : Gtkada.Types.Chars_Ptr := New_String (Interface_Name);
      Tmp_Method_Name    : Gtkada.Types.Chars_Ptr := New_String (Method_Name);
      Tmp_Return         : System.Address;
   begin
      Tmp_Bus_Name :=
        (if Bus_Name = ""
         then Gtkada.Types.Null_Ptr
         else New_String (Bus_Name));
      Tmp_Return := Internal (Get_Object (Self), Tmp_Bus_Name, Tmp_Object_Path, Tmp_Interface_Name, Tmp_Method_Name, Get_Object (Parameters), Reply_Type, Flags, Timeout_Msec, Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
      Error := Acc_Error;
      Free (Tmp_Method_Name);
      Free (Tmp_Interface_Name);
      Free (Tmp_Object_Path);
      Free (Tmp_Bus_Name);
      return
        (if Error = null
         then From_Object (Tmp_Return)
         else Null_Gvariant);
   end Call_Sync;

   ----------------------------
   -- Call_With_Unix_Fd_List --
   ----------------------------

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
       Callback       : Gasync_Ready_Callback)
   is
      Tmp_Bus_Name       : Gtkada.Types.Chars_Ptr;
      Tmp_Object_Path    : Gtkada.Types.Chars_Ptr := New_String (Object_Path);
      Tmp_Interface_Name : Gtkada.Types.Chars_Ptr := New_String (Interface_Name);
      Tmp_Method_Name    : Gtkada.Types.Chars_Ptr := New_String (Method_Name);
   begin
      if Callback = null then
         Tmp_Bus_Name :=
           (if Bus_Name = ""
            then Gtkada.Types.Null_Ptr
            else New_String (Bus_Name));
         C_G_Dbus_Connection_Call_With_Unix_Fd_List (Get_Object (Self), Tmp_Bus_Name, Tmp_Object_Path, Tmp_Interface_Name, Tmp_Method_Name, Get_Object (Parameters), Reply_Type, Flags, Timeout_Msec, Get_Object_Or_Null (GObject (Fd_List)), Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
         Free (Tmp_Method_Name);
         Free (Tmp_Interface_Name);
         Free (Tmp_Object_Path);
         Free (Tmp_Bus_Name);
      else
         Tmp_Bus_Name :=
           (if Bus_Name = ""
            then Gtkada.Types.Null_Ptr
            else New_String (Bus_Name));
         C_G_Dbus_Connection_Call_With_Unix_Fd_List (Get_Object (Self), Tmp_Bus_Name, Tmp_Object_Path, Tmp_Interface_Name, Tmp_Method_Name, Get_Object (Parameters), Reply_Type, Flags, Timeout_Msec, Get_Object_Or_Null (GObject (Fd_List)), Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
         Free (Tmp_Method_Name);
         Free (Tmp_Interface_Name);
         Free (Tmp_Object_Path);
         Free (Tmp_Bus_Name);
      end if;
   end Call_With_Unix_Fd_List;

   -----------------------------------
   -- Call_With_Unix_Fd_List_Finish --
   -----------------------------------

   function Call_With_Unix_Fd_List_Finish
      (Self        : not null access Gdbus_Connection_Record;
       Out_Fd_List : access Glib.GUnixFDList.Gunix_Fdlist := null;
       Res         : Glib.G_Async_Result;
       Error       : out Glib.Error.GError) return Glib.Variant.Gvariant
   is
      function Internal
         (Self        : System.Address;
          Out_Fd_List : access System.Address;
          Res         : Glib.G_Async_Result;
          Acc_Error   : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_dbus_connection_call_with_unix_fd_list_finish");
      Acc_Error         : aliased Glib.Error.GError;
      Tmp_Out_Fd_List   : aliased System.Address := System.Null_Address;
      Acc_Out_Fd_List   : constant access System.Address := (if Out_Fd_List /= null then Tmp_Out_Fd_List'Access else null);
      Stub_Gunix_Fdlist : Glib.GUnixFDList.Gunix_Fdlist_Record;
      Tmp_Return        : System.Address;
   begin
      Tmp_Return := Internal (Get_Object (Self), Acc_Out_Fd_List, Res, Acc_Error'Access);
      if Out_Fd_List /= null then
         Out_Fd_List.all := Glib.GUnixFDList.Gunix_Fdlist (Get_User_Data (Tmp_Out_Fd_List, Stub_Gunix_Fdlist));
      end if;
      Error := Acc_Error;
      return
        (if Error = null
         then From_Object (Tmp_Return)
         else Null_Gvariant);
   end Call_With_Unix_Fd_List_Finish;

   ---------------------------------
   -- Call_With_Unix_Fd_List_Sync --
   ---------------------------------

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
       Error          : out Glib.Error.GError) return Glib.Variant.Gvariant
   is
      function Internal
         (Self           : System.Address;
          Bus_Name       : Gtkada.Types.Chars_Ptr;
          Object_Path    : Gtkada.Types.Chars_Ptr;
          Interface_Name : Gtkada.Types.Chars_Ptr;
          Method_Name    : Gtkada.Types.Chars_Ptr;
          Parameters     : System.Address;
          Reply_Type     : Glib.Variant.Gvariant_Type;
          Flags          : Glib.GEnums.GDBus_Call_Flags;
          Timeout_Msec   : Glib.Gint;
          Fd_List        : System.Address;
          Out_Fd_List    : access System.Address;
          Cancellable    : System.Address;
          Acc_Error      : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_dbus_connection_call_with_unix_fd_list_sync");
      Acc_Error          : aliased Glib.Error.GError;
      Tmp_Bus_Name       : Gtkada.Types.Chars_Ptr;
      Tmp_Object_Path    : Gtkada.Types.Chars_Ptr := New_String (Object_Path);
      Tmp_Interface_Name : Gtkada.Types.Chars_Ptr := New_String (Interface_Name);
      Tmp_Method_Name    : Gtkada.Types.Chars_Ptr := New_String (Method_Name);
      Tmp_Out_Fd_List    : aliased System.Address := System.Null_Address;
      Acc_Out_Fd_List    : constant access System.Address := (if Out_Fd_List /= null then Tmp_Out_Fd_List'Access else null);
      Stub_Gunix_Fdlist  : Glib.GUnixFDList.Gunix_Fdlist_Record;
      Tmp_Return         : System.Address;
   begin
      Tmp_Bus_Name :=
        (if Bus_Name = ""
         then Gtkada.Types.Null_Ptr
         else New_String (Bus_Name));
      Tmp_Return := Internal (Get_Object (Self), Tmp_Bus_Name, Tmp_Object_Path, Tmp_Interface_Name, Tmp_Method_Name, Get_Object (Parameters), Reply_Type, Flags, Timeout_Msec, Get_Object_Or_Null (GObject (Fd_List)), Acc_Out_Fd_List, Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
      if Out_Fd_List /= null then
         Out_Fd_List.all := Glib.GUnixFDList.Gunix_Fdlist (Get_User_Data (Tmp_Out_Fd_List, Stub_Gunix_Fdlist));
      end if;
      Error := Acc_Error;
      Free (Tmp_Method_Name);
      Free (Tmp_Interface_Name);
      Free (Tmp_Object_Path);
      Free (Tmp_Bus_Name);
      return
        (if Error = null
         then From_Object (Tmp_Return)
         else Null_Gvariant);
   end Call_With_Unix_Fd_List_Sync;

   -----------
   -- Close --
   -----------

   procedure Close
      (Self        : not null access Gdbus_Connection_Record;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback    : Gasync_Ready_Callback)
   is
   begin
      if Callback = null then
         C_G_Dbus_Connection_Close (Get_Object (Self), Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
      else
         C_G_Dbus_Connection_Close (Get_Object (Self), Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
      end if;
   end Close;

   ------------------
   -- Close_Finish --
   ------------------

   function Close_Finish
      (Self  : not null access Gdbus_Connection_Record;
       Res   : Glib.G_Async_Result;
       Error : out Glib.Error.GError) return Boolean
   is
      function Internal
         (Self      : System.Address;
          Res       : Glib.G_Async_Result;
          Acc_Error : access Glib.Error.GError) return Glib.Gboolean;
      pragma Import (C, Internal, "g_dbus_connection_close_finish");
      Acc_Error  : aliased Glib.Error.GError;
      Tmp_Return : Glib.Gboolean;
   begin
      Tmp_Return := Internal (Get_Object (Self), Res, Acc_Error'Access);
      Error := Acc_Error;
      return Tmp_Return /= 0;
   end Close_Finish;

   ----------------
   -- Close_Sync --
   ----------------

   function Close_Sync
      (Self        : not null access Gdbus_Connection_Record;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError) return Boolean
   is
      function Internal
         (Self        : System.Address;
          Cancellable : System.Address;
          Acc_Error   : access Glib.Error.GError) return Glib.Gboolean;
      pragma Import (C, Internal, "g_dbus_connection_close_sync");
      Acc_Error  : aliased Glib.Error.GError;
      Tmp_Return : Glib.Gboolean;
   begin
      Tmp_Return := Internal (Get_Object (Self), Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
      Error := Acc_Error;
      return Tmp_Return /= 0;
   end Close_Sync;

   -----------------
   -- Emit_Signal --
   -----------------

   function Emit_Signal
      (Self                 : not null access Gdbus_Connection_Record;
       Destination_Bus_Name : UTF8_String := "";
       Object_Path          : UTF8_String;
       Interface_Name       : UTF8_String;
       Signal_Name          : UTF8_String;
       Parameters           : Glib.Variant.Gvariant;
       Error                : out Glib.Error.GError) return Boolean
   is
      function Internal
         (Self                 : System.Address;
          Destination_Bus_Name : Gtkada.Types.Chars_Ptr;
          Object_Path          : Gtkada.Types.Chars_Ptr;
          Interface_Name       : Gtkada.Types.Chars_Ptr;
          Signal_Name          : Gtkada.Types.Chars_Ptr;
          Parameters           : System.Address;
          Acc_Error            : access Glib.Error.GError)
          return Glib.Gboolean;
      pragma Import (C, Internal, "g_dbus_connection_emit_signal");
      Acc_Error                : aliased Glib.Error.GError;
      Tmp_Destination_Bus_Name : Gtkada.Types.Chars_Ptr;
      Tmp_Object_Path          : Gtkada.Types.Chars_Ptr := New_String (Object_Path);
      Tmp_Interface_Name       : Gtkada.Types.Chars_Ptr := New_String (Interface_Name);
      Tmp_Signal_Name          : Gtkada.Types.Chars_Ptr := New_String (Signal_Name);
      Tmp_Return               : Glib.Gboolean;
   begin
      Tmp_Destination_Bus_Name :=
        (if Destination_Bus_Name = ""
         then Gtkada.Types.Null_Ptr
         else New_String (Destination_Bus_Name));
      Tmp_Return := Internal (Get_Object (Self), Tmp_Destination_Bus_Name, Tmp_Object_Path, Tmp_Interface_Name, Tmp_Signal_Name, Get_Object (Parameters), Acc_Error'Access);
      Error := Acc_Error;
      Free (Tmp_Signal_Name);
      Free (Tmp_Interface_Name);
      Free (Tmp_Object_Path);
      Free (Tmp_Destination_Bus_Name);
      return Tmp_Return /= 0;
   end Emit_Signal;

   -------------------------
   -- Export_Action_Group --
   -------------------------

   function Export_Action_Group
      (Self         : not null access Gdbus_Connection_Record;
       Object_Path  : UTF8_String;
       Action_Group : Glib.Action_Group.Gaction_Group;
       Error        : out Glib.Error.GError) return Guint
   is
      function Internal
         (Self         : System.Address;
          Object_Path  : Gtkada.Types.Chars_Ptr;
          Action_Group : Glib.Action_Group.Gaction_Group;
          Acc_Error    : access Glib.Error.GError) return Guint;
      pragma Import (C, Internal, "g_dbus_connection_export_action_group");
      Acc_Error       : aliased Glib.Error.GError;
      Return_Obj      : Guint := 0;
      Tmp_Object_Path : Gtkada.Types.Chars_Ptr := New_String (Object_Path);
      Tmp_Return      : Guint;
   begin
      Tmp_Return := Internal (Get_Object (Self), Tmp_Object_Path, Action_Group, Acc_Error'Access);
      Error := Acc_Error;
      Free (Tmp_Object_Path);
      if Error = null then
         Return_Obj := Tmp_Return;
      end if;
      return Return_Obj;
   end Export_Action_Group;

   -----------------------
   -- Export_Menu_Model --
   -----------------------

   function Export_Menu_Model
      (Self        : not null access Gdbus_Connection_Record;
       Object_Path : UTF8_String;
       Menu        : not null access Glib.Menu_Model.Gmenu_Model_Record'Class;
       Error       : out Glib.Error.GError) return Guint
   is
      function Internal
         (Self        : System.Address;
          Object_Path : Gtkada.Types.Chars_Ptr;
          Menu        : System.Address;
          Acc_Error   : access Glib.Error.GError) return Guint;
      pragma Import (C, Internal, "g_dbus_connection_export_menu_model");
      Acc_Error       : aliased Glib.Error.GError;
      Return_Obj      : Guint := 0;
      Tmp_Object_Path : Gtkada.Types.Chars_Ptr := New_String (Object_Path);
      Tmp_Return      : Guint;
   begin
      Tmp_Return := Internal (Get_Object (Self), Tmp_Object_Path, Get_Object (Menu), Acc_Error'Access);
      Error := Acc_Error;
      Free (Tmp_Object_Path);
      if Error = null then
         Return_Obj := Tmp_Return;
      end if;
      return Return_Obj;
   end Export_Menu_Model;

   -----------
   -- Flush --
   -----------

   procedure Flush
      (Self        : not null access Gdbus_Connection_Record;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback    : Gasync_Ready_Callback)
   is
   begin
      if Callback = null then
         C_G_Dbus_Connection_Flush (Get_Object (Self), Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
      else
         C_G_Dbus_Connection_Flush (Get_Object (Self), Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
      end if;
   end Flush;

   ------------------
   -- Flush_Finish --
   ------------------

   function Flush_Finish
      (Self  : not null access Gdbus_Connection_Record;
       Res   : Glib.G_Async_Result;
       Error : out Glib.Error.GError) return Boolean
   is
      function Internal
         (Self      : System.Address;
          Res       : Glib.G_Async_Result;
          Acc_Error : access Glib.Error.GError) return Glib.Gboolean;
      pragma Import (C, Internal, "g_dbus_connection_flush_finish");
      Acc_Error  : aliased Glib.Error.GError;
      Tmp_Return : Glib.Gboolean;
   begin
      Tmp_Return := Internal (Get_Object (Self), Res, Acc_Error'Access);
      Error := Acc_Error;
      return Tmp_Return /= 0;
   end Flush_Finish;

   ----------------
   -- Flush_Sync --
   ----------------

   function Flush_Sync
      (Self        : not null access Gdbus_Connection_Record;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError) return Boolean
   is
      function Internal
         (Self        : System.Address;
          Cancellable : System.Address;
          Acc_Error   : access Glib.Error.GError) return Glib.Gboolean;
      pragma Import (C, Internal, "g_dbus_connection_flush_sync");
      Acc_Error  : aliased Glib.Error.GError;
      Tmp_Return : Glib.Gboolean;
   begin
      Tmp_Return := Internal (Get_Object (Self), Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
      Error := Acc_Error;
      return Tmp_Return /= 0;
   end Flush_Sync;

   ----------------------
   -- Get_Capabilities --
   ----------------------

   function Get_Capabilities
      (Self : not null access Gdbus_Connection_Record)
       return Glib.GEnums.GDBus_Capability_Flags
   is
      function Internal
         (Self : System.Address) return Glib.GEnums.GDBus_Capability_Flags;
      pragma Import (C, Internal, "g_dbus_connection_get_capabilities");
   begin
      return Internal (Get_Object (Self));
   end Get_Capabilities;

   -----------------------
   -- Get_Exit_On_Close --
   -----------------------

   function Get_Exit_On_Close
      (Self : not null access Gdbus_Connection_Record) return Boolean
   is
      function Internal (Self : System.Address) return Glib.Gboolean;
      pragma Import (C, Internal, "g_dbus_connection_get_exit_on_close");
   begin
      return Internal (Get_Object (Self)) /= 0;
   end Get_Exit_On_Close;

   ---------------
   -- Get_Flags --
   ---------------

   function Get_Flags
      (Self : not null access Gdbus_Connection_Record)
       return Glib.GEnums.GDBus_Connection_Flags
   is
      function Internal
         (Self : System.Address) return Glib.GEnums.GDBus_Connection_Flags;
      pragma Import (C, Internal, "g_dbus_connection_get_flags");
   begin
      return Internal (Get_Object (Self));
   end Get_Flags;

   --------------
   -- Get_Guid --
   --------------

   function Get_Guid
      (Self : not null access Gdbus_Connection_Record) return UTF8_String
   is
      function Internal
         (Self : System.Address) return Gtkada.Types.Chars_Ptr;
      pragma Import (C, Internal, "g_dbus_connection_get_guid");
   begin
      return Gtkada.Bindings.Value_Allowing_Null (Internal (Get_Object (Self)));
   end Get_Guid;

   ---------------------
   -- Get_Last_Serial --
   ---------------------

   function Get_Last_Serial
      (Self : not null access Gdbus_Connection_Record) return Guint32
   is
      function Internal (Self : System.Address) return Guint32;
      pragma Import (C, Internal, "g_dbus_connection_get_last_serial");
   begin
      return Internal (Get_Object (Self));
   end Get_Last_Serial;

   --------------------------
   -- Get_Peer_Credentials --
   --------------------------

   function Get_Peer_Credentials
      (Self : not null access Gdbus_Connection_Record)
       return Glib.GCredentials.Gcredentials
   is
      function Internal (Self : System.Address) return System.Address;
      pragma Import (C, Internal, "g_dbus_connection_get_peer_credentials");
      Stub_Gcredentials : Glib.GCredentials.Gcredentials_Record;
   begin
      return Glib.GCredentials.Gcredentials (Get_User_Data (Internal (Get_Object (Self)), Stub_Gcredentials));
   end Get_Peer_Credentials;

   ----------------
   -- Get_Stream --
   ----------------

   function Get_Stream
      (Self : not null access Gdbus_Connection_Record)
       return Glib.IO_Stream.Giostream
   is
      function Internal (Self : System.Address) return System.Address;
      pragma Import (C, Internal, "g_dbus_connection_get_stream");
      Stub_Giostream : Glib.IO_Stream.Giostream_Record;
   begin
      return Glib.IO_Stream.Giostream (Get_User_Data (Internal (Get_Object (Self)), Stub_Giostream));
   end Get_Stream;

   ---------------------
   -- Get_Unique_Name --
   ---------------------

   function Get_Unique_Name
      (Self : not null access Gdbus_Connection_Record) return UTF8_String
   is
      function Internal
         (Self : System.Address) return Gtkada.Types.Chars_Ptr;
      pragma Import (C, Internal, "g_dbus_connection_get_unique_name");
   begin
      return Gtkada.Bindings.Value_Allowing_Null (Internal (Get_Object (Self)));
   end Get_Unique_Name;

   ---------------
   -- Is_Closed --
   ---------------

   function Is_Closed
      (Self : not null access Gdbus_Connection_Record) return Boolean
   is
      function Internal (Self : System.Address) return Glib.Gboolean;
      pragma Import (C, Internal, "g_dbus_connection_is_closed");
   begin
      return Internal (Get_Object (Self)) /= 0;
   end Is_Closed;

   ---------------------
   -- New_For_Address --
   ---------------------

   procedure New_For_Address
      (Address     : UTF8_String;
       Flags       : Glib.GEnums.GDBus_Connection_Flags;
       Observer    : access Glib.GDBus_AuthObserver.Gdbus_Auth_Observer_Record'Class;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback    : Gasync_Ready_Callback)
   is
      Tmp_Address : Gtkada.Types.Chars_Ptr := New_String (Address);
   begin
      if Callback = null then
         C_G_Dbus_Connection_New_For_Address (Tmp_Address, Flags, Get_Object_Or_Null (GObject (Observer)), Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
         Free (Tmp_Address);
      else
         C_G_Dbus_Connection_New_For_Address (Tmp_Address, Flags, Get_Object_Or_Null (GObject (Observer)), Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
         Free (Tmp_Address);
      end if;
   end New_For_Address;

   package body New_For_Address_User_Data is

      package Users is new Glib.Object.User_Data_Closure
        (User_Data_Type, Destroy);

      function To_Gasync_Ready_Callback is new Ada.Unchecked_Conversion
        (System.Address, Gasync_Ready_Callback);

      function To_Address is new Ada.Unchecked_Conversion
        (Gasync_Ready_Callback, System.Address);

      procedure Internal_Cb
         (Source_Object : System.Address;
          Res           : Glib.G_Async_Result;
          Data          : System.Address);
      pragma Convention (C, Internal_Cb);
      --  Type definition for a function that will be called back when an
      --  asynchronous operation within GIO has been completed.
      --  Gasync_Ready_Callback callbacks from Gtask.Gtask are guaranteed to be
      --  invoked in a later iteration of the thread-default main context (see
      --  [methodGlib.MainContext.push_thread_default]) where the Gtask.Gtask
      --  was created. All other users of Gasync_Ready_Callback must likewise
      --  call it asynchronously in a later iteration of the main context.
      --  The asynchronous operation is guaranteed to have held a reference to
      --  Source_Object from the time when the `*_async` function was called,
      --  until after this callback returns.
      --  @param Source_Object the object the asynchronous operation was
      --  started with.
      --  @param Res a Glib.G_Async_Result.
      --  @param Data user data passed to the callback.

      -----------------
      -- Internal_Cb --
      -----------------

      procedure Internal_Cb
         (Source_Object : System.Address;
          Res           : Glib.G_Async_Result;
          Data          : System.Address)
      is
         D            : constant Users.Internal_Data_Access := Users.Convert (Data);
         Stub_GObject : Glib.Object.GObject_Record;
      begin
         begin
            To_Gasync_Ready_Callback (D.Func) (Get_User_Data (Source_Object, Stub_GObject), Res, D.Data.all);
            Users.Free_Data (Data);
         exception
            when E : others => Users.Free_Data (Data);
            Process_Exception (E);
         end;
      end Internal_Cb;

      ---------------------
      -- New_For_Address --
      ---------------------

      procedure New_For_Address
         (Address     : UTF8_String;
          Flags       : Glib.GEnums.GDBus_Connection_Flags;
          Observer    : access Glib.GDBus_AuthObserver.Gdbus_Auth_Observer_Record'Class;
          Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
          Callback    : Gasync_Ready_Callback;
          User_Data   : User_Data_Type)
      is
         Tmp_Address : Gtkada.Types.Chars_Ptr := New_String (Address);
         D           : System.Address;
      begin
         if Callback = null then
            C_G_Dbus_Connection_New_For_Address (Tmp_Address, Flags, Get_Object_Or_Null (GObject (Observer)), Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
            Free (Tmp_Address);
         else
            D := Users.Build (To_Address (Callback), User_Data);
            C_G_Dbus_Connection_New_For_Address (Tmp_Address, Flags, Get_Object_Or_Null (GObject (Observer)), Get_Object_Or_Null (GObject (Cancellable)), Internal_Cb'Address, D);
            Free (Tmp_Address);
         end if;
      end New_For_Address;

   end New_For_Address_User_Data;

   ---------------------
   -- Register_Object --
   ---------------------

   function Register_Object
      (Self                : not null access Gdbus_Connection_Record;
       Object_Path         : UTF8_String;
       Interface_Info      : Glib.GDBus_Interface_Infos.Gdbus_Interface_Info_Access;
       Vtable              : access GDBus_Interface_VTable;
       User_Data           : System.Address;
       User_Data_Free_Func : Glib.G_Destroy_Notify_Address;
       Error               : out Glib.Error.GError) return Guint
   is
      function Internal
         (Self                : System.Address;
          Object_Path         : Gtkada.Types.Chars_Ptr;
          Interface_Info      : Glib.GDBus_Interface_Infos.Gdbus_Interface_Info_Access;
          Vtable              : access GDBus_Interface_VTable;
          User_Data           : System.Address;
          User_Data_Free_Func : Glib.G_Destroy_Notify_Address;
          Acc_Error           : access Glib.Error.GError) return Guint;
      pragma Import (C, Internal, "g_dbus_connection_register_object");
      Acc_Error       : aliased Glib.Error.GError;
      Return_Obj      : Guint := 0;
      Tmp_Object_Path : Gtkada.Types.Chars_Ptr := New_String (Object_Path);
      Tmp_Return      : Guint;
   begin
      Tmp_Return := Internal (Get_Object (Self), Tmp_Object_Path, Interface_Info, Vtable, User_Data, User_Data_Free_Func, Acc_Error'Access);
      Error := Acc_Error;
      Free (Tmp_Object_Path);
      if Error = null then
         Return_Obj := Tmp_Return;
      end if;
      return Return_Obj;
   end Register_Object;

   -----------------------------------
   -- Register_Object_With_Closures --
   -----------------------------------

   function Register_Object_With_Closures
      (Self                 : not null access Gdbus_Connection_Record;
       Object_Path          : UTF8_String;
       Interface_Info       : Glib.GDBus_Interface_Infos.Gdbus_Interface_Info_Access;
       Method_Call_Closure  : System.Address;
       Get_Property_Closure : System.Address;
       Set_Property_Closure : System.Address;
       Error                : out Glib.Error.GError) return Guint
   is
      function Internal
         (Self                 : System.Address;
          Object_Path          : Gtkada.Types.Chars_Ptr;
          Interface_Info       : Glib.GDBus_Interface_Infos.Gdbus_Interface_Info_Access;
          Method_Call_Closure  : System.Address;
          Get_Property_Closure : System.Address;
          Set_Property_Closure : System.Address;
          Acc_Error            : access Glib.Error.GError) return Guint;
      pragma Import (C, Internal, "g_dbus_connection_register_object_with_closures");
      Acc_Error       : aliased Glib.Error.GError;
      Return_Obj      : Guint := 0;
      Tmp_Object_Path : Gtkada.Types.Chars_Ptr := New_String (Object_Path);
      Tmp_Return      : Guint;
   begin
      Tmp_Return := Internal (Get_Object (Self), Tmp_Object_Path, Interface_Info, Method_Call_Closure, Get_Property_Closure, Set_Property_Closure, Acc_Error'Access);
      Error := Acc_Error;
      Free (Tmp_Object_Path);
      if Error = null then
         Return_Obj := Tmp_Return;
      end if;
      return Return_Obj;
   end Register_Object_With_Closures;

   ------------------------------------
   -- Register_Object_With_Closures2 --
   ------------------------------------

   function Register_Object_With_Closures2
      (Self                 : not null access Gdbus_Connection_Record;
       Object_Path          : UTF8_String;
       Interface_Info       : Glib.GDBus_Interface_Infos.Gdbus_Interface_Info_Access;
       Method_Call_Closure  : System.Address;
       Get_Property_Closure : System.Address;
       Set_Property_Closure : System.Address;
       Error                : out Glib.Error.GError) return Guint
   is
      function Internal
         (Self                 : System.Address;
          Object_Path          : Gtkada.Types.Chars_Ptr;
          Interface_Info       : Glib.GDBus_Interface_Infos.Gdbus_Interface_Info_Access;
          Method_Call_Closure  : System.Address;
          Get_Property_Closure : System.Address;
          Set_Property_Closure : System.Address;
          Acc_Error            : access Glib.Error.GError) return Guint;
      pragma Import (C, Internal, "g_dbus_connection_register_object_with_closures2");
      Acc_Error       : aliased Glib.Error.GError;
      Return_Obj      : Guint := 0;
      Tmp_Object_Path : Gtkada.Types.Chars_Ptr := New_String (Object_Path);
      Tmp_Return      : Guint;
   begin
      Tmp_Return := Internal (Get_Object (Self), Tmp_Object_Path, Interface_Info, Method_Call_Closure, Get_Property_Closure, Set_Property_Closure, Acc_Error'Access);
      Error := Acc_Error;
      Free (Tmp_Object_Path);
      if Error = null then
         Return_Obj := Tmp_Return;
      end if;
      return Return_Obj;
   end Register_Object_With_Closures2;

   ----------------------
   -- Register_Subtree --
   ----------------------

   function Register_Subtree
      (Self                : not null access Gdbus_Connection_Record;
       Object_Path         : UTF8_String;
       Vtable              : access GDBus_Subtree_VTable;
       Flags               : Glib.GEnums.GDBus_Subtree_Flags;
       User_Data           : System.Address;
       User_Data_Free_Func : Glib.G_Destroy_Notify_Address;
       Error               : out Glib.Error.GError) return Guint
   is
      function Internal
         (Self                : System.Address;
          Object_Path         : Gtkada.Types.Chars_Ptr;
          Vtable              : access GDBus_Subtree_VTable;
          Flags               : Glib.GEnums.GDBus_Subtree_Flags;
          User_Data           : System.Address;
          User_Data_Free_Func : Glib.G_Destroy_Notify_Address;
          Acc_Error           : access Glib.Error.GError) return Guint;
      pragma Import (C, Internal, "g_dbus_connection_register_subtree");
      Acc_Error       : aliased Glib.Error.GError;
      Return_Obj      : Guint := 0;
      Tmp_Object_Path : Gtkada.Types.Chars_Ptr := New_String (Object_Path);
      Tmp_Return      : Guint;
   begin
      Tmp_Return := Internal (Get_Object (Self), Tmp_Object_Path, Vtable, Flags, User_Data, User_Data_Free_Func, Acc_Error'Access);
      Error := Acc_Error;
      Free (Tmp_Object_Path);
      if Error = null then
         Return_Obj := Tmp_Return;
      end if;
      return Return_Obj;
   end Register_Subtree;

   -------------------
   -- Remove_Filter --
   -------------------

   procedure Remove_Filter
      (Self      : not null access Gdbus_Connection_Record;
       Filter_Id : Guint)
   is
      procedure Internal (Self : System.Address; Filter_Id : Guint);
      pragma Import (C, Internal, "g_dbus_connection_remove_filter");
   begin
      Internal (Get_Object (Self), Filter_Id);
   end Remove_Filter;

   ------------------
   -- Send_Message --
   ------------------

   function Send_Message
      (Self       : not null access Gdbus_Connection_Record;
       Message    : not null access Glib.GDBus_Message.Gdbus_Message_Record'Class;
       Flags      : Glib.GEnums.GDBus_Send_Message_Flags;
       Out_Serial : out Guint32;
       Error      : out Glib.Error.GError) return Boolean
   is
      function Internal
         (Self           : System.Address;
          Message        : System.Address;
          Flags          : Glib.GEnums.GDBus_Send_Message_Flags;
          Acc_Out_Serial : access Guint32;
          Acc_Error      : access Glib.Error.GError) return Glib.Gboolean;
      pragma Import (C, Internal, "g_dbus_connection_send_message");
      Acc_Out_Serial : aliased Guint32 := 0;
      Acc_Error      : aliased Glib.Error.GError;
      Tmp_Return     : Glib.Gboolean;
   begin
      Tmp_Return := Internal
        (Get_Object (Self),
         Get_Object (Message),
         Flags,
         Acc_Out_Serial'Access,
         Acc_Error'Access);
      Out_Serial := Acc_Out_Serial;
      Error := Acc_Error;
      return Tmp_Return /= 0;
   end Send_Message;

   -----------------------------
   -- Send_Message_With_Reply --
   -----------------------------

   procedure Send_Message_With_Reply
      (Self         : not null access Gdbus_Connection_Record;
       Message      : not null access Glib.GDBus_Message.Gdbus_Message_Record'Class;
       Flags        : Glib.GEnums.GDBus_Send_Message_Flags;
       Timeout_Msec : Glib.Gint;
       Out_Serial   : out Guint32;
       Cancellable  : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback     : Gasync_Ready_Callback)
   is
      procedure Internal
         (Self         : System.Address;
          Message      : System.Address;
          Flags        : Glib.GEnums.GDBus_Send_Message_Flags;
          Timeout_Msec : Glib.Gint;
          Out_Serial   : access Guint32;
          Cancellable  : System.Address;
          Callback     : System.Address;
          User_Data    : System.Address);
      pragma Import (C, Internal, "g_dbus_connection_send_message_with_reply");
      Acc_Out_Serial : aliased Guint32 := 0;
   begin
      if Callback = null then
         Internal (Get_Object (Self),
                   Get_Object (Message),
                   Flags,
                   Timeout_Msec,
                   Acc_Out_Serial'Access,
                   Get_Object_Or_Null (GObject (Cancellable)),
                   System.Null_Address,
                   System.Null_Address);
      else
         Internal (Get_Object (Self),
                   Get_Object (Message),
                   Flags,
                   Timeout_Msec,
                   Acc_Out_Serial'Access,
                   Get_Object_Or_Null (GObject (Cancellable)),
                   Internal_Gasync_Ready_Callback'Address,
                   To_Address (Callback));
      end if;
      Out_Serial := Acc_Out_Serial;
   end Send_Message_With_Reply;

   ------------------------------------
   -- Send_Message_With_Reply_Finish --
   ------------------------------------

   function Send_Message_With_Reply_Finish
      (Self  : not null access Gdbus_Connection_Record;
       Res   : Glib.G_Async_Result;
       Error : out Glib.Error.GError)
       return Glib.GDBus_Message.Gdbus_Message
   is
      function Internal
         (Self      : System.Address;
          Res       : Glib.G_Async_Result;
          Acc_Error : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_dbus_connection_send_message_with_reply_finish");
      Acc_Error          : aliased Glib.Error.GError;
      Return_Obj         : Glib.GDBus_Message.Gdbus_Message;
      Stub_Gdbus_Message : Glib.GDBus_Message.Gdbus_Message_Record;
      Tmp_Return         : System.Address;
   begin
      Tmp_Return := Internal (Get_Object (Self), Res, Acc_Error'Access);
      Error := Acc_Error;
      if Error = null then
         Return_Obj := Glib.GDBus_Message.Gdbus_Message (Get_User_Data (Tmp_Return, Stub_Gdbus_Message));
      end if;
      return Return_Obj;
   end Send_Message_With_Reply_Finish;

   ----------------------------------
   -- Send_Message_With_Reply_Sync --
   ----------------------------------

   function Send_Message_With_Reply_Sync
      (Self         : not null access Gdbus_Connection_Record;
       Message      : not null access Glib.GDBus_Message.Gdbus_Message_Record'Class;
       Flags        : Glib.GEnums.GDBus_Send_Message_Flags;
       Timeout_Msec : Glib.Gint;
       Out_Serial   : out Guint32;
       Cancellable  : access Glib.Cancellable.Gcancellable_Record'Class;
       Error        : out Glib.Error.GError)
       return Glib.GDBus_Message.Gdbus_Message
   is
      function Internal
         (Self           : System.Address;
          Message        : System.Address;
          Flags          : Glib.GEnums.GDBus_Send_Message_Flags;
          Timeout_Msec   : Glib.Gint;
          Acc_Out_Serial : access Guint32;
          Cancellable    : System.Address;
          Acc_Error      : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_dbus_connection_send_message_with_reply_sync");
      Acc_Out_Serial     : aliased Guint32 := 0;
      Acc_Error          : aliased Glib.Error.GError;
      Return_Obj         : Glib.GDBus_Message.Gdbus_Message;
      Stub_Gdbus_Message : Glib.GDBus_Message.Gdbus_Message_Record;
      Tmp_Return         : System.Address;
   begin
      Tmp_Return := Internal
        (Get_Object (Self),
         Get_Object (Message),
         Flags,
         Timeout_Msec,
         Acc_Out_Serial'Access,
         Get_Object_Or_Null (GObject (Cancellable)),
         Acc_Error'Access);
      Out_Serial := Acc_Out_Serial;
      Error := Acc_Error;
      if Error = null then
         Return_Obj := Glib.GDBus_Message.Gdbus_Message
           (Get_User_Data (Tmp_Return, Stub_Gdbus_Message));
      end if;
      return Return_Obj;
   end Send_Message_With_Reply_Sync;

   -----------------------
   -- Set_Exit_On_Close --
   -----------------------

   procedure Set_Exit_On_Close
      (Self          : not null access Gdbus_Connection_Record;
       Exit_On_Close : Boolean)
   is
      procedure Internal
         (Self          : System.Address;
          Exit_On_Close : Glib.Gboolean);
      pragma Import (C, Internal, "g_dbus_connection_set_exit_on_close");
   begin
      Internal (Get_Object (Self), Boolean'Pos (Exit_On_Close));
   end Set_Exit_On_Close;

   ----------------------
   -- Signal_Subscribe --
   ----------------------

   function Signal_Subscribe
      (Self           : not null access Gdbus_Connection_Record;
       Sender         : UTF8_String := "";
       Interface_Name : UTF8_String := "";
       Member         : UTF8_String := "";
       Object_Path    : UTF8_String := "";
       Arg0           : UTF8_String := "";
       Flags          : Glib.GEnums.GDBus_Signal_Flags;
       Callback       : not null Gdbus_Signal_Callback) return Guint
   is
      Tmp_Sender         : Gtkada.Types.Chars_Ptr;
      Tmp_Interface_Name : Gtkada.Types.Chars_Ptr;
      Tmp_Member         : Gtkada.Types.Chars_Ptr;
      Tmp_Object_Path    : Gtkada.Types.Chars_Ptr;
      Tmp_Arg0           : Gtkada.Types.Chars_Ptr;
      Tmp_Return         : Guint;
   begin
      Tmp_Sender :=
        (if Sender = ""
         then Gtkada.Types.Null_Ptr
         else New_String (Sender));
      Tmp_Interface_Name :=
        (if Interface_Name = ""
         then Gtkada.Types.Null_Ptr
         else New_String (Interface_Name));
      Tmp_Member :=
        (if Member = ""
         then Gtkada.Types.Null_Ptr
         else New_String (Member));
      Tmp_Object_Path :=
        (if Object_Path = ""
         then Gtkada.Types.Null_Ptr
         else New_String (Object_Path));
      Tmp_Arg0 :=
        (if Arg0 = ""
         then Gtkada.Types.Null_Ptr
         else New_String (Arg0));
      Tmp_Return := C_G_Dbus_Connection_Signal_Subscribe (Get_Object (Self), Tmp_Sender, Tmp_Interface_Name, Tmp_Member, Tmp_Object_Path, Tmp_Arg0, Flags, Internal_Gdbus_Signal_Callback'Address, To_Address (Callback), System.Null_Address);
      Free (Tmp_Arg0);
      Free (Tmp_Object_Path);
      Free (Tmp_Member);
      Free (Tmp_Interface_Name);
      Free (Tmp_Sender);
      return Tmp_Return;
   end Signal_Subscribe;

   package body Signal_Subscribe_User_Data is

      package Users is new Glib.Object.User_Data_Closure
        (User_Data_Type, Destroy);

      function To_Gdbus_Signal_Callback is new Ada.Unchecked_Conversion
        (System.Address, Gdbus_Signal_Callback);

      function To_Address is new Ada.Unchecked_Conversion
        (Gdbus_Signal_Callback, System.Address);

      procedure Internal_Cb
         (Connection     : System.Address;
          Sender_Name    : Gtkada.Types.Chars_Ptr;
          Object_Path    : Gtkada.Types.Chars_Ptr;
          Interface_Name : Gtkada.Types.Chars_Ptr;
          Signal_Name    : Gtkada.Types.Chars_Ptr;
          Parameters     : System.Address;
          User_Data      : System.Address);
      pragma Convention (C, Internal_Cb);
      --  Signature for callback function used in
      --  Glib.GDBus_Connection.Signal_Subscribe.
      --  Since: gtk+ 2.26
      --  @param Connection A Glib.GDBus_Connection.Gdbus_Connection.
      --  @param Sender_Name The unique bus name of the sender of the signal,
      --  or null on a peer-to-peer D-Bus connection.
      --  @param Object_Path The object path that the signal was emitted on.
      --  @param Interface_Name The name of the interface.
      --  @param Signal_Name The name of the signal.
      --  @param Parameters A Glib.Variant.Gvariant tuple with parameters for
      --  the signal.
      --  @param User_Data User data passed when subscribing to the signal.

      -----------------
      -- Internal_Cb --
      -----------------

      procedure Internal_Cb
         (Connection     : System.Address;
          Sender_Name    : Gtkada.Types.Chars_Ptr;
          Object_Path    : Gtkada.Types.Chars_Ptr;
          Interface_Name : Gtkada.Types.Chars_Ptr;
          Signal_Name    : Gtkada.Types.Chars_Ptr;
          Parameters     : System.Address;
          User_Data      : System.Address)
      is
         D                     : constant Users.Internal_Data_Access := Users.Convert (User_Data);
         Stub_Gdbus_Connection : Glib.GDBus_Connection.Gdbus_Connection_Record;
      begin
         To_Gdbus_Signal_Callback (D.Func) (Glib.GDBus_Connection.Gdbus_Connection (Get_User_Data (Connection, Stub_Gdbus_Connection)), Gtkada.Bindings.Value_Allowing_Null (Sender_Name), Gtkada.Bindings.Value_Allowing_Null (Object_Path), Gtkada.Bindings.Value_Allowing_Null (Interface_Name), Gtkada.Bindings.Value_Allowing_Null (Signal_Name), From_Object (Parameters), D.Data.all);
      exception when E : others => Process_Exception (E);
      end Internal_Cb;

      ----------------------
      -- Signal_Subscribe --
      ----------------------

      function Signal_Subscribe
         (Self           : not null access Glib.GDBus_Connection.Gdbus_Connection_Record'Class;
          Sender         : UTF8_String := "";
          Interface_Name : UTF8_String := "";
          Member         : UTF8_String := "";
          Object_Path    : UTF8_String := "";
          Arg0           : UTF8_String := "";
          Flags          : Glib.GEnums.GDBus_Signal_Flags;
          Callback       : not null Gdbus_Signal_Callback;
          User_Data      : User_Data_Type) return Guint
      is
         Tmp_Sender         : Gtkada.Types.Chars_Ptr;
         Tmp_Interface_Name : Gtkada.Types.Chars_Ptr;
         Tmp_Member         : Gtkada.Types.Chars_Ptr;
         Tmp_Object_Path    : Gtkada.Types.Chars_Ptr;
         Tmp_Arg0           : Gtkada.Types.Chars_Ptr;
         Tmp_Return         : Guint;
         D                  : System.Address;
      begin
         D := Users.Build (To_Address (Callback), User_Data);
         Tmp_Sender :=
           (if Sender = ""
            then Gtkada.Types.Null_Ptr
            else New_String (Sender));
         Tmp_Interface_Name :=
           (if Interface_Name = ""
            then Gtkada.Types.Null_Ptr
            else New_String (Interface_Name));
         Tmp_Member :=
           (if Member = ""
            then Gtkada.Types.Null_Ptr
            else New_String (Member));
         Tmp_Object_Path :=
           (if Object_Path = ""
            then Gtkada.Types.Null_Ptr
            else New_String (Object_Path));
         Tmp_Arg0 :=
           (if Arg0 = ""
            then Gtkada.Types.Null_Ptr
            else New_String (Arg0));
         Tmp_Return := C_G_Dbus_Connection_Signal_Subscribe (Get_Object (Self), Tmp_Sender, Tmp_Interface_Name, Tmp_Member, Tmp_Object_Path, Tmp_Arg0, Flags, Internal_Cb'Address, D, Users.Free_Data'Address);
         Free (Tmp_Arg0);
         Free (Tmp_Object_Path);
         Free (Tmp_Member);
         Free (Tmp_Interface_Name);
         Free (Tmp_Sender);
         return Tmp_Return;
      end Signal_Subscribe;

   end Signal_Subscribe_User_Data;

   ------------------------
   -- Signal_Unsubscribe --
   ------------------------

   procedure Signal_Unsubscribe
      (Self            : not null access Gdbus_Connection_Record;
       Subscription_Id : Guint)
   is
      procedure Internal (Self : System.Address; Subscription_Id : Guint);
      pragma Import (C, Internal, "g_dbus_connection_signal_unsubscribe");
   begin
      Internal (Get_Object (Self), Subscription_Id);
   end Signal_Unsubscribe;

   ------------------------------
   -- Start_Message_Processing --
   ------------------------------

   procedure Start_Message_Processing
      (Self : not null access Gdbus_Connection_Record)
   is
      procedure Internal (Self : System.Address);
      pragma Import (C, Internal, "g_dbus_connection_start_message_processing");
   begin
      Internal (Get_Object (Self));
   end Start_Message_Processing;

   ---------------------------
   -- Unexport_Action_Group --
   ---------------------------

   procedure Unexport_Action_Group
      (Self      : not null access Gdbus_Connection_Record;
       Export_Id : Guint)
   is
      procedure Internal (Self : System.Address; Export_Id : Guint);
      pragma Import (C, Internal, "g_dbus_connection_unexport_action_group");
   begin
      Internal (Get_Object (Self), Export_Id);
   end Unexport_Action_Group;

   -------------------------
   -- Unexport_Menu_Model --
   -------------------------

   procedure Unexport_Menu_Model
      (Self      : not null access Gdbus_Connection_Record;
       Export_Id : Guint)
   is
      procedure Internal (Self : System.Address; Export_Id : Guint);
      pragma Import (C, Internal, "g_dbus_connection_unexport_menu_model");
   begin
      Internal (Get_Object (Self), Export_Id);
   end Unexport_Menu_Model;

   -----------------------
   -- Unregister_Object --
   -----------------------

   function Unregister_Object
      (Self            : not null access Gdbus_Connection_Record;
       Registration_Id : Guint) return Boolean
   is
      function Internal
         (Self            : System.Address;
          Registration_Id : Guint) return Glib.Gboolean;
      pragma Import (C, Internal, "g_dbus_connection_unregister_object");
   begin
      return Internal (Get_Object (Self), Registration_Id) /= 0;
   end Unregister_Object;

   ------------------------
   -- Unregister_Subtree --
   ------------------------

   function Unregister_Subtree
      (Self            : not null access Gdbus_Connection_Record;
       Registration_Id : Guint) return Boolean
   is
      function Internal
         (Self            : System.Address;
          Registration_Id : Guint) return Glib.Gboolean;
      pragma Import (C, Internal, "g_dbus_connection_unregister_subtree");
   begin
      return Internal (Get_Object (Self), Registration_Id) /= 0;
   end Unregister_Subtree;

   ----------------------
   -- From_Object_Free --
   ----------------------

   function From_Object_Free
     (B : not null access GDBus_Interface_VTable) return GDBus_Interface_VTable
   is
      Result : constant GDBus_Interface_VTable := B.all;
   begin
      Glib.g_free (B.all'Address);
      return Result;
   end From_Object_Free;

   ----------------------
   -- From_Object_Free --
   ----------------------

   function From_Object_Free
     (B : not null access GDBus_Subtree_VTable) return GDBus_Subtree_VTable
   is
      Result : constant GDBus_Subtree_VTable := B.all;
   begin
      Glib.g_free (B.all'Address);
      return Result;
   end From_Object_Free;

   function Cb_To_Address is new Ada.Unchecked_Conversion
     (Cb_Gdbus_Connection_Boolean_GError_Void, System.Address);
   function Address_To_Cb is new Ada.Unchecked_Conversion
     (System.Address, Cb_Gdbus_Connection_Boolean_GError_Void);

   function Cb_To_Address is new Ada.Unchecked_Conversion
     (Cb_GObject_Boolean_GError_Void, System.Address);
   function Address_To_Cb is new Ada.Unchecked_Conversion
     (System.Address, Cb_GObject_Boolean_GError_Void);

   procedure Connect
      (Object  : access Gdbus_Connection_Record'Class;
       C_Name  : Glib.Signal_Name;
       Handler : Cb_Gdbus_Connection_Boolean_GError_Void;
       After   : Boolean);

   procedure Connect_Slot
      (Object  : access Gdbus_Connection_Record'Class;
       C_Name  : Glib.Signal_Name;
       Handler : Cb_GObject_Boolean_GError_Void;
       After   : Boolean;
       Slot    : access Glib.Object.GObject_Record'Class := null);

   procedure Marsh_GObject_Boolean_GError_Void
      (Closure         : GClosure;
       Return_Value    : Glib.Values.GValue;
       N_Params        : Glib.Guint;
       Params          : Glib.Values.C_GValues;
       Invocation_Hint : System.Address;
       User_Data       : System.Address);
   pragma Convention (C, Marsh_GObject_Boolean_GError_Void);

   procedure Marsh_Gdbus_Connection_Boolean_GError_Void
      (Closure         : GClosure;
       Return_Value    : Glib.Values.GValue;
       N_Params        : Glib.Guint;
       Params          : Glib.Values.C_GValues;
       Invocation_Hint : System.Address;
       User_Data       : System.Address);
   pragma Convention (C, Marsh_Gdbus_Connection_Boolean_GError_Void);

   -------------
   -- Connect --
   -------------

   procedure Connect
      (Object  : access Gdbus_Connection_Record'Class;
       C_Name  : Glib.Signal_Name;
       Handler : Cb_Gdbus_Connection_Boolean_GError_Void;
       After   : Boolean)
   is
   begin
      Unchecked_Do_Signal_Connect
        (Object      => Object,
         C_Name      => C_Name,
         Marshaller  => Marsh_Gdbus_Connection_Boolean_GError_Void'Access,
         Handler     => Cb_To_Address (Handler),--  Set in the closure
         After       => After);
   end Connect;

   ------------------
   -- Connect_Slot --
   ------------------

   procedure Connect_Slot
      (Object  : access Gdbus_Connection_Record'Class;
       C_Name  : Glib.Signal_Name;
       Handler : Cb_GObject_Boolean_GError_Void;
       After   : Boolean;
       Slot    : access Glib.Object.GObject_Record'Class := null)
   is
   begin
      Unchecked_Do_Signal_Connect
        (Object      => Object,
         C_Name      => C_Name,
         Marshaller  => Marsh_GObject_Boolean_GError_Void'Access,
         Handler     => Cb_To_Address (Handler),--  Set in the closure
         Slot_Object => Slot,
         After       => After);
   end Connect_Slot;

   ---------------------------------------
   -- Marsh_GObject_Boolean_GError_Void --
   ---------------------------------------

   procedure Marsh_GObject_Boolean_GError_Void
      (Closure         : GClosure;
       Return_Value    : Glib.Values.GValue;
       N_Params        : Glib.Guint;
       Params          : Glib.Values.C_GValues;
       Invocation_Hint : System.Address;
       User_Data       : System.Address)
   is
      pragma Unreferenced (Return_Value, N_Params, Invocation_Hint, User_Data);
      H   : constant Cb_GObject_Boolean_GError_Void := Address_To_Cb (Get_Callback (Closure));
      Obj : constant Glib.Object.GObject := Glib.Object.Convert (Get_Data (Closure));
   begin
      H (Obj, Unchecked_To_Boolean (Params, 1), Unchecked_To_GError (Params, 2));
   exception
      when E : others => Process_Exception (E);
   end Marsh_GObject_Boolean_GError_Void;

   ------------------------------------------------
   -- Marsh_Gdbus_Connection_Boolean_GError_Void --
   ------------------------------------------------

   procedure Marsh_Gdbus_Connection_Boolean_GError_Void
      (Closure         : GClosure;
       Return_Value    : Glib.Values.GValue;
       N_Params        : Glib.Guint;
       Params          : Glib.Values.C_GValues;
       Invocation_Hint : System.Address;
       User_Data       : System.Address)
   is
      pragma Unreferenced (Return_Value, N_Params, Invocation_Hint, User_Data);
      H   : constant Cb_Gdbus_Connection_Boolean_GError_Void := Address_To_Cb (Get_Callback (Closure));
      Obj : constant Gdbus_Connection := Gdbus_Connection (Unchecked_To_Object (Params, 0));
   begin
      H (Obj, Unchecked_To_Boolean (Params, 1), Unchecked_To_GError (Params, 2));
   exception
      when E : others => Process_Exception (E);
   end Marsh_Gdbus_Connection_Boolean_GError_Void;

   ---------------
   -- On_Closed --
   ---------------

   procedure On_Closed
      (Self  : not null access Gdbus_Connection_Record;
       Call  : Cb_Gdbus_Connection_Boolean_GError_Void;
       After : Boolean := False)
   is
   begin
      Connect (Self, "closed" & ASCII.NUL, Call, After);
   end On_Closed;

   ---------------
   -- On_Closed --
   ---------------

   procedure On_Closed
      (Self  : not null access Gdbus_Connection_Record;
       Call  : Cb_GObject_Boolean_GError_Void;
       Slot  : not null access Glib.Object.GObject_Record'Class;
       After : Boolean := False)
   is
   begin
      Connect_Slot (Self, "closed" & ASCII.NUL, Call, After, Slot);
   end On_Closed;

end Glib.GDBus_Connection;
