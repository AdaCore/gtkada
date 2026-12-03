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

--  The Glib.GDBus_AuthObserver.Gdbus_Auth_Observer type provides a mechanism
--  for participating in how a Glib.GDBus_Server.Gdbus_Server (or a
--  Glib.GDBus_Connection.Gdbus_Connection) authenticates remote peers. Simply
--  instantiate a Glib.GDBus_AuthObserver.Gdbus_Auth_Observer and connect to
--  the signals you are interested in. Note that new signals may be added in
--  the future
--
--  ## Controlling Authentication Mechanisms
--
--  By default, a Glib.GDBus_Server.Gdbus_Server or server-side
--  Glib.GDBus_Connection.Gdbus_Connection will allow any authentication
--  mechanism to be used. If you only want to allow D-Bus connections with the
--  `EXTERNAL` mechanism, which makes use of credentials passing and is the
--  recommended mechanism for modern Unix platforms such as Linux and the BSD
--  family, you would use a signal handler like this:
--
--     static gboolean
--     on_allow_mechanism (GDBusAuthObserver *observer,
--                         const gchar       *mechanism,
--                         gpointer           user_data)
--     {
--       if (g_strcmp0 (mechanism, "EXTERNAL") == 0)
--         {
--           return TRUE;
--         }
--
--       return FALSE;
--     }
--
--
--  ## Controlling Authorization # {auth-observer}
--
--  By default, a Glib.GDBus_Server.Gdbus_Server or server-side
--  Glib.GDBus_Connection.Gdbus_Connection will accept connections from any
--  successfully authenticated user (but not from anonymous connections using
--  the `ANONYMOUS` mechanism). If you only want to allow D-Bus connections
--  from processes owned by the same uid as the server, since GLib 2.68, you
--  should use the
--  Glib.GEnums.G_Dbus_Server_Flags_Authentication_Require_Same_User flag. It's
--  equivalent to the following signal handler:
--
--     static gboolean
--     on_authorize_authenticated_peer (GDBusAuthObserver *observer,
--                                      GIOStream         *stream,
--                                      GCredentials      *credentials,
--                                      gpointer           user_data)
--     {
--       gboolean authorized;
--
--       authorized = FALSE;
--       if (credentials != NULL)
--         {
--           GCredentials *own_credentials;
--           own_credentials = g_credentials_new ();
--           if (g_credentials_is_same_user (credentials, own_credentials, NULL))
--             authorized = TRUE;
--           g_object_unref (own_credentials);
--         }
--
--       return authorized;
--     }

pragma Warnings (Off, "*is already use-visible*");
with Glib.GCredentials; use Glib.GCredentials;
with Glib.IO_Stream;    use Glib.IO_Stream;
with Glib.Object;       use Glib.Object;

package Glib.GDBus_AuthObserver is

   type Gdbus_Auth_Observer_Record is new GObject_Record with null record;
   type Gdbus_Auth_Observer is access all Gdbus_Auth_Observer_Record'Class;

   ------------------
   -- Constructors --
   ------------------

   procedure G_New (Self : out Gdbus_Auth_Observer);
   --  Creates a new Glib.GDBus_AuthObserver.Gdbus_Auth_Observer object.
   --  Since: gtk+ 2.26

   procedure Initialize
      (Self : not null access Gdbus_Auth_Observer_Record'Class);
   --  Creates a new Glib.GDBus_AuthObserver.Gdbus_Auth_Observer object.
   --  Since: gtk+ 2.26
   --  Initialize does nothing if the object was already created with another
   --  call to Initialize* or G_New.

   function Gdbus_Auth_Observer_New return Gdbus_Auth_Observer;
   --  Creates a new Glib.GDBus_AuthObserver.Gdbus_Auth_Observer object.
   --  Since: gtk+ 2.26

   function Get_Type return Glib.GType;
   pragma Import (C, Get_Type, "g_dbus_auth_observer_get_type");

   -------------
   -- Methods --
   -------------

   function Allow_Mechanism
      (Self      : not null access Gdbus_Auth_Observer_Record;
       Mechanism : UTF8_String) return Boolean;
   --  Emits the Glib.GDBus_AuthObserver.Gdbus_Auth_Observer::allow-mechanism
   --  signal on Observer.
   --  Since: gtk+ 2.34
   --  @param Mechanism The name of the mechanism, e.g. `DBUS_COOKIE_SHA1`.
   --  @return True if Mechanism can be used to authenticate the other peer,
   --  False if not.

   function Authorize_Authenticated_Peer
      (Self        : not null access Gdbus_Auth_Observer_Record;
       Stream      : not null access Glib.IO_Stream.Giostream_Record'Class;
       Credentials : access Glib.GCredentials.Gcredentials_Record'Class)
       return Boolean;
   --  Emits the
   --  Glib.GDBus_AuthObserver.Gdbus_Auth_Observer::authorize-authenticated-peer
   --  signal on Observer.
   --  Since: gtk+ 2.26
   --  @param Stream A Glib.IO_Stream.Giostream for the
   --  Glib.GDBus_Connection.Gdbus_Connection.
   --  @param Credentials Credentials received from the peer or null.
   --  @return True if the peer is authorized, False if not.

   -------------
   -- Signals --
   -------------

   type Cb_Gdbus_Auth_Observer_UTF8_String_Boolean is not null access function
     (Self      : access Gdbus_Auth_Observer_Record'Class;
      Mechanism : UTF8_String) return Boolean;

   type Cb_GObject_UTF8_String_Boolean is not null access function
     (Self      : access Glib.Object.GObject_Record'Class;
      Mechanism : UTF8_String) return Boolean;

   Signal_Allow_Mechanism : constant Glib.Signal_Name := "allow-mechanism";
   procedure On_Allow_Mechanism
      (Self  : not null access Gdbus_Auth_Observer_Record;
       Call  : Cb_Gdbus_Auth_Observer_UTF8_String_Boolean;
       After : Boolean := False);
   procedure On_Allow_Mechanism
      (Self  : not null access Gdbus_Auth_Observer_Record;
       Call  : Cb_GObject_UTF8_String_Boolean;
       Slot  : not null access Glib.Object.GObject_Record'Class;
       After : Boolean := False);
   --  Emitted to check if Mechanism is allowed to be used.
   -- 
   --  Callback parameters:
   --    --  @param Mechanism The name of the mechanism, e.g. `DBUS_COOKIE_SHA1`.

   type Cb_Gdbus_Auth_Observer_Giostream_Gcredentials_Boolean is not null access function
     (Self        : access Gdbus_Auth_Observer_Record'Class;
      Stream      : Glib.IO_Stream.Giostream;
      Credentials : Glib.GCredentials.Gcredentials)
   return Boolean;

   type Cb_GObject_Giostream_Gcredentials_Boolean is not null access function
     (Self        : access Glib.Object.GObject_Record'Class;
      Stream      : Glib.IO_Stream.Giostream;
      Credentials : Glib.GCredentials.Gcredentials)
   return Boolean;

   Signal_Authorize_Authenticated_Peer : constant Glib.Signal_Name := "authorize-authenticated-peer";
   procedure On_Authorize_Authenticated_Peer
      (Self  : not null access Gdbus_Auth_Observer_Record;
       Call  : Cb_Gdbus_Auth_Observer_Giostream_Gcredentials_Boolean;
       After : Boolean := False);
   procedure On_Authorize_Authenticated_Peer
      (Self  : not null access Gdbus_Auth_Observer_Record;
       Call  : Cb_GObject_Giostream_Gcredentials_Boolean;
       Slot  : not null access Glib.Object.GObject_Record'Class;
       After : Boolean := False);
   --  Emitted to check if a peer that is successfully authenticated is
   --  authorized.
   -- 
   --  Callback parameters:
   --    --  @param Stream A Glib.IO_Stream.Giostream for the
   --    --  Glib.GDBus_Connection.Gdbus_Connection.
   --    --  @param Credentials Credentials received from the peer or null.

end Glib.GDBus_AuthObserver;
