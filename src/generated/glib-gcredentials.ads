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

--  The Glib.GCredentials.Gcredentials type is a reference-counted wrapper for
--  native credentials. This information is typically used for identifying,
--  authenticating and authorizing other processes.
--
--  Some operating systems supports looking up the credentials of the remote
--  peer of a communication endpoint - see e.g. g_socket_get_credentials.
--
--  Some operating systems supports securely sending and receiving credentials
--  over a Unix Domain Socket, see
--  Gunix.Credentials_Message.Gunix_Credentials_Message,
--  g_unix_connection_send_credentials and
--  g_unix_connection_receive_credentials for details.
--
--  On Linux, the native credential type is a `struct ucred` - see the unix(7)
--  man page for details. This corresponds to Glib.GEnums.Linux_Ucred.
--
--  On Apple operating systems (including iOS, tvOS, and macOS), the native
--  credential type is a `struct xucred`. This corresponds to
--  Glib.GEnums.Apple_Xucred.
--
--  On FreeBSD, Debian GNU/kFreeBSD, and GNU/Hurd, the native credential type
--  is a `struct cmsgcred`. This corresponds to Glib.GEnums.Freebsd_Cmsgcred.
--
--  On NetBSD, the native credential type is a `struct unpcbid`. This
--  corresponds to Glib.GEnums.Netbsd_Unpcbid.
--
--  On OpenBSD, the native credential type is a `struct sockpeercred`. This
--  corresponds to Glib.GEnums.Openbsd_Sockpeercred.
--
--  On Solaris (including OpenSolaris and its derivatives), the native
--  credential type is a `ucred_t`. This corresponds to
--  Glib.GEnums.Solaris_Ucred.
--
--  Since GLib 2.72, on Windows, the native credentials may contain the PID of
--  a process. This corresponds to Glib.GEnums.Win32_Pid.

pragma Warnings (Off, "*is already use-visible*");
with Glib.Error;  use Glib.Error;
with Glib.GEnums; use Glib.GEnums;
with Glib.Object; use Glib.Object;
with Glib.Values; use Glib.Values;

package Glib.GCredentials is

   type Gcredentials_Record is new GObject_Record with null record;
   type Gcredentials is access all Gcredentials_Record'Class;

   ------------------
   -- Constructors --
   ------------------

   procedure G_New (Self : out Gcredentials);
   --  Creates a new Glib.GCredentials.Gcredentials object with credentials
   --  matching the the current process.
   --  Since: gtk+ 2.26

   procedure Initialize (Self : not null access Gcredentials_Record'Class);
   --  Creates a new Glib.GCredentials.Gcredentials object with credentials
   --  matching the the current process.
   --  Since: gtk+ 2.26
   --  Initialize does nothing if the object was already created with another
   --  call to Initialize* or G_New.

   function Gcredentials_New return Gcredentials;
   --  Creates a new Glib.GCredentials.Gcredentials object with credentials
   --  matching the the current process.
   --  Since: gtk+ 2.26

   function Get_Type return Glib.GType;
   pragma Import (C, Get_Type, "g_credentials_get_type");

   -------------
   -- Methods --
   -------------

   function Get_Native
      (Self        : not null access Gcredentials_Record;
       Native_Type : Glib.GEnums.GCredentials_Type) return System.Address;
   --  Gets a pointer to native credentials of type Native_Type from
   --  Credentials.
   --  It is a programming error (which will cause a warning to be logged) to
   --  use this method if there is no Glib.GCredentials.Gcredentials support
   --  for the OS or if Native_Type isn't supported by the OS.
   --  Since: gtk+ 2.26
   --  @param Native_Type The type of native credentials to get.
   --  @return The pointer to native credentials or null if there is no
   --  Glib.GCredentials.Gcredentials support for the OS or if Native_Type
   --  isn't supported by the OS. Do not free the returned data, it is owned by
   --  Credentials.

   procedure Set_Native
      (Self        : not null access Gcredentials_Record;
       Native_Type : Glib.GEnums.GCredentials_Type;
       Native      : System.Address);
   --  Copies the native credentials of type Native_Type from Native into
   --  Credentials.
   --  It is a programming error (which will cause a warning to be logged) to
   --  use this method if there is no Glib.GCredentials.Gcredentials support
   --  for the OS or if Native_Type isn't supported by the OS.
   --  Since: gtk+ 2.26
   --  @param Native_Type The type of native credentials to set.
   --  @param Native A pointer to native credentials.

   function Get_Unix_Pid
      (Self  : not null access Gcredentials_Record;
       Error : out Glib.Error.GError) return Gint;
   --  Tries to get the UNIX process identifier from Credentials. This method
   --  is only available on UNIX platforms.
   --  This operation can fail if Glib.GCredentials.Gcredentials is not
   --  supported on the OS or if the native credentials type does not contain
   --  information about the UNIX process ID.
   --  Since: gtk+ 2.36
   --  @param Error the return location for a recoverable error
   --  @return The UNIX process ID, or `-1` if Error is set.

   function Get_Unix_User
      (Self  : not null access Gcredentials_Record;
       Error : out Glib.Error.GError) return Guint;
   --  Tries to get the UNIX user identifier from Credentials. This method is
   --  only available on UNIX platforms.
   --  This operation can fail if Glib.GCredentials.Gcredentials is not
   --  supported on the OS or if the native credentials type does not contain
   --  information about the UNIX user.
   --  Since: gtk+ 2.26
   --  @param Error the return location for a recoverable error
   --  @return The UNIX user identifier or `-1` if Error is set.

   function Set_Unix_User
      (Self  : not null access Gcredentials_Record;
       Uid   : Guint;
       Error : out Glib.Error.GError) return Boolean;
   --  Tries to set the UNIX user identifier on Credentials. This method is
   --  only available on UNIX platforms.
   --  This operation can fail if Glib.GCredentials.Gcredentials is not
   --  supported on the OS or if the native credentials type does not contain
   --  information about the UNIX user. It can also fail if the OS does not
   --  allow the use of "spoofed" credentials.
   --  Since: gtk+ 2.26
   --  @param Uid The UNIX user identifier to set.
   --  @param Error the return location for a recoverable error
   --  @return True if Uid was set, False if error is set.

   function Is_Same_User
      (Self              : not null access Gcredentials_Record;
       Other_Credentials : not null access Gcredentials_Record'Class;
       Error             : out Glib.Error.GError) return Boolean;
   --  Checks if Credentials and Other_Credentials is the same user.
   --  This operation can fail if Glib.GCredentials.Gcredentials is not
   --  supported on the the OS.
   --  Since: gtk+ 2.26
   --  @param Other_Credentials A Glib.GCredentials.Gcredentials.
   --  @param Error the return location for a recoverable error
   --  @return True if Credentials and Other_Credentials has the same user,
   --  False otherwise or if Error is set.

   function To_String
      (Self : not null access Gcredentials_Record) return UTF8_String;
   --  Creates a human-readable textual representation of Credentials that can
   --  be used in logging and debug messages. The format of the returned string
   --  may change in future GLib release.
   --  Since: gtk+ 2.26
   --  @return A string that should be freed with g_free.

   ----------------------
   -- GtkAda additions --
   ----------------------

   function Unchecked_To_Gcredentials
     (Args : Glib.Values.C_GValues; Num : Guint)
   return Glib.GCredentials.Gcredentials;

end Glib.GCredentials;
