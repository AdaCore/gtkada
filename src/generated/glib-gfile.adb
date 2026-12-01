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
with Glib.App_Info;            use Glib.App_Info;
with Glib.Error;
with Glib.File_Monitors;       use Glib.File_Monitors;
with Glib.GFile_Enumerators;   use Glib.GFile_Enumerators;
with Glib.GMounts;             use Glib.GMounts;
pragma Warnings(Off);  --  might be unused
with Gtkada.Bindings;          use Gtkada.Bindings;
with Gtkada.Types;             use Gtkada.Types;
pragma Warnings(On);

use type Glib.Error.GError;

package body Glib.GFile is

   function Convert (R : Glib.GFile.Gfile) return System.Address is
   begin
      return System.Address (R);
   end Convert;

   function Convert (R : System.Address) return Glib.GFile.Gfile is
   begin
      return Glib.GFile.Gfile (R);
   end Convert;


   procedure C_G_File_Append_To_Async
      (Self        : Gfile;
       Flags       : GFile_Create_Flags;
       Io_Priority : Glib.Gint;
       Cancellable : System.Address;
       Callback    : System.Address;
       User_Data   : System.Address);
   pragma Import (C, C_G_File_Append_To_Async, "g_file_append_to_async");
   --  Asynchronously opens File for appending.
   --  For more details, see Glib.GFile.Append_To which is the synchronous
   --  version of this call.
   --  When the operation is finished, Callback will be called. You can then
   --  call Glib.GFile.Append_To_Finish to get the result of the operation.
   --  @param Flags a set of Glib.GFile.GFile_Create_Flags
   --  @param Io_Priority the [I/O priority][io-priority] of the request
   --  @param Cancellable optional Glib.Cancellable.Gcancellable object, null
   --  to ignore
   --  @param Callback a Gasync_Ready_Callback to call when the request is
   --  satisfied
   --  @param User_Data the data to pass to callback function

   procedure C_G_File_Create_Async
      (Self        : Gfile;
       Flags       : GFile_Create_Flags;
       Io_Priority : Glib.Gint;
       Cancellable : System.Address;
       Callback    : System.Address;
       User_Data   : System.Address);
   pragma Import (C, C_G_File_Create_Async, "g_file_create_async");
   --  Asynchronously creates a new file and returns an output stream for
   --  writing to it. The file must not already exist.
   --  For more details, see Glib.GFile.Create which is the synchronous
   --  version of this call.
   --  When the operation is finished, Callback will be called. You can then
   --  call Glib.GFile.Create_Finish to get the result of the operation.
   --  @param Flags a set of Glib.GFile.GFile_Create_Flags
   --  @param Io_Priority the [I/O priority][io-priority] of the request
   --  @param Cancellable optional Glib.Cancellable.Gcancellable object, null
   --  to ignore
   --  @param Callback a Gasync_Ready_Callback to call when the request is
   --  satisfied
   --  @param User_Data the data to pass to callback function

   procedure C_G_File_Create_Readwrite_Async
      (Self        : Gfile;
       Flags       : GFile_Create_Flags;
       Io_Priority : Glib.Gint;
       Cancellable : System.Address;
       Callback    : System.Address;
       User_Data   : System.Address);
   pragma Import (C, C_G_File_Create_Readwrite_Async, "g_file_create_readwrite_async");
   --  Asynchronously creates a new file and returns a stream for reading and
   --  writing to it. The file must not already exist.
   --  For more details, see Glib.GFile.Create_Readwrite which is the
   --  synchronous version of this call.
   --  When the operation is finished, Callback will be called. You can then
   --  call Glib.GFile.Create_Readwrite_Finish to get the result of the
   --  operation.
   --  Since: gtk+ 2.22
   --  @param Flags a set of Glib.GFile.GFile_Create_Flags
   --  @param Io_Priority the [I/O priority][io-priority] of the request
   --  @param Cancellable optional Glib.Cancellable.Gcancellable object, null
   --  to ignore
   --  @param Callback a Gasync_Ready_Callback to call when the request is
   --  satisfied
   --  @param User_Data the data to pass to callback function

   procedure C_G_File_Delete_Async
      (Self        : Gfile;
       Io_Priority : Glib.Gint;
       Cancellable : System.Address;
       Callback    : System.Address;
       User_Data   : System.Address);
   pragma Import (C, C_G_File_Delete_Async, "g_file_delete_async");
   --  Asynchronously delete a file. If the File is a directory, it will only
   --  be deleted if it is empty. This has the same semantics as g_unlink.
   --  Since: gtk+ 2.34
   --  @param Io_Priority the [I/O priority][io-priority] of the request
   --  @param Cancellable optional Glib.Cancellable.Gcancellable object, null
   --  to ignore
   --  @param Callback a Gasync_Ready_Callback to call when the request is
   --  satisfied
   --  @param User_Data the data to pass to callback function

   procedure C_G_File_Eject_Mountable_With_Operation
      (Self            : Gfile;
       Flags           : Glib.GEnums.GMount_Unmount_Flags;
       Mount_Operation : System.Address;
       Cancellable     : System.Address;
       Callback        : System.Address;
       User_Data       : System.Address);
   pragma Import (C, C_G_File_Eject_Mountable_With_Operation, "g_file_eject_mountable_with_operation");
   --  Starts an asynchronous eject on a mountable. When this operation has
   --  completed, Callback will be called with User_User data, and the
   --  operation can be finalized with
   --  Glib.GFile.Eject_Mountable_With_Operation_Finish.
   --  If Cancellable is not null, then the operation can be cancelled by
   --  triggering the cancellable object from another thread. If the operation
   --  was cancelled, the error G_IO_ERROR_CANCELLED will be returned.
   --  Since: gtk+ 2.22
   --  @param Flags flags affecting the operation
   --  @param Mount_Operation a Glib.GMountOperations.Gmount_Operation, or
   --  null to avoid user interaction
   --  @param Cancellable optional Glib.Cancellable.Gcancellable object, null
   --  to ignore
   --  @param Callback a Gasync_Ready_Callback to call when the request is
   --  satisfied
   --  @param User_Data the data to pass to callback function

   procedure C_G_File_Enumerate_Children_Async
      (Self        : Gfile;
       Attributes  : Gtkada.Types.Chars_Ptr;
       Flags       : GFile_Query_Info_Flags;
       Io_Priority : Glib.Gint;
       Cancellable : System.Address;
       Callback    : System.Address;
       User_Data   : System.Address);
   pragma Import (C, C_G_File_Enumerate_Children_Async, "g_file_enumerate_children_async");
   --  Asynchronously gets the requested information about the files in a
   --  directory. The result is a Glib.GFile_Enumerators.Gfile_Enumerator
   --  object that will give out Glib.File_Info.Gfile_Info objects for all the
   --  files in the directory.
   --  For more details, see Glib.GFile.Enumerate_Children which is the
   --  synchronous version of this call.
   --  When the operation is finished, Callback will be called. You can then
   --  call Glib.GFile.Enumerate_Children_Finish to get the result of the
   --  operation.
   --  @param Attributes an attribute query string
   --  @param Flags a set of Glib.GFile.GFile_Query_Info_Flags
   --  @param Io_Priority the [I/O priority][io-priority] of the request
   --  @param Cancellable optional Glib.Cancellable.Gcancellable object, null
   --  to ignore
   --  @param Callback a Gasync_Ready_Callback to call when the request is
   --  satisfied
   --  @param User_Data the data to pass to callback function

   procedure C_G_File_Find_Enclosing_Mount_Async
      (Self        : Gfile;
       Io_Priority : Glib.Gint;
       Cancellable : System.Address;
       Callback    : System.Address;
       User_Data   : System.Address);
   pragma Import (C, C_G_File_Find_Enclosing_Mount_Async, "g_file_find_enclosing_mount_async");
   --  Asynchronously gets the mount for the file.
   --  For more details, see Glib.GFile.Find_Enclosing_Mount which is the
   --  synchronous version of this call.
   --  When the operation is finished, Callback will be called. You can then
   --  call Glib.GFile.Find_Enclosing_Mount_Finish to get the result of the
   --  operation.
   --  @param Io_Priority the [I/O priority][io-priority] of the request
   --  @param Cancellable optional Glib.Cancellable.Gcancellable object, null
   --  to ignore
   --  @param Callback a Gasync_Ready_Callback to call when the request is
   --  satisfied
   --  @param User_Data the data to pass to callback function

   procedure C_G_File_Load_Bytes_Async
      (Self        : Gfile;
       Cancellable : System.Address;
       Callback    : System.Address;
       User_Data   : System.Address);
   pragma Import (C, C_G_File_Load_Bytes_Async, "g_file_load_bytes_async");
   --  Asynchronously loads the contents of File as Glib.Bytes.Gbytes.
   --  If File is a resource:// based URI, the resulting bytes will reference
   --  the embedded resource instead of a copy. Otherwise, this is equivalent
   --  to calling g_file_load_contents_async and g_bytes_new_take.
   --  Callback should call Glib.GFile.Load_Bytes_Finish to get the result of
   --  this asynchronous operation.
   --  See Glib.GFile.Load_Bytes for more information.
   --  Since: gtk+ 2.56
   --  @param Cancellable a Glib.Cancellable.Gcancellable or null
   --  @param Callback a Gasync_Ready_Callback to call when the request is
   --  satisfied
   --  @param User_Data the data to pass to callback function

   procedure C_G_File_Make_Directory_Async
      (Self        : Gfile;
       Io_Priority : Glib.Gint;
       Cancellable : System.Address;
       Callback    : System.Address;
       User_Data   : System.Address);
   pragma Import (C, C_G_File_Make_Directory_Async, "g_file_make_directory_async");
   --  Asynchronously creates a directory.
   --  Since: gtk+ 2.38
   --  @param Io_Priority the [I/O priority][io-priority] of the request
   --  @param Cancellable optional Glib.Cancellable.Gcancellable object, null
   --  to ignore
   --  @param Callback a Gasync_Ready_Callback to call when the request is
   --  satisfied
   --  @param User_Data the data to pass to callback function

   procedure C_G_File_Make_Symbolic_Link_Async
      (Self          : Gfile;
       Symlink_Value : Gtkada.Types.Chars_Ptr;
       Io_Priority   : Glib.Gint;
       Cancellable   : System.Address;
       Callback      : System.Address;
       User_Data     : System.Address);
   pragma Import (C, C_G_File_Make_Symbolic_Link_Async, "g_file_make_symbolic_link_async");
   --  Asynchronously creates a symbolic link named File which contains the
   --  string Symlink_Value.
   --  Since: gtk+ 2.74
   --  @param Symlink_Value a string with the path for the target of the new
   --  symlink
   --  @param Io_Priority the [I/O priority][io-priority] of the request
   --  @param Cancellable optional Glib.Cancellable.Gcancellable object, null
   --  to ignore
   --  @param Callback a Gasync_Ready_Callback to call when the request is
   --  satisfied
   --  @param User_Data the data to pass to callback function

   procedure C_G_File_Mount_Enclosing_Volume
      (Self            : Gfile;
       Flags           : Glib.GEnums.GMount_Mount_Flags;
       Mount_Operation : System.Address;
       Cancellable     : System.Address;
       Callback        : System.Address;
       User_Data       : System.Address);
   pragma Import (C, C_G_File_Mount_Enclosing_Volume, "g_file_mount_enclosing_volume");
   --  Starts a Mount_Operation, mounting the volume that contains the file
   --  Location.
   --  When this operation has completed, Callback will be called with
   --  User_User data, and the operation can be finalized with
   --  Glib.GFile.Mount_Enclosing_Volume_Finish.
   --  If Cancellable is not null, then the operation can be cancelled by
   --  triggering the cancellable object from another thread. If the operation
   --  was cancelled, the error G_IO_ERROR_CANCELLED will be returned.
   --  @param Flags flags affecting the operation
   --  @param Mount_Operation a Glib.GMountOperations.Gmount_Operation or null
   --  to avoid user interaction
   --  @param Cancellable optional Glib.Cancellable.Gcancellable object, null
   --  to ignore
   --  @param Callback a Gasync_Ready_Callback to call when the request is
   --  satisfied, or null
   --  @param User_Data the data to pass to callback function

   procedure C_G_File_Mount_Mountable
      (Self            : Gfile;
       Flags           : Glib.GEnums.GMount_Mount_Flags;
       Mount_Operation : System.Address;
       Cancellable     : System.Address;
       Callback        : System.Address;
       User_Data       : System.Address);
   pragma Import (C, C_G_File_Mount_Mountable, "g_file_mount_mountable");
   --  Mounts a file of type G_FILE_TYPE_MOUNTABLE. Using Mount_Operation, you
   --  can request callbacks when, for instance, passwords are needed during
   --  authentication.
   --  If Cancellable is not null, then the operation can be cancelled by
   --  triggering the cancellable object from another thread. If the operation
   --  was cancelled, the error G_IO_ERROR_CANCELLED will be returned.
   --  When the operation is finished, Callback will be called. You can then
   --  call Glib.GFile.Mount_Mountable_Finish to get the result of the
   --  operation.
   --  @param Flags flags affecting the operation
   --  @param Mount_Operation a Glib.GMountOperations.Gmount_Operation, or
   --  null to avoid user interaction
   --  @param Cancellable optional Glib.Cancellable.Gcancellable object, null
   --  to ignore
   --  @param Callback a Gasync_Ready_Callback to call when the request is
   --  satisfied
   --  @param User_Data the data to pass to callback function

   procedure C_G_File_New_Tmp_Async
      (Tmpl        : Gtkada.Types.Chars_Ptr;
       Io_Priority : Glib.Gint;
       Cancellable : System.Address;
       Callback    : System.Address;
       User_Data   : System.Address);
   pragma Import (C, C_G_File_New_Tmp_Async, "g_file_new_tmp_async");
   --  Asynchronously opens a file in the preferred directory for temporary
   --  files (as returned by g_get_tmp_dir) as Glib.GFile.New_Tmp.
   --  Tmpl should be a string in the GLib file name encoding containing a
   --  sequence of six 'X' characters, and containing no directory components.
   --  If it is null, a default template is used.
   --  Since: gtk+ 2.74
   --  @param Tmpl Template for the file name, as in g_file_open_tmp, or null
   --  for a default template
   --  @param Io_Priority the [I/O priority][io-priority] of the request
   --  @param Cancellable optional Glib.Cancellable.Gcancellable object, null
   --  to ignore
   --  @param Callback a Gasync_Ready_Callback to call when the request is
   --  done
   --  @param User_Data data to pass to Callback

   procedure C_G_File_New_Tmp_Dir_Async
      (Tmpl        : Gtkada.Types.Chars_Ptr;
       Io_Priority : Glib.Gint;
       Cancellable : System.Address;
       Callback    : System.Address;
       User_Data   : System.Address);
   pragma Import (C, C_G_File_New_Tmp_Dir_Async, "g_file_new_tmp_dir_async");
   --  Asynchronously creates a directory in the preferred directory for
   --  temporary files (as returned by g_get_tmp_dir) as g_dir_make_tmp.
   --  Tmpl should be a string in the GLib file name encoding containing a
   --  sequence of six 'X' characters, and containing no directory components.
   --  If it is null, a default template is used.
   --  Since: gtk+ 2.74
   --  @param Tmpl Template for the file name, as in g_dir_make_tmp, or null
   --  for a default template
   --  @param Io_Priority the [I/O priority][io-priority] of the request
   --  @param Cancellable optional Glib.Cancellable.Gcancellable object, null
   --  to ignore
   --  @param Callback a Gasync_Ready_Callback to call when the request is
   --  done
   --  @param User_Data data to pass to Callback

   procedure C_G_File_Open_Readwrite_Async
      (Self        : Gfile;
       Io_Priority : Glib.Gint;
       Cancellable : System.Address;
       Callback    : System.Address;
       User_Data   : System.Address);
   pragma Import (C, C_G_File_Open_Readwrite_Async, "g_file_open_readwrite_async");
   --  Asynchronously opens File for reading and writing.
   --  For more details, see Glib.GFile.Open_Readwrite which is the
   --  synchronous version of this call.
   --  When the operation is finished, Callback will be called. You can then
   --  call Glib.GFile.Open_Readwrite_Finish to get the result of the
   --  operation.
   --  Since: gtk+ 2.22
   --  @param Io_Priority the [I/O priority][io-priority] of the request
   --  @param Cancellable optional Glib.Cancellable.Gcancellable object, null
   --  to ignore
   --  @param Callback a Gasync_Ready_Callback to call when the request is
   --  satisfied
   --  @param User_Data the data to pass to callback function

   procedure C_G_File_Poll_Mountable
      (Self        : Gfile;
       Cancellable : System.Address;
       Callback    : System.Address;
       User_Data   : System.Address);
   pragma Import (C, C_G_File_Poll_Mountable, "g_file_poll_mountable");
   --  Polls a file of type Glib.File_Info.G_File_Type_Mountable.
   --  If Cancellable is not null, then the operation can be cancelled by
   --  triggering the cancellable object from another thread. If the operation
   --  was cancelled, the error G_IO_ERROR_CANCELLED will be returned.
   --  When the operation is finished, Callback will be called. You can then
   --  call Glib.GFile.Mount_Mountable_Finish to get the result of the
   --  operation.
   --  Use poll_mountable_finish to get the result of the operation.
   --  Since: gtk+ 2.22
   --  @param Cancellable optional Glib.Cancellable.Gcancellable object, null
   --  to ignore
   --  @param Callback a Gasync_Ready_Callback to call when the request is
   --  satisfied, or null
   --  @param User_Data the data to pass to callback function

   procedure C_G_File_Query_Default_Handler_Async
      (Self        : Gfile;
       Io_Priority : Glib.Gint;
       Cancellable : System.Address;
       Callback    : System.Address;
       User_Data   : System.Address);
   pragma Import (C, C_G_File_Query_Default_Handler_Async, "g_file_query_default_handler_async");
   --  Async version of Glib.GFile.Query_Default_Handler.
   --  Since: gtk+ 2.60
   --  @param Io_Priority the [I/O priority][io-priority] of the request
   --  @param Cancellable optional Glib.Cancellable.Gcancellable object, null
   --  to ignore
   --  @param Callback a Gasync_Ready_Callback to call when the request is
   --  done
   --  @param User_Data data to pass to Callback

   procedure C_G_File_Query_Filesystem_Info_Async
      (Self        : Gfile;
       Attributes  : Gtkada.Types.Chars_Ptr;
       Io_Priority : Glib.Gint;
       Cancellable : System.Address;
       Callback    : System.Address;
       User_Data   : System.Address);
   pragma Import (C, C_G_File_Query_Filesystem_Info_Async, "g_file_query_filesystem_info_async");
   --  Asynchronously gets the requested information about the filesystem that
   --  the specified File is on. The result is a Glib.File_Info.Gfile_Info
   --  object that contains key-value attributes (such as type or size for the
   --  file).
   --  For more details, see Glib.GFile.Query_Filesystem_Info which is the
   --  synchronous version of this call.
   --  When the operation is finished, Callback will be called. You can then
   --  call Glib.GFile.Query_Info_Finish to get the result of the operation.
   --  @param Attributes an attribute query string
   --  @param Io_Priority the [I/O priority][io-priority] of the request
   --  @param Cancellable optional Glib.Cancellable.Gcancellable object, null
   --  to ignore
   --  @param Callback a Gasync_Ready_Callback to call when the request is
   --  satisfied
   --  @param User_Data the data to pass to callback function

   procedure C_G_File_Query_Info_Async
      (Self        : Gfile;
       Attributes  : Gtkada.Types.Chars_Ptr;
       Flags       : GFile_Query_Info_Flags;
       Io_Priority : Glib.Gint;
       Cancellable : System.Address;
       Callback    : System.Address;
       User_Data   : System.Address);
   pragma Import (C, C_G_File_Query_Info_Async, "g_file_query_info_async");
   --  Asynchronously gets the requested information about specified File. The
   --  result is a Glib.File_Info.Gfile_Info object that contains key-value
   --  attributes (such as type or size for the file).
   --  For more details, see Glib.GFile.Query_Info which is the synchronous
   --  version of this call.
   --  When the operation is finished, Callback will be called. You can then
   --  call Glib.GFile.Query_Info_Finish to get the result of the operation.
   --  @param Attributes an attribute query string
   --  @param Flags a set of Glib.GFile.GFile_Query_Info_Flags
   --  @param Io_Priority the [I/O priority][io-priority] of the request
   --  @param Cancellable optional Glib.Cancellable.Gcancellable object, null
   --  to ignore
   --  @param Callback a Gasync_Ready_Callback to call when the request is
   --  satisfied
   --  @param User_Data the data to pass to callback function

   procedure C_G_File_Read_Async
      (Self        : Gfile;
       Io_Priority : Glib.Gint;
       Cancellable : System.Address;
       Callback    : System.Address;
       User_Data   : System.Address);
   pragma Import (C, C_G_File_Read_Async, "g_file_read_async");
   --  Asynchronously opens File for reading.
   --  For more details, see Glib.GFile.Read which is the synchronous version
   --  of this call.
   --  When the operation is finished, Callback will be called. You can then
   --  call Glib.GFile.Read_Finish to get the result of the operation.
   --  @param Io_Priority the [I/O priority][io-priority] of the request
   --  @param Cancellable optional Glib.Cancellable.Gcancellable object, null
   --  to ignore
   --  @param Callback a Gasync_Ready_Callback to call when the request is
   --  satisfied
   --  @param User_Data the data to pass to callback function

   procedure C_G_File_Replace_Async
      (Self        : Gfile;
       Etag        : Gtkada.Types.Chars_Ptr;
       Make_Backup : Glib.Gboolean;
       Flags       : GFile_Create_Flags;
       Io_Priority : Glib.Gint;
       Cancellable : System.Address;
       Callback    : System.Address;
       User_Data   : System.Address);
   pragma Import (C, C_G_File_Replace_Async, "g_file_replace_async");
   --  Asynchronously overwrites the file, replacing the contents, possibly
   --  creating a backup copy of the file first.
   --  For more details, see Glib.GFile.Replace which is the synchronous
   --  version of this call.
   --  When the operation is finished, Callback will be called. You can then
   --  call Glib.GFile.Replace_Finish to get the result of the operation.
   --  @param Etag an [entity tag][gfile-etag] for the current
   --  Glib.GFile.Gfile, or null to ignore
   --  @param Make_Backup True if a backup should be created
   --  @param Flags a set of Glib.GFile.GFile_Create_Flags
   --  @param Io_Priority the [I/O priority][io-priority] of the request
   --  @param Cancellable optional Glib.Cancellable.Gcancellable object, null
   --  to ignore
   --  @param Callback a Gasync_Ready_Callback to call when the request is
   --  satisfied
   --  @param User_Data the data to pass to callback function

   procedure C_G_File_Replace_Contents_Async
      (Self        : Gfile;
       Contents    : System.Address;
       Length      : Gsize;
       Etag        : Gtkada.Types.Chars_Ptr;
       Make_Backup : Glib.Gboolean;
       Flags       : GFile_Create_Flags;
       Cancellable : System.Address;
       Callback    : System.Address;
       User_Data   : System.Address);
   pragma Import (C, C_G_File_Replace_Contents_Async, "g_file_replace_contents_async");
   --  Starts an asynchronous replacement of File with the given Contents of
   --  Length bytes. Etag will replace the document's current entity tag.
   --  When this operation has completed, Callback will be called with
   --  User_User data, and the operation can be finalized with
   --  Glib.GFile.Replace_Contents_Finish.
   --  If Cancellable is not null, then the operation can be cancelled by
   --  triggering the cancellable object from another thread. If the operation
   --  was cancelled, the error G_IO_ERROR_CANCELLED will be returned.
   --  If Make_Backup is True, this function will attempt to make a backup of
   --  File.
   --  Note that no copy of Contents will be made, so it must stay valid until
   --  Callback is called. See Glib.GFile.Replace_Contents_Bytes_Async for a
   --  Glib.Bytes.Gbytes version that will automatically hold a reference to
   --  the contents (without copying) for the duration of the call.
   --  @param Contents string of contents to replace the file with
   --  @param Etag a new [entity tag][gfile-etag] for the File, or null
   --  @param Make_Backup True if a backup should be created
   --  @param Flags a set of Glib.GFile.GFile_Create_Flags
   --  @param Cancellable optional Glib.Cancellable.Gcancellable object, null
   --  to ignore
   --  @param Callback a Gasync_Ready_Callback to call when the request is
   --  satisfied
   --  @param User_Data the data to pass to callback function

   procedure C_G_File_Replace_Contents_Bytes_Async
      (Self        : Gfile;
       Contents    : System.Address;
       Etag        : Gtkada.Types.Chars_Ptr;
       Make_Backup : Glib.Gboolean;
       Flags       : GFile_Create_Flags;
       Cancellable : System.Address;
       Callback    : System.Address;
       User_Data   : System.Address);
   pragma Import (C, C_G_File_Replace_Contents_Bytes_Async, "g_file_replace_contents_bytes_async");
   --  Same as Glib.GFile.Replace_Contents_Async but takes a Glib.Bytes.Gbytes
   --  input instead. This function will keep a ref on Contents until the
   --  operation is done. Unlike Glib.GFile.Replace_Contents_Async this allows
   --  forgetting about the content without waiting for the callback.
   --  When this operation has completed, Callback will be called with
   --  User_User data, and the operation can be finalized with
   --  Glib.GFile.Replace_Contents_Finish.
   --  Since: gtk+ 2.40
   --  @param Contents a Glib.Bytes.Gbytes
   --  @param Etag a new [entity tag][gfile-etag] for the File, or null
   --  @param Make_Backup True if a backup should be created
   --  @param Flags a set of Glib.GFile.GFile_Create_Flags
   --  @param Cancellable optional Glib.Cancellable.Gcancellable object, null
   --  to ignore
   --  @param Callback a Gasync_Ready_Callback to call when the request is
   --  satisfied
   --  @param User_Data the data to pass to callback function

   procedure C_G_File_Replace_Readwrite_Async
      (Self        : Gfile;
       Etag        : Gtkada.Types.Chars_Ptr;
       Make_Backup : Glib.Gboolean;
       Flags       : GFile_Create_Flags;
       Io_Priority : Glib.Gint;
       Cancellable : System.Address;
       Callback    : System.Address;
       User_Data   : System.Address);
   pragma Import (C, C_G_File_Replace_Readwrite_Async, "g_file_replace_readwrite_async");
   --  Asynchronously overwrites the file in read-write mode, replacing the
   --  contents, possibly creating a backup copy of the file first.
   --  For more details, see Glib.GFile.Replace_Readwrite which is the
   --  synchronous version of this call.
   --  When the operation is finished, Callback will be called. You can then
   --  call Glib.GFile.Replace_Readwrite_Finish to get the result of the
   --  operation.
   --  Since: gtk+ 2.22
   --  @param Etag an [entity tag][gfile-etag] for the current
   --  Glib.GFile.Gfile, or null to ignore
   --  @param Make_Backup True if a backup should be created
   --  @param Flags a set of Glib.GFile.GFile_Create_Flags
   --  @param Io_Priority the [I/O priority][io-priority] of the request
   --  @param Cancellable optional Glib.Cancellable.Gcancellable object, null
   --  to ignore
   --  @param Callback a Gasync_Ready_Callback to call when the request is
   --  satisfied
   --  @param User_Data the data to pass to callback function

   procedure C_G_File_Set_Attributes_Async
      (Self        : Gfile;
       Info        : System.Address;
       Flags       : GFile_Query_Info_Flags;
       Io_Priority : Glib.Gint;
       Cancellable : System.Address;
       Callback    : System.Address;
       User_Data   : System.Address);
   pragma Import (C, C_G_File_Set_Attributes_Async, "g_file_set_attributes_async");
   --  Asynchronously sets the attributes of File with Info.
   --  For more details, see Glib.GFile.Set_Attributes_From_Info, which is the
   --  synchronous version of this call.
   --  When the operation is finished, Callback will be called. You can then
   --  call Glib.GFile.Set_Attributes_Finish to get the result of the
   --  operation.
   --  @param Info a Glib.File_Info.Gfile_Info
   --  @param Flags a Glib.GFile.GFile_Query_Info_Flags
   --  @param Io_Priority the [I/O priority][io-priority] of the request
   --  @param Cancellable optional Glib.Cancellable.Gcancellable object, null
   --  to ignore
   --  @param Callback a Gasync_Ready_Callback to call when the request is
   --  satisfied
   --  @param User_Data the data to pass to callback function

   procedure C_G_File_Set_Display_Name_Async
      (Self         : Gfile;
       Display_Name : Gtkada.Types.Chars_Ptr;
       Io_Priority  : Glib.Gint;
       Cancellable  : System.Address;
       Callback     : System.Address;
       User_Data    : System.Address);
   pragma Import (C, C_G_File_Set_Display_Name_Async, "g_file_set_display_name_async");
   --  Asynchronously sets the display name for a given Glib.GFile.Gfile.
   --  For more details, see Glib.GFile.Set_Display_Name which is the
   --  synchronous version of this call.
   --  When the operation is finished, Callback will be called. You can then
   --  call Glib.GFile.Set_Display_Name_Finish to get the result of the
   --  operation.
   --  @param Display_Name a string
   --  @param Io_Priority the [I/O priority][io-priority] of the request
   --  @param Cancellable optional Glib.Cancellable.Gcancellable object, null
   --  to ignore
   --  @param Callback a Gasync_Ready_Callback to call when the request is
   --  satisfied
   --  @param User_Data the data to pass to callback function

   procedure C_G_File_Start_Mountable
      (Self            : Gfile;
       Flags           : Glib.GEnums.GDrive_Start_Flags;
       Start_Operation : System.Address;
       Cancellable     : System.Address;
       Callback        : System.Address;
       User_Data       : System.Address);
   pragma Import (C, C_G_File_Start_Mountable, "g_file_start_mountable");
   --  Starts a file of type Glib.File_Info.G_File_Type_Mountable. Using
   --  Start_Operation, you can request callbacks when, for instance, passwords
   --  are needed during authentication.
   --  If Cancellable is not null, then the operation can be cancelled by
   --  triggering the cancellable object from another thread. If the operation
   --  was cancelled, the error G_IO_ERROR_CANCELLED will be returned.
   --  When the operation is finished, Callback will be called. You can then
   --  call Glib.GFile.Mount_Mountable_Finish to get the result of the
   --  operation.
   --  Use start_mountable_finish to get the result of the operation.
   --  Since: gtk+ 2.22
   --  @param Flags flags affecting the operation
   --  @param Start_Operation a Glib.GMountOperations.Gmount_Operation, or
   --  null to avoid user interaction
   --  @param Cancellable optional Glib.Cancellable.Gcancellable object, null
   --  to ignore
   --  @param Callback a Gasync_Ready_Callback to call when the request is
   --  satisfied, or null
   --  @param User_Data the data to pass to callback function

   procedure C_G_File_Stop_Mountable
      (Self            : Gfile;
       Flags           : Glib.GEnums.GMount_Unmount_Flags;
       Mount_Operation : System.Address;
       Cancellable     : System.Address;
       Callback        : System.Address;
       User_Data       : System.Address);
   pragma Import (C, C_G_File_Stop_Mountable, "g_file_stop_mountable");
   --  Stops a file of type Glib.File_Info.G_File_Type_Mountable.
   --  If Cancellable is not null, then the operation can be cancelled by
   --  triggering the cancellable object from another thread. If the operation
   --  was cancelled, the error G_IO_ERROR_CANCELLED will be returned.
   --  When the operation is finished, Callback will be called. You can then
   --  call Glib.GFile.Stop_Mountable_Finish to get the result of the
   --  operation.
   --  Since: gtk+ 2.22
   --  @param Flags flags affecting the operation
   --  @param Mount_Operation a Glib.GMountOperations.Gmount_Operation, or
   --  null to avoid user interaction.
   --  @param Cancellable optional Glib.Cancellable.Gcancellable object, null
   --  to ignore
   --  @param Callback a Gasync_Ready_Callback to call when the request is
   --  satisfied, or null
   --  @param User_Data the data to pass to callback function

   procedure C_G_File_Trash_Async
      (Self        : Gfile;
       Io_Priority : Glib.Gint;
       Cancellable : System.Address;
       Callback    : System.Address;
       User_Data   : System.Address);
   pragma Import (C, C_G_File_Trash_Async, "g_file_trash_async");
   --  Asynchronously sends File to the Trash location, if possible.
   --  Since: gtk+ 2.38
   --  @param Io_Priority the [I/O priority][io-priority] of the request
   --  @param Cancellable optional Glib.Cancellable.Gcancellable object, null
   --  to ignore
   --  @param Callback a Gasync_Ready_Callback to call when the request is
   --  satisfied
   --  @param User_Data the data to pass to callback function

   procedure C_G_File_Unmount_Mountable_With_Operation
      (Self            : Gfile;
       Flags           : Glib.GEnums.GMount_Unmount_Flags;
       Mount_Operation : System.Address;
       Cancellable     : System.Address;
       Callback        : System.Address;
       User_Data       : System.Address);
   pragma Import (C, C_G_File_Unmount_Mountable_With_Operation, "g_file_unmount_mountable_with_operation");
   --  Unmounts a file of type Glib.File_Info.G_File_Type_Mountable.
   --  If Cancellable is not null, then the operation can be cancelled by
   --  triggering the cancellable object from another thread. If the operation
   --  was cancelled, the error G_IO_ERROR_CANCELLED will be returned.
   --  When the operation is finished, Callback will be called. You can then
   --  call g_file_unmount_mountable_finish to get the result of the operation.
   --  Use unmount_mountable_with_operation_finish to get the result of the
   --  operation.
   --  Since: gtk+ 2.22
   --  @param Flags flags affecting the operation
   --  @param Mount_Operation a Glib.GMountOperations.Gmount_Operation, or
   --  null to avoid user interaction
   --  @param Cancellable optional Glib.Cancellable.Gcancellable object, null
   --  to ignore
   --  @param Callback a Gasync_Ready_Callback to call when the request is
   --  satisfied
   --  @param User_Data the data to pass to callback function

   function To_Gasync_Ready_Callback is new Ada.Unchecked_Conversion
     (System.Address, Gasync_Ready_Callback);

   function To_Address is new Ada.Unchecked_Conversion
     (Gasync_Ready_Callback, System.Address);

   procedure Internal_Gasync_Ready_Callback
      (Source_Object : System.Address;
       Res           : Glib.G_Async_Result;
       Data          : System.Address);
   pragma Convention (C, Internal_Gasync_Ready_Callback);
   --  @param Source_Object the object the asynchronous operation was started
   --  with.
   --  @param Res a Glib.G_Async_Result.
   --  @param Data user data passed to the callback.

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

   ---------------
   -- Append_To --
   ---------------

   function Append_To
      (Self        : Gfile;
       Flags       : GFile_Create_Flags;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError)
       return Glib.File_Output_Stream.Gfile_Output_Stream
   is
      function Internal
         (Self        : Gfile;
          Flags       : GFile_Create_Flags;
          Cancellable : System.Address;
          Acc_Error   : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_file_append_to");
      Acc_Error                : aliased Glib.Error.GError;
      Return_Obj               : Glib.File_Output_Stream.Gfile_Output_Stream;
      Stub_Gfile_Output_Stream : Glib.File_Output_Stream.Gfile_Output_Stream_Record;
      Tmp_Return               : System.Address;
   begin
      Tmp_Return := Internal (Self, Flags, Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
      Error := Acc_Error;
      if Error = null then
         Return_Obj := Glib.File_Output_Stream.Gfile_Output_Stream (Get_User_Data (Tmp_Return, Stub_Gfile_Output_Stream));
      end if;
      return Return_Obj;
   end Append_To;

   ---------------------
   -- Append_To_Async --
   ---------------------

   procedure Append_To_Async
      (Self        : Gfile;
       Flags       : GFile_Create_Flags;
       Io_Priority : Glib.Gint;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback    : Gasync_Ready_Callback)
   is
   begin
      if Callback = null then
         C_G_File_Append_To_Async (Self, Flags, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
      else
         C_G_File_Append_To_Async (Self, Flags, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
      end if;
   end Append_To_Async;

   ----------------------
   -- Append_To_Finish --
   ----------------------

   function Append_To_Finish
      (Self  : Gfile;
       Res   : Glib.G_Async_Result;
       Error : out Glib.Error.GError)
       return Glib.File_Output_Stream.Gfile_Output_Stream
   is
      function Internal
         (Self      : Gfile;
          Res       : Glib.G_Async_Result;
          Acc_Error : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_file_append_to_finish");
      Acc_Error                : aliased Glib.Error.GError;
      Return_Obj               : Glib.File_Output_Stream.Gfile_Output_Stream;
      Stub_Gfile_Output_Stream : Glib.File_Output_Stream.Gfile_Output_Stream_Record;
      Tmp_Return               : System.Address;
   begin
      Tmp_Return := Internal (Self, Res, Acc_Error'Access);
      Error := Acc_Error;
      if Error = null then
         Return_Obj := Glib.File_Output_Stream.Gfile_Output_Stream (Get_User_Data (Tmp_Return, Stub_Gfile_Output_Stream));
      end if;
      return Return_Obj;
   end Append_To_Finish;

   -----------------------------------
   -- Build_Attribute_List_For_Copy --
   -----------------------------------

   function Build_Attribute_List_For_Copy
      (Self        : Gfile;
       Flags       : GFile_Copy_Flags;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError) return UTF8_String
   is
      function Internal
         (Self        : Gfile;
          Flags       : GFile_Copy_Flags;
          Cancellable : System.Address;
          Acc_Error   : access Glib.Error.GError)
          return Gtkada.Types.Chars_Ptr;
      pragma Import (C, Internal, "g_file_build_attribute_list_for_copy");
      Acc_Error  : aliased Glib.Error.GError;
      Tmp_Return : Gtkada.Types.Chars_Ptr;
   begin
      Tmp_Return := Internal (Self, Flags, Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
      Error := Acc_Error;
      if Error = null then
         return Gtkada.Bindings.Value_And_Free (Tmp_Return);
      else
         Free (Tmp_Return);
         return "";
      end if;
   end Build_Attribute_List_For_Copy;

   ------------------------------
   -- Copy_Async_With_Closures --
   ------------------------------

   procedure Copy_Async_With_Closures
      (Self                      : Gfile;
       Destination               : Gfile;
       Flags                     : GFile_Copy_Flags;
       Io_Priority               : Glib.Gint;
       Cancellable               : access Glib.Cancellable.Gcancellable_Record'Class;
       Progress_Callback_Closure : System.Address;
       Ready_Callback_Closure    : System.Address)
   is
      procedure Internal
         (Self                      : Gfile;
          Destination               : Gfile;
          Flags                     : GFile_Copy_Flags;
          Io_Priority               : Glib.Gint;
          Cancellable               : System.Address;
          Progress_Callback_Closure : System.Address;
          Ready_Callback_Closure    : System.Address);
      pragma Import (C, Internal, "g_file_copy_async_with_closures");
   begin
      Internal (Self, Destination, Flags, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), Progress_Callback_Closure, Ready_Callback_Closure);
   end Copy_Async_With_Closures;

   ---------------------
   -- Copy_Attributes --
   ---------------------

   function Copy_Attributes
      (Self        : Gfile;
       Destination : Gfile;
       Flags       : GFile_Copy_Flags;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError) return Boolean
   is
      function Internal
         (Self        : Gfile;
          Destination : Gfile;
          Flags       : GFile_Copy_Flags;
          Cancellable : System.Address;
          Acc_Error   : access Glib.Error.GError) return Glib.Gboolean;
      pragma Import (C, Internal, "g_file_copy_attributes");
      Acc_Error  : aliased Glib.Error.GError;
      Tmp_Return : Glib.Gboolean;
   begin
      Tmp_Return := Internal (Self, Destination, Flags, Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
      Error := Acc_Error;
      return Tmp_Return /= 0;
   end Copy_Attributes;

   ------------
   -- Create --
   ------------

   function Create
      (Self        : Gfile;
       Flags       : GFile_Create_Flags;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError)
       return Glib.File_Output_Stream.Gfile_Output_Stream
   is
      function Internal
         (Self        : Gfile;
          Flags       : GFile_Create_Flags;
          Cancellable : System.Address;
          Acc_Error   : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_file_create");
      Acc_Error                : aliased Glib.Error.GError;
      Return_Obj               : Glib.File_Output_Stream.Gfile_Output_Stream;
      Stub_Gfile_Output_Stream : Glib.File_Output_Stream.Gfile_Output_Stream_Record;
      Tmp_Return               : System.Address;
   begin
      Tmp_Return := Internal (Self, Flags, Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
      Error := Acc_Error;
      if Error = null then
         Return_Obj := Glib.File_Output_Stream.Gfile_Output_Stream (Get_User_Data (Tmp_Return, Stub_Gfile_Output_Stream));
      end if;
      return Return_Obj;
   end Create;

   ------------------
   -- Create_Async --
   ------------------

   procedure Create_Async
      (Self        : Gfile;
       Flags       : GFile_Create_Flags;
       Io_Priority : Glib.Gint;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback    : Gasync_Ready_Callback)
   is
   begin
      if Callback = null then
         C_G_File_Create_Async (Self, Flags, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
      else
         C_G_File_Create_Async (Self, Flags, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
      end if;
   end Create_Async;

   -------------------
   -- Create_Finish --
   -------------------

   function Create_Finish
      (Self  : Gfile;
       Res   : Glib.G_Async_Result;
       Error : out Glib.Error.GError)
       return Glib.File_Output_Stream.Gfile_Output_Stream
   is
      function Internal
         (Self      : Gfile;
          Res       : Glib.G_Async_Result;
          Acc_Error : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_file_create_finish");
      Acc_Error                : aliased Glib.Error.GError;
      Return_Obj               : Glib.File_Output_Stream.Gfile_Output_Stream;
      Stub_Gfile_Output_Stream : Glib.File_Output_Stream.Gfile_Output_Stream_Record;
      Tmp_Return               : System.Address;
   begin
      Tmp_Return := Internal (Self, Res, Acc_Error'Access);
      Error := Acc_Error;
      if Error = null then
         Return_Obj := Glib.File_Output_Stream.Gfile_Output_Stream (Get_User_Data (Tmp_Return, Stub_Gfile_Output_Stream));
      end if;
      return Return_Obj;
   end Create_Finish;

   ----------------------
   -- Create_Readwrite --
   ----------------------

   function Create_Readwrite
      (Self        : Gfile;
       Flags       : GFile_Create_Flags;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError)
       return Glib.File_IO_Stream.Gfile_Iostream
   is
      function Internal
         (Self        : Gfile;
          Flags       : GFile_Create_Flags;
          Cancellable : System.Address;
          Acc_Error   : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_file_create_readwrite");
      Acc_Error           : aliased Glib.Error.GError;
      Return_Obj          : Glib.File_IO_Stream.Gfile_Iostream;
      Stub_Gfile_Iostream : Glib.File_IO_Stream.Gfile_Iostream_Record;
      Tmp_Return          : System.Address;
   begin
      Tmp_Return := Internal (Self, Flags, Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
      Error := Acc_Error;
      if Error = null then
         Return_Obj := Glib.File_IO_Stream.Gfile_Iostream (Get_User_Data (Tmp_Return, Stub_Gfile_Iostream));
      end if;
      return Return_Obj;
   end Create_Readwrite;

   ----------------------------
   -- Create_Readwrite_Async --
   ----------------------------

   procedure Create_Readwrite_Async
      (Self        : Gfile;
       Flags       : GFile_Create_Flags;
       Io_Priority : Glib.Gint;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback    : Gasync_Ready_Callback)
   is
   begin
      if Callback = null then
         C_G_File_Create_Readwrite_Async (Self, Flags, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
      else
         C_G_File_Create_Readwrite_Async (Self, Flags, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
      end if;
   end Create_Readwrite_Async;

   -----------------------------
   -- Create_Readwrite_Finish --
   -----------------------------

   function Create_Readwrite_Finish
      (Self  : Gfile;
       Res   : Glib.G_Async_Result;
       Error : out Glib.Error.GError)
       return Glib.File_IO_Stream.Gfile_Iostream
   is
      function Internal
         (Self      : Gfile;
          Res       : Glib.G_Async_Result;
          Acc_Error : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_file_create_readwrite_finish");
      Acc_Error           : aliased Glib.Error.GError;
      Return_Obj          : Glib.File_IO_Stream.Gfile_Iostream;
      Stub_Gfile_Iostream : Glib.File_IO_Stream.Gfile_Iostream_Record;
      Tmp_Return          : System.Address;
   begin
      Tmp_Return := Internal (Self, Res, Acc_Error'Access);
      Error := Acc_Error;
      if Error = null then
         Return_Obj := Glib.File_IO_Stream.Gfile_Iostream (Get_User_Data (Tmp_Return, Stub_Gfile_Iostream));
      end if;
      return Return_Obj;
   end Create_Readwrite_Finish;

   ------------
   -- Delete --
   ------------

   function Delete
      (Self        : Gfile;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError) return Boolean
   is
      function Internal
         (Self        : Gfile;
          Cancellable : System.Address;
          Acc_Error   : access Glib.Error.GError) return Glib.Gboolean;
      pragma Import (C, Internal, "g_file_delete");
      Acc_Error  : aliased Glib.Error.GError;
      Tmp_Return : Glib.Gboolean;
   begin
      Tmp_Return := Internal (Self, Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
      Error := Acc_Error;
      return Tmp_Return /= 0;
   end Delete;

   ------------------
   -- Delete_Async --
   ------------------

   procedure Delete_Async
      (Self        : Gfile;
       Io_Priority : Glib.Gint;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback    : Gasync_Ready_Callback)
   is
   begin
      if Callback = null then
         C_G_File_Delete_Async (Self, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
      else
         C_G_File_Delete_Async (Self, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
      end if;
   end Delete_Async;

   -------------------
   -- Delete_Finish --
   -------------------

   function Delete_Finish
      (Self   : Gfile;
       Result : Glib.G_Async_Result;
       Error  : out Glib.Error.GError) return Boolean
   is
      function Internal
         (Self      : Gfile;
          Result    : Glib.G_Async_Result;
          Acc_Error : access Glib.Error.GError) return Glib.Gboolean;
      pragma Import (C, Internal, "g_file_delete_finish");
      Acc_Error  : aliased Glib.Error.GError;
      Tmp_Return : Glib.Gboolean;
   begin
      Tmp_Return := Internal (Self, Result, Acc_Error'Access);
      Error := Acc_Error;
      return Tmp_Return /= 0;
   end Delete_Finish;

   ------------------------------------
   -- Eject_Mountable_With_Operation --
   ------------------------------------

   procedure Eject_Mountable_With_Operation
      (Self            : Gfile;
       Flags           : Glib.GEnums.GMount_Unmount_Flags;
       Mount_Operation : access Glib.GMountOperations.Gmount_Operation_Record'Class;
       Cancellable     : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback        : Gasync_Ready_Callback)
   is
   begin
      if Callback = null then
         C_G_File_Eject_Mountable_With_Operation (Self, Flags, Get_Object_Or_Null (GObject (Mount_Operation)), Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
      else
         C_G_File_Eject_Mountable_With_Operation (Self, Flags, Get_Object_Or_Null (GObject (Mount_Operation)), Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
      end if;
   end Eject_Mountable_With_Operation;

   -------------------------------------------
   -- Eject_Mountable_With_Operation_Finish --
   -------------------------------------------

   function Eject_Mountable_With_Operation_Finish
      (Self   : Gfile;
       Result : Glib.G_Async_Result;
       Error  : out Glib.Error.GError) return Boolean
   is
      function Internal
         (Self      : Gfile;
          Result    : Glib.G_Async_Result;
          Acc_Error : access Glib.Error.GError) return Glib.Gboolean;
      pragma Import (C, Internal, "g_file_eject_mountable_with_operation_finish");
      Acc_Error  : aliased Glib.Error.GError;
      Tmp_Return : Glib.Gboolean;
   begin
      Tmp_Return := Internal (Self, Result, Acc_Error'Access);
      Error := Acc_Error;
      return Tmp_Return /= 0;
   end Eject_Mountable_With_Operation_Finish;

   ------------------------
   -- Enumerate_Children --
   ------------------------

   function Enumerate_Children
      (Self        : Gfile;
       Attributes  : UTF8_String;
       Flags       : GFile_Query_Info_Flags;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError)
       return Glib.GFile_Enumerators.Gfile_Enumerator
   is
      function Internal
         (Self        : Gfile;
          Attributes  : Gtkada.Types.Chars_Ptr;
          Flags       : GFile_Query_Info_Flags;
          Cancellable : System.Address;
          Acc_Error   : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_file_enumerate_children");
      Acc_Error             : aliased Glib.Error.GError;
      Return_Obj            : Glib.GFile_Enumerators.Gfile_Enumerator;
      Tmp_Attributes        : Gtkada.Types.Chars_Ptr := New_String (Attributes);
      Stub_Gfile_Enumerator : Glib.GFile_Enumerators.Gfile_Enumerator_Record;
      Tmp_Return            : System.Address;
   begin
      Tmp_Return := Internal (Self, Tmp_Attributes, Flags, Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
      Error := Acc_Error;
      Free (Tmp_Attributes);
      if Error = null then
         Return_Obj := Glib.GFile_Enumerators.Gfile_Enumerator (Get_User_Data (Tmp_Return, Stub_Gfile_Enumerator));
      end if;
      return Return_Obj;
   end Enumerate_Children;

   ------------------------------
   -- Enumerate_Children_Async --
   ------------------------------

   procedure Enumerate_Children_Async
      (Self        : Gfile;
       Attributes  : UTF8_String;
       Flags       : GFile_Query_Info_Flags;
       Io_Priority : Glib.Gint;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback    : Gasync_Ready_Callback)
   is
      Tmp_Attributes : Gtkada.Types.Chars_Ptr := New_String (Attributes);
   begin
      if Callback = null then
         C_G_File_Enumerate_Children_Async (Self, Tmp_Attributes, Flags, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
         Free (Tmp_Attributes);
      else
         C_G_File_Enumerate_Children_Async (Self, Tmp_Attributes, Flags, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
         Free (Tmp_Attributes);
      end if;
   end Enumerate_Children_Async;

   -------------------------------
   -- Enumerate_Children_Finish --
   -------------------------------

   function Enumerate_Children_Finish
      (Self  : Gfile;
       Res   : Glib.G_Async_Result;
       Error : out Glib.Error.GError)
       return Glib.GFile_Enumerators.Gfile_Enumerator
   is
      function Internal
         (Self      : Gfile;
          Res       : Glib.G_Async_Result;
          Acc_Error : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_file_enumerate_children_finish");
      Acc_Error             : aliased Glib.Error.GError;
      Return_Obj            : Glib.GFile_Enumerators.Gfile_Enumerator;
      Stub_Gfile_Enumerator : Glib.GFile_Enumerators.Gfile_Enumerator_Record;
      Tmp_Return            : System.Address;
   begin
      Tmp_Return := Internal (Self, Res, Acc_Error'Access);
      Error := Acc_Error;
      if Error = null then
         Return_Obj := Glib.GFile_Enumerators.Gfile_Enumerator (Get_User_Data (Tmp_Return, Stub_Gfile_Enumerator));
      end if;
      return Return_Obj;
   end Enumerate_Children_Finish;

   -----------
   -- Equal --
   -----------

   function Equal (Self : Gfile; File2 : Gfile) return Boolean is
      function Internal (Self : Gfile; File2 : Gfile) return Glib.Gboolean;
      pragma Import (C, Internal, "g_file_equal");
   begin
      return Internal (Self, File2) /= 0;
   end Equal;

   --------------------------
   -- Find_Enclosing_Mount --
   --------------------------

   function Find_Enclosing_Mount
      (Self        : Gfile;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError) return Glib.GMounts.Gmount
   is
      function Internal
         (Self        : Gfile;
          Cancellable : System.Address;
          Acc_Error   : access Glib.Error.GError) return Glib.GMounts.Gmount;
      pragma Import (C, Internal, "g_file_find_enclosing_mount");
      Acc_Error  : aliased Glib.Error.GError;
      Tmp_Return : Glib.GMounts.Gmount;
   begin
      Tmp_Return := Internal (Self, Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
      Error := Acc_Error;
      return
        (if Error = null
         then Tmp_Return
         else Null_Gmount);
   end Find_Enclosing_Mount;

   --------------------------------
   -- Find_Enclosing_Mount_Async --
   --------------------------------

   procedure Find_Enclosing_Mount_Async
      (Self        : Gfile;
       Io_Priority : Glib.Gint;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback    : Gasync_Ready_Callback)
   is
   begin
      if Callback = null then
         C_G_File_Find_Enclosing_Mount_Async (Self, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
      else
         C_G_File_Find_Enclosing_Mount_Async (Self, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
      end if;
   end Find_Enclosing_Mount_Async;

   ------------------
   -- Get_Basename --
   ------------------

   function Get_Basename (Self : Gfile) return UTF8_String is
      function Internal (Self : Gfile) return Gtkada.Types.Chars_Ptr;
      pragma Import (C, Internal, "g_file_get_basename");
   begin
      return Gtkada.Bindings.Value_And_Free (Internal (Self));
   end Get_Basename;

   ---------------
   -- Get_Child --
   ---------------

   function Get_Child (Self : Gfile; Name : UTF8_String) return Gfile is
      function Internal
         (Self : Gfile;
          Name : Gtkada.Types.Chars_Ptr) return Gfile;
      pragma Import (C, Internal, "g_file_get_child");
      Tmp_Name   : Gtkada.Types.Chars_Ptr := New_String (Name);
      Tmp_Return : Gfile;
   begin
      Tmp_Return := Internal (Self, Tmp_Name);
      Free (Tmp_Name);
      return Tmp_Return;
   end Get_Child;

   --------------------------------
   -- Get_Child_For_Display_Name --
   --------------------------------

   function Get_Child_For_Display_Name
      (Self         : Gfile;
       Display_Name : UTF8_String;
       Error        : out Glib.Error.GError) return Gfile
   is
      function Internal
         (Self         : Gfile;
          Display_Name : Gtkada.Types.Chars_Ptr;
          Acc_Error    : access Glib.Error.GError) return Gfile;
      pragma Import (C, Internal, "g_file_get_child_for_display_name");
      Acc_Error        : aliased Glib.Error.GError;
      Tmp_Display_Name : Gtkada.Types.Chars_Ptr := New_String (Display_Name);
      Tmp_Return       : Gfile;
   begin
      Tmp_Return := Internal (Self, Tmp_Display_Name, Acc_Error'Access);
      Error := Acc_Error;
      Free (Tmp_Display_Name);
      return
        (if Error = null
         then Tmp_Return
         else Null_Gfile);
   end Get_Child_For_Display_Name;

   --------------------
   -- Get_Parse_Name --
   --------------------

   function Get_Parse_Name (Self : Gfile) return UTF8_String is
      function Internal (Self : Gfile) return Gtkada.Types.Chars_Ptr;
      pragma Import (C, Internal, "g_file_get_parse_name");
   begin
      return Gtkada.Bindings.Value_And_Free (Internal (Self));
   end Get_Parse_Name;

   --------------
   -- Get_Path --
   --------------

   function Get_Path (Self : Gfile) return UTF8_String is
      function Internal (Self : Gfile) return Gtkada.Types.Chars_Ptr;
      pragma Import (C, Internal, "g_file_get_path");
   begin
      return Gtkada.Bindings.Value_And_Free (Internal (Self));
   end Get_Path;

   -----------------------
   -- Get_Relative_Path --
   -----------------------

   function Get_Relative_Path
      (Self       : Gfile;
       Descendant : Gfile) return UTF8_String
   is
      function Internal
         (Self       : Gfile;
          Descendant : Gfile) return Gtkada.Types.Chars_Ptr;
      pragma Import (C, Internal, "g_file_get_relative_path");
   begin
      return Gtkada.Bindings.Value_And_Free (Internal (Self, Descendant));
   end Get_Relative_Path;

   -------------
   -- Get_Uri --
   -------------

   function Get_Uri (Self : Gfile) return UTF8_String is
      function Internal (Self : Gfile) return Gtkada.Types.Chars_Ptr;
      pragma Import (C, Internal, "g_file_get_uri");
   begin
      return Gtkada.Bindings.Value_And_Free (Internal (Self));
   end Get_Uri;

   --------------------
   -- Get_Uri_Scheme --
   --------------------

   function Get_Uri_Scheme (Self : Gfile) return UTF8_String is
      function Internal (Self : Gfile) return Gtkada.Types.Chars_Ptr;
      pragma Import (C, Internal, "g_file_get_uri_scheme");
   begin
      return Gtkada.Bindings.Value_And_Free (Internal (Self));
   end Get_Uri_Scheme;

   ----------------
   -- Has_Parent --
   ----------------

   function Has_Parent (Self : Gfile; Parent : Gfile) return Boolean is
      function Internal (Self : Gfile; Parent : Gfile) return Glib.Gboolean;
      pragma Import (C, Internal, "g_file_has_parent");
   begin
      return Internal (Self, Parent) /= 0;
   end Has_Parent;

   ----------------
   -- Has_Prefix --
   ----------------

   function Has_Prefix (Self : Gfile; Prefix : Gfile) return Boolean is
      function Internal (Self : Gfile; Prefix : Gfile) return Glib.Gboolean;
      pragma Import (C, Internal, "g_file_has_prefix");
   begin
      return Internal (Self, Prefix) /= 0;
   end Has_Prefix;

   --------------------
   -- Has_Uri_Scheme --
   --------------------

   function Has_Uri_Scheme
      (Self       : Gfile;
       Uri_Scheme : UTF8_String) return Boolean
   is
      function Internal
         (Self       : Gfile;
          Uri_Scheme : Gtkada.Types.Chars_Ptr) return Glib.Gboolean;
      pragma Import (C, Internal, "g_file_has_uri_scheme");
      Tmp_Uri_Scheme : Gtkada.Types.Chars_Ptr := New_String (Uri_Scheme);
      Tmp_Return     : Glib.Gboolean;
   begin
      Tmp_Return := Internal (Self, Tmp_Uri_Scheme);
      Free (Tmp_Uri_Scheme);
      return Tmp_Return /= 0;
   end Has_Uri_Scheme;

   ---------------
   -- Is_Native --
   ---------------

   function Is_Native (Self : Gfile) return Boolean is
      function Internal (Self : Gfile) return Glib.Gboolean;
      pragma Import (C, Internal, "g_file_is_native");
   begin
      return Internal (Self) /= 0;
   end Is_Native;

   ----------------
   -- Load_Bytes --
   ----------------

   function Load_Bytes
      (Self        : Gfile;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Etag_Out    : access Ada.Strings.Unbounded.Unbounded_String := null;
       Error       : out Glib.Error.GError) return Glib.Bytes.Gbytes
   is
      function Internal
         (Self        : Gfile;
          Cancellable : System.Address;
          Etag_Out    : access Gtkada.Types.Chars_Ptr;
          Acc_Error   : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_file_load_bytes");
      Acc_Error    : aliased Glib.Error.GError;
      Tmp_Etag_Out : aliased Gtkada.Types.Chars_Ptr := Gtkada.Types.Null_Ptr;
      Acc_Etag_Out : constant access Gtkada.Types.Chars_Ptr := (if Etag_Out /= null then Tmp_Etag_Out'Access else null);
      Tmp_Return   : System.Address;
   begin
      Tmp_Return := Internal (Self, Get_Object_Or_Null (GObject (Cancellable)), Acc_Etag_Out, Acc_Error'Access);
      if Etag_Out /= null then
         Etag_Out.all := Ada.Strings.Unbounded.To_Unbounded_String (Gtkada.Bindings.Value_And_Free (Tmp_Etag_Out));
      end if;
      Error := Acc_Error;
      return
        (if Error = null
         then From_Object (Tmp_Return)
         else Null_Gbytes);
   end Load_Bytes;

   ----------------------
   -- Load_Bytes_Async --
   ----------------------

   procedure Load_Bytes_Async
      (Self        : Gfile;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback    : Gasync_Ready_Callback)
   is
   begin
      if Callback = null then
         C_G_File_Load_Bytes_Async (Self, Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
      else
         C_G_File_Load_Bytes_Async (Self, Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
      end if;
   end Load_Bytes_Async;

   -----------------------
   -- Load_Bytes_Finish --
   -----------------------

   function Load_Bytes_Finish
      (Self     : Gfile;
       Result   : Glib.G_Async_Result;
       Etag_Out : access Ada.Strings.Unbounded.Unbounded_String := null;
       Error    : out Glib.Error.GError) return Glib.Bytes.Gbytes
   is
      function Internal
         (Self      : Gfile;
          Result    : Glib.G_Async_Result;
          Etag_Out  : access Gtkada.Types.Chars_Ptr;
          Acc_Error : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_file_load_bytes_finish");
      Acc_Error    : aliased Glib.Error.GError;
      Tmp_Etag_Out : aliased Gtkada.Types.Chars_Ptr := Gtkada.Types.Null_Ptr;
      Acc_Etag_Out : constant access Gtkada.Types.Chars_Ptr := (if Etag_Out /= null then Tmp_Etag_Out'Access else null);
      Tmp_Return   : System.Address;
   begin
      Tmp_Return := Internal (Self, Result, Acc_Etag_Out, Acc_Error'Access);
      if Etag_Out /= null then
         Etag_Out.all := Ada.Strings.Unbounded.To_Unbounded_String (Gtkada.Bindings.Value_And_Free (Tmp_Etag_Out));
      end if;
      Error := Acc_Error;
      return
        (if Error = null
         then From_Object (Tmp_Return)
         else Null_Gbytes);
   end Load_Bytes_Finish;

   --------------------
   -- Make_Directory --
   --------------------

   function Make_Directory
      (Self        : Gfile;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError) return Boolean
   is
      function Internal
         (Self        : Gfile;
          Cancellable : System.Address;
          Acc_Error   : access Glib.Error.GError) return Glib.Gboolean;
      pragma Import (C, Internal, "g_file_make_directory");
      Acc_Error  : aliased Glib.Error.GError;
      Tmp_Return : Glib.Gboolean;
   begin
      Tmp_Return := Internal (Self, Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
      Error := Acc_Error;
      return Tmp_Return /= 0;
   end Make_Directory;

   --------------------------
   -- Make_Directory_Async --
   --------------------------

   procedure Make_Directory_Async
      (Self        : Gfile;
       Io_Priority : Glib.Gint;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback    : Gasync_Ready_Callback)
   is
   begin
      if Callback = null then
         C_G_File_Make_Directory_Async (Self, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
      else
         C_G_File_Make_Directory_Async (Self, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
      end if;
   end Make_Directory_Async;

   ---------------------------
   -- Make_Directory_Finish --
   ---------------------------

   function Make_Directory_Finish
      (Self   : Gfile;
       Result : Glib.G_Async_Result;
       Error  : out Glib.Error.GError) return Boolean
   is
      function Internal
         (Self      : Gfile;
          Result    : Glib.G_Async_Result;
          Acc_Error : access Glib.Error.GError) return Glib.Gboolean;
      pragma Import (C, Internal, "g_file_make_directory_finish");
      Acc_Error  : aliased Glib.Error.GError;
      Tmp_Return : Glib.Gboolean;
   begin
      Tmp_Return := Internal (Self, Result, Acc_Error'Access);
      Error := Acc_Error;
      return Tmp_Return /= 0;
   end Make_Directory_Finish;

   ---------------------------------
   -- Make_Directory_With_Parents --
   ---------------------------------

   function Make_Directory_With_Parents
      (Self        : Gfile;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError) return Boolean
   is
      function Internal
         (Self        : Gfile;
          Cancellable : System.Address;
          Acc_Error   : access Glib.Error.GError) return Glib.Gboolean;
      pragma Import (C, Internal, "g_file_make_directory_with_parents");
      Acc_Error  : aliased Glib.Error.GError;
      Tmp_Return : Glib.Gboolean;
   begin
      Tmp_Return := Internal (Self, Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
      Error := Acc_Error;
      return Tmp_Return /= 0;
   end Make_Directory_With_Parents;

   ------------------------
   -- Make_Symbolic_Link --
   ------------------------

   function Make_Symbolic_Link
      (Self          : Gfile;
       Symlink_Value : UTF8_String;
       Cancellable   : access Glib.Cancellable.Gcancellable_Record'Class;
       Error         : out Glib.Error.GError) return Boolean
   is
      function Internal
         (Self          : Gfile;
          Symlink_Value : Gtkada.Types.Chars_Ptr;
          Cancellable   : System.Address;
          Acc_Error     : access Glib.Error.GError) return Glib.Gboolean;
      pragma Import (C, Internal, "g_file_make_symbolic_link");
      Acc_Error         : aliased Glib.Error.GError;
      Tmp_Symlink_Value : Gtkada.Types.Chars_Ptr := New_String (Symlink_Value);
      Tmp_Return        : Glib.Gboolean;
   begin
      Tmp_Return := Internal (Self, Tmp_Symlink_Value, Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
      Error := Acc_Error;
      Free (Tmp_Symlink_Value);
      return Tmp_Return /= 0;
   end Make_Symbolic_Link;

   ------------------------------
   -- Make_Symbolic_Link_Async --
   ------------------------------

   procedure Make_Symbolic_Link_Async
      (Self          : Gfile;
       Symlink_Value : UTF8_String;
       Io_Priority   : Glib.Gint;
       Cancellable   : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback      : Gasync_Ready_Callback)
   is
      Tmp_Symlink_Value : Gtkada.Types.Chars_Ptr := New_String (Symlink_Value);
   begin
      if Callback = null then
         C_G_File_Make_Symbolic_Link_Async (Self, Tmp_Symlink_Value, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
         Free (Tmp_Symlink_Value);
      else
         C_G_File_Make_Symbolic_Link_Async (Self, Tmp_Symlink_Value, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
         Free (Tmp_Symlink_Value);
      end if;
   end Make_Symbolic_Link_Async;

   -------------------------------
   -- Make_Symbolic_Link_Finish --
   -------------------------------

   function Make_Symbolic_Link_Finish
      (Self   : Gfile;
       Result : Glib.G_Async_Result;
       Error  : out Glib.Error.GError) return Boolean
   is
      function Internal
         (Self      : Gfile;
          Result    : Glib.G_Async_Result;
          Acc_Error : access Glib.Error.GError) return Glib.Gboolean;
      pragma Import (C, Internal, "g_file_make_symbolic_link_finish");
      Acc_Error  : aliased Glib.Error.GError;
      Tmp_Return : Glib.Gboolean;
   begin
      Tmp_Return := Internal (Self, Result, Acc_Error'Access);
      Error := Acc_Error;
      return Tmp_Return /= 0;
   end Make_Symbolic_Link_Finish;

   -------------
   -- Monitor --
   -------------

   function Monitor
      (Self        : Gfile;
       Flags       : Glib.GEnums.GFile_Monitor_Flags;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError)
       return Glib.File_Monitors.Gfile_Monitor
   is
      function Internal
         (Self        : Gfile;
          Flags       : Glib.GEnums.GFile_Monitor_Flags;
          Cancellable : System.Address;
          Acc_Error   : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_file_monitor");
      Acc_Error          : aliased Glib.Error.GError;
      Return_Obj         : Glib.File_Monitors.Gfile_Monitor;
      Stub_Gfile_Monitor : Glib.File_Monitors.Gfile_Monitor_Record;
      Tmp_Return         : System.Address;
   begin
      Tmp_Return := Internal (Self, Flags, Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
      Error := Acc_Error;
      if Error = null then
         Return_Obj := Glib.File_Monitors.Gfile_Monitor (Get_User_Data (Tmp_Return, Stub_Gfile_Monitor));
      end if;
      return Return_Obj;
   end Monitor;

   -----------------------
   -- Monitor_Directory --
   -----------------------

   function Monitor_Directory
      (Self        : Gfile;
       Flags       : Glib.GEnums.GFile_Monitor_Flags;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError)
       return Glib.File_Monitors.Gfile_Monitor
   is
      function Internal
         (Self        : Gfile;
          Flags       : Glib.GEnums.GFile_Monitor_Flags;
          Cancellable : System.Address;
          Acc_Error   : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_file_monitor_directory");
      Acc_Error          : aliased Glib.Error.GError;
      Return_Obj         : Glib.File_Monitors.Gfile_Monitor;
      Stub_Gfile_Monitor : Glib.File_Monitors.Gfile_Monitor_Record;
      Tmp_Return         : System.Address;
   begin
      Tmp_Return := Internal (Self, Flags, Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
      Error := Acc_Error;
      if Error = null then
         Return_Obj := Glib.File_Monitors.Gfile_Monitor (Get_User_Data (Tmp_Return, Stub_Gfile_Monitor));
      end if;
      return Return_Obj;
   end Monitor_Directory;

   ------------------
   -- Monitor_File --
   ------------------

   function Monitor_File
      (Self        : Gfile;
       Flags       : Glib.GEnums.GFile_Monitor_Flags;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError)
       return Glib.File_Monitors.Gfile_Monitor
   is
      function Internal
         (Self        : Gfile;
          Flags       : Glib.GEnums.GFile_Monitor_Flags;
          Cancellable : System.Address;
          Acc_Error   : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_file_monitor_file");
      Acc_Error          : aliased Glib.Error.GError;
      Return_Obj         : Glib.File_Monitors.Gfile_Monitor;
      Stub_Gfile_Monitor : Glib.File_Monitors.Gfile_Monitor_Record;
      Tmp_Return         : System.Address;
   begin
      Tmp_Return := Internal (Self, Flags, Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
      Error := Acc_Error;
      if Error = null then
         Return_Obj := Glib.File_Monitors.Gfile_Monitor (Get_User_Data (Tmp_Return, Stub_Gfile_Monitor));
      end if;
      return Return_Obj;
   end Monitor_File;

   ----------------------------
   -- Mount_Enclosing_Volume --
   ----------------------------

   procedure Mount_Enclosing_Volume
      (Self            : Gfile;
       Flags           : Glib.GEnums.GMount_Mount_Flags;
       Mount_Operation : access Glib.GMountOperations.Gmount_Operation_Record'Class;
       Cancellable     : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback        : Gasync_Ready_Callback)
   is
   begin
      if Callback = null then
         C_G_File_Mount_Enclosing_Volume (Self, Flags, Get_Object_Or_Null (GObject (Mount_Operation)), Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
      else
         C_G_File_Mount_Enclosing_Volume (Self, Flags, Get_Object_Or_Null (GObject (Mount_Operation)), Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
      end if;
   end Mount_Enclosing_Volume;

   -----------------------------------
   -- Mount_Enclosing_Volume_Finish --
   -----------------------------------

   function Mount_Enclosing_Volume_Finish
      (Self   : Gfile;
       Result : Glib.G_Async_Result;
       Error  : out Glib.Error.GError) return Boolean
   is
      function Internal
         (Self      : Gfile;
          Result    : Glib.G_Async_Result;
          Acc_Error : access Glib.Error.GError) return Glib.Gboolean;
      pragma Import (C, Internal, "g_file_mount_enclosing_volume_finish");
      Acc_Error  : aliased Glib.Error.GError;
      Tmp_Return : Glib.Gboolean;
   begin
      Tmp_Return := Internal (Self, Result, Acc_Error'Access);
      Error := Acc_Error;
      return Tmp_Return /= 0;
   end Mount_Enclosing_Volume_Finish;

   ---------------------
   -- Mount_Mountable --
   ---------------------

   procedure Mount_Mountable
      (Self            : Gfile;
       Flags           : Glib.GEnums.GMount_Mount_Flags;
       Mount_Operation : access Glib.GMountOperations.Gmount_Operation_Record'Class;
       Cancellable     : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback        : Gasync_Ready_Callback)
   is
   begin
      if Callback = null then
         C_G_File_Mount_Mountable (Self, Flags, Get_Object_Or_Null (GObject (Mount_Operation)), Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
      else
         C_G_File_Mount_Mountable (Self, Flags, Get_Object_Or_Null (GObject (Mount_Operation)), Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
      end if;
   end Mount_Mountable;

   ------------------------------
   -- Move_Async_With_Closures --
   ------------------------------

   procedure Move_Async_With_Closures
      (Self                      : Gfile;
       Destination               : Gfile;
       Flags                     : GFile_Copy_Flags;
       Io_Priority               : Glib.Gint;
       Cancellable               : access Glib.Cancellable.Gcancellable_Record'Class;
       Progress_Callback_Closure : System.Address;
       Ready_Callback_Closure    : System.Address)
   is
      procedure Internal
         (Self                      : Gfile;
          Destination               : Gfile;
          Flags                     : GFile_Copy_Flags;
          Io_Priority               : Glib.Gint;
          Cancellable               : System.Address;
          Progress_Callback_Closure : System.Address;
          Ready_Callback_Closure    : System.Address);
      pragma Import (C, Internal, "g_file_move_async_with_closures");
   begin
      Internal (Self, Destination, Flags, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), Progress_Callback_Closure, Ready_Callback_Closure);
   end Move_Async_With_Closures;

   -----------------
   -- Move_Finish --
   -----------------

   function Move_Finish
      (Self   : Gfile;
       Result : Glib.G_Async_Result;
       Error  : out Glib.Error.GError) return Boolean
   is
      function Internal
         (Self      : Gfile;
          Result    : Glib.G_Async_Result;
          Acc_Error : access Glib.Error.GError) return Glib.Gboolean;
      pragma Import (C, Internal, "g_file_move_finish");
      Acc_Error  : aliased Glib.Error.GError;
      Tmp_Return : Glib.Gboolean;
   begin
      Tmp_Return := Internal (Self, Result, Acc_Error'Access);
      Error := Acc_Error;
      return Tmp_Return /= 0;
   end Move_Finish;

   -------------------
   -- New_Tmp_Async --
   -------------------

   procedure New_Tmp_Async
      (Tmpl        : UTF8_String := "";
       Io_Priority : Glib.Gint;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback    : Gasync_Ready_Callback)
   is
      Tmp_Tmpl : Gtkada.Types.Chars_Ptr;
   begin
      if Callback = null then
         Tmp_Tmpl :=
           (if Tmpl = ""
            then Gtkada.Types.Null_Ptr
            else New_String (Tmpl));
         C_G_File_New_Tmp_Async (Tmp_Tmpl, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
         Free (Tmp_Tmpl);
      else
         Tmp_Tmpl :=
           (if Tmpl = ""
            then Gtkada.Types.Null_Ptr
            else New_String (Tmpl));
         C_G_File_New_Tmp_Async (Tmp_Tmpl, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
         Free (Tmp_Tmpl);
      end if;
   end New_Tmp_Async;

   -----------------------
   -- New_Tmp_Dir_Async --
   -----------------------

   procedure New_Tmp_Dir_Async
      (Tmpl        : UTF8_String := "";
       Io_Priority : Glib.Gint;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback    : Gasync_Ready_Callback)
   is
      Tmp_Tmpl : Gtkada.Types.Chars_Ptr;
   begin
      if Callback = null then
         Tmp_Tmpl :=
           (if Tmpl = ""
            then Gtkada.Types.Null_Ptr
            else New_String (Tmpl));
         C_G_File_New_Tmp_Dir_Async (Tmp_Tmpl, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
         Free (Tmp_Tmpl);
      else
         Tmp_Tmpl :=
           (if Tmpl = ""
            then Gtkada.Types.Null_Ptr
            else New_String (Tmpl));
         C_G_File_New_Tmp_Dir_Async (Tmp_Tmpl, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
         Free (Tmp_Tmpl);
      end if;
   end New_Tmp_Dir_Async;

   --------------------
   -- Open_Readwrite --
   --------------------

   function Open_Readwrite
      (Self        : Gfile;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError)
       return Glib.File_IO_Stream.Gfile_Iostream
   is
      function Internal
         (Self        : Gfile;
          Cancellable : System.Address;
          Acc_Error   : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_file_open_readwrite");
      Acc_Error           : aliased Glib.Error.GError;
      Return_Obj          : Glib.File_IO_Stream.Gfile_Iostream;
      Stub_Gfile_Iostream : Glib.File_IO_Stream.Gfile_Iostream_Record;
      Tmp_Return          : System.Address;
   begin
      Tmp_Return := Internal (Self, Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
      Error := Acc_Error;
      if Error = null then
         Return_Obj := Glib.File_IO_Stream.Gfile_Iostream (Get_User_Data (Tmp_Return, Stub_Gfile_Iostream));
      end if;
      return Return_Obj;
   end Open_Readwrite;

   --------------------------
   -- Open_Readwrite_Async --
   --------------------------

   procedure Open_Readwrite_Async
      (Self        : Gfile;
       Io_Priority : Glib.Gint;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback    : Gasync_Ready_Callback)
   is
   begin
      if Callback = null then
         C_G_File_Open_Readwrite_Async (Self, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
      else
         C_G_File_Open_Readwrite_Async (Self, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
      end if;
   end Open_Readwrite_Async;

   ---------------------------
   -- Open_Readwrite_Finish --
   ---------------------------

   function Open_Readwrite_Finish
      (Self  : Gfile;
       Res   : Glib.G_Async_Result;
       Error : out Glib.Error.GError)
       return Glib.File_IO_Stream.Gfile_Iostream
   is
      function Internal
         (Self      : Gfile;
          Res       : Glib.G_Async_Result;
          Acc_Error : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_file_open_readwrite_finish");
      Acc_Error           : aliased Glib.Error.GError;
      Return_Obj          : Glib.File_IO_Stream.Gfile_Iostream;
      Stub_Gfile_Iostream : Glib.File_IO_Stream.Gfile_Iostream_Record;
      Tmp_Return          : System.Address;
   begin
      Tmp_Return := Internal (Self, Res, Acc_Error'Access);
      Error := Acc_Error;
      if Error = null then
         Return_Obj := Glib.File_IO_Stream.Gfile_Iostream (Get_User_Data (Tmp_Return, Stub_Gfile_Iostream));
      end if;
      return Return_Obj;
   end Open_Readwrite_Finish;

   ---------------
   -- Peek_Path --
   ---------------

   function Peek_Path (Self : Gfile) return UTF8_String is
      function Internal (Self : Gfile) return Gtkada.Types.Chars_Ptr;
      pragma Import (C, Internal, "g_file_peek_path");
   begin
      return Gtkada.Bindings.Value_Allowing_Null (Internal (Self));
   end Peek_Path;

   --------------------
   -- Poll_Mountable --
   --------------------

   procedure Poll_Mountable
      (Self        : Gfile;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback    : Gasync_Ready_Callback)
   is
   begin
      if Callback = null then
         C_G_File_Poll_Mountable (Self, Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
      else
         C_G_File_Poll_Mountable (Self, Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
      end if;
   end Poll_Mountable;

   ---------------------------
   -- Poll_Mountable_Finish --
   ---------------------------

   function Poll_Mountable_Finish
      (Self   : Gfile;
       Result : Glib.G_Async_Result;
       Error  : out Glib.Error.GError) return Boolean
   is
      function Internal
         (Self      : Gfile;
          Result    : Glib.G_Async_Result;
          Acc_Error : access Glib.Error.GError) return Glib.Gboolean;
      pragma Import (C, Internal, "g_file_poll_mountable_finish");
      Acc_Error  : aliased Glib.Error.GError;
      Tmp_Return : Glib.Gboolean;
   begin
      Tmp_Return := Internal (Self, Result, Acc_Error'Access);
      Error := Acc_Error;
      return Tmp_Return /= 0;
   end Poll_Mountable_Finish;

   ---------------------------
   -- Query_Default_Handler --
   ---------------------------

   function Query_Default_Handler
      (Self        : Gfile;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError) return Glib.App_Info.Gapp_Info
   is
      function Internal
         (Self        : Gfile;
          Cancellable : System.Address;
          Acc_Error   : access Glib.Error.GError)
          return Glib.App_Info.Gapp_Info;
      pragma Import (C, Internal, "g_file_query_default_handler");
      Acc_Error  : aliased Glib.Error.GError;
      Tmp_Return : Glib.App_Info.Gapp_Info;
   begin
      Tmp_Return := Internal (Self, Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
      Error := Acc_Error;
      return
        (if Error = null
         then Tmp_Return
         else Null_Gapp_Info);
   end Query_Default_Handler;

   ---------------------------------
   -- Query_Default_Handler_Async --
   ---------------------------------

   procedure Query_Default_Handler_Async
      (Self        : Gfile;
       Io_Priority : Glib.Gint;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback    : Gasync_Ready_Callback)
   is
   begin
      if Callback = null then
         C_G_File_Query_Default_Handler_Async (Self, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
      else
         C_G_File_Query_Default_Handler_Async (Self, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
      end if;
   end Query_Default_Handler_Async;

   ------------------
   -- Query_Exists --
   ------------------

   function Query_Exists
      (Self        : Gfile;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class)
       return Boolean
   is
      function Internal
         (Self        : Gfile;
          Cancellable : System.Address) return Glib.Gboolean;
      pragma Import (C, Internal, "g_file_query_exists");
   begin
      return Internal (Self, Get_Object_Or_Null (GObject (Cancellable))) /= 0;
   end Query_Exists;

   ---------------------
   -- Query_File_Type --
   ---------------------

   function Query_File_Type
      (Self        : Gfile;
       Flags       : GFile_Query_Info_Flags;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class)
       return Glib.File_Info.GFile_Type
   is
      function Internal
         (Self        : Gfile;
          Flags       : GFile_Query_Info_Flags;
          Cancellable : System.Address) return Glib.File_Info.GFile_Type;
      pragma Import (C, Internal, "g_file_query_file_type");
   begin
      return Internal (Self, Flags, Get_Object_Or_Null (GObject (Cancellable)));
   end Query_File_Type;

   ---------------------------
   -- Query_Filesystem_Info --
   ---------------------------

   function Query_Filesystem_Info
      (Self        : Gfile;
       Attributes  : UTF8_String;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError) return Glib.File_Info.Gfile_Info
   is
      function Internal
         (Self        : Gfile;
          Attributes  : Gtkada.Types.Chars_Ptr;
          Cancellable : System.Address;
          Acc_Error   : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_file_query_filesystem_info");
      Acc_Error       : aliased Glib.Error.GError;
      Return_Obj      : Glib.File_Info.Gfile_Info;
      Tmp_Attributes  : Gtkada.Types.Chars_Ptr := New_String (Attributes);
      Stub_Gfile_Info : Glib.File_Info.Gfile_Info_Record;
      Tmp_Return      : System.Address;
   begin
      Tmp_Return := Internal (Self, Tmp_Attributes, Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
      Error := Acc_Error;
      Free (Tmp_Attributes);
      if Error = null then
         Return_Obj := Glib.File_Info.Gfile_Info (Get_User_Data (Tmp_Return, Stub_Gfile_Info));
      end if;
      return Return_Obj;
   end Query_Filesystem_Info;

   ---------------------------------
   -- Query_Filesystem_Info_Async --
   ---------------------------------

   procedure Query_Filesystem_Info_Async
      (Self        : Gfile;
       Attributes  : UTF8_String;
       Io_Priority : Glib.Gint;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback    : Gasync_Ready_Callback)
   is
      Tmp_Attributes : Gtkada.Types.Chars_Ptr := New_String (Attributes);
   begin
      if Callback = null then
         C_G_File_Query_Filesystem_Info_Async (Self, Tmp_Attributes, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
         Free (Tmp_Attributes);
      else
         C_G_File_Query_Filesystem_Info_Async (Self, Tmp_Attributes, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
         Free (Tmp_Attributes);
      end if;
   end Query_Filesystem_Info_Async;

   ----------------------------------
   -- Query_Filesystem_Info_Finish --
   ----------------------------------

   function Query_Filesystem_Info_Finish
      (Self  : Gfile;
       Res   : Glib.G_Async_Result;
       Error : out Glib.Error.GError) return Glib.File_Info.Gfile_Info
   is
      function Internal
         (Self      : Gfile;
          Res       : Glib.G_Async_Result;
          Acc_Error : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_file_query_filesystem_info_finish");
      Acc_Error       : aliased Glib.Error.GError;
      Return_Obj      : Glib.File_Info.Gfile_Info;
      Stub_Gfile_Info : Glib.File_Info.Gfile_Info_Record;
      Tmp_Return      : System.Address;
   begin
      Tmp_Return := Internal (Self, Res, Acc_Error'Access);
      Error := Acc_Error;
      if Error = null then
         Return_Obj := Glib.File_Info.Gfile_Info (Get_User_Data (Tmp_Return, Stub_Gfile_Info));
      end if;
      return Return_Obj;
   end Query_Filesystem_Info_Finish;

   ----------------
   -- Query_Info --
   ----------------

   function Query_Info
      (Self        : Gfile;
       Attributes  : UTF8_String;
       Flags       : GFile_Query_Info_Flags;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError) return Glib.File_Info.Gfile_Info
   is
      function Internal
         (Self        : Gfile;
          Attributes  : Gtkada.Types.Chars_Ptr;
          Flags       : GFile_Query_Info_Flags;
          Cancellable : System.Address;
          Acc_Error   : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_file_query_info");
      Acc_Error       : aliased Glib.Error.GError;
      Return_Obj      : Glib.File_Info.Gfile_Info;
      Tmp_Attributes  : Gtkada.Types.Chars_Ptr := New_String (Attributes);
      Stub_Gfile_Info : Glib.File_Info.Gfile_Info_Record;
      Tmp_Return      : System.Address;
   begin
      Tmp_Return := Internal (Self, Tmp_Attributes, Flags, Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
      Error := Acc_Error;
      Free (Tmp_Attributes);
      if Error = null then
         Return_Obj := Glib.File_Info.Gfile_Info (Get_User_Data (Tmp_Return, Stub_Gfile_Info));
      end if;
      return Return_Obj;
   end Query_Info;

   ----------------------
   -- Query_Info_Async --
   ----------------------

   procedure Query_Info_Async
      (Self        : Gfile;
       Attributes  : UTF8_String;
       Flags       : GFile_Query_Info_Flags;
       Io_Priority : Glib.Gint;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback    : Gasync_Ready_Callback)
   is
      Tmp_Attributes : Gtkada.Types.Chars_Ptr := New_String (Attributes);
   begin
      if Callback = null then
         C_G_File_Query_Info_Async (Self, Tmp_Attributes, Flags, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
         Free (Tmp_Attributes);
      else
         C_G_File_Query_Info_Async (Self, Tmp_Attributes, Flags, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
         Free (Tmp_Attributes);
      end if;
   end Query_Info_Async;

   -----------------------
   -- Query_Info_Finish --
   -----------------------

   function Query_Info_Finish
      (Self  : Gfile;
       Res   : Glib.G_Async_Result;
       Error : out Glib.Error.GError) return Glib.File_Info.Gfile_Info
   is
      function Internal
         (Self      : Gfile;
          Res       : Glib.G_Async_Result;
          Acc_Error : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_file_query_info_finish");
      Acc_Error       : aliased Glib.Error.GError;
      Return_Obj      : Glib.File_Info.Gfile_Info;
      Stub_Gfile_Info : Glib.File_Info.Gfile_Info_Record;
      Tmp_Return      : System.Address;
   begin
      Tmp_Return := Internal (Self, Res, Acc_Error'Access);
      Error := Acc_Error;
      if Error = null then
         Return_Obj := Glib.File_Info.Gfile_Info (Get_User_Data (Tmp_Return, Stub_Gfile_Info));
      end if;
      return Return_Obj;
   end Query_Info_Finish;

   ----------
   -- Read --
   ----------

   function Read
      (Self        : Gfile;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError)
       return Glib.File_Input_Stream.Gfile_Input_Stream
   is
      function Internal
         (Self        : Gfile;
          Cancellable : System.Address;
          Acc_Error   : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_file_read");
      Acc_Error               : aliased Glib.Error.GError;
      Return_Obj              : Glib.File_Input_Stream.Gfile_Input_Stream;
      Stub_Gfile_Input_Stream : Glib.File_Input_Stream.Gfile_Input_Stream_Record;
      Tmp_Return              : System.Address;
   begin
      Tmp_Return := Internal (Self, Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
      Error := Acc_Error;
      if Error = null then
         Return_Obj := Glib.File_Input_Stream.Gfile_Input_Stream (Get_User_Data (Tmp_Return, Stub_Gfile_Input_Stream));
      end if;
      return Return_Obj;
   end Read;

   ----------------
   -- Read_Async --
   ----------------

   procedure Read_Async
      (Self        : Gfile;
       Io_Priority : Glib.Gint;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback    : Gasync_Ready_Callback)
   is
   begin
      if Callback = null then
         C_G_File_Read_Async (Self, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
      else
         C_G_File_Read_Async (Self, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
      end if;
   end Read_Async;

   -----------------
   -- Read_Finish --
   -----------------

   function Read_Finish
      (Self  : Gfile;
       Res   : Glib.G_Async_Result;
       Error : out Glib.Error.GError)
       return Glib.File_Input_Stream.Gfile_Input_Stream
   is
      function Internal
         (Self      : Gfile;
          Res       : Glib.G_Async_Result;
          Acc_Error : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_file_read_finish");
      Acc_Error               : aliased Glib.Error.GError;
      Return_Obj              : Glib.File_Input_Stream.Gfile_Input_Stream;
      Stub_Gfile_Input_Stream : Glib.File_Input_Stream.Gfile_Input_Stream_Record;
      Tmp_Return              : System.Address;
   begin
      Tmp_Return := Internal (Self, Res, Acc_Error'Access);
      Error := Acc_Error;
      if Error = null then
         Return_Obj := Glib.File_Input_Stream.Gfile_Input_Stream (Get_User_Data (Tmp_Return, Stub_Gfile_Input_Stream));
      end if;
      return Return_Obj;
   end Read_Finish;

   -------------
   -- Replace --
   -------------

   function Replace
      (Self        : Gfile;
       Etag        : UTF8_String := "";
       Make_Backup : Boolean;
       Flags       : GFile_Create_Flags;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError)
       return Glib.File_Output_Stream.Gfile_Output_Stream
   is
      function Internal
         (Self        : Gfile;
          Etag        : Gtkada.Types.Chars_Ptr;
          Make_Backup : Glib.Gboolean;
          Flags       : GFile_Create_Flags;
          Cancellable : System.Address;
          Acc_Error   : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_file_replace");
      Acc_Error                : aliased Glib.Error.GError;
      Return_Obj               : Glib.File_Output_Stream.Gfile_Output_Stream;
      Tmp_Etag                 : Gtkada.Types.Chars_Ptr;
      Stub_Gfile_Output_Stream : Glib.File_Output_Stream.Gfile_Output_Stream_Record;
      Tmp_Return               : System.Address;
   begin
      Tmp_Etag :=
        (if Etag = ""
         then Gtkada.Types.Null_Ptr
         else New_String (Etag));
      Tmp_Return := Internal (Self, Tmp_Etag, Boolean'Pos (Make_Backup), Flags, Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
      Error := Acc_Error;
      Free (Tmp_Etag);
      if Error = null then
         Return_Obj := Glib.File_Output_Stream.Gfile_Output_Stream (Get_User_Data (Tmp_Return, Stub_Gfile_Output_Stream));
      end if;
      return Return_Obj;
   end Replace;

   -------------------
   -- Replace_Async --
   -------------------

   procedure Replace_Async
      (Self        : Gfile;
       Etag        : UTF8_String := "";
       Make_Backup : Boolean;
       Flags       : GFile_Create_Flags;
       Io_Priority : Glib.Gint;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback    : Gasync_Ready_Callback)
   is
      Tmp_Etag : Gtkada.Types.Chars_Ptr;
   begin
      if Callback = null then
         Tmp_Etag :=
           (if Etag = ""
            then Gtkada.Types.Null_Ptr
            else New_String (Etag));
         C_G_File_Replace_Async (Self, Tmp_Etag, Boolean'Pos (Make_Backup), Flags, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
         Free (Tmp_Etag);
      else
         Tmp_Etag :=
           (if Etag = ""
            then Gtkada.Types.Null_Ptr
            else New_String (Etag));
         C_G_File_Replace_Async (Self, Tmp_Etag, Boolean'Pos (Make_Backup), Flags, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
         Free (Tmp_Etag);
      end if;
   end Replace_Async;

   ----------------------
   -- Replace_Contents --
   ----------------------

   function Replace_Contents
      (Self        : Gfile;
       Contents    : Guint8_Array;
       Etag        : UTF8_String := "";
       Make_Backup : Boolean;
       Flags       : GFile_Create_Flags;
       New_Etag    : access Ada.Strings.Unbounded.Unbounded_String := null;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError) return Boolean
   is
      function Internal
         (Self        : Gfile;
          Contents    : System.Address;
          Length      : Gsize;
          Etag        : Gtkada.Types.Chars_Ptr;
          Make_Backup : Glib.Gboolean;
          Flags       : GFile_Create_Flags;
          New_Etag    : access Gtkada.Types.Chars_Ptr;
          Cancellable : System.Address;
          Acc_Error   : access Glib.Error.GError) return Glib.Gboolean;
      pragma Import (C, Internal, "g_file_replace_contents");
      Acc_Error    : aliased Glib.Error.GError;
      Tmp_Etag     : Gtkada.Types.Chars_Ptr;
      Tmp_New_Etag : aliased Gtkada.Types.Chars_Ptr := Gtkada.Types.Null_Ptr;
      Acc_New_Etag : constant access Gtkada.Types.Chars_Ptr := (if New_Etag /= null then Tmp_New_Etag'Access else null);
      Tmp_Return   : Glib.Gboolean;
   begin
      Tmp_Etag :=
        (if Etag = ""
         then Gtkada.Types.Null_Ptr
         else New_String (Etag));
      Tmp_Return := Internal (Self, Contents'Address, Contents'Length, Tmp_Etag, Boolean'Pos (Make_Backup), Flags, Acc_New_Etag, Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
      if New_Etag /= null then
         New_Etag.all := Ada.Strings.Unbounded.To_Unbounded_String (Gtkada.Bindings.Value_And_Free (Tmp_New_Etag));
      end if;
      Error := Acc_Error;
      Free (Tmp_Etag);
      return Tmp_Return /= 0;
   end Replace_Contents;

   ----------------------------
   -- Replace_Contents_Async --
   ----------------------------

   procedure Replace_Contents_Async
      (Self        : Gfile;
       Contents    : Guint8_Array;
       Etag        : UTF8_String := "";
       Make_Backup : Boolean;
       Flags       : GFile_Create_Flags;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback    : Gasync_Ready_Callback)
   is
      Tmp_Etag : Gtkada.Types.Chars_Ptr;
   begin
      if Callback = null then
         Tmp_Etag :=
           (if Etag = ""
            then Gtkada.Types.Null_Ptr
            else New_String (Etag));
         C_G_File_Replace_Contents_Async (Self, Contents'Address, Contents'Length, Tmp_Etag, Boolean'Pos (Make_Backup), Flags, Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
         Free (Tmp_Etag);
      else
         Tmp_Etag :=
           (if Etag = ""
            then Gtkada.Types.Null_Ptr
            else New_String (Etag));
         C_G_File_Replace_Contents_Async (Self, Contents'Address, Contents'Length, Tmp_Etag, Boolean'Pos (Make_Backup), Flags, Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
         Free (Tmp_Etag);
      end if;
   end Replace_Contents_Async;

   ----------------------------------
   -- Replace_Contents_Bytes_Async --
   ----------------------------------

   procedure Replace_Contents_Bytes_Async
      (Self        : Gfile;
       Contents    : Glib.Bytes.Gbytes;
       Etag        : UTF8_String := "";
       Make_Backup : Boolean;
       Flags       : GFile_Create_Flags;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback    : Gasync_Ready_Callback)
   is
      Tmp_Etag : Gtkada.Types.Chars_Ptr;
   begin
      if Callback = null then
         Tmp_Etag :=
           (if Etag = ""
            then Gtkada.Types.Null_Ptr
            else New_String (Etag));
         C_G_File_Replace_Contents_Bytes_Async (Self, Get_Object (Contents), Tmp_Etag, Boolean'Pos (Make_Backup), Flags, Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
         Free (Tmp_Etag);
      else
         Tmp_Etag :=
           (if Etag = ""
            then Gtkada.Types.Null_Ptr
            else New_String (Etag));
         C_G_File_Replace_Contents_Bytes_Async (Self, Get_Object (Contents), Tmp_Etag, Boolean'Pos (Make_Backup), Flags, Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
         Free (Tmp_Etag);
      end if;
   end Replace_Contents_Bytes_Async;

   -----------------------------
   -- Replace_Contents_Finish --
   -----------------------------

   function Replace_Contents_Finish
      (Self     : Gfile;
       Res      : Glib.G_Async_Result;
       New_Etag : access Ada.Strings.Unbounded.Unbounded_String := null;
       Error    : out Glib.Error.GError) return Boolean
   is
      function Internal
         (Self      : Gfile;
          Res       : Glib.G_Async_Result;
          New_Etag  : access Gtkada.Types.Chars_Ptr;
          Acc_Error : access Glib.Error.GError) return Glib.Gboolean;
      pragma Import (C, Internal, "g_file_replace_contents_finish");
      Acc_Error    : aliased Glib.Error.GError;
      Tmp_New_Etag : aliased Gtkada.Types.Chars_Ptr := Gtkada.Types.Null_Ptr;
      Acc_New_Etag : constant access Gtkada.Types.Chars_Ptr := (if New_Etag /= null then Tmp_New_Etag'Access else null);
      Tmp_Return   : Glib.Gboolean;
   begin
      Tmp_Return := Internal (Self, Res, Acc_New_Etag, Acc_Error'Access);
      if New_Etag /= null then
         New_Etag.all := Ada.Strings.Unbounded.To_Unbounded_String (Gtkada.Bindings.Value_And_Free (Tmp_New_Etag));
      end if;
      Error := Acc_Error;
      return Tmp_Return /= 0;
   end Replace_Contents_Finish;

   --------------------
   -- Replace_Finish --
   --------------------

   function Replace_Finish
      (Self  : Gfile;
       Res   : Glib.G_Async_Result;
       Error : out Glib.Error.GError)
       return Glib.File_Output_Stream.Gfile_Output_Stream
   is
      function Internal
         (Self      : Gfile;
          Res       : Glib.G_Async_Result;
          Acc_Error : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_file_replace_finish");
      Acc_Error                : aliased Glib.Error.GError;
      Return_Obj               : Glib.File_Output_Stream.Gfile_Output_Stream;
      Stub_Gfile_Output_Stream : Glib.File_Output_Stream.Gfile_Output_Stream_Record;
      Tmp_Return               : System.Address;
   begin
      Tmp_Return := Internal (Self, Res, Acc_Error'Access);
      Error := Acc_Error;
      if Error = null then
         Return_Obj := Glib.File_Output_Stream.Gfile_Output_Stream (Get_User_Data (Tmp_Return, Stub_Gfile_Output_Stream));
      end if;
      return Return_Obj;
   end Replace_Finish;

   -----------------------
   -- Replace_Readwrite --
   -----------------------

   function Replace_Readwrite
      (Self        : Gfile;
       Etag        : UTF8_String := "";
       Make_Backup : Boolean;
       Flags       : GFile_Create_Flags;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError)
       return Glib.File_IO_Stream.Gfile_Iostream
   is
      function Internal
         (Self        : Gfile;
          Etag        : Gtkada.Types.Chars_Ptr;
          Make_Backup : Glib.Gboolean;
          Flags       : GFile_Create_Flags;
          Cancellable : System.Address;
          Acc_Error   : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_file_replace_readwrite");
      Acc_Error           : aliased Glib.Error.GError;
      Return_Obj          : Glib.File_IO_Stream.Gfile_Iostream;
      Tmp_Etag            : Gtkada.Types.Chars_Ptr;
      Stub_Gfile_Iostream : Glib.File_IO_Stream.Gfile_Iostream_Record;
      Tmp_Return          : System.Address;
   begin
      Tmp_Etag :=
        (if Etag = ""
         then Gtkada.Types.Null_Ptr
         else New_String (Etag));
      Tmp_Return := Internal (Self, Tmp_Etag, Boolean'Pos (Make_Backup), Flags, Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
      Error := Acc_Error;
      Free (Tmp_Etag);
      if Error = null then
         Return_Obj := Glib.File_IO_Stream.Gfile_Iostream (Get_User_Data (Tmp_Return, Stub_Gfile_Iostream));
      end if;
      return Return_Obj;
   end Replace_Readwrite;

   -----------------------------
   -- Replace_Readwrite_Async --
   -----------------------------

   procedure Replace_Readwrite_Async
      (Self        : Gfile;
       Etag        : UTF8_String := "";
       Make_Backup : Boolean;
       Flags       : GFile_Create_Flags;
       Io_Priority : Glib.Gint;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback    : Gasync_Ready_Callback)
   is
      Tmp_Etag : Gtkada.Types.Chars_Ptr;
   begin
      if Callback = null then
         Tmp_Etag :=
           (if Etag = ""
            then Gtkada.Types.Null_Ptr
            else New_String (Etag));
         C_G_File_Replace_Readwrite_Async (Self, Tmp_Etag, Boolean'Pos (Make_Backup), Flags, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
         Free (Tmp_Etag);
      else
         Tmp_Etag :=
           (if Etag = ""
            then Gtkada.Types.Null_Ptr
            else New_String (Etag));
         C_G_File_Replace_Readwrite_Async (Self, Tmp_Etag, Boolean'Pos (Make_Backup), Flags, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
         Free (Tmp_Etag);
      end if;
   end Replace_Readwrite_Async;

   ------------------------------
   -- Replace_Readwrite_Finish --
   ------------------------------

   function Replace_Readwrite_Finish
      (Self  : Gfile;
       Res   : Glib.G_Async_Result;
       Error : out Glib.Error.GError)
       return Glib.File_IO_Stream.Gfile_Iostream
   is
      function Internal
         (Self      : Gfile;
          Res       : Glib.G_Async_Result;
          Acc_Error : access Glib.Error.GError) return System.Address;
      pragma Import (C, Internal, "g_file_replace_readwrite_finish");
      Acc_Error           : aliased Glib.Error.GError;
      Return_Obj          : Glib.File_IO_Stream.Gfile_Iostream;
      Stub_Gfile_Iostream : Glib.File_IO_Stream.Gfile_Iostream_Record;
      Tmp_Return          : System.Address;
   begin
      Tmp_Return := Internal (Self, Res, Acc_Error'Access);
      Error := Acc_Error;
      if Error = null then
         Return_Obj := Glib.File_IO_Stream.Gfile_Iostream (Get_User_Data (Tmp_Return, Stub_Gfile_Iostream));
      end if;
      return Return_Obj;
   end Replace_Readwrite_Finish;

   ---------------------------
   -- Resolve_Relative_Path --
   ---------------------------

   function Resolve_Relative_Path
      (Self          : Gfile;
       Relative_Path : UTF8_String) return Gfile
   is
      function Internal
         (Self          : Gfile;
          Relative_Path : Gtkada.Types.Chars_Ptr) return Gfile;
      pragma Import (C, Internal, "g_file_resolve_relative_path");
      Tmp_Relative_Path : Gtkada.Types.Chars_Ptr := New_String (Relative_Path);
      Tmp_Return        : Gfile;
   begin
      Tmp_Return := Internal (Self, Tmp_Relative_Path);
      Free (Tmp_Relative_Path);
      return Tmp_Return;
   end Resolve_Relative_Path;

   -------------------
   -- Set_Attribute --
   -------------------

   function Set_Attribute
      (Self        : Gfile;
       Attribute   : UTF8_String;
       The_Type    : Glib.GEnums.GFile_Attribute_Type;
       Value_P     : System.Address;
       Flags       : GFile_Query_Info_Flags;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError) return Boolean
   is
      function Internal
         (Self        : Gfile;
          Attribute   : Gtkada.Types.Chars_Ptr;
          The_Type    : Glib.GEnums.GFile_Attribute_Type;
          Value_P     : System.Address;
          Flags       : GFile_Query_Info_Flags;
          Cancellable : System.Address;
          Acc_Error   : access Glib.Error.GError) return Glib.Gboolean;
      pragma Import (C, Internal, "g_file_set_attribute");
      Acc_Error     : aliased Glib.Error.GError;
      Tmp_Attribute : Gtkada.Types.Chars_Ptr := New_String (Attribute);
      Tmp_Return    : Glib.Gboolean;
   begin
      Tmp_Return := Internal (Self, Tmp_Attribute, The_Type, Value_P, Flags, Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
      Error := Acc_Error;
      Free (Tmp_Attribute);
      return Tmp_Return /= 0;
   end Set_Attribute;

   -------------------------------
   -- Set_Attribute_Byte_String --
   -------------------------------

   function Set_Attribute_Byte_String
      (Self        : Gfile;
       Attribute   : UTF8_String;
       Value       : UTF8_String;
       Flags       : GFile_Query_Info_Flags;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError) return Boolean
   is
      function Internal
         (Self        : Gfile;
          Attribute   : Gtkada.Types.Chars_Ptr;
          Value       : Gtkada.Types.Chars_Ptr;
          Flags       : GFile_Query_Info_Flags;
          Cancellable : System.Address;
          Acc_Error   : access Glib.Error.GError) return Glib.Gboolean;
      pragma Import (C, Internal, "g_file_set_attribute_byte_string");
      Acc_Error     : aliased Glib.Error.GError;
      Tmp_Attribute : Gtkada.Types.Chars_Ptr := New_String (Attribute);
      Tmp_Value     : Gtkada.Types.Chars_Ptr := New_String (Value);
      Tmp_Return    : Glib.Gboolean;
   begin
      Tmp_Return := Internal (Self, Tmp_Attribute, Tmp_Value, Flags, Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
      Error := Acc_Error;
      Free (Tmp_Value);
      Free (Tmp_Attribute);
      return Tmp_Return /= 0;
   end Set_Attribute_Byte_String;

   -------------------------
   -- Set_Attribute_Int32 --
   -------------------------

   function Set_Attribute_Int32
      (Self        : Gfile;
       Attribute   : UTF8_String;
       Value       : Gint32;
       Flags       : GFile_Query_Info_Flags;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError) return Boolean
   is
      function Internal
         (Self        : Gfile;
          Attribute   : Gtkada.Types.Chars_Ptr;
          Value       : Gint32;
          Flags       : GFile_Query_Info_Flags;
          Cancellable : System.Address;
          Acc_Error   : access Glib.Error.GError) return Glib.Gboolean;
      pragma Import (C, Internal, "g_file_set_attribute_int32");
      Acc_Error     : aliased Glib.Error.GError;
      Tmp_Attribute : Gtkada.Types.Chars_Ptr := New_String (Attribute);
      Tmp_Return    : Glib.Gboolean;
   begin
      Tmp_Return := Internal (Self, Tmp_Attribute, Value, Flags, Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
      Error := Acc_Error;
      Free (Tmp_Attribute);
      return Tmp_Return /= 0;
   end Set_Attribute_Int32;

   -------------------------
   -- Set_Attribute_Int64 --
   -------------------------

   function Set_Attribute_Int64
      (Self        : Gfile;
       Attribute   : UTF8_String;
       Value       : Gint64;
       Flags       : GFile_Query_Info_Flags;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError) return Boolean
   is
      function Internal
         (Self        : Gfile;
          Attribute   : Gtkada.Types.Chars_Ptr;
          Value       : Gint64;
          Flags       : GFile_Query_Info_Flags;
          Cancellable : System.Address;
          Acc_Error   : access Glib.Error.GError) return Glib.Gboolean;
      pragma Import (C, Internal, "g_file_set_attribute_int64");
      Acc_Error     : aliased Glib.Error.GError;
      Tmp_Attribute : Gtkada.Types.Chars_Ptr := New_String (Attribute);
      Tmp_Return    : Glib.Gboolean;
   begin
      Tmp_Return := Internal (Self, Tmp_Attribute, Value, Flags, Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
      Error := Acc_Error;
      Free (Tmp_Attribute);
      return Tmp_Return /= 0;
   end Set_Attribute_Int64;

   --------------------------
   -- Set_Attribute_String --
   --------------------------

   function Set_Attribute_String
      (Self        : Gfile;
       Attribute   : UTF8_String;
       Value       : UTF8_String;
       Flags       : GFile_Query_Info_Flags;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError) return Boolean
   is
      function Internal
         (Self        : Gfile;
          Attribute   : Gtkada.Types.Chars_Ptr;
          Value       : Gtkada.Types.Chars_Ptr;
          Flags       : GFile_Query_Info_Flags;
          Cancellable : System.Address;
          Acc_Error   : access Glib.Error.GError) return Glib.Gboolean;
      pragma Import (C, Internal, "g_file_set_attribute_string");
      Acc_Error     : aliased Glib.Error.GError;
      Tmp_Attribute : Gtkada.Types.Chars_Ptr := New_String (Attribute);
      Tmp_Value     : Gtkada.Types.Chars_Ptr := New_String (Value);
      Tmp_Return    : Glib.Gboolean;
   begin
      Tmp_Return := Internal (Self, Tmp_Attribute, Tmp_Value, Flags, Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
      Error := Acc_Error;
      Free (Tmp_Value);
      Free (Tmp_Attribute);
      return Tmp_Return /= 0;
   end Set_Attribute_String;

   --------------------------
   -- Set_Attribute_Uint32 --
   --------------------------

   function Set_Attribute_Uint32
      (Self        : Gfile;
       Attribute   : UTF8_String;
       Value       : Guint32;
       Flags       : GFile_Query_Info_Flags;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError) return Boolean
   is
      function Internal
         (Self        : Gfile;
          Attribute   : Gtkada.Types.Chars_Ptr;
          Value       : Guint32;
          Flags       : GFile_Query_Info_Flags;
          Cancellable : System.Address;
          Acc_Error   : access Glib.Error.GError) return Glib.Gboolean;
      pragma Import (C, Internal, "g_file_set_attribute_uint32");
      Acc_Error     : aliased Glib.Error.GError;
      Tmp_Attribute : Gtkada.Types.Chars_Ptr := New_String (Attribute);
      Tmp_Return    : Glib.Gboolean;
   begin
      Tmp_Return := Internal (Self, Tmp_Attribute, Value, Flags, Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
      Error := Acc_Error;
      Free (Tmp_Attribute);
      return Tmp_Return /= 0;
   end Set_Attribute_Uint32;

   --------------------------
   -- Set_Attribute_Uint64 --
   --------------------------

   function Set_Attribute_Uint64
      (Self        : Gfile;
       Attribute   : UTF8_String;
       Value       : Guint64;
       Flags       : GFile_Query_Info_Flags;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError) return Boolean
   is
      function Internal
         (Self        : Gfile;
          Attribute   : Gtkada.Types.Chars_Ptr;
          Value       : Guint64;
          Flags       : GFile_Query_Info_Flags;
          Cancellable : System.Address;
          Acc_Error   : access Glib.Error.GError) return Glib.Gboolean;
      pragma Import (C, Internal, "g_file_set_attribute_uint64");
      Acc_Error     : aliased Glib.Error.GError;
      Tmp_Attribute : Gtkada.Types.Chars_Ptr := New_String (Attribute);
      Tmp_Return    : Glib.Gboolean;
   begin
      Tmp_Return := Internal (Self, Tmp_Attribute, Value, Flags, Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
      Error := Acc_Error;
      Free (Tmp_Attribute);
      return Tmp_Return /= 0;
   end Set_Attribute_Uint64;

   --------------------------
   -- Set_Attributes_Async --
   --------------------------

   procedure Set_Attributes_Async
      (Self        : Gfile;
       Info        : not null access Glib.File_Info.Gfile_Info_Record'Class;
       Flags       : GFile_Query_Info_Flags;
       Io_Priority : Glib.Gint;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback    : Gasync_Ready_Callback)
   is
   begin
      if Callback = null then
         C_G_File_Set_Attributes_Async (Self, Get_Object (Info), Flags, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
      else
         C_G_File_Set_Attributes_Async (Self, Get_Object (Info), Flags, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
      end if;
   end Set_Attributes_Async;

   ---------------------------
   -- Set_Attributes_Finish --
   ---------------------------

   function Set_Attributes_Finish
      (Self   : Gfile;
       Result : Glib.G_Async_Result;
       Info   : out Glib.File_Info.Gfile_Info;
       Error  : out Glib.Error.GError) return Boolean
   is
      function Internal
         (Self      : Gfile;
          Result    : Glib.G_Async_Result;
          Acc_Info  : access System.Address;
          Acc_Error : access Glib.Error.GError) return Glib.Gboolean;
      pragma Import (C, Internal, "g_file_set_attributes_finish");
      Acc_Info        : aliased Glib.File_Info.Gfile_Info;
      Acc_Error       : aliased Glib.Error.GError;
      Tmp_Acc_Info    : aliased System.Address;
      Stub_Gfile_Info : Glib.File_Info.Gfile_Info_Record;
      Tmp_Return      : Glib.Gboolean;
   begin
      Tmp_Return := Internal (Self, Result, Tmp_Acc_Info'Access, Acc_Error'Access);
      Acc_Info := Glib.File_Info.Gfile_Info (Get_User_Data (Tmp_Acc_Info, Stub_Gfile_Info));
      Info := Acc_Info;
      Error := Acc_Error;
      return Tmp_Return /= 0;
   end Set_Attributes_Finish;

   ------------------------------
   -- Set_Attributes_From_Info --
   ------------------------------

   function Set_Attributes_From_Info
      (Self        : Gfile;
       Info        : not null access Glib.File_Info.Gfile_Info_Record'Class;
       Flags       : GFile_Query_Info_Flags;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError) return Boolean
   is
      function Internal
         (Self        : Gfile;
          Info        : System.Address;
          Flags       : GFile_Query_Info_Flags;
          Cancellable : System.Address;
          Acc_Error   : access Glib.Error.GError) return Glib.Gboolean;
      pragma Import (C, Internal, "g_file_set_attributes_from_info");
      Acc_Error  : aliased Glib.Error.GError;
      Tmp_Return : Glib.Gboolean;
   begin
      Tmp_Return := Internal (Self, Get_Object (Info), Flags, Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
      Error := Acc_Error;
      return Tmp_Return /= 0;
   end Set_Attributes_From_Info;

   ----------------------
   -- Set_Display_Name --
   ----------------------

   function Set_Display_Name
      (Self         : Gfile;
       Display_Name : UTF8_String;
       Cancellable  : access Glib.Cancellable.Gcancellable_Record'Class;
       Error        : out Glib.Error.GError) return Gfile
   is
      function Internal
         (Self         : Gfile;
          Display_Name : Gtkada.Types.Chars_Ptr;
          Cancellable  : System.Address;
          Acc_Error    : access Glib.Error.GError) return Gfile;
      pragma Import (C, Internal, "g_file_set_display_name");
      Acc_Error        : aliased Glib.Error.GError;
      Tmp_Display_Name : Gtkada.Types.Chars_Ptr := New_String (Display_Name);
      Tmp_Return       : Gfile;
   begin
      Tmp_Return := Internal (Self, Tmp_Display_Name, Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
      Error := Acc_Error;
      Free (Tmp_Display_Name);
      return
        (if Error = null
         then Tmp_Return
         else Null_Gfile);
   end Set_Display_Name;

   ----------------------------
   -- Set_Display_Name_Async --
   ----------------------------

   procedure Set_Display_Name_Async
      (Self         : Gfile;
       Display_Name : UTF8_String;
       Io_Priority  : Glib.Gint;
       Cancellable  : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback     : Gasync_Ready_Callback)
   is
      Tmp_Display_Name : Gtkada.Types.Chars_Ptr := New_String (Display_Name);
   begin
      if Callback = null then
         C_G_File_Set_Display_Name_Async (Self, Tmp_Display_Name, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
         Free (Tmp_Display_Name);
      else
         C_G_File_Set_Display_Name_Async (Self, Tmp_Display_Name, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
         Free (Tmp_Display_Name);
      end if;
   end Set_Display_Name_Async;

   ---------------------
   -- Start_Mountable --
   ---------------------

   procedure Start_Mountable
      (Self            : Gfile;
       Flags           : Glib.GEnums.GDrive_Start_Flags;
       Start_Operation : access Glib.GMountOperations.Gmount_Operation_Record'Class;
       Cancellable     : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback        : Gasync_Ready_Callback)
   is
   begin
      if Callback = null then
         C_G_File_Start_Mountable (Self, Flags, Get_Object_Or_Null (GObject (Start_Operation)), Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
      else
         C_G_File_Start_Mountable (Self, Flags, Get_Object_Or_Null (GObject (Start_Operation)), Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
      end if;
   end Start_Mountable;

   ----------------------------
   -- Start_Mountable_Finish --
   ----------------------------

   function Start_Mountable_Finish
      (Self   : Gfile;
       Result : Glib.G_Async_Result;
       Error  : out Glib.Error.GError) return Boolean
   is
      function Internal
         (Self      : Gfile;
          Result    : Glib.G_Async_Result;
          Acc_Error : access Glib.Error.GError) return Glib.Gboolean;
      pragma Import (C, Internal, "g_file_start_mountable_finish");
      Acc_Error  : aliased Glib.Error.GError;
      Tmp_Return : Glib.Gboolean;
   begin
      Tmp_Return := Internal (Self, Result, Acc_Error'Access);
      Error := Acc_Error;
      return Tmp_Return /= 0;
   end Start_Mountable_Finish;

   --------------------
   -- Stop_Mountable --
   --------------------

   procedure Stop_Mountable
      (Self            : Gfile;
       Flags           : Glib.GEnums.GMount_Unmount_Flags;
       Mount_Operation : access Glib.GMountOperations.Gmount_Operation_Record'Class;
       Cancellable     : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback        : Gasync_Ready_Callback)
   is
   begin
      if Callback = null then
         C_G_File_Stop_Mountable (Self, Flags, Get_Object_Or_Null (GObject (Mount_Operation)), Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
      else
         C_G_File_Stop_Mountable (Self, Flags, Get_Object_Or_Null (GObject (Mount_Operation)), Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
      end if;
   end Stop_Mountable;

   ---------------------------
   -- Stop_Mountable_Finish --
   ---------------------------

   function Stop_Mountable_Finish
      (Self   : Gfile;
       Result : Glib.G_Async_Result;
       Error  : out Glib.Error.GError) return Boolean
   is
      function Internal
         (Self      : Gfile;
          Result    : Glib.G_Async_Result;
          Acc_Error : access Glib.Error.GError) return Glib.Gboolean;
      pragma Import (C, Internal, "g_file_stop_mountable_finish");
      Acc_Error  : aliased Glib.Error.GError;
      Tmp_Return : Glib.Gboolean;
   begin
      Tmp_Return := Internal (Self, Result, Acc_Error'Access);
      Error := Acc_Error;
      return Tmp_Return /= 0;
   end Stop_Mountable_Finish;

   ------------------------------
   -- Supports_Thread_Contexts --
   ------------------------------

   function Supports_Thread_Contexts (Self : Gfile) return Boolean is
      function Internal (Self : Gfile) return Glib.Gboolean;
      pragma Import (C, Internal, "g_file_supports_thread_contexts");
   begin
      return Internal (Self) /= 0;
   end Supports_Thread_Contexts;

   -----------
   -- Trash --
   -----------

   function Trash
      (Self        : Gfile;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Error       : out Glib.Error.GError) return Boolean
   is
      function Internal
         (Self        : Gfile;
          Cancellable : System.Address;
          Acc_Error   : access Glib.Error.GError) return Glib.Gboolean;
      pragma Import (C, Internal, "g_file_trash");
      Acc_Error  : aliased Glib.Error.GError;
      Tmp_Return : Glib.Gboolean;
   begin
      Tmp_Return := Internal (Self, Get_Object_Or_Null (GObject (Cancellable)), Acc_Error'Access);
      Error := Acc_Error;
      return Tmp_Return /= 0;
   end Trash;

   -----------------
   -- Trash_Async --
   -----------------

   procedure Trash_Async
      (Self        : Gfile;
       Io_Priority : Glib.Gint;
       Cancellable : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback    : Gasync_Ready_Callback)
   is
   begin
      if Callback = null then
         C_G_File_Trash_Async (Self, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
      else
         C_G_File_Trash_Async (Self, Io_Priority, Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
      end if;
   end Trash_Async;

   ------------------
   -- Trash_Finish --
   ------------------

   function Trash_Finish
      (Self   : Gfile;
       Result : Glib.G_Async_Result;
       Error  : out Glib.Error.GError) return Boolean
   is
      function Internal
         (Self      : Gfile;
          Result    : Glib.G_Async_Result;
          Acc_Error : access Glib.Error.GError) return Glib.Gboolean;
      pragma Import (C, Internal, "g_file_trash_finish");
      Acc_Error  : aliased Glib.Error.GError;
      Tmp_Return : Glib.Gboolean;
   begin
      Tmp_Return := Internal (Self, Result, Acc_Error'Access);
      Error := Acc_Error;
      return Tmp_Return /= 0;
   end Trash_Finish;

   --------------------------------------
   -- Unmount_Mountable_With_Operation --
   --------------------------------------

   procedure Unmount_Mountable_With_Operation
      (Self            : Gfile;
       Flags           : Glib.GEnums.GMount_Unmount_Flags;
       Mount_Operation : access Glib.GMountOperations.Gmount_Operation_Record'Class;
       Cancellable     : access Glib.Cancellable.Gcancellable_Record'Class;
       Callback        : Gasync_Ready_Callback)
   is
   begin
      if Callback = null then
         C_G_File_Unmount_Mountable_With_Operation (Self, Flags, Get_Object_Or_Null (GObject (Mount_Operation)), Get_Object_Or_Null (GObject (Cancellable)), System.Null_Address, System.Null_Address);
      else
         C_G_File_Unmount_Mountable_With_Operation (Self, Flags, Get_Object_Or_Null (GObject (Mount_Operation)), Get_Object_Or_Null (GObject (Cancellable)), Internal_Gasync_Ready_Callback'Address, To_Address (Callback));
      end if;
   end Unmount_Mountable_With_Operation;

   ---------------------------------------------
   -- Unmount_Mountable_With_Operation_Finish --
   ---------------------------------------------

   function Unmount_Mountable_With_Operation_Finish
      (Self   : Gfile;
       Result : Glib.G_Async_Result;
       Error  : out Glib.Error.GError) return Boolean
   is
      function Internal
         (Self      : Gfile;
          Result    : Glib.G_Async_Result;
          Acc_Error : access Glib.Error.GError) return Glib.Gboolean;
      pragma Import (C, Internal, "g_file_unmount_mountable_with_operation_finish");
      Acc_Error  : aliased Glib.Error.GError;
      Tmp_Return : Glib.Gboolean;
   begin
      Tmp_Return := Internal (Self, Result, Acc_Error'Access);
      Error := Acc_Error;
      return Tmp_Return /= 0;
   end Unmount_Mountable_With_Operation_Finish;

   -------------------------
   -- New_Build_Filenamev --
   -------------------------

   function New_Build_Filenamev
      (Args : GNAT.Strings.String_List) return Gfile
   is
      function Internal (Args : Gtkada.Types.chars_ptr_array) return Gfile;
      pragma Import (C, Internal, "g_file_new_build_filenamev");
      Tmp_Args   : Gtkada.Types.chars_ptr_array := From_String_List (Args);
      Tmp_Return : Gfile;
   begin
      Tmp_Return := Internal (Tmp_Args);
      Gtkada.Types.Free (Tmp_Args);
      return Tmp_Return;
   end New_Build_Filenamev;

   -----------------------------
   -- New_For_Commandline_Arg --
   -----------------------------

   function New_For_Commandline_Arg (Arg : UTF8_String) return Gfile is
      function Internal (Arg : Gtkada.Types.Chars_Ptr) return Gfile;
      pragma Import (C, Internal, "g_file_new_for_commandline_arg");
      Tmp_Arg    : Gtkada.Types.Chars_Ptr := New_String (Arg);
      Tmp_Return : Gfile;
   begin
      Tmp_Return := Internal (Tmp_Arg);
      Free (Tmp_Arg);
      return Tmp_Return;
   end New_For_Commandline_Arg;

   -------------------------------------
   -- New_For_Commandline_Arg_And_Cwd --
   -------------------------------------

   function New_For_Commandline_Arg_And_Cwd
      (Arg : UTF8_String;
       Cwd : UTF8_String) return Gfile
   is
      function Internal
         (Arg : Gtkada.Types.Chars_Ptr;
          Cwd : Gtkada.Types.Chars_Ptr) return Gfile;
      pragma Import (C, Internal, "g_file_new_for_commandline_arg_and_cwd");
      Tmp_Arg    : Gtkada.Types.Chars_Ptr := New_String (Arg);
      Tmp_Cwd    : Gtkada.Types.Chars_Ptr := New_String (Cwd);
      Tmp_Return : Gfile;
   begin
      Tmp_Return := Internal (Tmp_Arg, Tmp_Cwd);
      Free (Tmp_Cwd);
      Free (Tmp_Arg);
      return Tmp_Return;
   end New_For_Commandline_Arg_And_Cwd;

   ------------------
   -- New_For_Path --
   ------------------

   function New_For_Path (Path : UTF8_String) return Gfile is
      function Internal (Path : Gtkada.Types.Chars_Ptr) return Gfile;
      pragma Import (C, Internal, "g_file_new_for_path");
      Tmp_Path   : Gtkada.Types.Chars_Ptr := New_String (Path);
      Tmp_Return : Gfile;
   begin
      Tmp_Return := Internal (Tmp_Path);
      Free (Tmp_Path);
      return Tmp_Return;
   end New_For_Path;

   -----------------
   -- New_For_Uri --
   -----------------

   function New_For_Uri (URI : UTF8_String) return Gfile is
      function Internal (URI : Gtkada.Types.Chars_Ptr) return Gfile;
      pragma Import (C, Internal, "g_file_new_for_uri");
      Tmp_URI    : Gtkada.Types.Chars_Ptr := New_String (URI);
      Tmp_Return : Gfile;
   begin
      Tmp_Return := Internal (Tmp_URI);
      Free (Tmp_URI);
      return Tmp_Return;
   end New_For_Uri;

   -------------
   -- New_Tmp --
   -------------

   function New_Tmp
      (Tmpl     : UTF8_String := "";
       Iostream : out Glib.File_IO_Stream.Gfile_Iostream;
       Error    : out Glib.Error.GError) return Gfile
   is
      function Internal
         (Tmpl         : Gtkada.Types.Chars_Ptr;
          Acc_Iostream : access System.Address;
          Acc_Error    : access Glib.Error.GError) return Gfile;
      pragma Import (C, Internal, "g_file_new_tmp");
      Acc_Iostream        : aliased Glib.File_IO_Stream.Gfile_Iostream;
      Acc_Error           : aliased Glib.Error.GError;
      Tmp_Tmpl            : Gtkada.Types.Chars_Ptr;
      Tmp_Acc_Iostream    : aliased System.Address;
      Stub_Gfile_Iostream : Glib.File_IO_Stream.Gfile_Iostream_Record;
      Tmp_Return          : Gfile;
   begin
      Tmp_Tmpl :=
        (if Tmpl = ""
         then Gtkada.Types.Null_Ptr
         else New_String (Tmpl));
      Tmp_Return := Internal (Tmp_Tmpl, Tmp_Acc_Iostream'Access, Acc_Error'Access);
      Acc_Iostream := Glib.File_IO_Stream.Gfile_Iostream (Get_User_Data (Tmp_Acc_Iostream, Stub_Gfile_Iostream));
      Iostream := Acc_Iostream;
      Error := Acc_Error;
      Free (Tmp_Tmpl);
      return
        (if Error = null
         then Tmp_Return
         else Null_Gfile);
   end New_Tmp;

   --------------------
   -- New_Tmp_Finish --
   --------------------

   function New_Tmp_Finish
      (Result   : Glib.G_Async_Result;
       Iostream : out Glib.File_IO_Stream.Gfile_Iostream;
       Error    : out Glib.Error.GError) return Gfile
   is
      function Internal
         (Result       : Glib.G_Async_Result;
          Acc_Iostream : access System.Address;
          Acc_Error    : access Glib.Error.GError) return Gfile;
      pragma Import (C, Internal, "g_file_new_tmp_finish");
      Acc_Iostream        : aliased Glib.File_IO_Stream.Gfile_Iostream;
      Acc_Error           : aliased Glib.Error.GError;
      Tmp_Acc_Iostream    : aliased System.Address;
      Stub_Gfile_Iostream : Glib.File_IO_Stream.Gfile_Iostream_Record;
      Tmp_Return          : Gfile;
   begin
      Tmp_Return := Internal (Result, Tmp_Acc_Iostream'Access, Acc_Error'Access);
      Acc_Iostream := Glib.File_IO_Stream.Gfile_Iostream (Get_User_Data (Tmp_Acc_Iostream, Stub_Gfile_Iostream));
      Iostream := Acc_Iostream;
      Error := Acc_Error;
      return
        (if Error = null
         then Tmp_Return
         else Null_Gfile);
   end New_Tmp_Finish;

   ----------------
   -- Parse_Name --
   ----------------

   function Parse_Name (Parse_Name : UTF8_String) return Gfile is
      function Internal (Parse_Name : Gtkada.Types.Chars_Ptr) return Gfile;
      pragma Import (C, Internal, "g_file_parse_name");
      Tmp_Parse_Name : Gtkada.Types.Chars_Ptr := New_String (Parse_Name);
      Tmp_Return     : Gfile;
   begin
      Tmp_Return := Internal (Tmp_Parse_Name);
      Free (Tmp_Parse_Name);
      return Tmp_Return;
   end Parse_Name;

   function "+" (W : Gfile) return Gfile is
   begin
      return W;
   end "+";

end Glib.GFile;
