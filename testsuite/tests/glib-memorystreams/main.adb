--  Simple test of the Glib.Memory_*_Stream and base classes
with Ada.Command_Line;

with Interfaces.C;
with Glib;                      use Glib;
with Glib.Test;
with Gtkada.Types;

with Glib.GEnums;
with Glib.IO_Stream;            use Glib.IO_Stream;
with Glib.Simple_IO_Stream;
with Glib.Memory_Input_Stream;  use Glib.Memory_Input_Stream;
with Glib.Memory_Output_Stream; use Glib.Memory_Output_Stream;
with Glib.Bytes;
with Glib.Error;

with System;

procedure Main is
   use Glib.Test;
   use type System.Address;

   procedure Base_Test
   with Convention => C;

   In_Stream1     : Glib.Memory_Input_Stream.Gmemory_Input_Stream;
   In_Stream2     : Glib.Memory_Input_Stream.Gmemory_Input_Stream;
   In_Stream3     : Glib.Memory_Input_Stream.Gmemory_Input_Stream;
   In_Stream4     : Glib.Memory_Input_Stream.Gmemory_Input_Stream;
   In_Stream5     : Glib.Memory_Input_Stream.Gmemory_Input_Stream;

   Data           : Glib.Guint8_Array(1 .. 5) := (1, 2, 3, 4, 5);
   D              : Glib.Guint8_Array(1 .. 10);
   Bytes          : Glib.Bytes.Gbytes;
   Error          : Glib.Error.GError;

   function C_Malloc (Size : Gsize) return System.Address
     with Import => True, Convention => C, External_Name => "malloc";

   function C_Realloc (Ptr : System.Address; Size : Gsize) return System.Address
      with Import => True, Convention => C, External_Name => "realloc";

   function Realloc (Ptr : System.Address; Size : Gsize) return System.Address is
     (C_Realloc (Ptr, Size)) with Convention => C;

   procedure Base_Test is
   begin
      Assert_True (Glib.IO_Stream.Get_Type /= 0);
      Assert_True (Glib.Simple_IO_Stream.Get_Type /= 0);
      Assert_True (Glib.Memory_Input_Stream.Get_Type /= 0);
      Assert_True (Glib.Memory_Output_Stream.Get_Type /= 0);

      G_New (In_Stream1);

      Glib.Bytes.G_New (Bytes, Data, 5);

      G_New_From_Bytes (In_Stream2, Bytes);
      Assert_True (In_Stream2.Read (D, null, Error) = 5);
      Assert_True (D(1 .. 5) = Data);

      In_Stream3 := Gmemory_Input_Stream_New_From_Bytes (Bytes);
      Assert_True (In_Stream3.Read (D, null, Error) = 5);
      Assert_True (D(1 .. 5) = Data);

      G_New_From_Data (In_Stream4, Data, 5, null);
      Assert_True (In_Stream4.Read (D, null, Error) = 5);
      Assert_True (D(1 .. 5) = Data);

      In_Stream5 := Gmemory_Input_Stream_New_From_Data (Data, 5, null);
      Assert_True (In_Stream5.Read (D, null, Error) = 5);
      Assert_True (D(1 .. 5) = Data);

      In_Stream1.Add_Bytes (Bytes);
      In_Stream1.Add_Data (Data, 5, null);
      Assert_True (In_Stream1.Read (D, null, Error) = 10);
      Assert_True (D = Data & Data);

      declare
         Out_Stream : Glib.Memory_Output_Stream.Gmemory_Output_Stream;
      begin
         G_New (Out_Stream, C_Malloc (10), 10, Realloc'Unrestricted_Access, null);
         Assert_True (Out_Stream.Get_Data /= System.Null_Address);
         Assert_True (Out_Stream.Get_Data_Size = 0);
         Assert_True (Out_Stream.Get_Size = 10);

         Assert_True (Out_Stream.Close (null, Error));
         Assert_True (Out_Stream.Steal_Data /= System.Null_Address);
      end;

      declare
         Out_Stream : Glib.Memory_Output_Stream.Gmemory_Output_Stream :=
           Gmemory_Output_Stream_New (C_Malloc (10), 10, Realloc'Unrestricted_Access, null);
         Bytes      : Glib.Bytes.Gbytes;
      begin
         Assert_True (Out_Stream.Close (null, Error));
         Bytes := Out_Stream.Steal_As_Bytes;
         Assert_True (Bytes.Get_Size = 0);
      end;

      declare
         Out_Stream : Glib.Memory_Output_Stream.Gmemory_Output_Stream;
      begin
         G_New_Resizable (Out_Stream);
         Assert_True (Out_Stream.Write ((1,2), null, Error) = 2);
         Assert_True (Out_Stream.Get_Data_Size = 2);
      end;

      declare
         Out_Stream : Glib.Memory_Output_Stream.Gmemory_Output_Stream :=
           Gmemory_Output_Stream_New_Resizable;
      begin
         Assert_True (Out_Stream.Write ((1,2), null, Error) = 2);
         Assert_True (Out_Stream.Get_Data_Size = 2);
      end;
   end Base_Test;

begin
   --  Initialize GLib before registering the ordinary and data-backed cases.
   Glib.Test.Init;
   Add_Func ("/glib-test/base", Base_Test'Unrestricted_Access);

   --  Return GLib's result so an unexpected test failure fails this test.
   Ada.Command_Line.Set_Exit_Status (Glib.Test.Run);
end Main;
