--  Graphene.Size tests for equality and GtkAda's copy-and-free helper.
--  No matching graphene_size C test exists in testsuite/c_tests/ to port.

with Ada.Command_Line;
with Ada.Unchecked_Conversion;
with System;

with Glib.Test;      use Glib.Test;
with Graphene.Size;  use Graphene.Size;
with Interfaces.C;   use Interfaces.C;

procedure Main is
   --  From_Object_Free calls g_free, so its temporary record must come from
   --  GLib's allocator rather than an Ada allocator.
   type Size_Access is access all Graphene_Size_T;
   function To_Size_Access is new Ada.Unchecked_Conversion
     (System.Address, Size_Access);
   function G_Malloc (Size : size_t) return System.Address;
   pragma Import (C, G_Malloc, "g_malloc");

   procedure Check_Float (Actual, Expected : C_float) is
   begin
      --  Graphene stores size components as single-precision floats.
      Assert_Cmpfloat_With_Epsilon
        (Glib.Gdouble (Actual), Glib.Gdouble (Expected), 0.0001);
   end Check_Float;

   --  From_Object_Free must preserve the copied components and consume the
   --  GLib-allocated input record.
   procedure Test_Copy_And_Free with Convention => C;
   procedure Test_Copy_And_Free is
      Bytes : constant size_t :=
        size_t (Graphene_Size_T'Size / System.Storage_Unit);
      Heap_Size : constant Size_Access :=
        To_Size_Access (G_Malloc (Bytes));
   begin
      --  Distinct nonzero dimensions make both fields observable after free.
      Heap_Size.all := (Width => -4.5, Height => 8.25);
      declare
         Copy : aliased Graphene_Size_T := From_Object_Free (Heap_Size);
      begin
         Check_Float (Copy.Width, -4.5);
         Check_Float (Copy.Height, 8.25);
      end;
   end Test_Copy_And_Free;

   --  Regression for graphene-size.bool-return-abi: Equal must return False
   --  when either component differs. The C function returns _Bool, but the
   --  defective binding reads a full Glib.Gboolean, so unspecified upper
   --  return-register bits can turn a false result into True.
   procedure Test_Equal with Convention => C;
   procedure Test_Equal is
      --  Aliased records and 'Access supply the pointers that Graphene's
      --  record-based API expects; these sizes need no heap allocation.
      A : aliased Graphene_Size_T := (Width => 4.0, Height => 8.0);
      B : aliased Graphene_Size_T := (Width => 4.0, Height => 8.0);
   begin
      Assert_True
        (Equal (A'Access, B'Access),
         "Equal must return True for identical size components");

      --  Keep widths equal to exercise a false result from the height check.
      B.Height := 16.0;
      Assert_False
        (Equal (A'Access, B'Access),
         "Equal must return False for sizes with different heights");

      B := (Width => 16.0, Height => 8.0);
      Assert_False
        (Equal (A'Access, B'Access),
         "Equal must return False for sizes with different widths");
   end Test_Equal;

begin
   Glib.Test.Init;
   Add_Func
     ("/graphene/size/copy-free",
      Test_Copy_And_Free'Unrestricted_Access);
   Add_Func ("/graphene/size/equal", Test_Equal'Unrestricted_Access);
   Ada.Command_Line.Set_Exit_Status (Glib.Test.Run);
end Main;
