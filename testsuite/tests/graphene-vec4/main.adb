--  Test GtkAda's Graphene.Vec4 comparisons and copy-and-free helper.
--  No matching C test for graphene_vec4 exists in testsuite/c_tests/.

with Ada.Command_Line;
with Ada.Unchecked_Conversion;
with System;

with Glib.Test;     use Glib.Test;
with Graphene.Vec4; use Graphene.Vec4;
with Interfaces.C;  use Interfaces.C;

procedure Main is
   --  From_Object_Free releases its input with g_free, so allocate the
   --  temporary vector with GLib's allocator rather than an Ada allocator.
   type Vec4_Access is access all Graphene_Vec4_T;
   function To_Vec4_Access is new Ada.Unchecked_Conversion
     (System.Address, Vec4_Access);
   function G_Malloc (Size : size_t) return System.Address;
   pragma Import (C, G_Malloc, "g_malloc");

   --  Graphene stores vector components as single-precision floats.
   procedure Check_Float (Actual, Expected : C_float) is
   begin
      Assert_Cmpfloat_With_Epsilon
        (Glib.Gdouble (Actual), Glib.Gdouble (Expected), 0.0001);
   end Check_Float;

   --  The helper returns a value copy and consumes the GLib allocation.
   procedure Test_Copy_And_Free with Convention => C;
   procedure Test_Copy_And_Free is
      Bytes : constant size_t :=
        size_t (Graphene_Vec4_T'Size / System.Storage_Unit);
      Heap_Vec4 : constant Vec4_Access :=
        To_Vec4_Access (G_Malloc (Bytes));
   begin
      --  Distinct components make it possible to verify the full copy after
      --  the original allocation has been released.
      declare
         Initialized : access Graphene_Vec4_T :=
           Init (Heap_Vec4, -4.5, 8.25, 2.75, -1.5);
      begin
         Check_Float (Get_X (Initialized), -4.5);
         Check_Float (Get_Y (Initialized), 8.25);
         Check_Float (Get_Z (Initialized), 2.75);
         Check_Float (Get_W (Initialized), -1.5);
      end;

      declare
         Copy : aliased Graphene_Vec4_T := From_Object_Free (Heap_Vec4);
      begin
         Check_Float (Get_X (Copy'Access), -4.5);
         Check_Float (Get_Y (Copy'Access), 8.25);
         Check_Float (Get_Z (Copy'Access), 2.75);
         Check_Float (Get_W (Copy'Access), -1.5);
      end;
   end Test_Copy_And_Free;

   --  Regression for graphene-vec4.bool-return-abi: Equal must preserve
   --  both true and false C _Bool results, rather than reading a gboolean.
   procedure Test_Equality with Convention => C;
   procedure Test_Equality is
      First, Same, Different : aliased Graphene_Vec4_T;
      Ignored : access Graphene_Vec4_T;
   begin
      --  Aliased locals supply the access parameters; Init returns its input
      --  pointer, which is unused here. No heap allocation is needed.
      Ignored := Init (First'Access, 1.0, -2.0, 3.5, -4.0);
      Ignored := Init (Same'Access, 1.0, -2.0, 3.5, -4.0);
      Ignored := Init (Different'Access, 1.5, -2.0, 3.5, -4.0);
      Assert_True
        (Equal (First'Access, Same'Access),
         "Vec4.Equal must return True for identical components");
      Assert_False
        (Equal (First'Access, Different'Access),
         "Vec4.Equal must return False for different components");
   end Test_Equality;

   --  Regression for graphene-vec4.bool-return-abi: a distance of 0.5 is
   --  outside epsilon 0.1. Importing C _Bool as a 32-bit gboolean can turn
   --  that false result into True by inspecting undefined upper bits.
   procedure Test_Near with Convention => C;
   procedure Test_Near is
      First, Different : aliased Graphene_Vec4_T;
      Ignored : access Graphene_Vec4_T;
   begin
      --  Pass aliased stack vectors via 'Access, as the public binding needs.
      Ignored := Init (First'Access, 1.0, -2.0, 3.5, -4.0);
      Ignored := Init (Different'Access, 1.5, -2.0, 3.5, -4.0);
      Assert_True
        (Near (First'Access, Different'Access, 0.6),
         "Vec4.Near must return True within epsilon 0.6");
      Assert_False
        (Near (First'Access, Different'Access, 0.1),
         "Vec4.Near must return False for distance 0.5 and epsilon 0.1");
   end Test_Near;

begin
   Glib.Test.Init;
   Add_Func
     ("/graphene/vec4/copy-free", Test_Copy_And_Free'Unrestricted_Access);
   --  Unrestricted_Access registers nested C-convention callbacks with GLib.
   Add_Func
     ("/graphene/vec4/equality", Test_Equality'Unrestricted_Access);
   Add_Func
     ("/graphene/vec4/near", Test_Near'Unrestricted_Access);
   Ada.Command_Line.Set_Exit_Status (Glib.Test.Run);
end Main;
