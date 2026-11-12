--  Graphene.Euler tests for equality and GtkAda's copy-and-free helper.
--  No graphene_euler test exists in testsuite/c_tests/ to port.

with Ada.Command_Line;
with Ada.Unchecked_Conversion;
with System;

with Glib.Test;       use Glib.Test;
with Graphene.Euler;  use Graphene.Euler;
with Interfaces.C;    use Interfaces.C;

procedure Main is
   --  From_Object_Free releases storage with g_free, so give it a GLib
   --  allocation that is large and aligned enough for the Euler record.
   type Euler_Access is access all Graphene_Euler_T;
   function To_Euler_Access is new Ada.Unchecked_Conversion
     (System.Address, Euler_Access);
   function G_Malloc (Size : size_t) return System.Address;
   pragma Import (C, G_Malloc, "g_malloc");

   procedure Test_Copy_And_Free with Convention => C;
   procedure Test_Copy_And_Free is
      Bytes : constant size_t :=
        size_t (Graphene_Euler_T'Max_Size_In_Storage_Elements);
      Heap_Euler : constant Euler_Access :=
        To_Euler_Access (G_Malloc (Bytes));
      Ignored : access Graphene_Euler_T;
   begin
      --  Copy nonzero angles and a nondefault order, then read the returned
      --  record through public accessors after its original allocation is freed.
      Ignored := Init_With_Order
        (Heap_Euler, 10.0, 20.0, 30.0, Graphene_Euler_Order_Zyx);
      declare
         Copy : aliased Graphene_Euler_T := From_Object_Free (Heap_Euler);
      begin
         Assert_Cmpfloat_With_Epsilon
           (Glib.Gdouble (Get_X (Copy'Access)), 10.0, 0.0001);
         Assert_Cmpfloat_With_Epsilon
           (Glib.Gdouble (Get_Y (Copy'Access)), 20.0, 0.0001);
         Assert_Cmpfloat_With_Epsilon
           (Glib.Gdouble (Get_Z (Copy'Access)), 30.0, 0.0001);
         --  The deprecated Zyx order is returned as its canonical Szyx alias.
         Assert_True (Get_Order (Copy'Access) = Graphene_Euler_Order_Szyx);
      end;
   end Test_Copy_And_Free;

   procedure Test_Equal with Convention => C;
   procedure Test_Equal is
      --  Aliased records let the public initializers and Equal take 'Access.
      A, B : aliased Graphene_Euler_T;
      Ignored : access Graphene_Euler_T;
   begin
      Ignored := Init_With_Order
        (A'Access, 10.0, 20.0, 30.0, Graphene_Euler_Order_Sxyz);
      Ignored := Init_From_Euler (B'Access, A'Access);
      Assert_True
        (Equal (A'Access, B'Access),
         "Equal must return true for identical Euler angles and order");

      --  Regression for graphene-euler.bool-return-abi: C returns _Bool,
      --  whereas the binding reads a wider Gboolean. Unspecified upper bits
      --  can turn false into true. Distinct angles in the same order must
      --  compare unequal, as promised by graphene_euler_equal.
      Ignored := Init_With_Order
        (B'Access, 40.0, 50.0, 60.0, Graphene_Euler_Order_Sxyz);
      Assert_False
        (Equal (A'Access, B'Access),
         "Equal must return false for different Euler angles");
   end Test_Equal;

begin
   Glib.Test.Init;
   Add_Func
     ("/graphene/euler/copy-free",
      Test_Copy_And_Free'Unrestricted_Access);
   Add_Func ("/graphene/euler/equal", Test_Equal'Unrestricted_Access);
   Ada.Command_Line.Set_Exit_Status (Glib.Test.Run);
end Main;
