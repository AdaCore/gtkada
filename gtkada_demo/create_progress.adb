------------------------------------------------------------------------------
--               GtkAda - Ada12 binding for the Gimp Toolkit                --
--                                                                          --
--                     Copyright (C) 1998-2026, AdaCore                     --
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

with Glib.Object;       use Glib.Object;
with Gtk.Box;           use Gtk.Box;
with Gtk.Button;        use Gtk.Button;
with Gtk.Enums;         use Gtk.Enums;
with Gtk.Label;         use Gtk.Label;
with Gtk.Progress_Bar;  use Gtk.Progress_Bar;
with Gtk.Scale;         use Gtk.Scale;
with Gtk.Toggle_Button; use Gtk.Toggle_Button;
with Pango.Layout;      use Pango.Layout;

package body Create_Progress is
   function Help return String is
   begin
      return "A @bGtk_Progress_Bar@B shows a fraction between zero and one."
        & " Move the scale to update the bars; one displays a percentage,"
        & " the other uses custom text and ellipsization."
        & ASCII.LF
        & "When the amount of work is unknown, call @bPulse@B repeatedly"
        & " to advance an activity indicator. Click Pulse to try it."
        & " @bSet_Pulse_Step@B controls the size of each step.";
   end Help;

   procedure Pulse (Object : access GObject_Record'Class) is
   begin
      Gtk_Progress_Bar (Object).Pulse;
   end Pulse;

   procedure Run (Frame : access Gtk.Frame.Gtk_Frame_Record'Class) is
      Box      : Gtk_Box;
      Scale    : Gtk_Scale;
      Bar      : Gtk_Progress_Bar;
      Activity : Gtk_Progress_Bar;
      Inverted : Gtk_Toggle_Button;
      Button   : Gtk_Button;
   begin
      Frame.Set_Label ("Progress Bars");
      Gtk_New (Box, Orientation_Vertical, 12);
      Box.Set_Margin_Start (12);
      Box.Set_Margin_End (12);
      Box.Set_Margin_Top (12);
      Box.Set_Margin_Bottom (12);
      Frame.Set_Child (Box);

      Gtk_New_With_Range (Scale, Orientation_Horizontal, 0.0, 1.0, 0.01);
      Scale.Set_Draw_Value (True);
      Box.Append (Scale);
      Gtk_New_With_Label (Inverted, "Inverted");

      for Custom_Text in Boolean loop
         Gtk_New (Bar);
         Bar.Set_Show_Text (True);
         if Custom_Text then
            Bar.Set_Text ("Processing files — custom progress text");
            Bar.Set_Ellipsize (Ellipsize_End);
         end if;
         Box.Append (Bar);
         Scale.Get_Adjustment.Bind_Property ("value", Bar, "fraction");
         Inverted.Bind_Property ("active", Bar, "inverted");
      end loop;
      Box.Append (Inverted);
      Scale.Set_Value (0.4);

      Box.Append (Gtk_Label_New ("Activity mode (unknown total)"));
      Gtk_New (Activity);
      Activity.Set_Pulse_Step (0.1);
      Box.Append (Activity);
      Gtk_New (Button, "Pulse");
      Button.On_Clicked (Pulse'Access, Slot => Activity);
      Box.Append (Button);
   end Run;
end Create_Progress;
