with Ada.Characters.Latin_1;
with Ada.Strings.Unbounded;  use Ada.Strings.Unbounded;
with Ada.Text_IO;            use Ada.Text_IO;

with Gnatformat.Configuration; use Gnatformat.Configuration;
with Gnatformat.Edits;         use Gnatformat.Edits;
with Gnatformat.Formatting;    use Gnatformat.Formatting;
with Gnatformat.Helpers;

with Langkit_Support.Slocs; use Langkit_Support.Slocs;
with Libadalang.Analysis;   use Libadalang.Analysis;

procedure Test is
   LF       : constant Character := Ada.Characters.Latin_1.LF;
   Filename : constant String := "demo.ads";
   Context  : constant Analysis_Context := Create_Context;

   procedure Check (Value, EOL : String; Final_Newline : Boolean);

   procedure Check (Value, EOL : String; Final_Newline : Boolean) is
      Source : constant Unbounded_String :=
        To_Unbounded_String
          ("-- header" & EOL
           & "with Ada.Text_IO;" & EOL
           & "package Demo is" & EOL
           & " S:constant String:=""" & Value & """;" & EOL
           & "end Demo;" & EOL
           & "-- footer" & (if Final_Newline then EOL else ""));
      Unit : constant Analysis_Unit :=
        Context.Get_From_Buffer (Filename, Buffer => Source);
      Expected : constant Unbounded_String :=
        Format (Unit, Default_Format_Options, Default_Unparsing_Configuration);
      EOF : constant Source_Location :=
        (if Final_Newline then (7, 1) else (6, 10));

      --  The explicit selection excludes the header and footer, but spans
      --  the with clause and the package. Formatting their common parent
      --  must replace the same text as formatting the whole file.
      Selections : constant array (1 .. 2) of Source_Location_Range :=
        [Make_Range ((2, 1), (5, 9)), No_Source_Location_Range];
   begin
      pragma Assert (Source /= Expected);
      for Selection of Selections loop
         declare
            Edit : constant Formatting_Edit_Type :=
              Range_Format
                (Unit, Selection, Default_Format_Options,
                 Default_Unparsing_Configuration);
            Edits : constant Text_Edit_Ordered_Set := [Edit.Text_Edit];
            Files : Formatting_Edits_Type;
         begin
            pragma Assert (Edit.Formatted_Node = Unit.Root);
            pragma Assert (Edit.Text_Edit.Location = Make_Range ((1, 1), EOF));
            pragma Assert (Edit.Text_Edit.Text = Expected);
            pragma Assert (Apply_Edits (Source, Edits) = Expected);

            Gnatformat.Helpers.Write (Filename, Source);
            Files.Insert (Filename, Edits);
            Apply_Edits (Files);
            pragma
              Assert
                (Gnatformat.Helpers.Read_To_Unbounded_String (Filename)
                 = Expected);
         end;
      end loop;
   end Check;
begin
   Check ("plain string", "" & LF, True);
   Check ("--!format off", "" & LF, True);
   Check ("--!format off", Ada.Characters.Latin_1.CR & LF, True);
   Check ("--!format off", "" & LF, False);
   Put_Line ("Whole-file replacement includes the header and footer: OK");
end Test;
