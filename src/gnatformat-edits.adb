--
--  Copyright (C) 2025, AdaCore
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
--

with Ada.Characters.Latin_1;
with Ada.Containers.Indefinite_Ordered_Maps;
with Ada.Containers.Vectors;
with Ada.Directories;

with VSS.Characters;
with VSS.Characters.Latin;
with VSS.Strings.Conversions;
with VSS.String_Vectors;
with VSS.Strings.Cursors.Iterators.Characters;
with VSS.Strings.Cursors.Iterators.Lines;

with Gnatformat.Encodings;
with Gnatformat.Helpers;

package body Gnatformat.Edits is
   package Positive_Vectors is new Ada.Containers.Vectors (Positive, Positive);

   subtype Positive_Vector is Positive_Vectors.Vector;

   use type Ada.Strings.Unbounded.Unbounded_String;

   package File_Name_To_Source_Maps is new
     Ada.Containers.Indefinite_Ordered_Maps
       (Key_Type     => Source_Path_Type,
        Element_Type => Ada.Strings.Unbounded.Unbounded_String);

   subtype File_Name_To_Source_Map is File_Name_To_Source_Maps.Map;

   function Apply_Edits
     (Edits : Formatting_Edits_Type; Charset : String)
      return File_Name_To_Source_Map;
   --  Decode each file using Charset and apply its edits in memory.

   procedure Compute_Line_Length
     (Line        : VSS.Strings.Virtual_String;
      Length      : out Natural;
      Tabs_Length : out Positive_Vector);
   --  Computes Line's Length by iterating through each character and
   --  considering that each VSS.Characters.Latin.Character_Tabulation has a
   --  maximum length of 8. The length of each
   --  VSS.Characters.Latin.Character_Tabulation also appended to Tabs_Length.

   -----------------
   -- Apply_Edits --
   -----------------

   procedure Apply_Edits
     (Edits : Formatting_Edits_Type; Charset : String := "utf-8")
   is
      use File_Name_To_Source_Maps;

      File_Edits   : constant File_Name_To_Source_Map :=
        Apply_Edits (Edits, Charset);
      Edits_Cursor : Cursor := File_Edits.First;

   begin
      if File_Edits.Is_Empty then
         return;
      end if;

      while Has_Element (Edits_Cursor) loop
         declare
            Buffer : constant Ada.Strings.Unbounded.Unbounded_String :=
              Element (Edits_Cursor);

         begin
            --  Encode the edited source back into the same Charset used to
            --  decode it, so that its encoding is preserved.

            Gnatformat.Helpers.Write
              (Key (Edits_Cursor),
               Gnatformat.Encodings.Encode (Buffer, Charset));

         exception
            when E : others =>
               Gnatformat_Trace.Trace (E);
         end;

         Next (Edits_Cursor);
      end loop;
   end Apply_Edits;

   -----------------
   -- Apply_Edits --
   -----------------

   function Apply_Edits
     (Edits : Formatting_Edits_Type; Charset : String)
      return File_Name_To_Source_Map
   is
      use Formatting_Edit_Hashed_Maps;

      Result : File_Name_To_Source_Map;
   begin
      for Position in Edits.Iterate loop
         declare
            File_Name : constant String := Key (Position);
            Source    : Ada.Strings.Unbounded.Unbounded_String;
         begin
            if not Edits (Position).Is_Empty then
               Source :=
                 Gnatformat.Encodings.Decode
                   (Gnatformat.Helpers.Read_To_Unbounded_String (File_Name),
                    Charset);
               Result.Insert
                 (File_Name, Apply_Edits (Source, Edits (Position)));
            end if;
         exception
            when E : others =>
               Gnatformat_Trace.Trace (E);
         end;
      end loop;

      return Result;
   end Apply_Edits;

   -----------------
   -- Apply_Edits --
   -----------------

   function Apply_Edits
     (Source : Ada.Strings.Unbounded.Unbounded_String;
      Edits  : Text_Edit_Ordered_Set)
      return Ada.Strings.Unbounded.Unbounded_String
   is
      Input_Buffer  : constant VSS.Strings.Virtual_String :=
        VSS.Strings.Conversions.To_Virtual_String (Source);
      Output_Buffer : VSS.Strings.Virtual_String;

      Lines          : constant VSS.String_Vectors.Virtual_String_Vector :=
        Input_Buffer.Split_Lines (Keep_Terminator => True);
      Lines_Iterator : constant VSS.String_Vectors.Reversible_Iterator :=
        VSS.String_Vectors.Iterate (Lines);
      Lines_Cursor   : VSS.String_Vectors.Cursor :=
        VSS.String_Vectors.Last (Lines_Iterator);

      Text_Edits_Cursor      : Text_Edit_Ordered_Sets.Cursor := Edits.Last;
      Current_Text_Edit      : Text_Edit_Type :=
        (if Text_Edit_Ordered_Sets.Has_Element (Text_Edits_Cursor)
         then Text_Edit_Ordered_Sets.Element (Text_Edits_Cursor)
         else No_Text_Edit);
      Skipping_Replaced_Text : Boolean := False;

      Current_Line_Number    : Natural;
      Current_Column_Number  : Natural;
      Current_Line           : VSS.Strings.Virtual_String;
      Current_Line_Length    : Natural;
      Current_Line_Tabs_Size : Positive_Vector;

      use type VSS.Characters.Virtual_Character;

      procedure Apply_Replacement_At_Position (Line, Column : Natural);
      --  The loop copies the source backwards. When (Line, Column) reaches
      --  the end of Current_Text_Edit's range, write its replacement text
      --  and make the loop skip the original text in that range. At the
      --  start of the range, let the loop copy the source again.

      -----------------------------------
      -- Apply_Replacement_At_Position --
      -----------------------------------

      procedure Apply_Replacement_At_Position (Line, Column : Natural) is
      begin
         while Current_Text_Edit /= No_Text_Edit loop
            if Line = Natural (Current_Text_Edit.Location.End_Line)
              and then Column = Natural (Current_Text_Edit.Location.End_Column)
            then
               Output_Buffer.Prepend
                 (VSS.Strings.Conversions.To_Virtual_String
                    (Current_Text_Edit.Text));
               Skipping_Replaced_Text := True;
            end if;

            exit when
              Line /= Natural (Current_Text_Edit.Location.Start_Line)
              or else
                Column /= Natural (Current_Text_Edit.Location.Start_Column);

            Skipping_Replaced_Text := False;
            Text_Edit_Ordered_Sets.Previous (Text_Edits_Cursor);
            Current_Text_Edit :=
              (if Text_Edit_Ordered_Sets.Has_Element (Text_Edits_Cursor)
               then Text_Edit_Ordered_Sets.Element (Text_Edits_Cursor)
               else No_Text_Edit);
         end loop;
      end Apply_Replacement_At_Position;

   begin
      if Edits.Is_Empty then
         return Source;
      end if;

      Current_Line_Tabs_Size.Reserve_Capacity (10);
      Current_Line_Number := Lines.Length;

      --  The exclusive end of a whole-file replacement has no character to
      --  visit. For "abc" it is 1:4; for "abc" followed by LF it is 2:1.
      if Input_Buffer.Is_Empty then
         Apply_Replacement_At_Position (1, 1);
      end if;

      while VSS.String_Vectors.Has_Element (Lines_Cursor) loop
         Current_Line := VSS.String_Vectors.Element (Lines, Lines_Cursor);

         Compute_Line_Length
           (Current_Line, Current_Line_Length, Current_Line_Tabs_Size);

         Current_Column_Number := Current_Line_Length;
         if Current_Line_Number = Lines.Length then
            if Input_Buffer.At_Last_Line.Has_Line_Terminator then
               Apply_Replacement_At_Position (Current_Line_Number + 1, 1);
            else
               Apply_Replacement_At_Position
                 (Current_Line_Number, Current_Line_Length + 1);
            end if;
         end if;

         declare
            Current_Line_Character_It :
              VSS.Strings.Cursors.Iterators.Characters.Character_Iterator :=
                Current_Line.After_Last_Character;

         begin
            while Current_Line_Character_It.Backward loop
               if Current_Line_Character_It.Element
                 = VSS.Characters.Latin.Character_Tabulation
               then
                  --  Compare edits with the tab's starting column.
                  Current_Column_Number :=
                    @ - Current_Line_Tabs_Size.Last_Element + 1;
                  Current_Line_Tabs_Size.Delete_Last;
               end if;

               if not Skipping_Replaced_Text then
                  Output_Buffer.Prepend (Current_Line_Character_It.Element);
               end if;

               Apply_Replacement_At_Position
                 (Current_Line_Number, Current_Column_Number);

               Current_Column_Number := @ - 1;
            end loop;
         end;

         Lines_Cursor :=
           VSS.String_Vectors.Previous (Lines_Iterator, Lines_Cursor);
         Current_Line_Number := @ - 1;
      end loop;

      return VSS.Strings.Conversions.To_Unbounded_UTF_8_String (Output_Buffer);
   end Apply_Edits;

   -------------------------
   -- Compute_Line_Length --
   -------------------------

   procedure Compute_Line_Length
     (Line        : VSS.Strings.Virtual_String;
      Length      : out Natural;
      Tabs_Length : out Positive_Vector)
   is
      Character_It :
        VSS.Strings.Cursors.Iterators.Characters.Character_Iterator :=
          Line.Before_First_Character;

      use type VSS.Characters.Virtual_Character;

   begin
      Length := 0;
      Tabs_Length := Positive_Vectors.Empty_Vector;
      while Character_It.Forward loop
         if Character_It.Element = VSS.Characters.Latin.Character_Tabulation
         then
            Tabs_Length.Append (8 - (Length mod 8));
            Length := @ + (8 - (@ mod 8));
         else
            Length := @ + 1;
         end if;
      end loop;
   end Compute_Line_Length;

   -----------
   -- Image --
   -----------

   function Image (Edit : Gnatformat.Edits.Formatting_Edit_Type) return String
   is
      use Ada.Directories;
      use Ada.Strings.Unbounded;
      use Langkit_Support.Slocs;

   begin
      return
        Simple_Name (Edit.Unit.Get_Filename)
        & "("
        & Edit.Formatted_Node.Image
        & ") - "
        & Image (Edit.Text_Edit.Location)
        & Ada.Characters.Latin_1.LF
        & '^'
        & Ada.Characters.Latin_1.LF
        & To_String (Edit.Text_Edit.Text)
        & '$';
   end Image;

   ----------------------
   -- Insert_Text_Edit --
   ----------------------

   procedure Insert_Text_Edit
     (Map         : in out Formatting_Edit_Hashed_Maps.Map;
      Source_Path : Source_Path_Type;
      Text_Edit   : Text_Edit_Type) is
   begin
      if Map.Contains (Source_Path) then
         Map.Reference (Source_Path).Insert (Text_Edit);

      else
         declare
            Edits : Text_Edit_Ordered_Set;

         begin
            Edits.Insert (Text_Edit);
            Map.Insert (Source_Path, Edits);
         end;
      end if;
   end Insert_Text_Edit;

end Gnatformat.Edits;
