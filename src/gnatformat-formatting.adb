--
--  Copyright (C) 2024-2025, AdaCore
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
--

with Ada.Characters.Conversions;
with Ada.Characters.Latin_1;
with Ada.Containers;
with Ada.Containers.Vectors;
with Ada.Directories;
with Ada.Strings.Wide_Wide_Fixed;

with Langkit_Support.Diagnostics; use Langkit_Support.Diagnostics;
with Langkit_Support.Text;
with Libadalang.Common;
with Libadalang.Generic_API;
with Prettier_Ada.Documents;      use Prettier_Ada.Documents;

package body Gnatformat.Formatting is

   use type Ada.Containers.Count_Type;

   function "+" (Source : String) return Ada.Strings.Unbounded.Unbounded_String
   renames Ada.Strings.Unbounded.To_Unbounded_String;

   type Marker_Kind is (Off, On);
   type Marker_Family is (None, Format_Marker, PP_Marker, Read_Only_Marker);
   subtype Known_Marker is
     Marker_Family range Format_Marker .. Read_Only_Marker;

   type Marker_Pair is
     array (Marker_Kind) of Ada.Strings.Unbounded.Unbounded_String;
   On_Off_Section_Markers : constant array (Known_Marker) of Marker_Pair :=
     [[+"--!format off", +"--!format on"],
      [+"--!pp off", +"--!pp on"],
      [+"--  begin read only", +"--  end read only"]];

   type Section_Boundary is record
      Family   : Known_Marker;
      Kind     : Marker_Kind;
      Position : Positive;
   end record;

   package Section_Boundaries is new
     Ada.Containers.Vectors (Positive, Section_Boundary);

   --  Read the same whole-line directives from Libadalang's decoded source
   --  and from the UTF-8 text returned by the formatter.
   generic
      type Code_Unit is (<>);
      type Line_Text is array (Positive range <>) of Code_Unit;
      with function From_ASCII (S : String) return Line_Text;
   procedure Read_Marker_Line
     (Line           : Line_Text;
      Open_Section   : in out Marker_Family;
      Boundary_Index : out Natural;
      Unpaired_Count : in out Natural);
   --  In "   --!format off", Boundary_Index points to the first space:
   --  keep the original text from there. In "   --!format on", it points
   --  to the first dash: keep the three spaces, then resume formatted text.
   --  Zero means this line neither opens nor closes a section.

   ----------------------
   -- Read_Marker_Line --
   ----------------------

   procedure Read_Marker_Line
     (Line           : Line_Text;
      Open_Section   : in out Marker_Family;
      Boundary_Index : out Natural;
      Unpaired_Count : in out Natural)
   is
      Space : constant Code_Unit := Code_Unit'Val (Character'Pos (' '));
      Tab   : constant Code_Unit :=
        Code_Unit'Val (Character'Pos (Ada.Characters.Latin_1.HT));
      LF    : constant Code_Unit :=
        Code_Unit'Val (Character'Pos (Ada.Characters.Latin_1.LF));
      CR    : constant Code_Unit :=
        Code_Unit'Val (Character'Pos (Ada.Characters.Latin_1.CR));
      Dash  : constant Code_Unit := Code_Unit'Val (Character'Pos ('-'));
      First : Positive := Line'First;
      Last  : Natural := Line'Last;
   begin
      Boundary_Index := 0;

      --  Only whole-line comments can be markers. Skip the indentation.
      while First <= Last and then Line (First) in Space | Tab loop
         First := First + 1;
      end loop;

      if First >= Last
        or else Line (First) /= Dash
        or else Line (First + 1) /= Dash
      then
         return;
      end if;

      --  Line terminators are not part of the directive.
      if Line (Last) = LF then
         Last := Last - 1;
      end if;

      if Line (Last) = CR then
         Last := Last - 1;
      end if;

      while Last > First and then Line (Last) in Space | Tab loop
         Last := Last - 1;
      end loop;

      for Family in Known_Marker loop
         for Kind in Marker_Kind loop
            declare
               Spelling : Ada.Strings.Unbounded.Unbounded_String renames
                 On_Off_Section_Markers (Family) (Kind);
            begin
               if Last - First + 1 = Ada.Strings.Unbounded.Length (Spelling)
                 and then
                   Line (First .. Last)
                   = From_ASCII (Ada.Strings.Unbounded.To_String (Spelling))
               then
                  case Kind is
                     when Off =>
                        --  Ignore a repeated Off, but do not nest families.
                        if Open_Section = None then
                           Open_Section := Family;
                           Boundary_Index := Line'First;
                        elsif Open_Section /= Family then
                           raise Off_On_Invalid_Marker
                             with
                               "On / Off marker section mismatch, expected """
                               & Ada.Strings.Unbounded.To_String
                                   (On_Off_Section_Markers (Open_Section) (On))
                               & """, found """
                               & Ada.Strings.Unbounded.To_String (Spelling)
                               & """";
                        end if;

                     when On =>
                        if Open_Section = Family then
                           Open_Section := None;
                           Boundary_Index := First;
                        else
                           --  Count an unmatched On without closing a section.
                           Unpaired_Count := Unpaired_Count + 1;
                        end if;
                  end case;

                  return;
               end if;
            end;
         end loop;
      end loop;
   end Read_Marker_Line;

   ---------------
   -- As_String --
   ---------------

   function As_String (S : String) return String
   is (S);

   procedure Read_UTF8_Marker is new
     Read_Marker_Line (Character, String, As_String);
   procedure Read_Source_Marker is new
     Read_Marker_Line
       (Wide_Wide_Character,
        Wide_Wide_String,
        Ada.Characters.Conversions.To_Wide_Wide_String);

   function Find_Boundaries
     (Source         : String;
      Initially_Open : Marker_Family;
      Unpaired_Count : out Natural) return Section_Boundaries.Vector;
   --  Positions are byte indices in Source. An initial Off boundary at the
   --  start of a fragment represents a section opened before that fragment.

   function Restore_Off_On_Sections
     (Original_Source  : Ada.Strings.Unbounded.Unbounded_String;
      Formatted_Source : Ada.Strings.Unbounded.Unbounded_String;
      Initially_Open   : Marker_Family;
      Unpaired_Count   : out Natural)
      return Ada.Strings.Unbounded.Unbounded_String;

   function Contains_Off_On_Markers
     (Source : Langkit_Support.Text.Text_Type) return Boolean;
   --  Checks if Source contains any of the On_Off_Section_Markers substrings.

   -----------------------------
   -- Contains_Off_On_Markers --
   -----------------------------

   function Contains_Off_On_Markers
     (Source : Langkit_Support.Text.Text_Type) return Boolean is
   begin
      for Markers of On_Off_Section_Markers loop
         for Kind in Marker_Kind loop
            if Ada.Strings.Wide_Wide_Fixed.Index
                 (Source,
                  Langkit_Support.Text.To_Text
                    (Ada.Strings.Unbounded.To_String (Markers (Kind))))
              /= 0
            then
               return True;
            end if;
         end loop;
      end loop;

      return False;
   end Contains_Off_On_Markers;

   ------------
   -- Format --
   ------------

   function Format
     (Unit           : Libadalang.Analysis.Analysis_Unit;
      Format_Options : Gnatformat.Configuration.Format_Options_Type;
      Configuration  :
        Langkit_Support.Generic_API.Unparsing.Unparsing_Configuration)
      return Ada.Strings.Unbounded.Unbounded_String
   is (Format
         (Libadalang.Generic_API.To_Generic_Unit (Unit),
          Gnatformat.Configuration.Into
            (Format_Options, Ada.Directories.Simple_Name (Unit.Get_Filename)),
          Configuration));

   ---------------------
   -- Find_Boundaries --
   ---------------------

   function Find_Boundaries
     (Source         : String;
      Initially_Open : Marker_Family;
      Unpaired_Count : out Natural) return Section_Boundaries.Vector
   is
      Result         : Section_Boundaries.Vector;
      Open_Section   : Marker_Family := Initially_Open;
      Line_Start     : Positive := Source'First;
      Line_End       : Natural;
      Boundary_Index : Natural;
      Previous       : Marker_Family;
   begin
      Unpaired_Count := 0;

      if Initially_Open /= None then
         --  The opening directive is before this fragment.
         Result.Append (Section_Boundary'(Initially_Open, Off, Source'First));
      end if;

      while Line_Start <= Source'Last loop
         Line_End := Line_Start;

         --  Include the LF if present; the last line may have none.
         while Line_End < Source'Last
           and then Source (Line_End) /= Ada.Characters.Latin_1.LF
         loop
            Line_End := Line_End + 1;
         end loop;

         Previous := Open_Section;
         Read_UTF8_Marker
           (Source (Line_Start .. Line_End),
            Open_Section,
            Boundary_Index,
            Unpaired_Count);

         --  Record only markers that open or close a section.
         if Boundary_Index /= 0 then
            Result.Append
              (if Open_Section = None
               then Section_Boundary'(Previous, On, Boundary_Index)
               else Section_Boundary'(Open_Section, Off, Boundary_Index));
         end if;

         Line_Start := Line_End + 1;
      end loop;

      return Result;
   end Find_Boundaries;

   -----------------------------
   -- Restore_Off_On_Sections --
   -----------------------------

   function Restore_Off_On_Sections
     (Original_Source  : Ada.Strings.Unbounded.Unbounded_String;
      Formatted_Source : Ada.Strings.Unbounded.Unbounded_String;
      Initially_Open   : Marker_Family;
      Unpaired_Count   : out Natural)
      return Ada.Strings.Unbounded.Unbounded_String
   is
      use Ada.Strings.Unbounded;
      Original : constant Section_Boundaries.Vector :=
        Find_Boundaries
          (To_String (Original_Source), Initially_Open, Unpaired_Count);
   begin
      if Original.Is_Empty then
         return Formatted_Source;
      end if;

      declare
         Ignored   : Natural;
         Formatted : constant Section_Boundaries.Vector :=
           Find_Boundaries
             (To_String (Formatted_Source), Initially_Open, Ignored);
         Result    : Unbounded_String;
         Copy_From : Positive := 1;
      begin
         if Original.Length /= Formatted.Length then
            raise Internal_Error_Off_On_Invalid_Marker
              with
                "Original source does not contain the same amount of markers "
                & "as the formatted source";
         end if;

         --  Match boundaries in source order; formatting can move them.
         for I in Original.First_Index .. Original.Last_Index loop
            if Original (I).Family /= Formatted (I).Family
              or else Original (I).Kind /= Formatted (I).Kind
            then
               raise Internal_Error_Off_On_Invalid_Marker
                 with
                   "Original source does not contain the same markers "
                   & "sequence as the formatted source";
            end if;

            --  At each boundary, switch which source supplies the next span.
            case Original (I).Kind is
               when Off =>
                  Append
                    (Result,
                     Slice
                       (Formatted_Source,
                        Copy_From,
                        Formatted (I).Position - 1));
                  Copy_From := Original (I).Position;

               when On =>
                  Append
                    (Result,
                     Slice
                       (Original_Source,
                        Copy_From,
                        Original (I).Position - 1));
                  Copy_From := Formatted (I).Position;
            end case;
         end loop;

         --  A final Off protects the rest of the original text.
         if Original.Last_Element.Kind = Off then
            Append
              (Result,
               Slice (Original_Source, Copy_From, Length (Original_Source)));
         else
            Append
              (Result,
               Slice (Formatted_Source, Copy_From, Length (Formatted_Source)));
         end if;

         return Result;
      end;
   end Restore_Off_On_Sections;

   -----------------------------
   -- Restore_Off_On_Sections --
   -----------------------------

   function Restore_Off_On_Sections
     (Original_Source  : Ada.Strings.Unbounded.Unbounded_String;
      Formatted_Source : Ada.Strings.Unbounded.Unbounded_String)
      return Ada.Strings.Unbounded.Unbounded_String
   is
      Ignored : Natural;
   begin
      return Restore_Off_On_Sections
               (Original_Source, Formatted_Source, None, Ignored);
   end Restore_Off_On_Sections;

   ------------
   -- Format --
   ------------

   function Format
     (Unit           : Langkit_Support.Generic_API.Analysis.Lk_Unit;
      Format_Options : Prettier_Ada.Documents.Format_Options_Type;
      Configuration  :
        Langkit_Support.Generic_API.Unparsing.Unparsing_Configuration)
      return Ada.Strings.Unbounded.Unbounded_String
   is
      use Ada.Strings.Unbounded;

   begin
      --  If Unit has diagnostics Raises Formatting_Error and attach
      --  the diagnostics content to this exception

      if Unit.Has_Diagnostics then
         declare
            Message : Unbounded_String;
         begin
            for Diagnostic of Unit.Diagnostics loop
               if Length (Message) > 0 then
                  Append (Message, Ada.Characters.Latin_1.LF);
               end if;
               Append (Message, To_Pretty_String (Diagnostic));
            end loop;
            raise Formatting_Error with To_String (Message);
         end;
      end if;

      declare
         Document : constant Prettier_Ada.Documents.Document_Type :=
           Langkit_Support.Generic_API.Unparsing.Unparse_To_Prettier
             (Unit.Root, Configuration);

         Original_Text    : constant Langkit_Support.Text.Text_Type :=
           Unit.Text;
         Formatted_Source : constant Ada.Strings.Unbounded.Unbounded_String :=
           Prettier_Ada.Documents.Format (Document, Format_Options);

         Unpaired_Count : Natural := 0;

         --  Restoring the off/on sections needs the original source converted
         --  to UTF-8, which is expensive for large sources. Skip both the
         --  conversion and the restoration for the common case of sources
         --  without any marker.

         Formatted_String : constant Ada.Strings.Unbounded.Unbounded_String :=
           (if Contains_Off_On_Markers (Original_Text)
            then
              Restore_Off_On_Sections
                (Ada.Strings.Unbounded.To_Unbounded_String
                   (Langkit_Support.Text.To_UTF8 (Original_Text)),
                 Formatted_Source,
                 None,
                 Unpaired_Count)
            else Formatted_Source);

      begin
         if Unpaired_Count /= 0 then
            Gnatformat_Trace.Trace
              ("WARNING: "
               & Unpaired_Count'Image
               & " unpaired ON markers found in "
               & Ada.Directories.Simple_Name (Unit.Filename));
         end if;

         return Formatted_String;
      end;

   end Format;

   function Format_Whole_Unit
     (Unit             : Libadalang.Analysis.Analysis_Unit;
      Options          : Prettier_Ada.Documents.Format_Options_Type;
      Unparsing_Config :
        Langkit_Support.Generic_API.Unparsing.Unparsing_Configuration)
      return Gnatformat.Edits.Formatting_Edit_Type;
   --  Return a single edit that replaces the entire source of Unit.

   function Diagnostics_Array_To_Vector
     (Arr : Diagnostics_Array) return Diagnostics_Vectors.Vector;
   --  Convert diagnostics array into dignostics vector

   procedure Find_Matching_Parents
     (Node     : Libadalang.Analysis.Ada_Node'Class;
      Match    :
        not null access function
          (Node : Libadalang.Analysis.Ada_Node'Class) return Boolean;
      Callback :
        not null access procedure
          (Parent : Libadalang.Analysis.Ada_Node; Stop : in out Boolean));
   --  Iterates through the parents of Node and calls Callback on the
   --  parents where Match returns True. This iterative process stops if
   --  Callback sets Stop to True.

   procedure Get_Selection_Enclosing_Node
     (Unit           : Libadalang.Analysis.Analysis_Unit;
      SL_Range       : Langkit_Support.Slocs.Source_Location_Range;
      Enclosing_Node : out Libadalang.Analysis.Ada_Node);
   --  Retrieves the closest enclosing parent for the given selection range

   function Get_Initial_Indentation
     (Node : Libadalang.Analysis.Ada_Node; Indentation : Natural := 3)
      return Natural;
   --  Returns the initial indentation that needs to be used for the selected
   --  Node formatting

   function Estimate_Indentation
     (Node               : Libadalang.Analysis.Ada_Node;
      Indentation        : Natural := 3;
      Inline_Indentation : Natural := 2) return Natural;
   --  Estimate the indentation for Node (assuming that it starts in the
   --  begining of its start line.

   -----------------------------------
   --  Diagnostics_Array_To_Vector  --
   -----------------------------------

   function Diagnostics_Array_To_Vector
     (Arr : Diagnostics_Array) return Diagnostics_Vectors.Vector
   is
      V : Diagnostics_Vectors.Vector := Diagnostics_Vectors.Empty_Vector;
   begin
      for I in Arr'Range loop
         Append
           (Diagnostics => V,
            Sloc_Range  => Arr (I).Sloc_Range,
            Message     => Langkit_Support.Text.To_Text (Arr (I).Message));
      end loop;
      return V;
   end Diagnostics_Array_To_Vector;

   -----------------------
   -- Format_Whole_Unit --
   -----------------------

   function Format_Whole_Unit
     (Unit             : Libadalang.Analysis.Analysis_Unit;
      Options          : Prettier_Ada.Documents.Format_Options_Type;
      Unparsing_Config :
        Langkit_Support.Generic_API.Unparsing.Unparsing_Configuration)
      return Gnatformat.Edits.Formatting_Edit_Type
   is
      use Ada.Strings.Unbounded;
      use Gnatformat.Edits;
      use Libadalang.Common;
      use Langkit_Support.Slocs;

      --  The replacement includes comments outside the syntax tree's range.
      --  For example, if "-- footer" follows "end Demo;", stopping the edit
      --  at the semicolon would leave the original footer below the new one.
      Whole_File_Range : constant Source_Location_Range :=
        Make_Range ((1, 1), End_Sloc (Sloc_Range (Data (Unit.Last_Token))));

      Formatted_Source : constant Unbounded_String :=
        Format
          (Unit           => Libadalang.Generic_API.To_Generic_Unit (Unit),
           Format_Options => Options,
           Configuration  => Unparsing_Config);

   begin
      return
        (Unit           => Unit,
         Text_Edit      =>
           (Location => Whole_File_Range, Text => Formatted_Source),
         Formatted_Node => Unit.Root,
         Diagnostics    => Diagnostics_Array_To_Vector (Unit.Diagnostics));
   end Format_Whole_Unit;

   ---------------------------
   -- Find_Matching_Parents --
   ---------------------------

   procedure Find_Matching_Parents
     (Node     : Libadalang.Analysis.Ada_Node'Class;
      Match    :
        not null access function
          (Node : Libadalang.Analysis.Ada_Node'Class) return Boolean;
      Callback :
        not null access procedure
          (Parent : Libadalang.Analysis.Ada_Node; Stop : in out Boolean))
   is
      use Libadalang.Analysis;
      Parent : Ada_Node := (if Node.Is_Null then No_Ada_Node else Node.Parent);
      Stop   : Boolean := False;

   begin
      while not Stop loop
         exit when Parent.Is_Null;

         if Match (Parent) then
            Callback (Parent, Stop);
         end if;

         Parent := Parent.Parent;
      end loop;
   end Find_Matching_Parents;

   ------------------------------------------
   --  Get_Selected_Region_Enclosing_Node  --
   ------------------------------------------

   procedure Get_Selection_Enclosing_Node
     (Unit           : Libadalang.Analysis.Analysis_Unit;
      SL_Range       : Langkit_Support.Slocs.Source_Location_Range;
      Enclosing_Node : out Libadalang.Analysis.Ada_Node)
   is
      use Libadalang.Analysis;
      use Libadalang.Common;
      use Langkit_Support.Slocs;

      type Search_Direction is (Forward, Backward);

      function Lookup
        (Unit  : Analysis_Unit;
         Token : Libadalang.Common.Token_Reference;
         Look  : Search_Direction) return Ada_Node;
      --  Finds the next Ada_Node relative to Token. Look param controls the
      --  search direction. If Token already belongs to an Ada_Node, that node
      --  is returned. Returns No_Ada_Node if no node is found or if
      --  Token = No_Token.

      function Expected_Basic_Decl (Kind : Ada_Node_Kind_Type) return Boolean;
      --  Checking for the node is an expected Ada_Basic_Decl filtering some
      --  node kinds that are excluded from the relevant parents.

      ------------
      -- Lookup --
      ------------

      function Lookup
        (Unit  : Analysis_Unit;
         Token : Libadalang.Common.Token_Reference;
         Look  : Search_Direction) return Ada_Node
      is
         Crt_Token      : Token_Reference := Token;
         Crt_Token_Kind : Libadalang.Common.Token_Kind :=
           Kind (Libadalang.Common.Data (Crt_Token));
      begin
         --  Nothing to do if Aux_Token <=> Token is a No_Token or already
         --  belongs to an Ada_Node.
         while not (Crt_Token = No_Token)
           and then Crt_Token_Kind in Ada_Comment | Ada_Whitespace
         loop
            case Look is
               when Forward =>
                  Crt_Token := Next (Crt_Token);

               when Backward =>
                  Crt_Token := Previous (Crt_Token);
            end case;
            Crt_Token_Kind := Kind (Data (Crt_Token));
         end loop;

         if Crt_Token = No_Token then
            return No_Ada_Node;
         end if;

         return Unit.Root.Lookup (Start_Sloc (Sloc_Range (Data (Crt_Token))))
                  .As_Ada_Node;
      end Lookup;

      function Widen_Initial_Selection
        (Unit     : Libadalang.Analysis.Analysis_Unit;
         SL_Range : Source_Location_Range) return Source_Location_Range;

      -------------------------------
      --  Widen_Initial_Selection  --
      -------------------------------

      function Widen_Initial_Selection
        (Unit     : Libadalang.Analysis.Analysis_Unit;
         SL_Range : Source_Location_Range) return Source_Location_Range
      is
         End_Column : Column_Number := 0;
         End_Line   : Line_Number := SL_Range.End_Line;
      begin
         if SL_Range.Start_Line = SL_Range.End_Line then
            End_Column :=
              Get_Line (Unit, Positive (SL_Range.Start_Line))'Length - 1;
         else
            if SL_Range.End_Column /= 0 then
               End_Column :=
                 Get_Line (Unit, Positive (SL_Range.End_Line))'Length - 1;
            else
               --  In order when we are passing only the start and the end line
               --  to range format selection without any start or end column
               --  this means that the selection stops on the line preceeding
               --  end line. For example, in the command line,
               --      gnatformat test.ads --range-format -SL 39 -EL 40
               --  this is meant to be a whole line selection formatting of the
               --  line 39)
               if SL_Range.End_Line = SL_Range.Start_Line + 1 then
                  End_Column :=
                    Get_Line (Unit, Positive (SL_Range.Start_Line))'Length;
                  End_Line := SL_Range.Start_Line;
               end if;
            end if;
         end if;

         return Source_Location_Range'
                  (Start_Line   => SL_Range.Start_Line,
                   End_Line     => End_Line,
                   Start_Column => 0,
                   End_Column   => End_Column);

      end Widen_Initial_Selection;

      Widen_SL_Range : constant Source_Location_Range :=
        Widen_Initial_Selection (Unit, SL_Range);

      Crt_Start_Tok : constant Token_Reference :=
        Unit.Lookup_Token
          (Source_Location'
             (Widen_SL_Range.Start_Line, Widen_SL_Range.Start_Column));
      Crt_End_Tok   : constant Token_Reference :=
        Unit.Lookup_Token
          (Source_Location'
             (Widen_SL_Range.End_Line, Widen_SL_Range.End_Column));

      Crt_Start_Node : constant Ada_Node :=
        Lookup (Unit, Crt_Start_Tok, Forward);
      Crt_End_Node   : constant Ada_Node :=
        Lookup (Unit, Crt_End_Tok, Backward);

      --  This is a variable used to find the first relevant parent of
      --  Crt_Start_Node and Crt_End_Node
      Parent_Node : Ada_Node := No_Ada_Node;

      ----------------------------
      --   Expected_Basic_Decl  --
      ----------------------------

      function Expected_Basic_Decl (Kind : Ada_Node_Kind_Type) return Boolean
      is
         function Excluded_Basic_Decl
           (Kind : Ada_Node_Kind_Type) return Boolean
         is (Kind
             in Ada_Abstract_State_Decl
              | Ada_Anonymous_Expr_Decl
              | Ada_Component_Decl
              | Ada_Discriminant_Spec
              | Ada_Param_Spec
              | Ada_Synthetic_Formal_Param_Decl
              | Ada_Generic_Package_Internal
              | Ada_Enum_Literal_Decl
              | Ada_Synthetic_Char_Enum_Lit
              | Ada_Generic_Subp_Internal
              | Ada_Entry_Index_Spec
              | Ada_Exception_Handler
              | Ada_For_Loop_Var_Decl
              | Ada_Label_Decl
              | Ada_Named_Stmt_Decl);
      begin
         return
           (Kind in Ada_Basic_Decl and then not Excluded_Basic_Decl (Kind));
      end Expected_Basic_Decl;

      function Is_Relevant_Parent_Kind
        (Kind : Ada_Node_Kind_Type) return Boolean
      is (Expected_Basic_Decl (Kind)
          or else
            Kind
            in Ada_Decl_Block
             | Ada_Type_Decl
             | Ada_Compilation_Unit
             | Ada_Stmt
             | Ada_Stmt_List
             | Ada_Ada_Node_List
             | Ada_Use_Type_Clause);

      function Is_Relevant_Parent_Node (Node : Ada_Node'Class) return Boolean
      is (not Node.Is_Null and then Is_Relevant_Parent_Kind (Node.Kind));

      procedure Is_Relevant_Parent_Node_Callback
        (Parent : Ada_Node; Stop : in out Boolean);
      --  When Parent is a relevant node stop the search and set Parent_Node.

      function Are_Overlapping_Nodes
        (Start_Node : Ada_Node; End_Node : Ada_Node) return Boolean;
      --  Returns True if one of these nodes is already overlapping the other.

      function Get_Overlapping_Node
        (Start_Node : Ada_Node; End_Node : Ada_Node) return Ada_Node;
      --  Returns the overlapping node.

      function Get_Common_Enclosing_Parent_Node
        (Start_Node : Ada_Node; End_Node : Ada_Node) return Ada_Node;
      --  Starting from 2 given nodes, get the first enclosing common parent

      --------------------------------------
      -- Is_Relevant_Parent_Node_Callback --
      --------------------------------------

      procedure Is_Relevant_Parent_Node_Callback
        (Parent : Ada_Node; Stop : in out Boolean) is
      begin
         Stop := True;
         Parent_Node := Parent;
      end Is_Relevant_Parent_Node_Callback;

      -------------------------------
      -- Are_Overlapping_Nodes --
      -------------------------------

      function Are_Overlapping_Nodes
        (Start_Node : Ada_Node; End_Node : Ada_Node) return Boolean
      is
         pragma Assert (Start_Node /= End_Node);
      begin
         return (Start_Node.Sloc_Range.Start_Line
                 > End_Node.Sloc_Range.Start_Line
                 and then
                   Start_Node.Sloc_Range.End_Line
                   < End_Node.Sloc_Range.End_Line)
           or else
             (Start_Node.Sloc_Range.Start_Line < End_Node.Sloc_Range.Start_Line
              and then
                Start_Node.Sloc_Range.End_Line > End_Node.Sloc_Range.End_Line);
      end Are_Overlapping_Nodes;

      --------------------------
      -- Get_Overlapping_Node --
      --------------------------

      function Get_Overlapping_Node
        (Start_Node : Ada_Node; End_Node : Ada_Node) return Ada_Node
      is
         pragma Assert
           (Start_Node /= End_Node
            and then Are_Overlapping_Nodes (Start_Node, End_Node));
      begin
         if Start_Node.Sloc_Range.Start_Line > End_Node.Sloc_Range.Start_Line
           and then
             Start_Node.Sloc_Range.End_Line < End_Node.Sloc_Range.End_Line
         then
            return End_Node;

         elsif Start_Node.Sloc_Range.Start_Line
           < End_Node.Sloc_Range.Start_Line
           and then
             Start_Node.Sloc_Range.End_Line > End_Node.Sloc_Range.End_Line
         then
            return Start_Node;
         end if;

         return No_Ada_Node;
      end Get_Overlapping_Node;

      ----------------------------------------
      --  Get_Common_Enclosing_Parent_Node  --
      ----------------------------------------

      function Get_Common_Enclosing_Parent_Node
        (Start_Node : Ada_Node; End_Node : Ada_Node) return Ada_Node
      is
         pragma Assert
           (Start_Node /= No_Ada_Node and then End_Node /= No_Ada_Node);
      begin
         if Start_Node = End_Node then
            return Start_Node;
         else
            declare
               Start_Parents : constant Ada_Node_Array := Start_Node.Parents;
               End_Parents   : constant Ada_Node_Array := End_Node.Parents;
            begin
               for Crt_Parent of Start_Parents loop
                  for I of End_Parents loop
                     if Crt_Parent = I then
                        return I.As_Ada_Node;
                     end if;
                  end loop;
               end loop;
            end;
         end if;

         return No_Ada_Node;
      end Get_Common_Enclosing_Parent_Node;

      Start_Node, End_Node : Ada_Node := No_Ada_Node;

      --  Start of Get_Selection_Enclosing_Node
   begin

      Enclosing_Node := No_Ada_Node;
      Parent_Node := Crt_Start_Node;

      --  Find the first relevant parent of Crt_Start_Node
      if not Is_Relevant_Parent_Kind (Kind (Crt_Start_Node)) then
         Find_Matching_Parents
           (Crt_Start_Node,
            Is_Relevant_Parent_Node'Access,
            Is_Relevant_Parent_Node_Callback'Access);
      end if;
      Start_Node := Parent_Node.As_Ada_Node;

      --  Find the first relevant parent of Crt_End_Node
      Parent_Node := Crt_End_Node.As_Ada_Node;

      if not Is_Relevant_Parent_Kind (Kind (Crt_End_Node)) then
         Find_Matching_Parents
           (Crt_End_Node,
            Is_Relevant_Parent_Node'Access,
            Is_Relevant_Parent_Node_Callback'Access);
      end if;
      End_Node := Parent_Node.As_Ada_Node;

      --  When the selection contains different parts of different nodes,
      --  find the first encolsing parent node, otherwise the Enclosing_Node
      --  will be equal to Start_Node or End_Node in some situations.
      if Start_Node /= End_Node then
         if Are_Overlapping_Nodes (Start_Node, End_Node) then
            Enclosing_Node := Get_Overlapping_Node (Start_Node, End_Node);
         else
            Enclosing_Node :=
              Get_Common_Enclosing_Parent_Node (Start_Node, End_Node);

            Parent_Node := Enclosing_Node;

            if Enclosing_Node /= No_Ada_Node
              and then not Is_Relevant_Parent_Kind (Kind (Enclosing_Node))
            then
               Find_Matching_Parents
                 (Enclosing_Node,
                  Is_Relevant_Parent_Node'Access,
                  Is_Relevant_Parent_Node_Callback'Access);
               Enclosing_Node := Parent_Node.As_Ada_Node;
            end if;
         end if;
         pragma Assert (Enclosing_Node /= No_Ada_Node);

      else
         Enclosing_Node := Start_Node;
      end if;

   end Get_Selection_Enclosing_Node;

   -------------------------------
   --  Get_Initial_Indentation  --
   -------------------------------

   function Get_Initial_Indentation
     (Node : Libadalang.Analysis.Ada_Node; Indentation : Natural := 3)
      return Natural
   is
      use Libadalang.Analysis;
      use Libadalang.Common;
      use Langkit_Support.Slocs;

      Parent_Node : Ada_Node := No_Ada_Node;

      function Get_Parent_Indentation (Node : Ada_Node) return Natural;
      --  Returns the Node's parent indentation

      function Is_Expected_Parent_Kind
        (Kind : Ada_Node_Kind_Type) return Boolean
      is (Kind
          in Ada_Package_Body
           | Ada_Package_Decl
           | Ada_Library_Item
           | Ada_Subp_Body
           | Ada_Task_Body
           | Ada_Decl_Block
           | Ada_For_Loop_Stmt
           | Ada_Loop_Stmt
           | Ada_While_Loop_Stmt
           | Ada_If_Stmt_Range
           | Ada_Case_Stmt_Range
           | Ada_Case_Stmt_Alternative_Range);

      function Is_Expected_Parent_Node (Node : Ada_Node'Class) return Boolean
      is (not Node.Is_Null and then Is_Expected_Parent_Kind (Node.Kind));

      procedure Is_Expected_Parent_Node_Callback
        (Parent : Ada_Node; Stop : in out Boolean);
      --  When Parent is a relevant node stop the search and set Parent_Node

      --------------------------------------
      -- Is_Expected_Parent_Node_Callback --
      --------------------------------------

      procedure Is_Expected_Parent_Node_Callback
        (Parent : Ada_Node; Stop : in out Boolean) is
      begin
         Stop := True;
         Parent_Node := Parent;
      end Is_Expected_Parent_Node_Callback;

      ---------------------------
      -- Get_Parent_Indenation --
      ---------------------------

      function Get_Parent_Indentation (Node : Ada_Node) return Natural is
         Offset : Natural := 0;
      begin
         Parent_Node := Node;
         Find_Matching_Parents
           (Node,
            Is_Expected_Parent_Node'Access,
            Is_Expected_Parent_Node_Callback'Access);

         if Kind (Parent_Node) = Ada_Library_Item
           and then Natural (Parent_Node.Sloc_Range.Start_Line) = 1
           and then Natural (Parent_Node.Sloc_Range.Start_Column) > 0
         then
            Offset := 0;
         else
            Offset := Natural (Parent_Node.Sloc_Range.Start_Column) - 1;
         end if;

         case Kind (Parent_Node) is
            when Ada_Package_Body
               | Ada_Package_Decl
               | Ada_Task_Body
               | Ada_Subp_Body
               | Ada_Decl_Block
               | Ada_For_Loop_Stmt
               | Ada_Loop_Stmt
               | Ada_While_Loop_Stmt
               | Ada_If_Stmt_Range
               | Ada_Case_Stmt_Range
               | Ada_Case_Stmt_Alternative_Range =>
               Offset := Offset + Indentation;

            when others =>
               null;
         end case;

         return Offset;
      end Get_Parent_Indentation;

      ----------------------------
      --  Get_Previous_Sibling  --
      ----------------------------

      function Get_Previous_Sibling (Node : Ada_Node) return Ada_Node
      is (if Node /= No_Ada_Node
          then Node.Previous_Sibling.As_Ada_Node
          else No_Ada_Node);
      --  Returns the Node previous sibling or No_Ada_Node if no sibling found

      ------------------------
      --  Get_Next_Sibling  --
      ------------------------

      function Get_Next_Sibling (Node : Ada_Node) return Ada_Node
      is (if Node /= No_Ada_Node
          then Node.Next_Sibling.As_Ada_Node
          else No_Ada_Node);
      --  Returns the Node next sibling or No_Ada_Node if no sibling found

      Prev_Sibling : constant Ada_Node := Get_Previous_Sibling (Node);
      Next_Sibling : constant Ada_Node := Get_Next_Sibling (Node);
      Offset       : Natural := 0;

   begin
      if Node.Kind in Ada_Ada_List then
         Offset :=
           (if Node.Sloc_Range.Start_Column = 0
            then 0
            else Natural (Node.Sloc_Range.Start_Column) - 1);

      elsif Node.Kind in Ada_Subp_Spec_Range then
         --  Subp_Spec nodes can have an overriding node sibling. The correct
         --  offset is given by the enclosing declaration, which is the
         --  parent node.
         Offset :=
           Get_Initial_Indentation
             (Node.P_Parent_Basic_Decl.As_Ada_Node, Indentation);

      elsif (not Prev_Sibling.Is_Null and not Next_Sibling.Is_Null)
        and then
          Prev_Sibling.Sloc_Range.Start_Column
          = Next_Sibling.Sloc_Range.Start_Column
      then
         Offset :=
           (if Prev_Sibling.Sloc_Range.Start_Column = 0
            then 0
            else Natural (Prev_Sibling.Sloc_Range.Start_Column) - 1);

      elsif not Prev_Sibling.Is_Null then
         if Node.Kind
            in Ada_Subp_Body
             | Ada_Package_Body
             | Ada_Package_Decl
             | Ada_Generic_Package_Renaming_Decl
         then
            if Prev_Sibling.Kind = Ada_Private_Absent
              and then Next_Sibling.Is_Null
            then
               --  Get the parent node which should be a Library_Item which
               --  will give us the offset to use for the reformatting
               Offset := Get_Parent_Indentation (Node);
            else
               Offset :=
                 (if Prev_Sibling.Sloc_Range.Start_Column = 0
                  then 0
                  else Natural (Prev_Sibling.Sloc_Range.Start_Column) - 1);
            end if;
         else
            Offset :=
              (if Prev_Sibling.Sloc_Range.Start_Column = 0
               then 0
               else Natural (Prev_Sibling.Sloc_Range.Start_Column) - 1);
         end if;

      elsif not Next_Sibling.Is_Null then
         Offset :=
           (if Next_Sibling.Sloc_Range.Start_Column = 0
            then 0
            else Natural (Next_Sibling.Sloc_Range.Start_Column) - 1);

      elsif Prev_Sibling.Is_Null and Next_Sibling.Is_Null then
         --  We should look backward for the Node parent to find the offset
         --  of the parent and compute the one related to the reformatted node
         --  based on gnatpp indentation and indent continuation parameters
         Offset := Get_Parent_Indentation (Node);

      else
         Offset :=
           (if Node.Sloc_Range.Start_Column = 0
            then 0
            else Natural (Node.Sloc_Range.Start_Column) - 1);
      end if;

      return Offset;
   end Get_Initial_Indentation;

   --------------------------
   -- Estimate_Indentation --
   --------------------------

   function Estimate_Indentation
     (Node               : Libadalang.Analysis.Ada_Node;
      Indentation        : Natural := 3;
      Inline_Indentation : Natural := 2) return Natural
   is
      use Libadalang.Analysis;

      function Parent_Based_Indentation
        (Parents            : Ada_Node_Array;
         Indentation        : Positive := 3;
         Inline_Indentation : Positive := 2) return Natural;
      --  Computes Indentation starting at zero and incrementing based on the
      --  Parents kind or returning earlier if finds a parent that always sets
      --  indentation, for instance, a parameter list.

      ------------------------------
      -- Parent_Based_Indentation --
      ------------------------------

      function Parent_Based_Indentation
        (Parents            : Ada_Node_Array;
         Indentation        : Positive := 3;
         Inline_Indentation : Positive := 2) return Natural
      is
         use Libadalang.Common;

         Current_Indentation : Natural := 0;
      begin
         for Parent of Parents loop
            case Parent.Kind is
               when Ada_Loop_Stmt_Range
                  | Ada_For_Loop_Stmt_Range
                  | Ada_While_Loop_Stmt_Range
                  | Ada_If_Stmt_Range
                  | Ada_Case_Stmt_Range
                  | Ada_Case_Stmt_Alternative_Range
                  | Ada_Record_Type_Def_Range
                  | Ada_Generic_Formal_Part_Range
                  | Ada_Begin_Block_Range
                  | Ada_Decl_Block_Range =>
                  Current_Indentation := @ + Indentation;

               when Ada_Declarative_Part_Range =>
                  --  When we type declare, a DeclBlock is created but not a
                  --  DeclarativePart one. Only when you close the block with
                  --  an end the node is created.
                  --  DeclarativePart is a node that adds indentation.
                  --  We cannot simply make DeclBlock also add indentation
                  --  because it would double indent. So only add indentation
                  --  to DeclarativeParts if their parent is not  DeclBlock.
                  if Parent.Parent.Kind not in Ada_Decl_Block_Range then
                     Current_Indentation := @ + Indentation;
                  end if;

               when Ada_Handled_Stmts_Range =>
                  --  HandledStmts can be children of DeclBlock and BeginBlock.
                  --  These two add indentation, so HandledStmts should not
                  --  double add if its their child.
                  if Parent.Parent.Kind
                     not in Ada_Begin_Block_Range | Ada_Decl_Block_Range
                  then
                     Current_Indentation := @ + Indentation;
                  end if;

               when Ada_Subp_Spec_Range | Ada_Assign_Stmt_Range =>
                  Current_Indentation := @ + Inline_Indentation;

               when Ada_Dotted_Name_Range =>
                  Current_Indentation :=
                    Natural (Parent.Sloc_Range.Start_Column)
                    - 1
                    + Inline_Indentation;
                  exit;

               when Ada_Params_Range =>
                  Current_Indentation :=
                    Natural (Parent.Sloc_Range.Start_Column) - 1 + 1;
                  exit;

               when Ada_Assoc_List_Range | Ada_Component_List_Range =>
                  Current_Indentation :=
                    Natural (Parent.Sloc_Range.Start_Column) - 1;
                  exit;

               when others =>
                  null;
            end case;
         end loop;

         return Current_Indentation;
      end Parent_Based_Indentation;

      Parents : constant Ada_Node_Array :=
        (if Node.Is_Null then [] else Node.Parents (False));

   begin
      return Parent_Based_Indentation
               (Parents, Indentation, Inline_Indentation);
   end Estimate_Indentation;

   --------------------
   --  Range_Format  --
   --------------------

   function Range_Format
     (Unit                    : Libadalang.Analysis.Analysis_Unit;
      Selection_Range         : Langkit_Support.Slocs.Source_Location_Range;
      Format_Options          : Gnatformat.Configuration.Format_Options_Type;
      Configuration           :
        Langkit_Support.Generic_API.Unparsing.Unparsing_Configuration;
      Use_Initial_Indentation : Boolean := False)
      return Gnatformat.Edits.Formatting_Edit_Type
   is
      use Gnatformat.Edits;
      use Libadalang.Analysis;
      use Langkit_Support.Slocs;

      Enclosing_Node        : Ada_Node := No_Ada_Node;
      Initial_Indentation   : Natural := 0;
      Indentation_Offset    : Indentation_Offset_Type := (0, 0);
      Estimated_Indentation : Natural := 0;

      Prettier_Format_Options : Prettier_Ada.Documents.Format_Options_Type :=
        Gnatformat.Configuration.Into
          (Format_Options, Ada.Directories.Simple_Name (Unit.Get_Filename));

      Offset_Set : Boolean := False;

   begin
      --  Preprocessor directives parsed without an active preprocessor, like
      --  other parsing errors, must be reported before accessing the AST or
      --  invoking the unparsering.

      if Unit.Has_Diagnostics then
         return Formatting_Edit_Type'
                  (Unit           => Unit,
                   Text_Edit      => No_Text_Edit,
                   Formatted_Node => No_Ada_Node,
                   Diagnostics    =>
                     Diagnostics_Array_To_Vector (Unit.Diagnostics));
      end if;

      --  If no selection range is provided dispatch to format the whole unit

      if Selection_Range = No_Source_Location_Range then
         return Format_Whole_Unit
                  (Unit             => Unit,
                   Options          => Prettier_Format_Options,
                   Unparsing_Config => Configuration);
      end if;

      --  If the selection starts after the

      if Selection_Range.Start_Line > Unit.Root.Sloc_Range.End_Line then
         Gnatformat_Trace.Trace
           ("End of file selection is not allowed! "
            & "Please change your selection and try again!");

         declare
            Diagnostics_Vector : Diagnostics_Vectors.Vector :=
              Diagnostics_Array_To_Vector (Unit.Diagnostics);
         begin
            Langkit_Support.Diagnostics.Append
              (Diagnostics => Diagnostics_Vector,
               Sloc_Range  => Selection_Range,
               Message     =>
                 Langkit_Support.Text.To_Text
                   ("End of file selection is not allowed!"));

            return Formatting_Edit_Type'
                     (Unit           => Unit,
                      Text_Edit      => No_Text_Edit,
                      Formatted_Node => Libadalang.Analysis.No_Ada_Node,
                      Diagnostics    => Diagnostics_Vector);
         end;
      end if;

      --  If an input selection is provided then follow the steps to get a
      --  partial formatting of the file for the encolsing node of the given
      --  selection

      --  1. Find the corresponding enclosing node given the initial
      --     selection range.

      Get_Selection_Enclosing_Node
        (Unit           => Unit,
         SL_Range       => Selection_Range,
         Enclosing_Node => Enclosing_Node);
      pragma Assert (Enclosing_Node /= No_Ada_Node);

      --  2. Compute the offset for the indentation of the enclosing node
      --     based on the previous or next sibling starting column position and
      --     also the estimated indentation. If these are different use the
      --     estimated value instead of the initial indetation since if the
      --     indentations of siblings are wrong we get a wrong value for it.
      --     and set this value for further usage by prettier.

      declare
         use Ada.Directories;
         Current_Indentation : constant Natural :=
           Gnatformat.Configuration.Get_Indentation
             (Self            => Format_Options,
              Source_Filename => Simple_Name (Unit.Get_Filename));

         Current_Continuation_Indent : constant Natural :=
           Gnatformat.Configuration.Get_Indentation_Continuation
             (Self            => Format_Options,
              Source_Filename => Simple_Name (Unit.Get_Filename));
      begin
         Initial_Indentation :=
           Get_Initial_Indentation
             (Node => Enclosing_Node, Indentation => Current_Indentation);

         Estimated_Indentation :=
           Estimate_Indentation
             (Node               => Enclosing_Node,
              Indentation        => Current_Indentation,
              Inline_Indentation => Current_Continuation_Indent);

         if not Use_Initial_Indentation
           and then Initial_Indentation /= Estimated_Indentation
         then
            Initial_Indentation := Estimated_Indentation;
         end if;

         --  Update the Indentation_Offset value of Format_Opt using the
         --  computed offset; this updated value is passed to prettier as
         --  format options when calling Prettier_Ada.Documents.Format at the
         --  next step with the document resulting from the unparsing of the
         --  Enclosing_Node.

         if Prettier_Format_Options.Indentation.Kind = Spaces then
            Indentation_Offset := (Tabs => 0, Spaces => Initial_Indentation);
         else
            --  Convert the offset into tabs usage compatible value
            Indentation_Offset :=
              (Tabs   =>
                 Initial_Indentation
                 / Prettier_Format_Options.Indentation.Width,
               Spaces =>
                 Initial_Indentation
                 mod Prettier_Format_Options.Indentation.Width);
         end if;

         if Prettier_Format_Options.Indentation.Offset /= Indentation_Offset
         then
            Prettier_Format_Options.Indentation.Offset := Indentation_Offset;
            Offset_Set := True;
         end if;
      end;

      --  3. Format the enclosing node and return the range it replaces.
      if Equals (Enclosing_Node, Unit.Root) then
         return Format_Whole_Unit
                  (Unit, Prettier_Format_Options, Configuration);
      end if;

      declare
         use Ada.Strings.Unbounded;
         use Libadalang.Common;
         use Langkit_Support.Text;

         Edit_Range : Source_Location_Range := Enclosing_Node.Sloc_Range;

         function Original_Edit_Text return Unbounded_String;
         --  Include indentation only when the edit replaces it.

         function Replacement_Text return Unbounded_String;

         ------------------------
         -- Original_Edit_Text --
         ------------------------

         function Original_Edit_Text return Unbounded_String is
            First_Token : constant Token_Reference :=
              Unit.Lookup_Token (Start_Sloc (Edit_Range));
            Source      : constant Text_Type :=
              Text (First_Token, Enclosing_Node.Token_End);
            First       : Positive :=
              Raw_Data (Enclosing_Node.Token_Start).Source_First;
         begin
            --  If the edit includes indentation, stop at the line break
            --  even when the whitespace token spans both lines.
            if Edit_Range.Start_Column = 1 then
               while First > Source'First
                 and then Source (First - 1) /= Chars.LF
               loop
                  First := First - 1;
               end loop;
            end if;

            return +To_UTF8 (Source (First .. Source'Last));
         end Original_Edit_Text;

         -----------------
         -- Format_Node --
         -----------------

         function Format_Node return Unbounded_String
         is (Prettier_Ada.Documents.Format
               (Langkit_Support.Generic_API.Unparsing.Unparse_To_Prettier
                  (Libadalang.Generic_API.To_Generic_Node (Enclosing_Node),
                   Configuration),
                Prettier_Format_Options));

         ----------------------
         -- Replacement_Text --
         ----------------------

         function Replacement_Text return Unbounded_String is
            Open_Section   : Marker_Family := None;
            Boundary_Index : Natural;
            Ignored_Count  : Natural := 0;
         begin
            --  Track the open section before the edit. Only lines between
            --  the node's first and last tokens can contain a marker.
            for Line in 1 .. Natural (Edit_Range.End_Line) - 1 loop
               declare
                  Previously_Open : constant Marker_Family := Open_Section;
               begin
                  Read_Source_Marker
                    (Unit.Get_Line (Line),
                     Open_Section,
                     Boundary_Index,
                     Ignored_Count);

                  if Line > Natural (Edit_Range.Start_Line)
                    and then Boundary_Index /= 0
                  then
                     --  At the first boundary inside the edit, Previously_Open
                     --  is still the state at the start of the fragment.
                     return Restore_Off_On_Sections
                              (Original_Edit_Text,
                               Format_Node,
                               Previously_Open,
                               Ignored_Count);
                  end if;
               end;
            end loop;

            --  With no boundary inside the edit, format all of it or none.
            return
              (if Open_Section = None
               then Format_Node
               else Original_Edit_Text);
         end Replacement_Text;
      begin
         if Offset_Set then
            Edit_Range.Start_Column := 1;
         end if;

         return
           (Unit           => Unit,
            Text_Edit      =>
              (Location => Edit_Range, Text => Replacement_Text),
            Formatted_Node => Enclosing_Node,
            Diagnostics    => Diagnostics_Array_To_Vector (Unit.Diagnostics));
      end;
   end Range_Format;

end Gnatformat.Formatting;
