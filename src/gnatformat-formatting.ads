--
--  Copyright (C) 2024-2025, AdaCore
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
--

with Ada.Strings.Unbounded;

with Gnatformat.Configuration;
with Gnatformat.Edits;

with Langkit_Support.Generic_API.Analysis;
with Langkit_Support.Generic_API.Unparsing;
with Langkit_Support.Slocs;

with Libadalang.Analysis;

with Prettier_Ada.Documents;

--  Package with the public API for formatting units of the supported languages

package Gnatformat.Formatting is

   Internal_Error_Off_On_Invalid_Marker : exception;
   Off_On_Invalid_Marker                : exception;
   Formatting_Error                     : exception;

   function Format
     (Unit           : Langkit_Support.Generic_API.Analysis.Lk_Unit;
      Format_Options : Prettier_Ada.Documents.Format_Options_Type;
      Configuration  :
        Langkit_Support.Generic_API.Unparsing.Unparsing_Configuration)
      return Ada.Strings.Unbounded.Unbounded_String;
   --  Formats the given Unit using the provided Format_Options and
   --  Configuation. Raises Formatting_Error with the unit's diagnostics if
   --  the unit has parsing errors, including inactive preprocessor directives.

   function Format
     (Unit           : Libadalang.Analysis.Analysis_Unit;
      Format_Options : Gnatformat.Configuration.Format_Options_Type;
      Configuration  :
        Langkit_Support.Generic_API.Unparsing.Unparsing_Configuration)
      return Ada.Strings.Unbounded.Unbounded_String;
   --  Formats the given Unit using the provided Format_Options and
   --  Configuration. Raises Formatting_Error with the unit's diagnostics if
   --  the unit has parsing errors, including inactive preprocessor directives.

   function Range_Format
     (Unit                    : Libadalang.Analysis.Analysis_Unit;
      Selection_Range         : Langkit_Support.Slocs.Source_Location_Range;
      Format_Options          : Gnatformat.Configuration.Format_Options_Type;
      Configuration           :
        Langkit_Support.Generic_API.Unparsing.Unparsing_Configuration;
      Use_Initial_Indentation : Boolean := False)
      return Gnatformat.Edits.Formatting_Edit_Type;
   --  Range formats a section of Unit using the provided Format_Options and
   --  Configuration. The section is computed based on the bottommost node that
   --  includes Selection_Range. If that node is the compilation unit, the
   --  edit replaces the entire file, including leading and trailing comments.
   --  Off/on sections are preserved even if the opening marker is outside
   --  the edit.
   --  If Unit has parsing errors, returns its diagnostics with No_Text_Edit
   --  and No_Ada_Node, without attempting to format it.

   function Restore_Off_On_Sections
     (Original_Source  : Ada.Strings.Unbounded.Unbounded_String;
      Formatted_Source : Ada.Strings.Unbounded.Unbounded_String)
      return Ada.Strings.Unbounded.Unbounded_String;
   --  Restores sections of the formatted source code that are delimitted by
   --  the off/on markers by copying them from the original source code.
   --
   --  The current markers are:
   --  '--!format off' and '--!format on'
   --  '--!pp off' and '--!pp on'
   --  '--  begin read only' and '--  end read only'

end Gnatformat.Formatting;
