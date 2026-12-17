--
--  Copyright (C) 2026  Reto Buerki <reet@codelabs.ch>
--  Copyright (C) 2026  Adrian-Ken Rueegsegger <ken@codelabs.ch>
--
--  This program is free software: you can redistribute it and/or modify
--  it under the terms of the GNU General Public License as published by
--  the Free Software Foundation, either version 3 of the License, or
--  (at your option) any later version.
--
--  This program is distributed in the hope that it will be useful,
--  but WITHOUT ANY WARRANTY; without even the implied warranty of
--  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
--  GNU General Public License for more details.
--
--  You should have received a copy of the GNU General Public License
--  along with this program.  If not, see <http://www.gnu.org/licenses/>.
--

with Ada.Strings.Unbounded;

with DOM.Core.Elements;
with DOM.Core.Nodes;

with McKae.XML.XPath.XIA;

with Mulog;
with Muxml.Utils;
with Mutools.Templates;
with Mutools.Utils;
with Mutools.XML_Utils;

with String_Templates;

package body Spec.Skp_Mitigations_H
is

   use Ada.Strings.Unbounded;
   use McKae.XML.XPath.XIA;

   --  Append the selection defines of the given mitigations section.
   procedure Append_Defines
     (Mitigations    : DOM.Core.Node;
      Section        : String;
      Policy_Enabled : Boolean;
      Defines        : in out Unbounded_String);

   --  Return the base selection define of the given mitigation leaf,
   --  e.g. "SK_MIT_RSB_STUFFING".
   function Selection_Define (Element : String) return String;

   -------------------------------------------------------------------------

   procedure Append_Defines
     (Mitigations    : DOM.Core.Node;
      Section        : String;
      Policy_Enabled : Boolean;
      Defines        : in out Unbounded_String)
   is
      Leaves : constant DOM.Core.Node_List := XPath_Query
        (N     => Mitigations,
         XPath => Section & "/*");
   begin
      for I in 0 .. DOM.Core.Nodes.Length (List => Leaves) - 1 loop
         declare
            Leaf    : constant DOM.Core.Node
              := DOM.Core.Nodes.Item (List  => Leaves,
                                      Index => I);
            Element : constant String
              := DOM.Core.Nodes.Node_Name (N => Leaf);
            Mode    : constant String
              := DOM.Core.Elements.Get_Attribute
                (Elem => Leaf,
                 Name => "mode");
            Enabled : constant Boolean := Policy_Enabled
              and then Boolean'Value
                (DOM.Core.Elements.Get_Attribute
                  (Elem => Leaf,
                   Name => "enable"));
            Define : constant String := Selection_Define (Element => Element);
         begin
            if Element = "rsbStuffing" then
               Defines := Defines
                 & "#define " & Define & "_FULLFILL32 "
                 & (if Enabled and then Mode = "fullFill32"
                    then "1" else "0")
                 & ASCII.LF
                 & "#define " & Define & "_SINGLECALL "
                 & (if Enabled and then Mode = "singleCall"
                    then "1" else "0")
                 & ASCII.LF;
            else
               Defines := Defines & "#define " & Define & " "
                 & (if Enabled then "1" else "0") & ASCII.LF;
            end if;
         end;
      end loop;
   end Append_Defines;

   -------------------------------------------------------------------------

   function Selection_Define (Element : String) return String
   is
   begin
      return "SK_MIT_" & Mutools.Utils.To_Upper_Snake (Str => Element);
   end Selection_Define;

   -------------------------------------------------------------------------

   procedure Write
     (Output_Dir : String;
      Policy     : Muxml.XML_Data_Type)
   is
      Pkg : constant String := Output_Dir & "/sk-mitigations.h";

      Tmpl    : Mutools.Templates.Template_Type;
      Defines : Unbounded_String;
   begin
      if Mutools.XML_Utils.Is_Arm64 (Policy => Policy) then
         return;
      end if;

      Mulog.Log (Msg => "Writing mitigations header to '" & Pkg & "'");

      Tmpl := Mutools.Templates.Create
        (Content => String_Templates.sk_mitigations_h);

      declare
         Mitigations : constant DOM.Core.Node := Muxml.Utils.Get_Element
           (Doc   => Policy.Doc,
            XPath => "/system/hardware/processor/x86_64/mitigations");
         Policy_Enabled : constant Boolean := Boolean'Value
           (DOM.Core.Elements.Get_Attribute
             (Elem => Mitigations,
              Name => "enable"));
      begin
         Append_Defines (Mitigations    => Mitigations,
                         Section        => "init",
                         Policy_Enabled => Policy_Enabled,
                         Defines        => Defines);
         Append_Defines (Mitigations    => Mitigations,
                         Section        => "vmEntry",
                         Policy_Enabled => Policy_Enabled,
                         Defines        => Defines);
         Append_Defines (Mitigations    => Mitigations,
                         Section        => "vmExit",
                         Policy_Enabled => Policy_Enabled,
                         Defines        => Defines);
      end;

      Mutools.Templates.Replace
        (Template => Tmpl,
         Pattern  => "__sk_mit_defines__",
         Content  => To_String (Defines));

      Mutools.Templates.Write
        (Template => Tmpl,
         Filename => Pkg);
   end Write;

end Spec.Skp_Mitigations_H;
