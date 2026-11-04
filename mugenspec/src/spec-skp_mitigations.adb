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

with DOM.Core.Elements;
with DOM.Core.Nodes;

with Interfaces;

with McKae.XML.XPath.XIA;

with Muxml.Utils;
with Mutools.Templates;
with Mutools.Utils;
with Mutools.XML_Utils;

with Mulog;

with Spec.Utils;
with String_Templates;

package body Spec.Skp_Mitigations
is

   use Interfaces;
   use McKae.XML.XPath.XIA;

   -------------------------------------------------------------------------

   --  Compute the IA32_ARCH_CAPABILITIES required mask from the
   --  <archCapabilities> child elements. Every declared bit must be set.
   procedure Compute_Arch_Cap_Mask
     (Mitigations : DOM.Core.Node;
      Mask        : out Interfaces.Unsigned_64);

   -------------------------------------------------------------------------

   procedure Compute_Arch_Cap_Mask
     (Mitigations : DOM.Core.Node;
      Mask        : out Interfaces.Unsigned_64)
   is
   begin
      Mask := 0;

      declare
         Requires : constant DOM.Core.Node_List := XPath_Query
           (N     => Mitigations,
            XPath => "archCapabilities/require");
      begin
         for I in 0 .. DOM.Core.Nodes.Length (List => Requires) - 1 loop
            declare
               Node   : constant DOM.Core.Node
                 := DOM.Core.Nodes.Item (List  => Requires,
                                         Index => I);
               Name   : constant String := DOM.Core.Elements.Get_Attribute
                 (Elem => Node,
                  Name => "bit");
               Bit    : constant Interfaces.Unsigned_64
                 := Shift_Left (Value  => 1,
                                Amount => Spec.Utils.Arch_Cap_Bit
                                  (Name => Name));
            begin
               Mask := Mask or Bit;
            end;
         end loop;
      end;
   end Compute_Arch_Cap_Mask;

   -------------------------------------------------------------------------

   procedure Write
     (Output_Dir : String;
      Policy     : Muxml.XML_Data_Type)
   is
      Pkg : constant String := Output_Dir & "/skp-mitigations.ads";

      Tmpl        : Mutools.Templates.Template_Type;
      Mitigations : constant DOM.Core.Node := Muxml.Utils.Get_Element
        (Doc   => Policy.Doc,
         XPath => "/system/hardware/processor/x86_64/mitigations");
   begin

      --  Not needed on ARMv8-A or when the mitigation policy is disabled.

      if Mutools.XML_Utils.Is_Arm64 (Policy => Policy)
        or else DOM.Core.Elements.Get_Attribute
          (Elem => Mitigations,
           Name => "enable") = "false"
      then
         return;
      end if;

      Mulog.Log (Msg => "Writing mitigation spec to '" & Pkg & "'");

      declare
         Min_MCU_Revision : constant String := Muxml.Utils.Get_Attribute
           (Doc   => Mitigations,
            XPath => "mcu",
            Name  => "minRevision");
         Mask : Interfaces.Unsigned_64;
      begin
         Compute_Arch_Cap_Mask
           (Mitigations => Mitigations,
            Mask        => Mask);

         Tmpl := Mutools.Templates.Create
           (Content => String_Templates.skp_mitigations_ads);
         Mutools.Templates.Replace
           (Template => Tmpl,
            Pattern  => "__min_mcu_revision__",
            Content  => Min_MCU_Revision);
         Mutools.Templates.Replace
           (Template => Tmpl,
            Pattern  => "__arch_cap_mask__",
            Content  => Mutools.Utils.To_Hex (Number => Mask));

         Mutools.Templates.Write
           (Template => Tmpl,
            Filename => Pkg);
      end;
   end Write;

end Spec.Skp_Mitigations;
