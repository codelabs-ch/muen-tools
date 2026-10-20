--
--  Copyright (C) 2014, 2015  Reto Buerki <reet@codelabs.ch>
--  Copyright (C) 2014, 2015  Adrian-Ken Rueegsegger <ken@codelabs.ch>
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

with Ada.Strings.Fixed;

with DOM.Core.Nodes;

with Muxml.Utils;

package body Spec.Utils
is

   -------------------------------------------------------------------------

   function Arch_Cap_Bit (Name : String) return Natural
   is
   begin
      if Name = "RDCL_NO" then
         return 0;
      elsif Name = "IBRS_ALL" then
         return 1;
      elsif Name = "SKIP_L1DFL_VMENTRY" then
         return 3;
      elsif Name = "SSB_NO" then
         return 4;
      elsif Name = "MDS_NO" then
         return 5;
      elsif Name = "IF_PSCHANGE_MC_NO" then
         return 6;
      elsif Name = "TAA_NO" then
         return 8;
      elsif Name = "SBDR_SSDP_NO" then
         return 13;
      elsif Name = "FBSDP_NO" then
         return 14;
      elsif Name = "PSDP_NO" then
         return 15;
      elsif Name = "FB_CLEAR" then
         return 17;
      elsif Name = "BHI_NO" then
         return 20;
      elsif Name = "PBRSB_NO" then
         return 24;
      elsif Name = "GDS_CTRL" then
         return 25;
      elsif Name = "GDS_NO" then
         return 26;
      elsif Name = "RFDS_NO" then
         return 27;
      elsif Name = "RFDS_CLEAR" then
         return 28;
      end if;
      raise Constraint_Error with "Unknown archCapabilities bit: " & Name;
   end Arch_Cap_Bit;

   -------------------------------------------------------------------------

   function Get_CPU_APIC_ID_Map
     (CPU_Nodes : DOM.Core.Node_List)
      return CPU_To_APIC_ID_Array
   is
      Max_CPU_ID : constant Natural := DOM.Core.Nodes.Length (CPU_Nodes) - 1;
      Res        : CPU_To_APIC_ID_Array (0 .. Max_CPU_ID) := (others => 0);
   begin
      for I in 0 .. Max_CPU_ID loop
         declare
            CPU_ID_Str : constant String := Ada.Strings.Fixed.Trim
              (Source => I'Img,
               Side   => Ada.Strings.Left);
            Cur_APIC_ID_Str : constant String
              := Muxml.Utils.Get_Attribute
                 (Nodes     => CPU_Nodes,
                  Ref_Attr  => "cpuId",
                  Ref_Value => CPU_ID_Str,
                  Attr_Name => "apicId");
         begin
            Res (I) := Natural'Value (Cur_APIC_ID_Str);
         end;
      end loop;

      return Res;
   end Get_CPU_APIC_ID_Map;

   -------------------------------------------------------------------------

   function Get_IRQ_Count
     (IRQs     : DOM.Core.Node_List;
      IRQ_Kind : Mutools.XML_Utils.IRQ_Kind)
      return Natural
   is
      Count : Natural := 0;
   begin
      for I in Natural range 0 .. DOM.Core.Nodes.Length (List => IRQs) - 1 loop
         declare
            use type Mutools.XML_Utils.IRQ_Kind;

            Irq_Node : constant DOM.Core.Node
              := DOM.Core.Nodes.Item (List  => IRQs,
                                      Index => I);
            Cur_Kind : constant Mutools.XML_Utils.IRQ_Kind
              := Mutools.XML_Utils.Get_IRQ_Kind
                (Dev => DOM.Core.Nodes.Parent_Node (N => Irq_Node));
         begin
            if Cur_Kind = IRQ_Kind then
               Count := Count + 1;
            end if;
         end;
      end loop;

      return Count;
   end Get_IRQ_Count;

   -------------------------------------------------------------------------

   function Requires_MCU (Policy : Muxml.XML_Data_Type) return Boolean
   is
      use type DOM.Core.Node;

      Node : constant DOM.Core.Node :=
        Muxml.Utils.Get_Element
          (Doc   => Policy.Doc,
           XPath => "/system/memory/memory[@type='kernel_microcode']");
   begin
      return Node /= null;
   end Requires_MCU;

   -------------------------------------------------------------------------

   function To_Number
     (Fields  : DOM.Core.Node_List;
      Default : Interfaces.Unsigned_64 := 0)
      return Interfaces.Unsigned_64
   is
      Result : Interfaces.Unsigned_64 := Default;
   begin
      for I in 0 .. DOM.Core.Nodes.Length (List => Fields) - 1 loop
         declare
            Flag_Node : constant DOM.Core.Node := DOM.Core.Nodes.Item
              (List  => Fields,
               Index => I);
            Flag_Name : constant Bitfield_Type := Bitfield_Type'Value
              (DOM.Core.Nodes.Node_Name (N => Flag_Node));
            Flag_Value : constant String       := DOM.Core.Nodes.Node_Value
              (N => DOM.Core.Nodes.First_Child (N => Flag_Node));
         begin
            if Flag_Value = "1" then
               Result := Mutools.Utils.Bit_Set
                 (Value => Result,
                  Pos   => Map (Flag_Name));
            else
               Result := Mutools.Utils.Bit_Clear
                 (Value => Result,
                  Pos   => Map (Flag_Name));
            end if;
         end;
      end loop;

      return Result;
   end To_Number;

end Spec.Utils;
