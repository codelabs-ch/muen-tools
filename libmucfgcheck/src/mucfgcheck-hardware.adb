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
with Ada.Strings.Unbounded;

with DOM.Core.Nodes;
with DOM.Core.Elements;

with McKae.XML.XPath.XIA;

with Mulog;
with Muxml.Utils;
with Mutools.Utils;
with Mutools.Match;
with Mutools.XML_Utils;
with Mutools.Constants;

with Mucfgcheck.Utils;
with Mucfgcheck.Validation_Errors;

package body Mucfgcheck.Hardware
is

   use McKae.XML.XPath.XIA;

   --  Checks that devices of given type identified by the specified capability
   --  name exist and declare Dev_Mem_Count device memory resources. Min_Count
   --  defines the minimum, Max_Count the maximum number of devices that must
   --  be present in the system. A Max_Count of 0 means that there is no upper
   --  limit.
   procedure Check_Hardware_Device_Presence
     (XML_Data      : Muxml.XML_Data_Type;
      Device_Type   : String;
      Cap_Name      : String;
      Min_Count     : Natural;
      Max_Count     : Natural;
      Dev_Mem_Count : Positive);

   -------------------------------------------------------------------------

   procedure Check_Hardware_Device_Presence
     (XML_Data      : Muxml.XML_Data_Type;
      Device_Type   : String;
      Cap_Name      : String;
      Min_Count     : Natural;
      Max_Count     : Natural;
      Dev_Mem_Count : Positive)
   is
      Devices   : constant DOM.Core.Node_List
        := McKae.XML.XPath.XIA.XPath_Query
          (N     => XML_Data.Doc,
           XPath => "/system/hardware/devices/device/capabilities/"
           & "capability[@name='" & Cap_Name & "']/../..");
      Dev_Count : constant Natural := DOM.Core.Nodes.Length (List => Devices);
   begin
      Mulog.Log (Msg => "Checking presence of" & Dev_Count'Img
                 & " " & Device_Type & " memory region(s)");

      if Dev_Count < Min_Count then
         Validation_Errors.Insert
           (Msg => Device_Type & " count is"
            & Dev_Count'Img & " but must be at least" & Min_Count'Img);
      elsif Max_Count /= 0 and then Dev_Count > Max_Count then
         Validation_Errors.Insert
           (Msg => Device_Type & " count is"
            & Dev_Count'Img & " but must not be larger than" & Max_Count'Img);
      end if;

      for I in 0 .. Dev_Count - 1 loop
         declare
            Dev_Node  : constant DOM.Core.Node
              := DOM.Core.Nodes.Item
                (List  => Devices,
                 Index => I);
            Dev_Name  : constant String
              := DOM.Core.Elements.Get_Attribute
                (Elem => Dev_Node,
                 Name => "name");
            Memory    : constant DOM.Core.Node_List
              := McKae.XML.XPath.XIA.XPath_Query
                (N     => Dev_Node,
                 XPath => "memory");
            Mem_Count : constant Natural
              := DOM.Core.Nodes.Length (List => Memory);
         begin
            if Mem_Count < 1 then
               Validation_Errors.Insert
                 (Msg => Device_Type & " device '"
                  & Dev_Name & "' has no memory region");
            elsif Mem_Count /= Dev_Mem_Count then
               Validation_Errors.Insert
                 (Msg => Device_Type & " device '"
                  & Dev_Name & "' has unexpected mmio count ("
                  & Ada.Strings.Fixed.Trim
                     (Source => Mem_Count'Img,
                      Side   => Ada.Strings.Left)
                  & " /=" & Dev_Mem_Count'Img & ")");
            end if;
         end;
      end loop;
   end Check_Hardware_Device_Presence;

   -------------------------------------------------------------------------

   procedure CPU_APIC_IDs (XML_Data : Muxml.XML_Data_Type)
   is
      Sub_Nodes : constant DOM.Core.Node_List
        := McKae.XML.XPath.XIA.XPath_Query
          (N     => XML_Data.Doc,
           XPath => "/system/hardware/processor/x86_64/cpu");
      Sub_Node_Count : constant Natural
        := DOM.Core.Nodes.Length (List => Sub_Nodes);
   begin
      Mulog.Log (Msg => "Checking CPU APIC IDs and BSP presence");
      --D @Item(List => cpu_apic_id_checks).
      --D Exactly one node with \texttt{apicId} value specified by the
      --D \texttt{bspApicId} attribute must exist and must have a \texttt{cpuId}
      --D value of 0, i.e. the BSP is part of the system scheduling plan and the
      --D first CPU.

      BSP_Presence :
      declare
         use type DOM.Core.Node;

         BSP_APIC_ID : constant String := Muxml.Utils.Get_Attribute
           (Doc   => XML_Data.Doc,
            XPath => "/system/hardware/processor/x86_64",
            Name  => "bspApicId");
         Nodes : constant DOM.Core.Node_List
           := McKae.XML.XPath.XIA.XPath_Query
             (N     => XML_Data.Doc,
              XPath => "/system/hardware/processor/x86_64/cpu[@apicId='"
              & BSP_APIC_ID & "']");
         Node_Count : constant Natural := DOM.Core.Nodes.Length (List => Nodes);
      begin
         if Node_Count /= 1 then
            if Node_Count < 1 then
               Validation_Errors.Insert
                 (Msg => "No BSP CPU with APIC ID " & BSP_APIC_ID & " present");
               return;
            else
               Validation_Errors.Insert
                 (Msg => "Multiple CPUs with BSP APIC ID " & BSP_APIC_ID
                  & " present");
            end if;
         end if;

         declare
            BSP : constant DOM.Core.Node
              := DOM.Core.Nodes.Item (List  => Nodes,
                                      Index => 0);
            CPU_ID : constant String
            := DOM.Core.Elements.Get_Attribute (Elem => BSP,
                                                Name => "cpuId");
         begin
            if CPU_ID /= "0" then
               Validation_Errors.Insert
                 (Msg => "BSP CPU has unexpected CPU ID " & CPU_ID
                  & ", must be 0");
            end if;
         end;
      end BSP_Presence;

      --D @Item(List => cpu_apic_id_checks).
      --D All \texttt{apicId} attributes must have even numbers

      Even_APIC_ID :
      for I in 0 .. Sub_Node_Count - 1 loop
         declare
            Node : constant DOM.Core.Node
              := DOM.Core.Nodes.Item
                (List  => Sub_Nodes,
                 Index => I);
            CPU_ID : constant String
              := DOM.Core.Elements.Get_Attribute
                (Elem => Node,
                 Name => "cpuId");
            APIC_ID : constant String
              := DOM.Core.Elements.Get_Attribute
                   (Elem => Node,
                    Name => "apicId");
         begin
            if Natural'Value (APIC_ID) mod 2 /= 0 then
               Validation_Errors.Insert
                 (Msg => "Processor CPU sub-element with "
                  & "CPU ID " & CPU_ID & " has uneven APIC ID " & APIC_ID);
            end if;
         end;
      end loop Even_APIC_ID;
   end CPU_APIC_IDs;

   -------------------------------------------------------------------------

   procedure CPU_Count (XML_Data : Muxml.XML_Data_Type)
   is
      Active_CPUs   : constant Positive
        := Mutools.XML_Utils.Get_Active_CPU_Count (Data => XML_Data);
      Physical_CPUs : constant Positive
        := Positive'Value
          (Muxml.Utils.Get_Attribute
             (Doc   => XML_Data.Doc,
              XPath => "/system/hardware/processor",
              Name  => "cpuCores"));
   begin
      Mulog.Log (Msg => "Checking CPU core count");

      if Active_CPUs > Physical_CPUs then
         Validation_Errors.Insert
           (Msg => "System requires" & Active_CPUs'Img
            & " but hardware only provides" & Physical_CPUs'Img
            & " CPU(s)");
      end if;
   end CPU_Count;

   -------------------------------------------------------------------------

   procedure CPU_Sub_Elements (XML_Data : Muxml.XML_Data_Type)
   is
      Physical_CPUs : constant Positive
        := Positive'Value
          (Muxml.Utils.Get_Attribute
             (Doc   => XML_Data.Doc,
              XPath => "/system/hardware/processor",
              Name  => "cpuCores"));
      Sub_Nodes : constant DOM.Core.Node_List
        := McKae.XML.XPath.XIA.XPath_Query
          (N     => XML_Data.Doc,
           XPath => "/system/hardware/processor/*/cpu");
      Sub_Node_Count : constant Natural
        := DOM.Core.Nodes.Length (List => Sub_Nodes);
   begin
      Mulog.Log (Msg => "Checking CPU configuration");

      --D @Text(Section  => 'system_src.xsd:processorType',
      --D       Priority => 0).
      --D The \texttt{cpu} elements must fulfill the following constraints to
      --D be valid:

      --D @UL(Id       => cpu_subs_checks,
      --D     Section  => 'system_src.xsd:processorType',
      --D     Priority => 0).

      --D @Item(List => cpu_subs_checks).
      --D A node exists for every physical core of the system

      if Sub_Node_Count /= Physical_CPUs then
         Validation_Errors.Insert
           (Msg => "Hardware processor element requires"
            & Physical_CPUs'Img & " CPU sub-elements, but" & Sub_Node_Count'Img
            & " given");
      end if;

      --D @Item(List => cpu_subs_checks).
      --D The optional \texttt{cpuId} attribute of all elements must be
      --D consecutive

      Consecutive_CPU_IDs :
      declare

         --  Returns the error message for a given reference node.
         procedure Error_Msg
           (Node    :     DOM.Core.Node;
            Err_Str : out Ada.Strings.Unbounded.Unbounded_String;
            Fatal   : out Boolean);

         --  Returns True if the left and right numbers are adjacent.
         function Is_Adjacent (Left, Right : DOM.Core.Node) return Boolean;

         -------------------------------------------------------------------

         procedure Error_Msg
           (Node    :     DOM.Core.Node;
            Err_Str : out Ada.Strings.Unbounded.Unbounded_String;
            Fatal   : out Boolean)
         is
            pragma Unreferenced (Node);
         begin
            Err_Str := Ada.Strings.Unbounded.To_Unbounded_String
              ("Processor CPU IDs not consecutive");
            Fatal := False;
         end Error_Msg;

         -------------------------------------------------------------------

         function Is_Adjacent (Left, Right : DOM.Core.Node) return Boolean
         is
         begin
            return Utils.Is_Adjacent_Number
              (Left  => Left,
               Right => Right,
               Attr  => "cpuId");
         end Is_Adjacent;
      begin
         if Sub_Node_Count > 1 then
            For_Each_Match
              (Source_Nodes => Sub_Nodes,
               Ref_Nodes    => Sub_Nodes,
               Log_Message  => "Allocated CPU IDs for consecutiveness",
               Error        => Error_Msg'Access,
               Match        => Is_Adjacent'Access);
         end if;
      end Consecutive_CPU_IDs;

      --D @Item(List => cpu_subs_checks).
      --D If specified, a node with \texttt{cpuId} value \texttt{0} must exist

      CPU_ID_0 :
      declare
         use type DOM.Core.Node;

         Node : constant DOM.Core.Node
           := Muxml.Utils.Get_Element
             (Nodes     => Sub_Nodes,
              Ref_Attr  => "cpuId",
              Ref_Value => "0");
      begin
         if Node = null then
            Validation_Errors.Insert
              (Msg => "CPU sub-element with CPU ID 0 not found");
         end if;
      end CPU_ID_0;
   end CPU_Sub_Elements;

   -------------------------------------------------------------------------

   procedure IOAPIC_Cap_SID (XML_Data : Muxml.XML_Data_Type)
   is
      IOAPICs : constant DOM.Core.Node_List
        := McKae.XML.XPath.XIA.XPath_Query
          (N     => XML_Data.Doc,
           XPath => "/system/hardware/devices/device[capabilities/"
           & "capability/@name='ioapic']");
      Count : constant Natural := DOM.Core.Nodes.Length (List => IOAPICs);
   begin
      Mulog.Log (Msg => "Checking Source ID capability for" & Count'Img
                 & " I/O APIC(s)");

      for I in 0 .. Count - 1 loop
         declare
            use type DOM.Core.Node;

            IOAPIC  : constant DOM.Core.Node
              := DOM.Core.Nodes.Item
                (List  => IOAPICs,
                 Index => I);
            Name    : constant String
              := DOM.Core.Elements.Get_Attribute
                (Elem => IOAPIC,
                 Name => "name");
            SID_Cap : constant DOM.Core.Node
              := Muxml.Utils.Get_Element
                (Doc   => IOAPIC,
                 XPath => "capabilities/capability[@name='source_id']");
         begin
            if SID_Cap = null or else DOM.Core.Nodes.Node_Value
              (N => DOM.Core.Nodes.First_Child (N => SID_Cap))'Length = 0
            then
               Validation_Errors.Insert
                 (Msg => "Source ID capability of I/O APIC '"
                  & Name & "' is not set");
               goto Continue_Loop;
            end if;

            declare
               SID_Str : constant String := DOM.Core.Nodes.Node_Value
                 (N => DOM.Core.Nodes.First_Child (N => SID_Cap));
               Unused_SID_Value : Interfaces.Unsigned_16;
            begin
               Unused_SID_Value := Interfaces.Unsigned_16'Value (SID_Str);

            exception
               when others =>
                  Validation_Errors.Insert
                    (Msg => "Source ID capability of I/O "
                     & "APIC '" & Name & "' set to invalid value '"
                     & SID_Str & "'");
            end;
         end;
         <<Continue_Loop>>
      end loop;
   end IOAPIC_Cap_SID;

   -------------------------------------------------------------------------

   procedure IOAPIC_Presence (XML_Data : Muxml.XML_Data_Type)
   is
   begin
      Check_Hardware_Device_Presence
        (XML_Data      => XML_Data,
         Device_Type   => "I/O APIC",
         Cap_Name      => "ioapic",
         Min_Count     => 1,
         Max_Count     => 0,
         Dev_Mem_Count => 1);
   end IOAPIC_Presence;

   -------------------------------------------------------------------------

   procedure IOMMU_Cap_Agaw (XML_Data : Muxml.XML_Data_Type)
   is
      use Ada.Strings.Unbounded;

      IOMMUs    : constant DOM.Core.Node_List
        := McKae.XML.XPath.XIA.XPath_Query
          (N     => XML_Data.Doc,
           XPath => "/system/hardware/devices/device[capabilities/"
           & "capability/@name='iommu']");
      Last_Agaw : Unbounded_String;
   begin
      Mulog.Log (Msg => "Checking AGAW capability for"
                 & DOM.Core.Nodes.Length (List => IOMMUs)'Img & " IOMMU(s)");

      for I in 0 .. DOM.Core.Nodes.Length (IOMMUs) - 1 loop
         declare
            use type DOM.Core.Node;

            IOMMU : constant DOM.Core.Node
              := DOM.Core.Nodes.Item
                (List  => IOMMUs,
                 Index => I);
            Name  : constant String
              := DOM.Core.Elements.Get_Attribute
                (Elem => IOMMU,
                 Name => "name");
            Agaw  : constant DOM.Core.Node
              := Muxml.Utils.Get_Element
                (Doc   => IOMMU,
                 XPath => "capabilities/capability[@name='agaw']");
         begin
            if Agaw = null or else DOM.Core.Nodes.Node_Value
              (N => DOM.Core.Nodes.First_Child (N => Agaw))'Length = 0
            then
               Validation_Errors.Insert
                 (Msg => "AGAW capability of IOMMU '" & Name & "' is not set");
            end if;

            declare
               Agaw_Str : constant String := DOM.Core.Nodes.Node_Value
                 (N => DOM.Core.Nodes.First_Child (N => Agaw));
            begin
               if Agaw_Str /= "39" and then Agaw_Str /= "48" then
                  Validation_Errors.Insert
                    (Msg => "AGAW capability of IOMMU '"
                     & Name & "' set to invalid value '" & Agaw_Str & "'");
               end if;

               if Last_Agaw = Null_Unbounded_String then
                  Last_Agaw := To_Unbounded_String (Agaw_Str);
               elsif Last_Agaw /= Agaw_Str then
                  Validation_Errors.Insert
                    (Msg => "IOMMUs have different AGAW "
                     & "capabilities set ('" & To_String (Last_Agaw)
                     & "' vs. '" & Agaw_Str & "')");
               end if;
            end;
         end;
      end loop;
   end IOMMU_Cap_Agaw;

   -------------------------------------------------------------------------

   procedure IOMMU_Cap_Register_Offsets (XML_Data : Muxml.XML_Data_Type)
   is
      --  Fault Register must not overlap common registers and exceed 4 KB.
      type Fr_Offset_Range is range 16#c0# .. 16#ff0#;
      --  See Intel VT-d Specification, "10.4.2 Capability Register"
      type NFR_Range is range 1 .. 256;

      IOMMUs : constant DOM.Core.Node_List
        := McKae.XML.XPath.XIA.XPath_Query
          (N     => XML_Data.Doc,
           XPath => "/system/hardware/devices/device[capabilities/"
           & "capability/@name='iommu']");
      Last_NFR : NFR_Range := NFR_Range'First;
      NFR_Seen : Boolean := False;
   begin
      Mulog.Log (Msg => "Checking register offset capabilities for"
                 & DOM.Core.Nodes.Length (List => IOMMUs)'Img & " IOMMU(s)");

      for I in 0 .. DOM.Core.Nodes.Length (List => IOMMUs) - 1 loop
         declare
            use type DOM.Core.Node;

            IOMMU : constant DOM.Core.Node
              := DOM.Core.Nodes.Item
                (List  => IOMMUs,
                 Index => I);
            Name : constant String
              := DOM.Core.Elements.Get_Attribute
                (Elem => IOMMU,
                 Name => "name");
            Fro_Cap : constant DOM.Core.Node
              := Muxml.Utils.Get_Element
                (Doc   => IOMMU,
                 XPath => "capabilities/capability[@name='fr_offset']");
            Nfr_Cap : constant DOM.Core.Node
              := Muxml.Utils.Get_Element
                (Doc   => IOMMU,
                 XPath => "capabilities/capability[@name='nfr']");
            Iotlb_Inv_Cap : constant DOM.Core.Node
              := Muxml.Utils.Get_Element
                (Doc   => IOMMU,
                 XPath => "capabilities/capability"
                 & "[@name='iotlb_invalidate_offset']");

            type Iotlb_Inv_Offset_Range is range 0 .. (2 ** 10 - 1) * 16 + 8;

            Fr_Offset_Value        : Fr_Offset_Range := Fr_Offset_Range'First;
            Fr_Offset_Valid        : Boolean := False;
            NFR_Value              : NFR_Range := NFR_Range'First;
            NFR_Valid              : Boolean := False;
            Iotlb_Inv_Offset_Value_Unused : Iotlb_Inv_Offset_Range;
         begin
            if Fro_Cap = null or else DOM.Core.Nodes.Node_Value
              (N => DOM.Core.Nodes.First_Child (N => Fro_Cap))'Length = 0
            then
               Validation_Errors.Insert
                 (Msg => "Capability 'fr_offset' of IOMMU '"
                  & Name & "' is not set");
            else
               begin
                  Fr_Offset_Value := Fr_Offset_Range'Value
                    (DOM.Core.Nodes.Node_Value
                       (N => DOM.Core.Nodes.First_Child (N => Fro_Cap)));
                  Fr_Offset_Valid := True;

               exception
                  when others =>
                     Validation_Errors.Insert
                       (Msg => "Capability 'fr_offset' of "
                        & "IOMMU '" & Name & "' not in allowed range"
                        & Fr_Offset_Range'First'Img & " .."
                        & Fr_Offset_Range'Last'Img);
               end;
            end if;

            if Nfr_Cap = null or else DOM.Core.Nodes.Node_Value
              (N => DOM.Core.Nodes.First_Child (N => Nfr_Cap))'Length = 0
            then
               Validation_Errors.Insert
                 (Msg => "Capability 'nfr' of IOMMU '"
                  & Name & "' is not set");
            else
               begin
                  NFR_Value := NFR_Range'Value
                    (DOM.Core.Nodes.Node_Value
                       (N => DOM.Core.Nodes.First_Child (N => Nfr_Cap)));
                  NFR_Valid := True;

               exception
                  when others =>
                     Validation_Errors.Insert
                       (Msg => "Capability 'nfr' of IOMMU '"
                        & Name & "' not in allowed range"
                        & NFR_Range'First'Img & " .."
                        & NFR_Range'Last'Img);
               end;
            end if;

            if NFR_Valid then
               if not NFR_Seen then
                  Last_NFR := NFR_Value;
                  NFR_Seen := True;
               elsif Last_NFR /= NFR_Value then
                  Validation_Errors.Insert
                    (Msg => "IOMMUs have differing NFR capability values:"
                     & Last_NFR'Img & " /=" & NFR_Value'Img);
               end if;
            end if;

            if Fr_Offset_Valid and NFR_Valid then
               if Natural (Fr_Offset_Value) + Natural (NFR_Value) * 16
                 > Mutools.Constants.Page_Size
               then
                  Validation_Errors.Insert
                    (Msg => "Capability 'fr_offset' of IOMMU '" & Name
                     & "' with NFR" & NFR_Value'Img
                     & " extends past the 4K register page");
               end if;
            end if;

            if Iotlb_Inv_Cap = null or else DOM.Core.Nodes.Node_Value
              (N => DOM.Core.Nodes.First_Child (N => Iotlb_Inv_Cap))'Length = 0
            then
               Validation_Errors.Insert
                 (Msg => "Capability "
                  & "'iotlb_invalidate_offset' of IOMMU '" & Name
                  & "' is not set");
            end if;

            begin
               Iotlb_Inv_Offset_Value_Unused := Iotlb_Inv_Offset_Range'Value
                 (DOM.Core.Nodes.Node_Value
                    (N => DOM.Core.Nodes.First_Child (N => Iotlb_Inv_Cap)));

            exception
               when others =>
                  Validation_Errors.Insert
                    (Msg => "Capability "
                     & "'iotlb_invalidate_offset' of IOMMU '" & Name
                     & "' not in allowed range"
                     & Iotlb_Inv_Offset_Range'First'Img & " .."
                     & Iotlb_Inv_Offset_Range'Last'Img);
            end;
         end;
      end loop;
   end IOMMU_Cap_Register_Offsets;

   -------------------------------------------------------------------------

   procedure IOMMU_Presence (XML_Data : Muxml.XML_Data_Type)
   is
   begin
      Check_Hardware_Device_Presence
        (XML_Data      => XML_Data,
         Device_Type   => "IOMMU",
         Cap_Name      => "iommu",
         Min_Count     => 1,
         Max_Count     => 8,
         Dev_Mem_Count => (if Mutools.XML_Utils.Is_Arm64
                            (Policy => XML_Data) then 2 else 1));
   end IOMMU_Presence;

   -------------------------------------------------------------------------

   procedure Memory_Block_Overlap (XML_Data : Muxml.XML_Data_Type)
   is
      Nodes : constant DOM.Core.Node_List := XPath_Query
        (N     => XML_Data.Doc,
         XPath => "/system/hardware/memory/memoryBlock");
   begin
      Check_Memory_Overlap (Nodes        => Nodes,
                            Region_Type  => "hardware memory block",
                            Address_Attr => "physicalAddress");
   end Memory_Block_Overlap;

   -------------------------------------------------------------------------

   procedure Memory_Block_Size (XML_Data : Muxml.XML_Data_Type)
   is
      Nodes : constant DOM.Core.Node_List := XPath_Query
        (N     => XML_Data.Doc,
         XPath => "/system/hardware/memory/memoryBlock");
   begin
      Check_Attribute (Nodes     => Nodes,
                       Node_Type => "hardware memory block",
                       Attr      => "size",
                       Name_Attr => "name",
                       Test      => Mod_Equal_Zero'Access,
                       B         => Mutools.Constants.Page_Size,
                       Error_Msg => "not multiple of page size (4K)");
   end Memory_Block_Size;

   -------------------------------------------------------------------------

   procedure Memory_Space (XML_Data : Muxml.XML_Data_Type)
   is
      Blocks    : constant DOM.Core.Node_List := XPath_Query
        (N     => XML_Data.Doc,
         XPath => "/system/hardware/memory/memoryBlock/@size");
      Mems      : constant DOM.Core.Node_List := XPath_Query
        (N     => XML_Data.Doc,
         XPath => "/system/memory/memory/@size");
      Block_Sum : constant Interfaces.Unsigned_64
        := Muxml.Utils.Sum
          (Nodes  => Blocks,
           Getter => DOM.Core.Nodes.Node_Value'Access);
      Mem_Sum   : constant Interfaces.Unsigned_64
        := Muxml.Utils.Sum
          (Nodes  => Mems,
           Getter => DOM.Core.Nodes.Node_Value'Access);
   begin
      Mulog.Log (Msg => "Checking size of" & DOM.Core.Nodes.Length
                 (List => Mems)'Img & " physical memory region(s) against"
                 & DOM.Core.Nodes.Length (List => Blocks)'Img
                 & " memory block(s)");

      if Mem_Sum > Block_Sum then
         Validation_Errors.Insert
           (Msg => "Allocated " & Mutools.Utils.To_Hex
              (Number => Mem_Sum) & " bytes of physical memory but only "
            & Mutools.Utils.To_Hex (Number => Block_Sum)
            & " bytes available by the hardware");
      end if;
   end Memory_Space;

   -------------------------------------------------------------------------

   procedure PCI_BAR_Config (XML_Data : Muxml.XML_Data_Type)
   is
      PCI_Devs : constant DOM.Core.Node_List := XPath_Query
        (N     => XML_Data.Doc,
         XPath => "/system/hardware/devices/device[pci]");
      PCI_Dev_Count : constant Natural
        := DOM.Core.Nodes.Length (List => PCI_Devs);
   begin
      Mulog.Log (Msg => "Checking PCI BAR config of"
                 & PCI_Dev_Count'Img & " device(s)");

      for I in 0 .. PCI_Dev_Count - 1 loop
         declare
            use type DOM.Core.Node;

            Dev : constant DOM.Core.Node
              := DOM.Core.Nodes.Item
                (List  => PCI_Devs,
                 Index => I);
            Dev_Name : constant String
              := DOM.Core.Elements.Get_Attribute
                (Elem => Dev,
                 Name => "name");
            Config : constant DOM.Core.Node
              := Muxml.Utils.Get_Element
                (Doc   => Dev,
                 XPath => "pci/bars");
            --  -1 because of mmconf, which must be present for every PCI
            --  device but is not a mmio BAR but a memory resource.
            Res_Count : constant Natural := DOM.Core.Nodes.Length
              (List => McKae.XML.XPath.XIA.XPath_Query
                 (N     => Dev,
                  XPath => "*[self::memory or self::ioPort]")) - 1;
         begin

            --  There are devices with no resources at all
            --  (i.e. host bridges).

            if Res_Count > 0 then
               if Config = null then
                  Validation_Errors.Insert
                    (Msg => "PCI device '" & Dev_Name & "' does not provide BAR"
                     & " config <bars> element");
               else
                  declare
                     Config_Bars : constant DOM.Core.Node_List
                       := McKae.XML.XPath.XIA.XPath_Query
                          (N     => Config,
                           XPath => "*[self::memory or self::ioPort or self::rom]");
                     Config_Bars_Count : constant Natural
                       := DOM.Core.Nodes.Length (List => Config_Bars);
                     Config_Ports : constant DOM.Core.Node_List
                       := McKae.XML.XPath.XIA.XPath_Query
                          (N     => Config,
                           XPath => "ioPort");
                     Config_Ports_Count : constant Natural
                       := DOM.Core.Nodes.Length (List => Config_Ports);
                     Port_Res_Count : constant Natural
                       := DOM.Core.Nodes.Length
                         (List => McKae.XML.XPath.XIA.XPath_Query
                            (N     => Dev,
                             XPath => "ioPort"));
                  begin

                     --  An explicitly empty <bars/> element is allowed and
                     --  signals that no BAR configuration is specified for
                     --  this device (e.g. device IO resources are specified
                     --  manually).

                     if Config_Bars_Count > 0 then

                        --  Additional memory regions without BAR configuration
                        --  (SR-IOV windows, ...) are permitted, so a
                        --  device may have fewer BAR config entries than
                        --  resources. Only more entries than available
                        --  resources are rejected.

                        if Config_Bars_Count > Res_Count then
                           Validation_Errors.Insert
                             (Msg => "PCI device '" & Dev_Name & "' BAR config"
                              & " count mismatch:" & Config_Bars_Count'Img & " >"
                              & Res_Count'Img);
                        end if;

                        --  Every I/O port resource must have a BAR config
                        --  entry. Only additional memory regions may be left
                        --  unconfigured.

                        if Config_Ports_Count /= Port_Res_Count then
                           Validation_Errors.Insert
                             (Msg => "PCI device '" & Dev_Name & "' BAR config"
                              & " I/O port count mismatch:" & Config_Ports_Count'Img
                              & " /=" & Port_Res_Count'Img);
                        end if;

                        --  Verify mem/port ref attribute uniqueness.

                        Attr_Uniqueness
                          (Nodes     =>
                             McKae.XML.XPath.XIA.XPath_Query
                               (N     => Config,
                                XPath => "memory"),
                           Attr_Name => "ref",
                           Error_Msg => "PCI device '" & Dev_Name
                           & "' BAR config memory reference not unique.");
                        Attr_Uniqueness
                          (Nodes     => Config_Ports,
                           Attr_Name => "ref",
                           Error_Msg => "PCI device '" & Dev_Name
                           & "' BAR config IO port reference not unique.");

                        --  Index attribute uniqueness.

                        Attr_Uniqueness
                          (Nodes     => Config_Bars,
                           Attr_Name => "index",
                           Error_Msg => "PCI device '" & Dev_Name
                           & "' BAR config index attributes not unique.");
                     end if;
                  end;
               end if;
            end if;
         end;
      end loop;
   end PCI_BAR_Config;

   -------------------------------------------------------------------------

   procedure PCI_BAR_Config_References (XML_Data : Muxml.XML_Data_Type)
   is

      use Ada.Strings.Unbounded;

      Res_Type : Unbounded_String := To_Unbounded_String ("memory");

      --  Returns the error message for a given reference node.
      procedure Error_Msg
        (Node    :     DOM.Core.Node;
         Err_Str : out Ada.Strings.Unbounded.Unbounded_String;
         Fatal   : out Boolean);

      ----------------------------------------------------------------------

      procedure Error_Msg
        (Node    :     DOM.Core.Node;
         Err_Str : out Ada.Strings.Unbounded.Unbounded_String;
         Fatal   : out Boolean)
      is
         Ref : constant String := DOM.Core.Elements.Get_Attribute
           (Elem => Node,
            Name => "ref");
         Dev : constant String := DOM.Core.Elements.Get_Attribute
           (Elem => Muxml.Utils.Ancestor_Node
              (Node  => Node,
               Level => 3),
            Name => "name");
      begin
         Err_Str := Ada.Strings.Unbounded.To_Unbounded_String
           ("PCI device '" & Dev & "' BAR config " & To_String (Res_Type)
            & " reference " & "'" & Ref & "' not found");
         Fatal := False;
      end Error_Msg;

      Devices : constant DOM.Core.Node_List
        := McKae.XML.XPath.XIA.XPath_Query
          (N     => XML_Data.Doc,
           XPath => "/system/hardware/devices/device[pci/bars]");
   begin
      for I in 0 .. DOM.Core.Nodes.Length (List => Devices) - 1 loop
         declare
            Dev : constant DOM.Core.Node
              := DOM.Core.Nodes.Item
                (List  => Devices,
                 Index => I);
            Dev_Name : constant String
              := DOM.Core.Elements.Get_Attribute
                (Elem => Dev,
                 Name => "name");
            Mem_Bars : constant DOM.Core.Node_List
              := McKae.XML.XPath.XIA.XPath_Query
                (N     => Dev,
                 XPath => "pci/bars/*[self::memory or self::rom]");
            Port_Bars : constant DOM.Core.Node_List
              := McKae.XML.XPath.XIA.XPath_Query
                (N     => Dev,
                 XPath => "pci/bars/ioPort");
            Dev_Memory : constant DOM.Core.Node_List
              := McKae.XML.XPath.XIA.XPath_Query
                (N     => Dev,
                 XPath => "memory");
            Dev_Ports : constant DOM.Core.Node_List
              := McKae.XML.XPath.XIA.XPath_Query
                (N     => Dev,
                 XPath => "ioPort");
         begin
            if DOM.Core.Nodes.Length (List => Mem_Bars) > 0 then
               For_Each_Match
                 (Source_Nodes => Mem_Bars,
                  Ref_Nodes    => Dev_Memory,
                  Log_Message  => "Device '" & Dev_Name & " 'BAR config memory ref(s)",
                  Error        => Error_Msg'Access,
                  Match        => Mutools.Match.Is_Valid_Ref_Name'Access);
            end if;

            if DOM.Core.Nodes.Length (List => Port_Bars) > 0 then
               Res_Type := To_Unbounded_String ("I/O port");
               For_Each_Match
                 (Source_Nodes => Port_Bars,
                  Ref_Nodes    => Dev_Ports,
                  Log_Message  => "Device '" & Dev_Name & " 'BAR config I/O port ref(s)",
                  Error        => Error_Msg'Access,
                  Match        => Mutools.Match.Is_Valid_Ref_Name'Access);
            end if;
         end;
      end loop;
   end PCI_BAR_Config_References;

   -------------------------------------------------------------------------

   procedure PCI_Config_Space (XML_Data : Muxml.XML_Data_Type)
   is
      Cfg_Address   : constant String := Muxml.Utils.Get_Attribute
        (Doc   => XML_Data.Doc,
         XPath => "/system/hardware/devices",
         Name  => "pciConfigAddress");
      Cfg_Size      : constant String := Muxml.Utils.Get_Attribute
        (Doc   => XML_Data.Doc,
         XPath => "/system/hardware/devices",
         Name  => "pciConfigSize");
      PCI_Dev_Count : constant Natural
        := DOM.Core.Nodes.Length
          (List => XPath_Query
             (N     => XML_Data.Doc,
              XPath => "/system/hardware/devices/device/pci"));
   begin
      Mulog.Log (Msg => "Checking PCI configuration space address & size");
      if PCI_Dev_Count > 0 then
         if Cfg_Address'Length = 0 then
            Validation_Errors.Insert
              (Msg => "Missing PCI configuration space address");
         end if;
         if Cfg_Size'Length = 0 then
            Validation_Errors.Insert
              (Msg => "Missing PCI configuration space size");
         end if;
      end if;
   end PCI_Config_Space;

   -------------------------------------------------------------------------

   procedure System_Board_Presence (XML_Data : Muxml.XML_Data_Type)
   is
      Devices : constant DOM.Core.Node_List
        := McKae.XML.XPath.XIA.XPath_Query
          (N     => XML_Data.Doc,
           XPath => "/system/hardware/devices/device[capabilities/"
           & "capability/@name='systemboard']");
   begin
      Mulog.Log (Msg => "Checking presence of system board device");

      if DOM.Core.Nodes.Length (List => Devices) = 1 then
         declare
            Dev : constant DOM.Core.Node
              := DOM.Core.Nodes.Item
                (List  => Devices,
                 Index => 0);
            Ports : constant DOM.Core.Node_List
              := McKae.XML.XPath.XIA.XPath_Query
                (N     => Dev,
                 XPath => "ioPort[(@start='16#0cf9#' and @end='16#0cf9#') or "
                 & "@name='pm1a_cnt']");
            Caps : constant DOM.Core.Node_List
              := McKae.XML.XPath.XIA.XPath_Query
                (N     => Dev,
                 XPath => "capabilities/capability[@name='pm1a_cnt_slp_typ']");
         begin
            if DOM.Core.Nodes.Length (List => Ports) = 2
              or else DOM.Core.Nodes.Length (List => Caps) = 1
            then
               return;
            end if;
         end;
      end if;

      Validation_Errors.Insert
        (Msg => "System board device with reset/poweroff configuration "
         & "missing or incomplete");
   end System_Board_Presence;

end Mucfgcheck.Hardware;
