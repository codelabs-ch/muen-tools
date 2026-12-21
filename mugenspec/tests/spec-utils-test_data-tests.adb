--  This package has been generated automatically by GNATtest.
--  You are allowed to add your code to the bodies of test routines.
--  Such changes will be kept during further regeneration of this file.
--  All code placed outside of test routine bodies will be lost. The
--  code intended to set up and tear down the test environment should be
--  placed into Spec.Utils.Test_Data.

with AUnit.Assertions; use AUnit.Assertions;
with System.Assertions;

--  begin read only
--  id:2.2/00/
--
--  This section can be used to add with clauses if necessary.
--
--  end read only
with Ada.Exceptions;
with Muxml.Utils;
--  begin read only
--  end read only
package body Spec.Utils.Test_Data.Tests is

--  begin read only
--  id:2.2/01/
--
--  This section can be used to add global variables and other elements.
--
--  end read only

--  begin read only
--  end read only

--  begin read only
   procedure Test_Get_IRQ_Count (Gnattest_T : in out Test);
   procedure Test_Get_IRQ_Count_6a25e1 (Gnattest_T : in out Test) renames Test_Get_IRQ_Count;
--  id:2.2/6a25e10d4be9c4b3/Get_IRQ_Count/1/0/
   procedure Test_Get_IRQ_Count (Gnattest_T : in out Test) is
--  end read only

      pragma Unreferenced (Gnattest_T);

      Policy : Muxml.XML_Data_Type;
   begin
      Muxml.Parse (Data => Policy,
                   Kind => Muxml.Format_B,
                   File => "data/test_policy.xml");

      declare
         Physical_IRQs : constant DOM.Core.Node_List
           := McKae.XML.XPath.XIA.XPath_Query
             (N     => Policy.Doc,
              XPath => "/system/hardware/devices/device/irq");
      begin
         Assert (Condition => Get_IRQ_Count
                 (IRQs     => Physical_IRQs,
                  IRQ_Kind => Mutools.XML_Utils.IRQ_ISA) = 2,
                 Message   => "ISA IRQ count mismatch");
         Assert (Condition => Get_IRQ_Count
                 (IRQs     => Physical_IRQs,
                  IRQ_Kind => Mutools.XML_Utils.IRQ_PCI_LSI) = 1,
                 Message   => "PCI LSI IRQ count mismatch");
         Assert (Condition => Get_IRQ_Count
                 (IRQs     => Physical_IRQs,
                  IRQ_Kind => Mutools.XML_Utils.IRQ_PCI_MSI) = 1,
                 Message   => "PCI MSI IRQ count mismatch");
      end;
--  begin read only
   end Test_Get_IRQ_Count;
--  end read only


--  begin read only
   procedure Test_Get_CPU_APIC_ID_Map (Gnattest_T : in out Test);
   procedure Test_Get_CPU_APIC_ID_Map_bfa44b (Gnattest_T : in out Test) renames Test_Get_CPU_APIC_ID_Map;
--  id:2.2/bfa44bc3a93fc7de/Get_CPU_APIC_ID_Map/1/0/
   procedure Test_Get_CPU_APIC_ID_Map (Gnattest_T : in out Test) is
--  end read only

      pragma Unreferenced (Gnattest_T);

      Impl   : DOM.Core.DOM_Implementation;
      Node   : DOM.Core.Node;
      Nodes  : DOM.Core.Node_List;
      Policy : Muxml.XML_Data_Type;
      Ref    : Utils.CPU_To_APIC_ID_Array
        := (32, 2, 10, 0, 4);
   begin
      Policy.Doc := DOM.Core.Create_Document (Implementation => Impl);
      Node := DOM.Core.Documents.Create_Element
        (Doc      => Policy.Doc,
         Tag_Name => "cpu");

      DOM.Core.Elements.Set_Attribute
        (Elem  => Node,
         Name  => "apicId",
         Value => "32");
      DOM.Core.Elements.Set_Attribute
        (Elem  => Node,
         Name  => "cpuId",
         Value => "0");
      DOM.Core.Append_Node (List => Nodes,
                            N    => Node);

      Node := DOM.Core.Nodes.Clone_Node (N => Node, Deep => False);
      DOM.Core.Elements.Set_Attribute
        (Elem  => Node,
         Name  => "apicId",
         Value => "2");
      DOM.Core.Elements.Set_Attribute
        (Elem  => Node,
         Name  => "cpuId",
         Value => "1");
      DOM.Core.Append_Node (List => Nodes,
                            N    => Node);

      Node := DOM.Core.Nodes.Clone_Node (N => Node, Deep => False);
      DOM.Core.Elements.Set_Attribute
        (Elem  => Node,
         Name  => "apicId",
         Value => "10");
      DOM.Core.Elements.Set_Attribute
        (Elem  => Node,
         Name  => "cpuId",
         Value => "2");
      DOM.Core.Append_Node (List => Nodes,
                            N    => Node);
      Node := DOM.Core.Nodes.Clone_Node (N => Node, Deep => False);
      DOM.Core.Elements.Set_Attribute
        (Elem  => Node,
         Name  => "apicId",
         Value => "4");
      DOM.Core.Elements.Set_Attribute
        (Elem  => Node,
         Name  => "cpuId",
         Value => "4");
      DOM.Core.Append_Node (List => Nodes,
                            N    => Node);
      Node := DOM.Core.Nodes.Clone_Node (N => Node, Deep => False);
      DOM.Core.Elements.Set_Attribute
        (Elem  => Node,
         Name  => "apicId",
         Value => "0");
      DOM.Core.Elements.Set_Attribute
        (Elem  => Node,
         Name  => "cpuId",
         Value => "3");
      DOM.Core.Append_Node (List => Nodes,
                            N    => Node);

      Assert (Condition => Get_CPU_APIC_ID_Map (CPU_Nodes => Nodes) = Ref,
              Message   => "CPU APIC ID Map mismatch");
--  begin read only
   end Test_Get_CPU_APIC_ID_Map;
--  end read only


--  begin read only
   procedure Test_Requires_MCU (Gnattest_T : in out Test);
   procedure Test_Requires_MCU_366fae (Gnattest_T : in out Test) renames Test_Requires_MCU;
--  id:2.2/366fae54ec0ed371/Requires_MCU/1/0/
   procedure Test_Requires_MCU (Gnattest_T : in out Test) is
--  end read only

      pragma Unreferenced (Gnattest_T);

      Policy : Muxml.XML_Data_Type;
   begin
      Muxml.Parse (Data => Policy,
                   Kind => Muxml.Format_B,
                   File => "data/test_policy.xml");
      Assert (Condition => Requires_MCU (Policy => Policy),
              Message   => "Expected MCU True");

      declare
         Node : DOM.Core.Node
           := Muxml.Utils.Get_Element
             (Doc   => Policy.Doc,
              XPath => "/system/memory/memory[@type='kernel_microcode']");
      begin
         Node :=
           DOM.Core.Nodes.Remove_Child
             (N         =>
                Muxml.Utils.Get_Element
                  (Doc => Policy.Doc, XPath => "/system/memory"),
              Old_Child => Node);
         Assert
           (Condition => not Requires_MCU (Policy => Policy),
            Message   => "Expected MCU False");
      end;
--  begin read only
   end Test_Requires_MCU;
--  end read only


--  begin read only
   procedure Test_Arch_Cap_Bit (Gnattest_T : in out Test);
   procedure Test_Arch_Cap_Bit_b8e503 (Gnattest_T : in out Test) renames Test_Arch_Cap_Bit;
--  id:2.2/b8e503a8b0fdb36f/Arch_Cap_Bit/1/0/
   procedure Test_Arch_Cap_Bit (Gnattest_T : in out Test) is
--  end read only

      pragma Unreferenced (Gnattest_T);

   begin
      Assert (Condition => Arch_Cap_Bit ("RDCL_NO") = 0,
              Message   => "RDCL_NO bit mismatch");
      Assert (Condition => Arch_Cap_Bit ("IBRS_ALL") = 1,
              Message   => "IBRS_ALL bit mismatch");
      Assert (Condition => Arch_Cap_Bit ("SKIP_L1DFL_VMENTRY") = 3,
              Message   => "SKIP_L1DFL_VMENTRY bit mismatch");
      Assert (Condition => Arch_Cap_Bit ("SSB_NO") = 4,
              Message   => "SSB_NO bit mismatch");
      Assert (Condition => Arch_Cap_Bit ("MDS_NO") = 5,
              Message   => "MDS_NO bit mismatch");
      Assert (Condition => Arch_Cap_Bit ("IF_PSCHANGE_MC_NO") = 6,
              Message   => "IF_PSCHANGE_MC_NO bit mismatch");
      Assert (Condition => Arch_Cap_Bit ("TAA_NO") = 8,
              Message   => "TAA_NO bit mismatch");
      Assert (Condition => Arch_Cap_Bit ("SBDR_SSDP_NO") = 13,
              Message   => "SBDR_SSDP_NO bit mismatch");
      Assert (Condition => Arch_Cap_Bit ("FBSDP_NO") = 14,
              Message   => "FBSDP_NO bit mismatch");
      Assert (Condition => Arch_Cap_Bit ("PSDP_NO") = 15,
              Message   => "PSDP_NO bit mismatch");
      Assert (Condition => Arch_Cap_Bit ("FB_CLEAR") = 17,
              Message   => "FB_CLEAR bit mismatch");
      Assert (Condition => Arch_Cap_Bit ("BHI_NO") = 20,
              Message   => "BHI_NO bit mismatch");
      Assert (Condition => Arch_Cap_Bit ("PBRSB_NO") = 24,
              Message   => "PBRSB_NO bit mismatch");
      Assert (Condition => Arch_Cap_Bit ("GDS_CTRL") = 25,
              Message   => "GDS_CTRL bit mismatch");
      Assert (Condition => Arch_Cap_Bit ("GDS_NO") = 26,
              Message   => "GDS_NO bit mismatch");
      Assert (Condition => Arch_Cap_Bit ("RFDS_NO") = 27,
              Message   => "RFDS_NO bit mismatch");
      Assert (Condition => Arch_Cap_Bit ("RFDS_CLEAR") = 28,
              Message   => "RFDS_CLEAR bit mismatch");

      begin
         declare
            Unused_Bit : constant Natural := Arch_Cap_Bit ("UNKNOWN");
         begin
            Assert (Condition => False,
                    Message   => "Unknown archCapabilities bit accepted");
         end;
      exception
         when E : Constraint_Error =>
            Assert (Condition => Ada.Exceptions.Exception_Message (E) =
                      "Unknown archCapabilities bit: UNKNOWN",
                    Message   => "Unexpected exception message");
      end;
--  begin read only
   end Test_Arch_Cap_Bit;
--  end read only

--  begin read only
--  id:2.2/02/
--
--  This section can be used to add elaboration code for the global state.
--
begin
--  end read only
   null;
--  begin read only
--  end read only
end Spec.Utils.Test_Data.Tests;
