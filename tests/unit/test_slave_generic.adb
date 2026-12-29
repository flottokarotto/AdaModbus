--  Test_Slave_Generic - Slave_Generic unit tests implementation
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT

with AUnit.Assertions; use AUnit.Assertions;
with AUnit.Test_Cases; use AUnit.Test_Cases;
with Ada_Modbus; use Ada_Modbus;
with Ada_Modbus.Protocol; use Ada_Modbus.Protocol;
with Ada_Modbus.Protocol.RTU;
with Ada_Modbus.Protocol.ASCII;
with Ada_Modbus.Protocol.TCP;
with Ada_Modbus.Slave_Generic;

package body Test_Slave_Generic is

   type Slave_Gen_Test_Case is new Test_Case with null record;

   overriding function Name (T : Slave_Gen_Test_Case) return AUnit.Message_String is
     (AUnit.Format ("Slave_Generic Tests"));

   overriding procedure Register_Tests (T : in out Slave_Gen_Test_Case);

   Holding : Register_Array (0 .. 15) :=
     [0 => 16#1234#, 1 => 16#5678#, others => 0];

   function Handle_Read_HR
     (Start_Address : Register_Address;
      Quantity      : Register_Count;
      Values        : out Register_Array) return Status
   is
   begin
      Values := [others => 0];
      if Natural (Start_Address) + Natural (Quantity) > Holding'Length then
         return Exception_Illegal_Address;
      end if;
      for I in 0 .. Natural (Quantity) - 1 loop
         Values (Values'First + I) := Holding (Natural (Start_Address) + I);
      end loop;
      return Success;
   end Handle_Read_HR;

   function Handle_Write_SR
     (Address : Register_Address;
      Value   : Register_Value) return Status
   is
   begin
      if Natural (Address) >= Holding'Length then
         return Exception_Illegal_Address;
      end if;
      Holding (Natural (Address)) := Value;
      return Success;
   end Handle_Write_SR;

   function Handle_Report_Server_Id
     (Server_Id     : out Byte;
      Run_Indicator : out Boolean;
      Add_Data      : out Byte_Array;
      Add_Data_Len  : out Natural) return Status
   is
   begin
      Server_Id := 16#42#;
      Run_Indicator := True;
      Add_Data := [others => 0];
      Add_Data (Add_Data'First) := 16#41#;
      Add_Data (Add_Data'First + 1) := 16#4D#;
      Add_Data_Len := 2;
      return Success;
   end Handle_Report_Server_Id;

   package Test_Slave is new Ada_Modbus.Slave_Generic
     (Slave_Unit_Id          => 1,
      Read_Holding_Registers => Handle_Read_HR,
      Write_Single_Register  => Handle_Write_SR,
      Report_Server_Id       => Handle_Report_Server_Id);

   procedure Test_RTU_And_ASCII (T : in out Test_Case'Class);
   procedure Test_RTU_And_ASCII (T : in out Test_Case'Class) is
      pragma Unreferenced (T);
      PDU       : PDU_Buffer;
      PDU_Len   : Natural;
      RTU_Req   : Protocol.RTU.ADU_Buffer := [others => 0];
      RTU_Resp  : Protocol.RTU.ADU_Buffer;
      RTU_Len   : Natural;
      Resp_Len  : Natural;
      Send_Resp : Boolean;
      ASC_Req   : Protocol.ASCII.Frame_Buffer := [others => 0];
      ASC_Resp  : Protocol.ASCII.Frame_Buffer;
      ASC_Len   : Natural;
   begin
      --  RTU FC 03
      Encode_Read_Registers_Request (PDU, PDU_Len, FC_Read_Holding_Registers, 0, 2);
      Protocol.RTU.Build_Frame (RTU_Req, RTU_Len, 1, PDU, PDU_Len);
      Test_Slave.Process_RTU_Request (RTU_Req, RTU_Len, RTU_Resp, Resp_Len, Send_Resp);
      Assert (Send_Resp and then Resp_Len = 9, "RTU FC03 response len=9");
      Assert (RTU_Resp (3) = 16#12# and then RTU_Resp (4) = 16#34#, "RTU reg0=0x1234");
      Assert (RTU_Resp (5) = 16#56# and then RTU_Resp (6) = 16#78#, "RTU reg1=0x5678");

      --  RTU FC 06
      Encode_Write_Single_Register_Request (PDU, PDU_Len, 2, 16#BEEF#);
      Protocol.RTU.Build_Frame (RTU_Req, RTU_Len, 1, PDU, PDU_Len);
      Test_Slave.Process_RTU_Request (RTU_Req, RTU_Len, RTU_Resp, Resp_Len, Send_Resp);
      Assert (Send_Resp and then Holding (2) = 16#BEEF#, "RTU FC06 wrote 0xBEEF");

      --  ASCII FC 03
      Encode_Read_Registers_Request (PDU, PDU_Len, FC_Read_Holding_Registers, 2, 1);
      Protocol.ASCII.Build_Frame (ASC_Req, ASC_Len, 1, PDU, PDU_Len);
      Test_Slave.Process_ASCII_Request (ASC_Req, ASC_Len, ASC_Resp, Resp_Len, Send_Resp);
      Assert (Send_Resp and then Resp_Len > 0 and then ASC_Resp (0) = Character'Pos (':'),
              "ASCII FC03 produced valid frame");
   end Test_RTU_And_ASCII;

   procedure Test_TCP_Unit_Ids_And_Wraparound (T : in out Test_Case'Class);
   procedure Test_TCP_Unit_Ids_And_Wraparound (T : in out Test_Case'Class) is
      pragma Unreferenced (T);
      PDU       : PDU_Buffer;
      PDU_Len   : Natural;
      TCP_Req   : Protocol.TCP.ADU_Buffer := [others => 0];
      TCP_Resp  : Protocol.TCP.ADU_Buffer;
      TCP_Len   : Natural;
      Resp_Len  : Natural;
      Send_Resp : Boolean;
   begin
      --  TCP Unit ID 0 and 255 accepted and echoed
      Encode_Read_Registers_Request (PDU, PDU_Len, FC_Read_Holding_Registers, 0, 1);
      Protocol.TCP.Build_Frame (TCP_Req, TCP_Len, 7, 0, PDU, PDU_Len);
      Test_Slave.Process_TCP_Request (TCP_Req, TCP_Len, TCP_Resp, Resp_Len, Send_Resp);
      Assert (Send_Resp and then TCP_Resp (6) = 0, "TCP echoes Unit ID 0");

      Protocol.TCP.Build_Frame (TCP_Req, TCP_Len, 8, 255, PDU, PDU_Len);
      Test_Slave.Process_TCP_Request (TCP_Req, TCP_Len, TCP_Resp, Resp_Len, Send_Resp);
      Assert (Send_Resp and then TCP_Resp (6) = 255, "TCP echoes Unit ID 255");

      --  16-bit address wraparound (Start=65530, Qty=10) -> Exception 02
      Encode_Read_Registers_Request (PDU, PDU_Len, FC_Read_Holding_Registers, 65530, 10);
      Protocol.TCP.Build_Frame (TCP_Req, TCP_Len, 9, 1, PDU, PDU_Len);
      Test_Slave.Process_TCP_Request (TCP_Req, TCP_Len, TCP_Resp, Resp_Len, Send_Resp);
      Assert (Send_Resp and then TCP_Resp (7) = 16#83# and then TCP_Resp (8) = 2,
              "Address wraparound returns Illegal Address (02)");

      --  FC 17 Report Server ID
      PDU := [others => 0];
      PDU (0) := Byte (FC_Report_Server_Id);
      Protocol.TCP.Build_Frame (TCP_Req, TCP_Len, 10, 1, PDU, 1);
      Test_Slave.Process_TCP_Request (TCP_Req, TCP_Len, TCP_Resp, Resp_Len, Send_Resp);
      Assert (Send_Resp and then TCP_Resp (7) = 17
              and then TCP_Resp (8) = 4
              and then TCP_Resp (9) = 16#42#
              and then TCP_Resp (10) = 16#FF#,
              "FC 17 Report Server ID echoes ID + run + add_data");
   end Test_TCP_Unit_Ids_And_Wraparound;

   procedure Test_Oversized_Request_Rejected (T : in out Test_Case'Class);
   procedure Test_Oversized_Request_Rejected (T : in out Test_Case'Class) is
      pragma Unreferenced (T);
      Req       : constant Protocol.TCP.ADU_Buffer := [others => 0];
      Resp      : Protocol.TCP.ADU_Buffer;
      Resp_Len  : Natural;
      Send_Resp : Boolean;
   begin
      Test_Slave.Process_TCP_Request
        (Req, Protocol.TCP.Max_ADU_Size + 1, Resp, Resp_Len, Send_Resp);
      Assert (not Send_Resp and then Resp_Len = 0,
              "Oversized TCP request safely rejected");
   end Test_Oversized_Request_Rejected;

   overriding procedure Register_Tests (T : in out Slave_Gen_Test_Case) is
   begin
      Registration.Register_Routine (T, Test_RTU_And_ASCII'Access,
                                     "RTU FC03/FC06 & ASCII FC03");
      Registration.Register_Routine (T, Test_TCP_Unit_Ids_And_Wraparound'Access,
                                     "TCP Unit IDs, wraparound, FC17");
      Registration.Register_Routine (T, Test_Oversized_Request_Rejected'Access,
                                     "Oversized request rejected");
   end Register_Tests;

   function Suite return AUnit.Test_Suites.Access_Test_Suite is
      S : constant AUnit.Test_Suites.Access_Test_Suite :=
        new AUnit.Test_Suites.Test_Suite;
   begin
      S.Add_Test (new Slave_Gen_Test_Case);
      return S;
   end Suite;

end Test_Slave_Generic;
