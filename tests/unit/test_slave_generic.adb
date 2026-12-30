--  Test_Slave_Generic - Slave_Generic full FC parity unit tests
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT

with Interfaces; use Interfaces;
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

   Coils           : Coil_Array (0 .. 31) := [0 => True, 2 => True, 7 => True, others => False];
   Discrete_Inputs : Coil_Array (0 .. 31) := [1 => True, 3 => True, 8 => True, others => False];
   Holding         : Register_Array (0 .. 31) :=
     [0 => 16#1234#, 1 => 16#5678#, 2 => 16#0000#, 3 => 16#00FF#, others => 0];
   Input_Regs      : Register_Array (0 .. 31) :=
     [0 => 16#AAAA#, 1 => 16#5555#, others => 0];
   Exc_Status_Byte      : Byte := 16#A5#;
   Force_Internal_Error : Boolean := False;

   procedure Reset_State is
   begin
      Coils := [0 => True, 2 => True, 7 => True, others => False];
      Discrete_Inputs := [1 => True, 3 => True, 8 => True, others => False];
      Holding := [0 => 16#1234#, 1 => 16#5678#, 2 => 16#0000#, 3 => 16#00FF#, others => 0];
      Input_Regs := [0 => 16#AAAA#, 1 => 16#5555#, others => 0];
      Exc_Status_Byte := 16#A5#;
      Force_Internal_Error := False;
   end Reset_State;

   function Handle_Read_Coils
     (Start_Address : Coil_Address;
      Quantity      : Coil_Count;
      Values        : out Coil_Array) return Status
   is
   begin
      Values := [others => False];
      if Force_Internal_Error then
         return Frame_Error;
      end if;
      if Natural (Start_Address) + Natural (Quantity) > Coils'Length then
         return Exception_Illegal_Address;
      end if;
      for I in 0 .. Natural (Quantity) - 1 loop
         Values (Values'First + I) := Coils (Natural (Start_Address) + I);
      end loop;
      return Success;
   end Handle_Read_Coils;

   function Handle_Read_DI
     (Start_Address : Coil_Address;
      Quantity      : Coil_Count;
      Values        : out Coil_Array) return Status
   is
   begin
      Values := [others => False];
      if Natural (Start_Address) + Natural (Quantity) > Discrete_Inputs'Length then
         return Exception_Illegal_Address;
      end if;
      for I in 0 .. Natural (Quantity) - 1 loop
         Values (Values'First + I) := Discrete_Inputs (Natural (Start_Address) + I);
      end loop;
      return Success;
   end Handle_Read_DI;

   function Handle_Read_HR
     (Start_Address : Register_Address;
      Quantity      : Register_Count;
      Values        : out Register_Array) return Status
   is
   begin
      Values := [others => 0];
      if Force_Internal_Error then
         return Frame_Error;
      end if;
      if Natural (Start_Address) + Natural (Quantity) > Holding'Length then
         return Exception_Illegal_Address;
      end if;
      for I in 0 .. Natural (Quantity) - 1 loop
         Values (Values'First + I) := Holding (Natural (Start_Address) + I);
      end loop;
      return Success;
   end Handle_Read_HR;

   function Handle_Read_IR
     (Start_Address : Register_Address;
      Quantity      : Register_Count;
      Values        : out Register_Array) return Status
   is
   begin
      Values := [others => 0];
      if Natural (Start_Address) + Natural (Quantity) > Input_Regs'Length then
         return Exception_Illegal_Address;
      end if;
      for I in 0 .. Natural (Quantity) - 1 loop
         Values (Values'First + I) := Input_Regs (Natural (Start_Address) + I);
      end loop;
      return Success;
   end Handle_Read_IR;

   function Handle_Write_SC
     (Address : Coil_Address;
      Value   : Coil_Value) return Status
   is
   begin
      if Natural (Address) >= Coils'Length then
         return Exception_Illegal_Address;
      end if;
      Coils (Natural (Address)) := Value;
      return Success;
   end Handle_Write_SC;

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

   function Handle_Write_MC
     (Start_Address : Coil_Address;
      Values        : Coil_Array) return Status
   is
   begin
      if Natural (Start_Address) + Values'Length > Coils'Length then
         return Exception_Illegal_Address;
      end if;
      for I in 0 .. Values'Length - 1 loop
         Coils (Natural (Start_Address) + I) := Values (Values'First + I);
      end loop;
      return Success;
   end Handle_Write_MC;

   function Handle_Write_MR
     (Start_Address : Register_Address;
      Values        : Register_Array) return Status
   is
   begin
      if Natural (Start_Address) + Values'Length > Holding'Length then
         return Exception_Illegal_Address;
      end if;
      for I in 0 .. Values'Length - 1 loop
         Holding (Natural (Start_Address) + I) := Values (Values'First + I);
      end loop;
      return Success;
   end Handle_Write_MR;

   function Handle_Read_Exception_Status
     (Exception_Status : out Byte) return Status
   is
   begin
      Exception_Status := Exc_Status_Byte;
      return Success;
   end Handle_Read_Exception_Status;

   function Handle_Diagnostics
     (Sub_Function : Unsigned_16;
      Data_In      : Unsigned_16;
      Data_Out     : out Unsigned_16) return Status
   is
   begin
      if Sub_Function = 16#0000# then
         Data_Out := Data_In;
         return Success;
      end if;
      Data_Out := 0;
      return Exception_Illegal_Function;
   end Handle_Diagnostics;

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

   function Handle_Mask_Write_Reg
     (Address  : Register_Address;
      And_Mask : Register_Value;
      Or_Mask  : Register_Value) return Status
   is
      Curr : Register_Value;
   begin
      if Natural (Address) >= Holding'Length then
         return Exception_Illegal_Address;
      end if;
      Curr := Holding (Natural (Address));
      Holding (Natural (Address)) := (Curr and And_Mask) or (Or_Mask and (not And_Mask));
      return Success;
   end Handle_Mask_Write_Reg;

   function Handle_Read_Write_Regs
     (Read_Start    : Register_Address;
      Read_Quantity : Register_Count;
      Read_Values   : out Register_Array;
      Write_Start   : Register_Address;
      Write_Values  : Register_Array) return Status
   is
   begin
      Read_Values := [others => 0];
      if Natural (Write_Start) + Write_Values'Length > Holding'Length
        or else Natural (Read_Start) + Natural (Read_Quantity) > Holding'Length
      then
         return Exception_Illegal_Address;
      end if;
      for I in 0 .. Write_Values'Length - 1 loop
         Holding (Natural (Write_Start) + I) := Write_Values (Write_Values'First + I);
      end loop;
      for I in 0 .. Natural (Read_Quantity) - 1 loop
         Read_Values (Read_Values'First + I) := Holding (Natural (Read_Start) + I);
      end loop;
      return Success;
   end Handle_Read_Write_Regs;

   package Full_Slave is new Ada_Modbus.Slave_Generic
     (Slave_Unit_Id            => 1,
      Read_Coils               => Handle_Read_Coils,
      Read_Discrete_Inputs     => Handle_Read_DI,
      Read_Holding_Registers   => Handle_Read_HR,
      Read_Input_Registers     => Handle_Read_IR,
      Write_Single_Coil        => Handle_Write_SC,
      Write_Single_Register    => Handle_Write_SR,
      Write_Multiple_Coils     => Handle_Write_MC,
      Write_Multiple_Registers => Handle_Write_MR,
      Read_Exception_Status    => Handle_Read_Exception_Status,
      Diagnostics              => Handle_Diagnostics,
      Report_Server_Id         => Handle_Report_Server_Id,
      Mask_Write_Register      => Handle_Mask_Write_Reg,
      Read_Write_Registers     => Handle_Read_Write_Regs);

   package Minimal_Slave is new Ada_Modbus.Slave_Generic (Slave_Unit_Id => 1);

   --  Helper: send a TCP PDU to Full_Slave and return response PDU bytes starting at index 7
   procedure Exec_TCP_Full
     (PDU       : PDU_Buffer;
      PDU_Len   : Natural;
      Resp      : out Protocol.TCP.ADU_Buffer;
      Resp_Len  : out Natural;
      Send_Resp : out Boolean;
      Unit      : Unit_Id := 1;
      Trans     : Protocol.TCP.Transaction_Id := 1)
   is
      Req     : Protocol.TCP.ADU_Buffer := [others => 0];
      Req_Len : Natural;
   begin
      Protocol.TCP.Build_Frame (Req, Req_Len, Trans, Unit, PDU, PDU_Len);
      Full_Slave.Process_TCP_Request (Req, Req_Len, Resp, Resp_Len, Send_Resp);
   end Exec_TCP_Full;

   procedure Exec_TCP_Minimal
     (PDU       : PDU_Buffer;
      PDU_Len   : Natural;
      Resp      : out Protocol.TCP.ADU_Buffer;
      Resp_Len  : out Natural;
      Send_Resp : out Boolean)
   is
      Req     : Protocol.TCP.ADU_Buffer := [others => 0];
      Req_Len : Natural;
   begin
      Protocol.TCP.Build_Frame (Req, Req_Len, 1, 1, PDU, PDU_Len);
      Minimal_Slave.Process_TCP_Request (Req, Req_Len, Resp, Resp_Len, Send_Resp);
   end Exec_TCP_Minimal;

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
      Reset_State;

      --  RTU FC 03
      Encode_Read_Registers_Request (PDU, PDU_Len, FC_Read_Holding_Registers, 0, 2);
      Protocol.RTU.Build_Frame (RTU_Req, RTU_Len, 1, PDU, PDU_Len);
      Full_Slave.Process_RTU_Request (RTU_Req, RTU_Len, RTU_Resp, Resp_Len, Send_Resp);
      Assert (Send_Resp and then Resp_Len = 9, "RTU FC03 response len=9");
      Assert (RTU_Resp (3) = 16#12# and then RTU_Resp (4) = 16#34#, "RTU reg0=0x1234");
      Assert (RTU_Resp (5) = 16#56# and then RTU_Resp (6) = 16#78#, "RTU reg1=0x5678");

      --  RTU FC 06
      Encode_Write_Single_Register_Request (PDU, PDU_Len, 2, 16#BEEF#);
      Protocol.RTU.Build_Frame (RTU_Req, RTU_Len, 1, PDU, PDU_Len);
      Full_Slave.Process_RTU_Request (RTU_Req, RTU_Len, RTU_Resp, Resp_Len, Send_Resp);
      Assert (Send_Resp and then Holding (2) = 16#BEEF#, "RTU FC06 wrote 0xBEEF");

      --  ASCII FC 03
      Encode_Read_Registers_Request (PDU, PDU_Len, FC_Read_Holding_Registers, 2, 1);
      Protocol.ASCII.Build_Frame (ASC_Req, ASC_Len, 1, PDU, PDU_Len);
      Full_Slave.Process_ASCII_Request (ASC_Req, ASC_Len, ASC_Resp, Resp_Len, Send_Resp);
      Assert (Send_Resp and then Resp_Len > 0 and then ASC_Resp (0) = Character'Pos (':'),
              "ASCII FC03 produced valid frame");

      --  ASCII bad LRC suppressed
      ASC_Req (ASC_Len - 3) := (if ASC_Req (ASC_Len - 3) = Character'Pos ('0')
                                then Character'Pos ('1') else Character'Pos ('0'));
      Full_Slave.Process_ASCII_Request (ASC_Req, ASC_Len, ASC_Resp, Resp_Len, Send_Resp);
      Assert (not Send_Resp and then Resp_Len = 0, "ASCII bad LRC should suppress response");
   end Test_RTU_And_ASCII;

   procedure Test_TCP_Unit_Ids_And_Wraparound (T : in out Test_Case'Class);
   procedure Test_TCP_Unit_Ids_And_Wraparound (T : in out Test_Case'Class) is
      pragma Unreferenced (T);
      PDU       : PDU_Buffer;
      PDU_Len   : Natural;
      TCP_Resp  : Protocol.TCP.ADU_Buffer;
      Resp_Len  : Natural;
      Send_Resp : Boolean;
   begin
      Reset_State;

      --  TCP Unit ID 0 and 255 accepted and echoed
      Encode_Read_Registers_Request (PDU, PDU_Len, FC_Read_Holding_Registers, 0, 1);
      Exec_TCP_Full (PDU, PDU_Len, TCP_Resp, Resp_Len, Send_Resp, Unit => 0, Trans => 7);
      Assert (Send_Resp and then TCP_Resp (6) = 0, "TCP echoes Unit ID 0");

      Exec_TCP_Full (PDU, PDU_Len, TCP_Resp, Resp_Len, Send_Resp, Unit => 255, Trans => 8);
      Assert (Send_Resp and then TCP_Resp (6) = 255, "TCP echoes Unit ID 255");

      --  16-bit address wraparound (Start=65530, Qty=10) -> Exception 02
      Encode_Read_Registers_Request (PDU, PDU_Len, FC_Read_Holding_Registers, 65530, 10);
      Exec_TCP_Full (PDU, PDU_Len, TCP_Resp, Resp_Len, Send_Resp, Unit => 1, Trans => 9);
      Assert (Send_Resp and then TCP_Resp (7) = 16#83# and then TCP_Resp (8) = 2,
              "Address wraparound returns Illegal Address (02)");

      --  FC 17 Report Server ID
      PDU := [others => 0];
      PDU (0) := Byte (FC_Report_Server_Id);
      Exec_TCP_Full (PDU, 1, TCP_Resp, Resp_Len, Send_Resp, Unit => 1, Trans => 10);
      Assert (Send_Resp and then TCP_Resp (7) = 17
              and then TCP_Resp (8) = 4
              and then TCP_Resp (9) = 16#42#
              and then TCP_Resp (10) = 16#FF#
              and then TCP_Resp (11) = 16#41#
              and then TCP_Resp (12) = 16#4D#,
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
      Full_Slave.Process_TCP_Request
        (Req, Protocol.TCP.Max_ADU_Size + 1, Resp, Resp_Len, Send_Resp);
      Assert (not Send_Resp and then Resp_Len = 0,
              "Oversized TCP request safely rejected");
   end Test_Oversized_Request_Rejected;

   procedure Test_Read_FCs_01_02_03_04 (T : in out Test_Case'Class);
   procedure Test_Read_FCs_01_02_03_04 (T : in out Test_Case'Class) is
      pragma Unreferenced (T);
      PDU       : PDU_Buffer;
      PDU_Len   : Natural;
      Resp      : Protocol.TCP.ADU_Buffer;
      Resp_Len  : Natural;
      Send_Resp : Boolean;
   begin
      Reset_State;

      --  FC 01 Read Coils (bits 0, 2, 7 set -> 0x85)
      Encode_Read_Bits_Request (PDU, PDU_Len, FC_Read_Coils, 0, 8);
      Exec_TCP_Full (PDU, PDU_Len, Resp, Resp_Len, Send_Resp);
      Assert (Send_Resp and then Resp (7) = 1 and then Resp (8) = 1 and then Resp (9) = 16#85#,
              "FC 01 Read Coils returns 0x85");

      --  FC 01 out-of-range -> Exception 02
      Encode_Read_Bits_Request (PDU, PDU_Len, FC_Read_Coils, 30, 8);
      Exec_TCP_Full (PDU, PDU_Len, Resp, Resp_Len, Send_Resp);
      Assert (Send_Resp and then Resp (7) = 16#81# and then Resp (8) = 2,
              "FC 01 out of range returns Exception 02");

      --  FC 02 Read Discrete Inputs (bits 1, 3, 8 set -> byte0=0x0A, byte1=0x01)
      Encode_Read_Bits_Request (PDU, PDU_Len, FC_Read_Discrete_Inputs, 0, 9);
      Exec_TCP_Full (PDU, PDU_Len, Resp, Resp_Len, Send_Resp);
      Assert (Send_Resp and then Resp (7) = 2 and then Resp (8) = 2
              and then Resp (9) = 16#0A# and then Resp (10) = 16#01#,
              "FC 02 Read Discrete Inputs returns 0x0A, 0x01");

      --  FC 02 out-of-range -> Exception 02
      Encode_Read_Bits_Request (PDU, PDU_Len, FC_Read_Discrete_Inputs, 28, 8);
      Exec_TCP_Full (PDU, PDU_Len, Resp, Resp_Len, Send_Resp);
      Assert (Send_Resp and then Resp (7) = 16#82# and then Resp (8) = 2,
              "FC 02 out of range returns Exception 02");

      --  FC 03 out-of-range -> Exception 02
      Encode_Read_Registers_Request (PDU, PDU_Len, FC_Read_Holding_Registers, 30, 4);
      Exec_TCP_Full (PDU, PDU_Len, Resp, Resp_Len, Send_Resp);
      Assert (Send_Resp and then Resp (7) = 16#83# and then Resp (8) = 2,
              "FC 03 out of range returns Exception 02");

      --  FC 04 Read Input Registers
      Encode_Read_Registers_Request (PDU, PDU_Len, FC_Read_Input_Registers, 0, 2);
      Exec_TCP_Full (PDU, PDU_Len, Resp, Resp_Len, Send_Resp);
      Assert (Send_Resp and then Resp (7) = 4 and then Resp (8) = 4
              and then Resp (9) = 16#AA# and then Resp (10) = 16#AA#
              and then Resp (11) = 16#55# and then Resp (12) = 16#55#,
              "FC 04 Read Input Registers returns 0xAAAA, 0x5555");

      --  FC 04 out-of-range -> Exception 02
      Encode_Read_Registers_Request (PDU, PDU_Len, FC_Read_Input_Registers, 31, 2);
      Exec_TCP_Full (PDU, PDU_Len, Resp, Resp_Len, Send_Resp);
      Assert (Send_Resp and then Resp (7) = 16#84# and then Resp (8) = 2,
              "FC 04 out of range returns Exception 02");
   end Test_Read_FCs_01_02_03_04;

   procedure Test_Write_FCs_05_06_15_16 (T : in out Test_Case'Class);
   procedure Test_Write_FCs_05_06_15_16 (T : in out Test_Case'Class) is
      pragma Unreferenced (T);
      PDU       : PDU_Buffer;
      PDU_Len   : Natural;
      Resp      : Protocol.TCP.ADU_Buffer;
      Resp_Len  : Natural;
      Send_Resp : Boolean;
      New_Coils : constant Coil_Array (0 .. 3) := [True, False, True, True];
      New_Regs  : constant Register_Array (0 .. 1) := [16#1111#, 16#2222#];
   begin
      Reset_State;

      --  FC 05 Write Single Coil ON (0xFF00) & OFF (0x0000)
      Encode_Write_Single_Coil_Request (PDU, PDU_Len, 5, True);
      Exec_TCP_Full (PDU, PDU_Len, Resp, Resp_Len, Send_Resp);
      Assert (Send_Resp and then Resp (7) = 5 and then Coils (5), "FC 05 ON sets coil 5");

      Encode_Write_Single_Coil_Request (PDU, PDU_Len, 5, False);
      Exec_TCP_Full (PDU, PDU_Len, Resp, Resp_Len, Send_Resp);
      Assert (Send_Resp and then Resp (7) = 5 and then not Coils (5), "FC 05 OFF clears coil 5");

      --  FC 05 invalid coil value (0x1234) -> Exception 03
      PDU := [0 => Byte (FC_Write_Single_Coil), 1 => 0, 2 => 5, 3 => 16#12#, 4 => 16#34#, others => 0];
      Exec_TCP_Full (PDU, 5, Resp, Resp_Len, Send_Resp);
      Assert (Send_Resp and then Resp (7) = 16#85# and then Resp (8) = 3,
              "FC 05 invalid value 0x1234 returns Exception 03");

      --  FC 06 Write Single Register
      Encode_Write_Single_Register_Request (PDU, PDU_Len, 10, 16#CAFE#);
      Exec_TCP_Full (PDU, PDU_Len, Resp, Resp_Len, Send_Resp);
      Assert (Send_Resp and then Resp (7) = 6 and then Holding (10) = 16#CAFE#,
              "FC 06 sets register 10 to 0xCAFE");

      --  FC 15 Write Multiple Coils valid
      Encode_Write_Multiple_Coils_Request (PDU, PDU_Len, 8, New_Coils);
      Exec_TCP_Full (PDU, PDU_Len, Resp, Resp_Len, Send_Resp);
      Assert (Send_Resp and then Resp (7) = 15
              and then Coils (8) and then not Coils (9) and then Coils (10) and then Coils (11),
              "FC 15 writes coils 8..11");

      --  FC 15 wrong byte count -> Exception 03
      PDU (5) := 2;  --  Expected 1 for 4 coils
      Exec_TCP_Full (PDU, PDU_Len, Resp, Resp_Len, Send_Resp);
      Assert (Send_Resp and then Resp (7) = 16#8F# and then Resp (8) = 3,
              "FC 15 wrong byte count returns Exception 03");

      --  FC 16 Write Multiple Registers valid
      Encode_Write_Multiple_Registers_Request (PDU, PDU_Len, 4, New_Regs);
      Exec_TCP_Full (PDU, PDU_Len, Resp, Resp_Len, Send_Resp);
      Assert (Send_Resp and then Resp (7) = 16
              and then Holding (4) = 16#1111# and then Holding (5) = 16#2222#,
              "FC 16 writes registers 4..5");

      --  FC 16 wrong byte count -> Exception 03
      PDU (5) := 6;  --  Expected 4 for 2 registers
      Exec_TCP_Full (PDU, PDU_Len, Resp, Resp_Len, Send_Resp);
      Assert (Send_Resp and then Resp (7) = 16#90# and then Resp (8) = 3,
              "FC 16 wrong byte count returns Exception 03");
   end Test_Write_FCs_05_06_15_16;

   procedure Test_Diag_And_Extended_FCs_07_08_22_23 (T : in out Test_Case'Class);
   procedure Test_Diag_And_Extended_FCs_07_08_22_23 (T : in out Test_Case'Class) is
      pragma Unreferenced (T);
      PDU       : PDU_Buffer;
      Resp      : Protocol.TCP.ADU_Buffer;
      Resp_Len  : Natural;
      Send_Resp : Boolean;
   begin
      Reset_State;

      --  FC 07 Read Exception Status
      PDU := [0 => Byte (FC_Read_Exception_Status), others => 0];
      Exec_TCP_Full (PDU, 1, Resp, Resp_Len, Send_Resp);
      Assert (Send_Resp and then Resp (7) = 7 and then Resp (8) = 16#A5#,
              "FC 07 returns exception status 0xA5");

      --  FC 08 Diagnostics echo (subfunction 0x0000, data 0x1234)
      PDU := [0 => Byte (FC_Diagnostics), 1 => 0, 2 => 0, 3 => 16#12#, 4 => 16#34#, others => 0];
      Exec_TCP_Full (PDU, 5, Resp, Resp_Len, Send_Resp);
      Assert (Send_Resp and then Resp (7) = 8
              and then Resp (8) = 0 and then Resp (9) = 0
              and then Resp (10) = 16#12# and then Resp (11) = 16#34#,
              "FC 08 echoes query data 0x1234");

      --  FC 22 Mask Write Register: Holding(3)=0x00FF, AND=0x00F0, OR=0x0F05 -> 0x0FF5
      Holding (3) := 16#00FF#;
      PDU := [0 => Byte (FC_Mask_Write_Register),
              1 => 0, 2 => 3,
              3 => 16#00#, 4 => 16#F0#,
              5 => 16#0F#, 6 => 16#05#,
              others => 0];
      Exec_TCP_Full (PDU, 7, Resp, Resp_Len, Send_Resp);
      Assert (Send_Resp and then Resp (7) = 22 and then Holding (3) = 16#0FF5#,
              "FC 22 updates Holding(3) to 0x0FF5");

      --  FC 23 Read/Write Multiple Registers: write 1 reg (0xABCD) at 6, read 2 regs at 6..7
      Holding (7) := 16#DCBA#;
      PDU := [0 => Byte (FC_Read_Write_Multiple_Registers),
              1 => 0, 2 => 6,       --  read start = 6
              3 => 0, 4 => 2,       --  read qty = 2
              5 => 0, 6 => 6,       --  write start = 6
              7 => 0, 8 => 1,       --  write qty = 1
              9 => 2,               --  write byte count = 2
              10 => 16#AB#, 11 => 16#CD#,
              others => 0];
      Exec_TCP_Full (PDU, 12, Resp, Resp_Len, Send_Resp);
      Assert (Send_Resp and then Resp (7) = 23 and then Resp (8) = 4
              and then Resp (9) = 16#AB# and then Resp (10) = 16#CD#
              and then Resp (11) = 16#DC# and then Resp (12) = 16#BA#,
              "FC 23 writes then reads back 0xABCD, 0xDCBA");

      --  FC 23 wrong write byte count -> Exception 03
      PDU (9) := 4;  --  Expected 2 for write qty = 1
      Exec_TCP_Full (PDU, 12, Resp, Resp_Len, Send_Resp);
      Assert (Send_Resp and then Resp (7) = 16#97# and then Resp (8) = 3,
              "FC 23 wrong byte count returns Exception 03");
   end Test_Diag_And_Extended_FCs_07_08_22_23;

   procedure Test_Errors_Broadcast_And_Minimal_Stubs (T : in out Test_Case'Class);
   procedure Test_Errors_Broadcast_And_Minimal_Stubs (T : in out Test_Case'Class) is
      pragma Unreferenced (T);
      PDU       : PDU_Buffer;
      PDU_Len   : Natural;
      RTU_Req   : Protocol.RTU.ADU_Buffer := [others => 0];
      RTU_Resp  : Protocol.RTU.ADU_Buffer;
      RTU_Len   : Natural;
      TCP_Req   : Protocol.TCP.ADU_Buffer := [others => 0];
      TCP_Resp  : Protocol.TCP.ADU_Buffer;
      TCP_Len   : Natural;
      Resp_Len  : Natural;
      Send_Resp : Boolean;
   begin
      Reset_State;

      --  RTU broadcast (unit 0) updates register and suppresses response
      Encode_Write_Single_Register_Request (PDU, PDU_Len, 1, 16#7777#);
      Protocol.RTU.Build_Frame (RTU_Req, RTU_Len, 0, PDU, PDU_Len);
      Full_Slave.Process_RTU_Request (RTU_Req, RTU_Len, RTU_Resp, Resp_Len, Send_Resp);
      Assert (not Send_Resp and then Resp_Len = 0 and then Holding (1) = 16#7777#,
              "RTU broadcast writes Holding(1) and suppresses response");

      --  RTU bad CRC suppresses response
      Encode_Read_Registers_Request (PDU, PDU_Len, FC_Read_Holding_Registers, 0, 1);
      Protocol.RTU.Build_Frame (RTU_Req, RTU_Len, 1, PDU, PDU_Len);
      RTU_Req (RTU_Len - 1) := RTU_Req (RTU_Len - 1) xor 16#FF#;
      Full_Slave.Process_RTU_Request (RTU_Req, RTU_Len, RTU_Resp, Resp_Len, Send_Resp);
      Assert (not Send_Resp and then Resp_Len = 0, "RTU bad CRC suppresses response");

      --  TCP invalid MBAP protocol ID suppresses response
      Protocol.TCP.Build_Frame (TCP_Req, TCP_Len, 1, 1, PDU, PDU_Len);
      TCP_Req (3) := 1;  --  Non-zero protocol ID
      Full_Slave.Process_TCP_Request (TCP_Req, TCP_Len, TCP_Resp, Resp_Len, Send_Resp);
      Assert (not Send_Resp and then Resp_Len = 0, "TCP invalid MBAP suppresses response");

      --  Internal callback error (Frame_Error) maps to Exception 04
      Force_Internal_Error := True;
      Encode_Read_Registers_Request (PDU, PDU_Len, FC_Read_Holding_Registers, 0, 1);
      Exec_TCP_Full (PDU, PDU_Len, TCP_Resp, Resp_Len, Send_Resp);
      Assert (Send_Resp and then TCP_Resp (7) = 16#83# and then TCP_Resp (8) = 4,
              "Internal callback error maps to Exception 04");
      Force_Internal_Error := False;

      --  Minimal_Slave default stubs return Exception 01 (Illegal Function)
      declare
         type FC_List is array (Positive range <>) of Function_Code;
         Stub_FCs : constant FC_List :=
           [FC_Read_Coils, FC_Read_Holding_Registers, FC_Write_Single_Coil,
            FC_Write_Single_Register, FC_Read_Exception_Status, FC_Diagnostics,
            FC_Write_Multiple_Coils, FC_Write_Multiple_Registers,
            FC_Report_Server_Id, FC_Mask_Write_Register,
            FC_Read_Write_Multiple_Registers];
      begin
         for FC of Stub_FCs loop
            PDU := [others => 0];
            case FC is
               when FC_Read_Exception_Status | FC_Report_Server_Id =>
                  PDU (0) := Byte (FC);
                  PDU_Len := 1;
               when FC_Write_Single_Coil | FC_Write_Single_Register =>
                  PDU (0) := Byte (FC);
                  PDU_Len := 5;
               when FC_Write_Multiple_Coils =>
                  PDU (0) := Byte (FC);
                  PDU (4) := 1;
                  PDU (5) := 1;
                  PDU_Len := 7;
               when FC_Write_Multiple_Registers =>
                  PDU (0) := Byte (FC);
                  PDU (4) := 1;
                  PDU (5) := 2;
                  PDU_Len := 8;
               when FC_Mask_Write_Register =>
                  PDU (0) := Byte (FC);
                  PDU_Len := 7;
               when FC_Read_Write_Multiple_Registers =>
                  PDU (0) := Byte (FC);
                  PDU (4) := 1;
                  PDU (8) := 1;
                  PDU (9) := 2;
                  PDU_Len := 12;
               when others =>
                  PDU (0) := Byte (FC);
                  PDU (4) := 1;
                  PDU_Len := 5;
            end case;
            Exec_TCP_Minimal (PDU, PDU_Len, TCP_Resp, Resp_Len, Send_Resp);
            Assert (Send_Resp
                    and then TCP_Resp (7) = (Byte (FC) or 16#80#)
                    and then TCP_Resp (8) = 1,
                    "Minimal_Slave FC" & FC'Image & " returns Exception 01");
         end loop;
      end;
   end Test_Errors_Broadcast_And_Minimal_Stubs;

   overriding procedure Register_Tests (T : in out Slave_Gen_Test_Case) is
   begin
      Registration.Register_Routine (T, Test_RTU_And_ASCII'Access,
                                     "RTU FC03/FC06 & ASCII FC03/bad LRC");
      Registration.Register_Routine (T, Test_TCP_Unit_Ids_And_Wraparound'Access,
                                     "TCP Unit IDs, wraparound, FC17");
      Registration.Register_Routine (T, Test_Oversized_Request_Rejected'Access,
                                     "Oversized request rejected");
      Registration.Register_Routine (T, Test_Read_FCs_01_02_03_04'Access,
                                     "Read FCs 01, 02, 03, 04 + out-of-range");
      Registration.Register_Routine (T, Test_Write_FCs_05_06_15_16'Access,
                                     "Write FCs 05, 06, 15, 16 + validation");
      Registration.Register_Routine (T, Test_Diag_And_Extended_FCs_07_08_22_23'Access,
                                     "Extended FCs 07, 08, 22, 23");
      Registration.Register_Routine (T, Test_Errors_Broadcast_And_Minimal_Stubs'Access,
                                     "Broadcast, bad CRC/MBAP, Exc 04, default stubs");
   end Register_Tests;

   function Suite return AUnit.Test_Suites.Access_Test_Suite is
      S : constant AUnit.Test_Suites.Access_Test_Suite :=
        new AUnit.Test_Suites.Test_Suite;
   begin
      S.Add_Test (new Slave_Gen_Test_Case);
      return S;
   end Suite;

end Test_Slave_Generic;
