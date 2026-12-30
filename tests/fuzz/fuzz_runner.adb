--  Fuzz_Runner - Deterministic property-based fuzz harness for AdaModbus
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT

with Ada.Command_Line;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with Ada_Modbus; use Ada_Modbus;
with Ada_Modbus.Protocol;
with Ada_Modbus.Protocol.RTU;
with Ada_Modbus.Protocol.ASCII;
with Ada_Modbus.Protocol.TCP;
with Ada_Modbus.Slave;
with Ada_Modbus.Gateway;

procedure Fuzz_Runner is

   RNG_State : Unsigned_64 := 16#9E37_79B9_7F4A_7C15#;

   function Next_U64 return Unsigned_64 is
      X : Unsigned_64 := RNG_State;
   begin
      X := X xor Shift_Left (X, 13);
      X := X xor Shift_Right (X, 7);
      X := X xor Shift_Left (X, 17);
      RNG_State := X;
      return X;
   end Next_U64;

   function Next_Byte return Byte is
   begin
      return Byte (Next_U64 and 16#FF#);
   end Next_Byte;

   function Next_Nat (Max : Natural) return Natural is
   begin
      if Max = 0 then
         return 0;
      end if;
      return Natural (Next_U64 mod Unsigned_64 (Max + 1));
   end Next_Nat;

   procedure Fill_Random (Buf : out Byte_Array) is
   begin
      for I in Buf'Range loop
         Buf (I) := Next_Byte;
      end loop;
   end Fill_Random;

   --  Minimal slave callbacks for fuzzing Slave.Process_Request
   function Fuzz_Read_HR
     (Start_Address : Register_Address;
      Quantity      : Register_Count;
      Values        : out Register_Array) return Status
   is
      pragma Unreferenced (Start_Address, Quantity);
   begin
      Values := [others => 16#1234#];
      return Success;
   end Fuzz_Read_HR;

   function Fuzz_Read_Coils
     (Start_Address : Coil_Address;
      Quantity      : Coil_Count;
      Values        : out Coil_Array) return Status
   is
      pragma Unreferenced (Start_Address, Quantity);
   begin
      Values := [others => True];
      return Success;
   end Fuzz_Read_Coils;

   function Fuzz_Write_SR
     (Address : Register_Address;
      Value   : Register_Value) return Status
   is
      pragma Unreferenced (Address, Value);
   begin
      return Success;
   end Fuzz_Write_SR;

   function Fuzz_Write_MR
     (Start_Address : Register_Address;
      Values        : Register_Array) return Status
   is
      pragma Unreferenced (Start_Address, Values);
   begin
      return Success;
   end Fuzz_Write_MR;

   function Fuzz_Write_MC
     (Start_Address : Coil_Address;
      Values        : Coil_Array) return Status
   is
      pragma Unreferenced (Start_Address, Values);
   begin
      return Success;
   end Fuzz_Write_MC;

   Callbacks : constant Slave.Slave_Callbacks :=
     (Read_Coils               => Fuzz_Read_Coils'Unrestricted_Access,
      Read_Discrete_Inputs     => Fuzz_Read_Coils'Unrestricted_Access,
      Read_Holding_Registers   => Fuzz_Read_HR'Unrestricted_Access,
      Read_Input_Registers     => Fuzz_Read_HR'Unrestricted_Access,
      Write_Single_Coil        => null,
      Write_Single_Register    => Fuzz_Write_SR'Unrestricted_Access,
      Write_Multiple_Coils     => Fuzz_Write_MC'Unrestricted_Access,
      Write_Multiple_Registers => Fuzz_Write_MR'Unrestricted_Access,
      Read_Exception_Status    => null,
      Diagnostics              => null,
      Report_Server_Id         => null,
      Mask_Write_Register      => null,
      Read_Write_Registers     => null);

   Iterations : Positive := 10_000;
   Failures   : Natural := 0;

   procedure Check (Cond : Boolean; Msg : String) is
   begin
      if not Cond then
         Put_Line ("FAIL: " & Msg);
         Failures := Failures + 1;
      end if;
   end Check;

begin
   if Ada.Command_Line.Argument_Count >= 1 then
      Iterations := Positive'Value (Ada.Command_Line.Argument (1));
   end if;

   Put_Line ("=== AdaModbus Deterministic Fuzz Harness ===");
   Put_Line ("Iterations per target:" & Iterations'Image);

   --  1. Protocol.RTU.Parse_Frame
   declare
      ADU     : Protocol.RTU.ADU_Buffer;
      PDU     : Protocol.PDU_Buffer;
      Slave_A : Unit_Id;
      PDU_Len : Natural;
      Res     : Status;
      Len     : Natural;
   begin
      for I in 1 .. Iterations loop
         Fill_Random (ADU);
         Len := Next_Nat (Protocol.RTU.Max_ADU_Size);
         if I mod 4 = 0 and then Len >= 4 then
            --  Structured mutation: valid CRC over random bytes
            declare
               CRC : constant Interfaces.Unsigned_16 :=
                 Interfaces.Unsigned_16 (Protocol.RTU.Calculate_CRC (ADU (0 .. Len - 3)));
            begin
               ADU (Len - 2) := Byte (CRC and 16#FF#);
               ADU (Len - 1) := Byte (Shift_Right (CRC, 8));
            end;
         end if;
         Protocol.RTU.Parse_Frame (ADU, Len, Slave_A, PDU, PDU_Len, Res);
         if Res = Success then
            Check (Len >= 4 and then PDU_Len = Len - 3 and then PDU_Len <= Protocol.Max_PDU_Size,
                   "RTU Parse_Frame post invariant");
         else
            Check (PDU_Len = 0, "RTU Parse_Frame error PDU_Len=0");
         end if;
      end loop;
      Put_Line ("  [OK] Protocol.RTU.Parse_Frame");
   end;

   --  2. Protocol.ASCII.Parse_Frame
   declare
      Frame   : Protocol.ASCII.Frame_Buffer;
      PDU     : Protocol.PDU_Buffer;
      Slave_A : Unit_Id;
      PDU_Len : Natural;
      Res     : Status;
      Len     : Natural;
   begin
      for I in 1 .. Iterations loop
         Fill_Random (Frame);
         Len := Next_Nat (Protocol.ASCII.Max_Frame_Size);
         if I mod 3 = 0 and then Len >= 9 then
            Frame (0) := Protocol.ASCII.Frame_Start;
            Frame (Len - 2) := Protocol.ASCII.Frame_CR;
            Frame (Len - 1) := Protocol.ASCII.Frame_LF;
         end if;
         Protocol.ASCII.Parse_Frame (Frame, Len, Slave_A, PDU, PDU_Len, Res);
         if Res = Success then
            Check (Len >= 9 and then PDU_Len <= Protocol.Max_PDU_Size,
                   "ASCII Parse_Frame post invariant");
         else
            Check (PDU_Len = 0, "ASCII Parse_Frame error PDU_Len=0");
         end if;
      end loop;
      Put_Line ("  [OK] Protocol.ASCII.Parse_Frame");
   end;

   --  3. Protocol.TCP.Parse_Frame
   declare
      ADU     : Protocol.TCP.ADU_Buffer;
      PDU     : Protocol.PDU_Buffer;
      Trans   : Protocol.TCP.Transaction_Id;
      Unit    : Unit_Id;
      PDU_Len : Natural;
      Res     : Status;
      Len     : Natural;
   begin
      for I in 1 .. Iterations loop
         Fill_Random (ADU);
         Len := Next_Nat (Protocol.TCP.Max_ADU_Size);
         if I mod 3 = 0 and then Len >= 8 then
            --  Valid MBAP header skeleton with random PDU
            ADU (2) := 0;
            ADU (3) := 0;
            ADU (4) := Byte ((Len - 6) / 256);
            ADU (5) := Byte ((Len - 6) mod 256);
         end if;
         Protocol.TCP.Parse_Frame (ADU, Len, Trans, Unit, PDU, PDU_Len, Res);
         if Res = Success then
            Check (Len >= 8 and then PDU_Len >= 1 and then PDU_Len <= Protocol.Max_PDU_Size,
                   "TCP Parse_Frame post invariant");
         else
            Check (PDU_Len = 0, "TCP Parse_Frame error PDU_Len=0");
         end if;
      end loop;
      Put_Line ("  [OK] Protocol.TCP.Parse_Frame");
   end;

   --  4. Protocol response decoders on random PDUs
   declare
      PDU      : Protocol.PDU_Buffer;
      Len      : Natural;
      Regs     : Register_Array (0 .. 125);
      Coils    : Coil_Array (0 .. 2000);
      Add_Data : Byte_Array (0 .. 255);
      Count    : Natural;
      Addr     : Register_Address;
      Val      : Register_Value;
      Qty      : Natural;
      Sub_Fn   : Unsigned_16;
      Data_Out : Unsigned_16;
      And_M    : Register_Value;
      Or_M     : Register_Value;
      Exc_St   : Byte;
      Srv_Id   : Byte;
      Run_Ind  : Boolean;
      Res      : Status;
   begin
      for I in 1 .. Iterations loop
         Fill_Random (PDU);
         Len := Next_Nat (Protocol.Max_PDU_Size);
         if Len > 0 and then I mod 2 = 0 then
            PDU (0) := Byte (Next_Nat (25));
         end if;
         Protocol.Decode_Read_Registers_Response (PDU, Len, Regs, Count, Res);
         Protocol.Decode_Read_Bits_Response (PDU, Len, Coils, Count, Res);
         Protocol.Decode_Write_Single_Response (PDU, Len, Addr, Val, Res);
         Protocol.Decode_Write_Multiple_Response (PDU, Len, Addr, Qty, Res);
         Protocol.Decode_Read_Exception_Status_Response (PDU, Len, Exc_St, Res);
         Protocol.Decode_Diagnostics_Response (PDU, Len, Sub_Fn, Data_Out, Res);
         Protocol.Decode_Report_Server_Id_Response
           (PDU, Len, Srv_Id, Run_Ind, Add_Data, Count, Res);
         Protocol.Decode_Mask_Write_Register_Response (PDU, Len, Addr, And_M, Or_M, Res);
         Protocol.Decode_Read_Write_Registers_Response (PDU, Len, Regs, Count, Res);
      end loop;
      Put_Line ("  [OK] Protocol.Decode_*");
   end;

   --  5. Slave.Process_Request (RTU, ASCII, TCP)
   declare
      Req      : Byte_Array (0 .. 512);
      Resp     : Byte_Array (0 .. 512);
      Req_Len  : Natural;
      Resp_Len : Natural;
      Send_Rsp : Boolean;
      Cfg_RTU  : constant Slave.Slave_Config :=
        (Mode => Slave.RTU, Unit_Id => 1, Callbacks => Callbacks);
      Cfg_ASC  : constant Slave.Slave_Config :=
        (Mode => Slave.ASCII, Unit_Id => 1, Callbacks => Callbacks);
      Cfg_TCP  : constant Slave.Slave_Config :=
        (Mode => Slave.TCP, Unit_Id => 1, Callbacks => Callbacks);
   begin
      for I in 1 .. Iterations loop
         Fill_Random (Req);
         Req_Len := Next_Nat (Req'Length);
         Slave.Process_Request (Cfg_RTU, Req, Req_Len, Resp, Resp_Len, Send_Rsp);
         Check (Resp_Len <= Resp'Length, "RTU slave resp bounds");

         Slave.Process_Request (Cfg_ASC, Req, Req_Len, Resp, Resp_Len, Send_Rsp);
         Check (Resp_Len <= Resp'Length, "ASCII slave resp bounds");

         --  Valid TCP MBAP header mutation every other iteration
         if I mod 2 = 0 and then Req_Len >= 8 and then Req_Len <= 260 then
            Req (2) := 0;
            Req (3) := 0;
            Req (4) := Byte ((Req_Len - 6) / 256);
            Req (5) := Byte ((Req_Len - 6) mod 256);
            Req (6) := 1;
         end if;
         Slave.Process_Request (Cfg_TCP, Req, Req_Len, Resp, Resp_Len, Send_Rsp);
         Check (Resp_Len <= Resp'Length, "TCP slave resp bounds");
      end loop;
      Put_Line ("  [OK] Slave.Process_Request (RTU/ASCII/TCP)");
   end;

   --  6. Gateway.TCP_To_RTU and Gateway.RTU_To_TCP
   declare
      TCP_Buf  : Protocol.TCP.ADU_Buffer;
      RTU_Buf  : Protocol.RTU.ADU_Buffer;
      TCP_Len  : Natural;
      RTU_Len  : Natural;
      Trans    : Protocol.TCP.Transaction_Id;
      Res      : Status;
   begin
      for I in 1 .. Iterations loop
         Fill_Random (TCP_Buf);
         TCP_Len := Next_Nat (Protocol.TCP.Max_ADU_Size);
         if I mod 3 = 0 and then TCP_Len >= 8 then
            TCP_Buf (2) := 0;
            TCP_Buf (3) := 0;
            TCP_Buf (4) := Byte ((TCP_Len - 6) / 256);
            TCP_Buf (5) := Byte ((TCP_Len - 6) mod 256);
         end if;
         Gateway.TCP_To_RTU
           (TCP_Buf, TCP_Len, RTU_Buf, RTU_Len, Trans, Res,
            Allow_Broadcast => (I mod 2 = 0));
         if Res = Success then
            Check (RTU_Len >= 4 and then RTU_Len <= Protocol.RTU.Max_ADU_Size,
                   "Gateway TCP_To_RTU length invariant");
         else
            Check (RTU_Len = 0, "Gateway TCP_To_RTU error len=0");
         end if;

         Fill_Random (RTU_Buf);
         RTU_Len := Next_Nat (Protocol.RTU.Max_ADU_Size);
         if I mod 3 = 0 and then RTU_Len >= 4 then
            declare
               CRC : constant Interfaces.Unsigned_16 :=
                 Interfaces.Unsigned_16 (Protocol.RTU.Calculate_CRC (RTU_Buf (0 .. RTU_Len - 3)));
            begin
               RTU_Buf (RTU_Len - 2) := Byte (CRC and 16#FF#);
               RTU_Buf (RTU_Len - 1) := Byte (Shift_Right (CRC, 8));
            end;
         end if;
         Gateway.RTU_To_TCP (RTU_Buf, RTU_Len, 16#1234#, TCP_Buf, TCP_Len, Res);
         if Res = Success then
            Check (TCP_Len >= 8 and then TCP_Len <= Protocol.TCP.Max_ADU_Size,
                   "Gateway RTU_To_TCP length invariant");
         else
            Check (TCP_Len = 0, "Gateway RTU_To_TCP error len=0");
         end if;
      end loop;
      Put_Line ("  [OK] Gateway.TCP_To_RTU / RTU_To_TCP");
   end;

   if Failures = 0 then
      Put_Line ("=== FUZZ HARNESS PASSED (0 failures) ===");
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Success);
   else
      Put_Line ("=== FUZZ HARNESS FAILED:" & Failures'Image & " failure(s) ===");
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Fuzz_Runner;
