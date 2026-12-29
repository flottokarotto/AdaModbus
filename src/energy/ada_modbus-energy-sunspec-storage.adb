--  Ada_Modbus.Energy.SunSpec.Storage - Implementation
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT

package body Ada_Modbus.Energy.SunSpec.Storage
  with SPARK_Mode => On
is

   ---------------------------------
   -- Encode_Read_Storage_Request --
   ---------------------------------

   procedure Encode_Read_Storage_Request
     (Base_Address : Register_Address;
      Model_Offset : Register_Address;
      Buffer       : out Protocol.PDU_Buffer;
      Length       : out Natural)
   is
   begin
      Protocol.Encode_Read_Registers_Request
        (FC            => FC_Read_Holding_Registers,
         Start_Address => Base_Address + Model_Offset + Reg_WChaMax,
         Quantity      => Model_124_Data_Length,
         Buffer        => Buffer,
         Length        => Length);
   end Encode_Read_Storage_Request;

   ------------------------------
   -- Decode_Storage_Registers --
   ------------------------------

   procedure Decode_Storage_Registers
     (Regs : Register_Array;
      Data : out Storage_Data)
   is
      Base       : constant Natural := Regs'First;
      WChaMax_SF : constant Scale_Factor :=
        To_Scale_Factor (Regs (Base + (Reg_WChaMax_SF - 2)));
      MinRsv_SF  : constant Scale_Factor :=
        To_Scale_Factor (Regs (Base + (Reg_MinRsvPct_SF - 2)));
      SOC_SF     : constant Scale_Factor :=
        To_Scale_Factor (Regs (Base + (Reg_ChaState_SF - 2)));
      Aval_SF    : constant Scale_Factor :=
        To_Scale_Factor (Regs (Base + (Reg_StorAval_SF - 2)));
      BatV_SF    : constant Scale_Factor :=
        To_Scale_Factor (Regs (Base + (Reg_InBatV_SF - 2)));
      Rate_SF    : constant Scale_Factor :=
        To_Scale_Factor (Regs (Base + (Reg_InOutWRte_SF - 2)));
   begin
      Data :=
        (Max_Charge_W       => 0.0,
         Min_Reserve_Pct    => 0.0,
         SOC_Percent        => 0.0,
         Available_Ah       => 0.0,
         Battery_Voltage_V  => 0.0,
         Discharge_Rate_Pct => 0.0,
         Charge_Rate_Pct    => 0.0,
         Status             => Off);

      --  Reg_WChaMax is at offset 2 (Base)
      if Is_Implemented (Regs (Base)) then
         Data.Max_Charge_W := Apply_Scale (Regs (Base), WChaMax_SF);
      end if;

      if Is_Implemented (Regs (Base + (Reg_MinRsvPct - 2))) then
         Data.Min_Reserve_Pct :=
           Apply_Scale (Regs (Base + (Reg_MinRsvPct - 2)), MinRsv_SF);
      end if;

      if Is_Implemented (Regs (Base + (Reg_ChaState - 2))) then
         Data.SOC_Percent :=
           Apply_Scale (Regs (Base + (Reg_ChaState - 2)), SOC_SF);
      end if;

      if Is_Implemented (Regs (Base + (Reg_StorAval - 2))) then
         Data.Available_Ah :=
           Apply_Scale (Regs (Base + (Reg_StorAval - 2)), Aval_SF);
      end if;

      if Is_Implemented (Regs (Base + (Reg_InBatV - 2))) then
         Data.Battery_Voltage_V :=
           Apply_Scale (Regs (Base + (Reg_InBatV - 2)), BatV_SF);
      end if;

      if Is_Implemented_Int16 (Regs (Base + (Reg_OutWRte - 2))) then
         Data.Discharge_Rate_Pct :=
           Apply_Scale_Signed (Regs (Base + (Reg_OutWRte - 2)), Rate_SF);
      end if;

      if Is_Implemented_Int16 (Regs (Base + (Reg_InWRte - 2))) then
         Data.Charge_Rate_Pct :=
           Apply_Scale_Signed (Regs (Base + (Reg_InWRte - 2)), Rate_SF);
      end if;

      if Is_Implemented (Regs (Base + (Reg_ChaSt - 2))) then
         Data.Status :=
           (case Regs (Base + (Reg_ChaSt - 2)) is
               when 1      => Off,
               when 2      => Empty,
               when 3      => Discharging,
               when 4      => Charging,
               when 5      => Full,
               when 6      => Holding,
               when 7      => Testing,
               when others => Off);
      end if;
   end Decode_Storage_Registers;

   -----------------------------
   -- Decode_Storage_Response --
   -----------------------------

   procedure Decode_Storage_Response
     (Buffer : Protocol.PDU_Buffer;
      Length : Natural;
      Data   : out Storage_Data;
      Result : out Ada_Modbus.Status)
   is
      Values    : Register_Array (0 .. Model_124_Data_Length - 1);
      Reg_Count : Natural;
   begin
      Data :=
        (Max_Charge_W       => 0.0,
         Min_Reserve_Pct    => 0.0,
         SOC_Percent        => 0.0,
         Available_Ah       => 0.0,
         Battery_Voltage_V  => 0.0,
         Discharge_Rate_Pct => 0.0,
         Charge_Rate_Pct    => 0.0,
         Status             => Off);

      Protocol.Decode_Read_Registers_Response
        (Buffer   => Buffer,
         Length   => Length,
         Values   => Values,
         Count    => Reg_Count,
         Response => Result);

      if Result = Success then
         if Reg_Count >= Model_124_Data_Length then
            Decode_Storage_Registers (Values, Data);
         else
            Result := Invalid_Response;
         end if;
      end if;
   end Decode_Storage_Response;

   --------------------------------
   -- Encode_Set_Control_Request --
   --------------------------------

   procedure Encode_Set_Control_Request
     (Base_Address : Register_Address;
      Model_Offset : Register_Address;
      Mode         : Charge_Control;
      Buffer       : out Protocol.PDU_Buffer;
      Length       : out Natural)
   is
      Value : constant Register_Value :=
        (case Mode is
            when Off                  => 0,
            when Charge               => 1,
            when Discharge            => 2,
            when Charge_And_Discharge => 3);
   begin
      Protocol.Encode_Write_Single_Register_Request
        (Address => Base_Address + Model_Offset + Reg_StorCtl_Mod,
         Value   => Value,
         Buffer  => Buffer,
         Length  => Length);
   end Encode_Set_Control_Request;

   ------------------------------
   -- Encode_Set_Power_Request --
   ------------------------------

   procedure Encode_Set_Power_Request
     (Base_Address : Register_Address;
      Model_Offset : Register_Address;
      Power_Pct    : Integer;
      Buffer       : out Protocol.PDU_Buffer;
      Length       : out Natural)
   is
      Out_Rte : Register_Value := 0;
      In_Rte  : Register_Value := 0;
      Clamped : Integer;
   begin
      if Power_Pct > 100 then
         Clamped := 100;
      elsif Power_Pct < -100 then
         Clamped := -100;
      else
         Clamped := Power_Pct;
      end if;

      if Clamped > 0 then
         In_Rte := Register_Value (Clamped);
      elsif Clamped < 0 then
         Out_Rte := Register_Value (-Clamped);
      end if;

      Protocol.Encode_Write_Multiple_Registers_Request
        (Start_Address => Base_Address + Model_Offset + Reg_OutWRte,
         Values        => [Out_Rte, In_Rte],
         Buffer        => Buffer,
         Length        => Length);
   end Encode_Set_Power_Request;

end Ada_Modbus.Energy.SunSpec.Storage;
