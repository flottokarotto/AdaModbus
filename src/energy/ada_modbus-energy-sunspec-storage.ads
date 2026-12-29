--  Ada_Modbus.Energy.SunSpec.Storage - SunSpec Storage Model (Model 124)
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT
--
--  Model 124: Basic Storage Controls
--  Controls battery storage system charge/discharge operations.
--
--  Register offsets validated against official SunSpec model_124.json.

with Ada_Modbus.Protocol;

package Ada_Modbus.Energy.SunSpec.Storage
  with SPARK_Mode => On
is

   --  SunSpec Model 124: Basic Storage Controls
   --  Total registers: 26 (header: 2, data: 24)
   Model_124_Data_Length : constant := 24;

   Reg_WChaMax           : constant := 2;   --  Max charge/discharge power (W)
   Reg_WChaGra           : constant := 3;   --  Max charge gradient (% WChaMax/sec)
   Reg_WDisChaGra        : constant := 4;   --  Max discharge gradient (% WChaMax/sec)
   Reg_StorCtl_Mod       : constant := 5;   --  Storage control mode (bitfield16)
   Reg_VAChaMax          : constant := 6;   --  Max charging VA
   Reg_MinRsvPct         : constant := 7;   --  Min reserve percentage (%)
   Reg_ChaState          : constant := 8;   --  State of Charge (%)
   Reg_StorAval          : constant := 9;   --  Available storage (AH)
   Reg_InBatV            : constant := 10;  --  Internal battery voltage (V)
   Reg_ChaSt             : constant := 11;  --  Charge status (enum16)
   Reg_OutWRte           : constant := 12;  --  Discharge rate (% WChaMax, int16)
   Reg_InWRte            : constant := 13;  --  Charge rate (% WChaMax, int16)
   Reg_InOutWRte_WinTms  : constant := 14;  --  Rate change window (secs)
   Reg_InOutWRte_RvrtTms : constant := 15;  --  Revert timeout (secs)
   Reg_InOutWRte_RmpTms  : constant := 16;  --  Ramp time (secs)
   Reg_ChaGriSet         : constant := 17;  --  Grid charging allowed (enum16)
   Reg_WChaMax_SF        : constant := 18;  --  WChaMax scale factor
   Reg_WChaDisChaGra_SF  : constant := 19;  --  WChaGra / WDisChaGra SF
   Reg_VAChaMax_SF       : constant := 20;  --  VAChaMax scale factor
   Reg_MinRsvPct_SF      : constant := 21;  --  MinRsvPct scale factor
   Reg_ChaState_SF       : constant := 22;  --  ChaState scale factor
   Reg_StorAval_SF       : constant := 23;  --  StorAval scale factor
   Reg_InBatV_SF         : constant := 24;  --  InBatV scale factor
   Reg_InOutWRte_SF      : constant := 25;  --  OutWRte / InWRte scale factor

   --  Charge status values (ChaSt enum16)
   type Storage_Status is
     (Off,
      Empty,
      Discharging,
      Charging,
      Full,
      Holding,
      Testing);

   --  Storage control mode (StorCtl_Mod bitfield16)
   type Charge_Control is
     (Off,
      Charge,
      Discharge,
      Charge_And_Discharge);

   --  Storage measurements (decoded from Model 124)
   type Storage_Data is record
      Max_Charge_W       : Float;           --  WChaMax (W)
      Min_Reserve_Pct    : Float;           --  MinRsvPct (%)
      SOC_Percent        : Float;           --  ChaState (%)
      Available_Ah       : Float;           --  StorAval (AH)
      Battery_Voltage_V  : Float;           --  InBatV (V)
      Discharge_Rate_Pct : Float;           --  OutWRte (% WChaMax)
      Charge_Rate_Pct    : Float;           --  InWRte (% WChaMax)
      Status             : Storage_Status;  --  ChaSt
   end record;

   --  Read complete Model 124 data block (24 registers starting at offset 2)
   procedure Encode_Read_Storage_Request
     (Base_Address : Register_Address;
      Model_Offset : Register_Address;
      Buffer       : out Protocol.PDU_Buffer;
      Length       : out Natural)
     with Post => Length <= Protocol.Max_PDU_Size;

   --  Decode Model 124 registers (data block starting at offset 2, 24 regs)
   procedure Decode_Storage_Registers
     (Regs : Register_Array;
      Data : out Storage_Data)
     with Pre => Regs'Length >= Model_124_Data_Length
                 and then Regs'First <= Natural'Last - Model_124_Data_Length;

   --  Decode Model 124 PDU response
   procedure Decode_Storage_Response
     (Buffer : Protocol.PDU_Buffer;
      Length : Natural;
      Data   : out Storage_Data;
      Result : out Ada_Modbus.Status)
     with Pre => Length <= Protocol.Max_PDU_Size;

   --  Set StorCtl_Mod bitfield16 register (FC 06 at offset 5)
   procedure Encode_Set_Control_Request
     (Base_Address : Register_Address;
      Model_Offset : Register_Address;
      Mode         : Charge_Control;
      Buffer       : out Protocol.PDU_Buffer;
      Length       : out Natural)
     with Post => Length <= Protocol.Max_PDU_Size;

   --  Set OutWRte/InWRte charge/discharge rate percent (FC 16 at offset 12)
   --  Positive = charge (InWRte), Negative = discharge (OutWRte), 0 = stop
   procedure Encode_Set_Power_Request
     (Base_Address : Register_Address;
      Model_Offset : Register_Address;
      Power_Pct    : Integer;
      Buffer       : out Protocol.PDU_Buffer;
      Length       : out Natural)
     with Post => Length <= Protocol.Max_PDU_Size;

end Ada_Modbus.Energy.SunSpec.Storage;
