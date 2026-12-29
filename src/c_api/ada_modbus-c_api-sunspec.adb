--  Ada_Modbus.C_API.SunSpec - Implementation
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT

with Interfaces; use Interfaces;

with Ada_Modbus.Energy.SunSpec;
with Ada_Modbus.Energy.SunSpec.Battery;
with Ada_Modbus.Energy.SunSpec.Meter;

package body Ada_Modbus.C_API.SunSpec is

   use Ada_Modbus.Energy.SunSpec;
   use type System.Address;

   --  Helper: Read registers via master handle
   function Read_Regs
     (Handle   : C_Master_Handle;
      Slave    : unsigned_char;
      Address  : unsigned_short;
      Quantity : Natural;
      Regs     : out Register_Array) return C_Status
   is
      function Internal_Read
        (H : C_Master_Handle;
         S : unsigned_char;
         A : unsigned_short;
         Q : unsigned_short;
         V : access unsigned_short;
         T : int) return C_Status
        with Import, Convention => C,
             External_Name => "modbus_read_holding_registers";

      Temp   : aliased array (0 .. Quantity - 1) of aliased unsigned_short;
      Result : C_Status;
   begin
      Regs := [others => 0];

      Result := Internal_Read
        (Handle, Slave, Address, unsigned_short (Quantity),
         Temp (0)'Access, 3000);

      if Result = C_Success then
         for I in 0 .. Quantity - 1 loop
            Regs (Regs'First + I) := Register_Value (Temp (I));
         end loop;
      end if;

      return Result;
   end Read_Regs;

   --  Helper: Copy string to C char_array
   procedure Copy_String
     (Source : String;
      Target : out char_array;
      Length : Natural)
   is
   begin
      Target := [others => nul];
      if Target'Length = 0 then
         return;
      end if;

      declare
         Copy_Len : constant Natural := Natural'Min (Length, Target'Length - 1);
      begin
         for I in 0 .. Copy_Len - 1 loop
            if I < Source'Length then
               Target (Target'First + size_t (I)) := char (Source (Source'First + I));
            end if;
         end loop;
      end;
   end Copy_String;

   --  Helper: Decode unsigned 32-bit energy register pair with Not-Implemented check
   function Decode_Acc32 (Hi, Lo : Register_Value; SF : Scale_Factor) return C_float is
      Raw : constant Unsigned_32 :=
        Unsigned_32 (Hi) * 65536 + Unsigned_32 (Lo);
   begin
      if Raw = 0 or else Raw = 16#FFFF_FFFF# then
         return 0.0;
      end if;
      return C_float (Float (Raw) * Scale_Multipliers (SF));
   end Decode_Acc32;

   -------------------
   -- SunSpec_Check --
   -------------------

   function SunSpec_Check
     (Master_Handle : C_Master_Handle;
      Slave         : unsigned_char;
      Base_Address  : unsigned_short) return C_Status
   is
      Regs   : Register_Array (0 .. 1);
      Result : C_Status;
   begin
      if Master_Handle = System.Null_Address
        or else Natural (Base_Address) + 2 > 65536
      then
         return C_Invalid_Request;
      end if;

      Result := Read_Regs (Master_Handle, Slave, Base_Address, 2, Regs);
      if Result /= C_Success then
         return Result;
      end if;

      if Regs (0) = SunS_ID_High and then Regs (1) = SunS_ID_Low then
         return C_Success;
      else
         return C_Invalid_Response;
      end if;
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         return C_Invalid_Request;
   end SunSpec_Check;

   ------------------------------
   -- SunSpec_Read_Model_Header --
   ------------------------------

   function SunSpec_Read_Model_Header
     (Master_Handle : C_Master_Handle;
      Slave         : unsigned_char;
      Address       : unsigned_short;
      Header        : access C_SunSpec_Model_Header) return C_Status
   is
      Regs   : Register_Array (0 .. 1);
      Result : C_Status;
   begin
      if Master_Handle = System.Null_Address
        or else Header = null
        or else Natural (Address) + 2 > 65536
      then
         return C_Invalid_Request;
      end if;

      Result := Read_Regs (Master_Handle, Slave, Address, 2, Regs);
      if Result /= C_Success then
         return Result;
      end if;

      Header.Model_ID := unsigned_short (Regs (0));
      Header.Length   := unsigned_short (Regs (1));
      Header.Address  := Address;

      return C_Success;
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         return C_Invalid_Request;
   end SunSpec_Read_Model_Header;

   -----------------------
   -- SunSpec_Find_Model --
   -----------------------

   function SunSpec_Find_Model
     (Master_Handle : C_Master_Handle;
      Slave         : unsigned_char;
      Start_Address : unsigned_short;
      Model_ID      : unsigned_short;
      Header        : access C_SunSpec_Model_Header) return C_Status
   is
      Addr           : unsigned_short := Start_Address;
      Next_Addr      : Natural;
      Result         : C_Status;
      Max_Iterations : constant := 50;
   begin
      if Master_Handle = System.Null_Address or else Header = null then
         return C_Invalid_Request;
      end if;

      for I in 1 .. Max_Iterations loop
         Result := SunSpec_Read_Model_Header (Master_Handle, Slave, Addr, Header);
         if Result /= C_Success then
            return Result;
         end if;

         --  End of model list
         if Header.Model_ID = unsigned_short (C_Model_End) then
            return C_Not_Implemented;
         end if;

         --  Found requested model
         if Header.Model_ID = Model_ID then
            return C_Success;
         end if;

         --  Move to next model without 16-bit wraparound
         Next_Addr := Natural (Addr) + Natural (Header.Length) + 2;
         if Next_Addr > 65534 then
            return C_Invalid_Response;
         end if;
         Addr := unsigned_short (Next_Addr);
      end loop;

      return C_Not_Implemented;
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         return C_Invalid_Request;
   end SunSpec_Find_Model;

   ------------------------
   -- SunSpec_Read_Common --
   ------------------------

   function SunSpec_Read_Common
     (Master_Handle : C_Master_Handle;
      Slave         : unsigned_char;
      Model_Address : unsigned_short;
      Data          : access C_SunSpec_Common) return C_Status
   is
      Regs    : Register_Array (0 .. 63);
      Result  : C_Status;
      Str_Val : SunSpec_String;
      Str_Len : Natural;
   begin
      if Master_Handle = System.Null_Address
        or else Data = null
        or else Natural (Model_Address) + 2 + 64 > 65536
      then
         return C_Invalid_Request;
      end if;

      --  Read Common model registers (64 data registers after header)
      Result := Read_Regs (Master_Handle, Slave,
                           Model_Address + 2, 64, Regs);
      if Result /= C_Success then
         return Result;
      end if;

      --  Decode strings using official SunSpec Model 1 offsets:
      --  Mn=0..15, Md=16..31, Opt=32..39, Vr=40..47, SN=48..63
      declare
         Mfr_Regs : Register_Array (0 .. 15);
         Mdl_Regs : Register_Array (0 .. 15);
         Ver_Regs : Register_Array (0 .. 7);
         Ser_Regs : Register_Array (0 .. 15);
      begin
         for I in 0 .. 15 loop
            Mfr_Regs (I) := Regs (I);
            Mdl_Regs (I) := Regs (16 + I);
            Ser_Regs (I) := Regs (48 + I);
         end loop;
         for I in 0 .. 7 loop
            Ver_Regs (I) := Regs (40 + I);
         end loop;

         Decode_String (Mfr_Regs, Str_Val, Str_Len);
         Copy_String (Str_Val (1 .. Str_Len), Data.Manufacturer, Str_Len);

         Decode_String (Mdl_Regs, Str_Val, Str_Len);
         Copy_String (Str_Val (1 .. Str_Len), Data.Model, Str_Len);

         Decode_String (Ser_Regs, Str_Val, Str_Len);
         Copy_String (Str_Val (1 .. Str_Len), Data.Serial, Str_Len);

         Decode_String (Ver_Regs, Str_Val, Str_Len);
         Copy_String (Str_Val (1 .. Str_Len), Data.Version, Str_Len);
      end;

      return C_Success;
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         return C_Invalid_Request;
   end SunSpec_Read_Common;

   --------------------------
   -- SunSpec_Read_Inverter --
   --------------------------

   function SunSpec_Read_Inverter
     (Master_Handle : C_Master_Handle;
      Slave         : unsigned_char;
      Model_Address : unsigned_short;
      Data          : access C_SunSpec_Inverter) return C_Status
   is
      Regs   : Register_Array (0 .. 49);
      Result : C_Status;
   begin
      if Master_Handle = System.Null_Address
        or else Data = null
        or else Natural (Model_Address) + 2 + 50 > 65536
      then
         return C_Invalid_Request;
      end if;

      Result := Read_Regs (Master_Handle, Slave,
                           Model_Address + 2, 50, Regs);
      if Result /= C_Success then
         return Result;
      end if;

      Data.all := (Operating_State => 0, others => 0.0);

      --  AC measurements
      declare
         I_SF : constant Scale_Factor := To_Scale_Factor (Regs (4));
         V_SF : constant Scale_Factor := To_Scale_Factor (Regs (11));
         P_SF : constant Scale_Factor := To_Scale_Factor (Regs (13));
         F_SF : constant Scale_Factor := To_Scale_Factor (Regs (15));
      begin
         if Is_Implemented (Regs (0)) then
            Data.AC_Current_A := C_float (Apply_Scale (Regs (0), I_SF));
         end if;
         if Is_Implemented (Regs (8)) then
            Data.AC_Voltage_V := C_float (Apply_Scale (Regs (8), V_SF));
         end if;
         if Is_Implemented_Int16 (Regs (12)) then
            Data.AC_Power_W := C_float (Apply_Scale_Signed (Regs (12), P_SF));
         end if;
         if Is_Implemented (Regs (14)) then
            Data.AC_Frequency_Hz := C_float (Apply_Scale (Regs (14), F_SF));
         end if;
      end;

      --  Energy (32-bit acc32)
      declare
         Energy_SF : constant Scale_Factor := To_Scale_Factor (Regs (24));
      begin
         Data.AC_Energy_Wh := Decode_Acc32 (Regs (22), Regs (23), Energy_SF);
      end;

      --  DC measurements
      declare
         DCI_SF : constant Scale_Factor := To_Scale_Factor (Regs (26));
         DCV_SF : constant Scale_Factor := To_Scale_Factor (Regs (28));
         DCW_SF : constant Scale_Factor := To_Scale_Factor (Regs (30));
      begin
         if Is_Implemented (Regs (25)) then
            Data.DC_Current_A := C_float (Apply_Scale (Regs (25), DCI_SF));
         end if;
         if Is_Implemented (Regs (27)) then
            Data.DC_Voltage_V := C_float (Apply_Scale (Regs (27), DCV_SF));
         end if;
         if Is_Implemented_Int16 (Regs (29)) then
            Data.DC_Power_W := C_float (Apply_Scale_Signed (Regs (29), DCW_SF));
         end if;
      end;

      --  Temperature (int16)
      declare
         Temp_SF : constant Scale_Factor := To_Scale_Factor (Regs (35));
      begin
         if Is_Implemented_Int16 (Regs (31)) then
            Data.Cabinet_Temp_C := C_float (Apply_Scale_Signed (Regs (31), Temp_SF));
         end if;
      end;

      --  State
      if Is_Implemented (Regs (36)) then
         Data.Operating_State := int (Regs (36));
      end if;

      return C_Success;
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         return C_Invalid_Request;
   end SunSpec_Read_Inverter;

   -----------------------
   -- SunSpec_Read_Meter --
   -----------------------

   function SunSpec_Read_Meter
     (Master_Handle : C_Master_Handle;
      Slave         : unsigned_char;
      Model_Address : unsigned_short;
      Data          : access C_SunSpec_Meter) return C_Status
   is
      use Ada_Modbus.Energy.SunSpec.Meter;
      Regs   : Register_Array (0 .. 54);
      SF     : Meter_Scale_Factors;
      Result : C_Status;
   begin
      if Master_Handle = System.Null_Address
        or else Data = null
        or else Natural (Model_Address) + 2 + 55 > 65536
      then
         return C_Invalid_Request;
      end if;

      Result := Read_Regs (Master_Handle, Slave,
                           Model_Address + 2, 55, Regs);
      if Result /= C_Success then
         return Result;
      end if;

      Data.all := (others => 0.0);
      Decode_Meter_Scale_Factors (Regs, SF);

      --  Totals (all int16 in SunSpec Models 201-204)
      if Is_Implemented_Int16 (Regs (0)) then
         Data.Total_Current_A := C_float (Apply_Scale_Signed (Regs (0), SF.A_SF));
      end if;
      if Is_Implemented_Int16 (Regs (5)) then
         Data.Total_Voltage_V := C_float (Apply_Scale_Signed (Regs (5), SF.V_SF));
      end if;
      if Is_Implemented_Int16 (Regs (14)) then
         Data.Frequency_Hz := C_float (Apply_Scale_Signed (Regs (14), SF.Hz_SF));
      end if;
      if Is_Implemented_Int16 (Regs (16)) then
         Data.Total_Power_W := C_float (Apply_Scale_Signed (Regs (16), SF.W_SF));
      end if;
      if Is_Implemented_Int16 (Regs (21)) then
         Data.Total_VA := C_float (Apply_Scale_Signed (Regs (21), SF.VA_SF));
      end if;
      if Is_Implemented_Int16 (Regs (26)) then
         Data.Total_VAR := C_float (Apply_Scale_Signed (Regs (26), SF.VAR_SF));
      end if;
      if Is_Implemented_Int16 (Regs (31)) then
         Data.Power_Factor := C_float (Apply_Scale_Signed (Regs (31), SF.PF_SF));
      end if;

      --  Energy (32-bit acc32 values)
      Data.Export_Wh := Decode_Acc32 (Regs (36), Regs (37), SF.Wh_SF);
      Data.Import_Wh := Decode_Acc32 (Regs (44), Regs (45), SF.Wh_SF);

      --  Per-phase (int16)
      if Is_Implemented_Int16 (Regs (1)) then
         Data.L1_Current_A := C_float (Apply_Scale_Signed (Regs (1), SF.A_SF));
      end if;
      if Is_Implemented_Int16 (Regs (2)) then
         Data.L2_Current_A := C_float (Apply_Scale_Signed (Regs (2), SF.A_SF));
      end if;
      if Is_Implemented_Int16 (Regs (3)) then
         Data.L3_Current_A := C_float (Apply_Scale_Signed (Regs (3), SF.A_SF));
      end if;

      if Is_Implemented_Int16 (Regs (6)) then
         Data.L1_Voltage_V := C_float (Apply_Scale_Signed (Regs (6), SF.V_SF));
      end if;
      if Is_Implemented_Int16 (Regs (7)) then
         Data.L2_Voltage_V := C_float (Apply_Scale_Signed (Regs (7), SF.V_SF));
      end if;
      if Is_Implemented_Int16 (Regs (8)) then
         Data.L3_Voltage_V := C_float (Apply_Scale_Signed (Regs (8), SF.V_SF));
      end if;

      if Is_Implemented_Int16 (Regs (17)) then
         Data.L1_Power_W := C_float (Apply_Scale_Signed (Regs (17), SF.W_SF));
      end if;
      if Is_Implemented_Int16 (Regs (18)) then
         Data.L2_Power_W := C_float (Apply_Scale_Signed (Regs (18), SF.W_SF));
      end if;
      if Is_Implemented_Int16 (Regs (19)) then
         Data.L3_Power_W := C_float (Apply_Scale_Signed (Regs (19), SF.W_SF));
      end if;

      return C_Success;
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         return C_Invalid_Request;
   end SunSpec_Read_Meter;

   -------------------------
   -- SunSpec_Read_Battery --
   -------------------------

   function SunSpec_Read_Battery
     (Master_Handle : C_Master_Handle;
      Slave         : unsigned_char;
      Model_Address : unsigned_short;
      Data          : access C_SunSpec_Battery) return C_Status
   is
      Header : Register_Array (0 .. 1);
      Result : C_Status;
   begin
      if Master_Handle = System.Null_Address
        or else Data = null
        or else Natural (Model_Address) + 2 > 65536
      then
         return C_Invalid_Request;
      end if;

      Data.all :=
        (SOC_Percent     => 0.0,
         SOH_Percent     => 0.0,
         Voltage_V       => 0.0,
         Current_A       => 0.0,
         Power_W         => 0.0,
         Capacity_Wh     => 0.0,
         Max_Charge_W    => 0.0,
         Max_Discharge_W => 0.0,
         Cycle_Count     => 0,
         State           => 0,
         Cell_V_Max      => 0.0,
         Cell_V_Min      => 0.0);

      Result := Read_Regs (Master_Handle, Slave, Model_Address, 2, Header);
      if Result /= C_Success then
         return Result;
      end if;

      if Header (0) = C_Model_Storage then
         if Natural (Model_Address) + 2 + 24 > 65536 then
            return C_Invalid_Request;
         end if;

         declare
            Regs : Register_Array (0 .. 23);
         begin
            Result := Read_Regs (Master_Handle, Slave,
                                 Model_Address + 2, 24, Regs);
            if Result /= C_Success then
               return Result;
            end if;

            --  Official SunSpec Model 124 offsets (relative to data start):
            --  0: WChaMax, 6: ChaState, 8: InBatV, 9: ChaSt
            --  16: WChaMax_SF, 20: ChaState_SF, 22: InBatV_SF
            if Is_Implemented (Regs (0)) then
               declare
                  W_SF : constant Scale_Factor := To_Scale_Factor (Regs (16));
                  W    : constant C_float := C_float (Apply_Scale (Regs (0), W_SF));
               begin
                  Data.Max_Charge_W    := W;
                  Data.Max_Discharge_W := W;
               end;
            end if;

            if Is_Implemented (Regs (6)) then
               Data.SOC_Percent :=
                 C_float (Apply_Scale (Regs (6), To_Scale_Factor (Regs (20))));
            end if;

            if Is_Implemented (Regs (8)) then
               Data.Voltage_V :=
                 C_float (Apply_Scale (Regs (8), To_Scale_Factor (Regs (22))));
            end if;

            if Is_Implemented (Regs (9)) then
               Data.State := int (Regs (9));
            end if;
         end;

         return C_Success;

      elsif Header (0) = C_Model_Battery then
         if Natural (Model_Address) + 2 + 62 > 65536 then
            return C_Invalid_Request;
         end if;

         declare
            use Ada_Modbus.Energy.SunSpec.Battery;
            Regs : Register_Array (0 .. 61);
            SF   : Battery_Scale_Factors;
            Bat  : Battery_Data;
         begin
            Result := Read_Regs (Master_Handle, Slave,
                                 Model_Address + 2, 62, Regs);
            if Result /= C_Success then
               return Result;
            end if;

            Decode_Battery_Scale_Factors (Regs, SF);
            Decode_Battery_Data (Regs, SF, Bat);

            Data.SOC_Percent     := C_float (Bat.SOC_Percent);
            Data.SOH_Percent     := C_float (Bat.SOH_Percent);
            Data.Voltage_V       := C_float (Bat.Voltage_V);
            Data.Current_A       := C_float (Bat.Current_A);
            Data.Power_W         := C_float (Bat.Power_W);
            Data.Capacity_Wh     := C_float (Bat.Capacity_Wh);
            Data.Max_Charge_W    := C_float (Bat.Max_Charge_W);
            Data.Max_Discharge_W := C_float (Bat.Max_Discharge_W);
            Data.Cycle_Count     := int (Bat.Cycle_Count);
            Data.State           := int (Battery_State'Pos (Bat.Bat_State));
            Data.Cell_V_Max      := C_float (Bat.Cell_V_Max);
            Data.Cell_V_Min      := C_float (Bat.Cell_V_Min);
         end;

         return C_Success;
      else
         return C_Not_Implemented;
      end if;
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         return C_Invalid_Request;
   end SunSpec_Read_Battery;

end Ada_Modbus.C_API.SunSpec;
