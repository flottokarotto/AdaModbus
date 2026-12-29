--  Ada_Modbus.Energy.SunSpec.Meter - Implementation
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT

package body Ada_Modbus.Energy.SunSpec.Meter
  with SPARK_Mode => On
is

   --  Helper to apply scale factor with signed interpretation
   function Scaled_Signed
     (Val : Register_Value; S : Scale_Factor) return Float is
     (if Is_Implemented_Int16 (Val) then Apply_Scale_Signed (Val, S) else 0.0);

   --  Helper for unsigned values
   function Scaled
     (Val : Register_Value; S : Scale_Factor) return Float is
     (if Is_Implemented (Val) then Apply_Scale (Val, S) else 0.0);

   --------------------------------
   -- Decode_Meter_Scale_Factors --
   --------------------------------

   procedure Decode_Meter_Scale_Factors
     (Regs : Register_Array;
      SF   : out Meter_Scale_Factors)
   is
      Base : constant Natural := Regs'First;
   begin
      SF.A_SF   := To_Scale_Factor (Regs (Base + Reg_A_SF - 2));
      SF.V_SF   := To_Scale_Factor (Regs (Base + Reg_V_SF - 2));
      SF.Hz_SF  := To_Scale_Factor (Regs (Base + Reg_Hz_SF - 2));
      SF.W_SF   := To_Scale_Factor (Regs (Base + Reg_W_SF - 2));
      SF.VA_SF  := To_Scale_Factor (Regs (Base + Reg_VA_SF - 2));
      SF.VAR_SF := To_Scale_Factor (Regs (Base + Reg_VAR_SF - 2));
      SF.PF_SF  := To_Scale_Factor (Regs (Base + Reg_PF_SF - 2));
      SF.Wh_SF  := To_Scale_Factor (Regs (Base + Reg_TotWh_SF - 2));
   end Decode_Meter_Scale_Factors;

   --------------------------
   -- Decode_Meter_Totals --
   --------------------------

   procedure Decode_Meter_Totals
     (Regs       : Register_Array;
      SF         : Meter_Scale_Factors;
      Meter_Kind : Meter_Type;
      Data       : out Meter_Data)
   is
      Base : constant Natural := Regs'First;
   begin
      Data.Meter_Kind := Meter_Kind;

      --  Totals
      Data.Total_Current    := Scaled_Signed (Regs (Base + Reg_A - 2), SF.A_SF);
      Data.Total_Voltage    := Scaled (Regs (Base + Reg_PhV - 2), SF.V_SF);   --  L-N average
      Data.Total_Voltage_LL := Scaled (Regs (Base + Reg_PPV - 2), SF.V_SF);   --  L-L average
      Data.Total_Power      := Scaled_Signed (Regs (Base + Reg_W - 2), SF.W_SF);
      Data.Total_VA      := Scaled_Signed (Regs (Base + Reg_VA - 2), SF.VA_SF);
      Data.Total_VAR     := Scaled_Signed (Regs (Base + Reg_VAR - 2), SF.VAR_SF);
      Data.Total_PF      := Scaled_Signed (Regs (Base + Reg_PF - 2), SF.PF_SF);
      Data.Frequency     := Scaled (Regs (Base + Reg_Hz - 2), SF.Hz_SF);

      --  Initialize energy to 0 (decoded in Decode_Meter_Phases if available)
      Data.Total_Exp_Wh := 0.0;
      Data.Total_Imp_Wh := 0.0;

      --  Initialize phases
      Data.Phase_A := (others => 0.0);
      Data.Phase_B := (others => 0.0);
      Data.Phase_C := (others => 0.0);
   end Decode_Meter_Totals;

   --------------------------
   -- Decode_Meter_Phases --
   --------------------------

   procedure Decode_Meter_Phases
     (Regs : Register_Array;
      SF   : Meter_Scale_Factors;
      Data : in out Meter_Data)
   is
      Base : constant Natural := Regs'First;

      --  Decode 32-bit energy value using Scaling.Apply_U32 (proven)
      function Decode_Energy (Reg_Offset : Natural) return Float is
         Hi : constant Register_Value := Regs (Base + Reg_Offset - 2);
         Lo : constant Register_Value := Regs (Base + Reg_Offset - 1);
      begin
         if Hi = Not_Implemented and then Lo = Not_Implemented then
            return 0.0;
         end if;
         return Scaling.Apply_U32 (Hi, Lo, SF.Wh_SF);
      end Decode_Energy;

   begin
      --  Phase A
      Data.Phase_A.Current_A  := Scaled_Signed (Regs (Base + Reg_AphA - 2), SF.A_SF);
      Data.Phase_A.Voltage_V  := Scaled (Regs (Base + Reg_PhVphA - 2), SF.V_SF);
      Data.Phase_A.Power_W    := Scaled_Signed (Regs (Base + Reg_WphA - 2), SF.W_SF);
      Data.Phase_A.VA         := Scaled_Signed (Regs (Base + Reg_VAphA - 2), SF.VA_SF);
      Data.Phase_A.VAR        := Scaled_Signed (Regs (Base + Reg_VARphA - 2), SF.VAR_SF);
      Data.Phase_A.PF         := Scaled_Signed (Regs (Base + Reg_PFphA - 2), SF.PF_SF);
      Data.Phase_A.Energy_Exp := Decode_Energy (Reg_TotWhExpPhA);
      Data.Phase_A.Energy_Imp := Decode_Energy (Reg_TotWhImpPhA);

      --  Phase B
      Data.Phase_B.Current_A  := Scaled_Signed (Regs (Base + Reg_AphB - 2), SF.A_SF);
      Data.Phase_B.Voltage_V  := Scaled (Regs (Base + Reg_PhVphB - 2), SF.V_SF);
      Data.Phase_B.Power_W    := Scaled_Signed (Regs (Base + Reg_WphB - 2), SF.W_SF);
      Data.Phase_B.VA         := Scaled_Signed (Regs (Base + Reg_VAphB - 2), SF.VA_SF);
      Data.Phase_B.VAR        := Scaled_Signed (Regs (Base + Reg_VARphB - 2), SF.VAR_SF);
      Data.Phase_B.PF         := Scaled_Signed (Regs (Base + Reg_PFphB - 2), SF.PF_SF);
      Data.Phase_B.Energy_Exp := Decode_Energy (Reg_TotWhExpPhB);
      Data.Phase_B.Energy_Imp := Decode_Energy (Reg_TotWhImpPhB);

      --  Phase C
      Data.Phase_C.Current_A  := Scaled_Signed (Regs (Base + Reg_AphC - 2), SF.A_SF);
      Data.Phase_C.Voltage_V  := Scaled (Regs (Base + Reg_PhVphC - 2), SF.V_SF);
      Data.Phase_C.Power_W    := Scaled_Signed (Regs (Base + Reg_WphC - 2), SF.W_SF);
      Data.Phase_C.VA         := Scaled_Signed (Regs (Base + Reg_VAphC - 2), SF.VA_SF);
      Data.Phase_C.VAR        := Scaled_Signed (Regs (Base + Reg_VARphC - 2), SF.VAR_SF);
      Data.Phase_C.PF         := Scaled_Signed (Regs (Base + Reg_PFphC - 2), SF.PF_SF);
      Data.Phase_C.Energy_Exp := Decode_Energy (Reg_TotWhExpPhC);
      Data.Phase_C.Energy_Imp := Decode_Energy (Reg_TotWhImpPhC);

      --  Total energy
      Data.Total_Exp_Wh := Decode_Energy (Reg_TotWhExp);
      Data.Total_Imp_Wh := Decode_Energy (Reg_TotWhImp);
   end Decode_Meter_Phases;

   --------------------
   -- To_Meter_Type --
   --------------------

   function To_Meter_Type (ID : Model_ID) return Meter_Type is
   begin
      case ID is
         when 201    => return Meter_1P;
         when 202    => return Meter_SP;
         when 203    => return Meter_3P_Wye;
         when 204    => return Meter_3P_Delta;
         when others => return Meter_1P;  --  Default fallback
      end case;
   end To_Meter_Type;

end Ada_Modbus.Energy.SunSpec.Meter;
