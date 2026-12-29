--  Test_Scaling - Scaling and Scaled_IO unit tests implementation
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT

with AUnit.Assertions; use AUnit.Assertions;
with AUnit.Test_Cases; use AUnit.Test_Cases;
with Ada_Modbus; use Ada_Modbus;
with Ada_Modbus.Scaling; use Ada_Modbus.Scaling;
with Ada_Modbus.Scaled_IO; use Ada_Modbus.Scaled_IO;

package body Test_Scaling is

   type Scaling_Test_Case is new Test_Case with null record;

   overriding function Name (T : Scaling_Test_Case) return AUnit.Message_String is
     (AUnit.Format ("Scaling & Scaled_IO Tests"));

   overriding procedure Register_Tests (T : in out Scaling_Test_Case);

   type Sample_Record is record
      Power_W   : Float;
      Temp_C    : Float;
      Energy_Wh : Float;
   end record;

   Sample_Fields : constant Field_Descriptor_Array :=
     [(Reg => 0, Kind => SF_S16, SF_Reg => 1, others => <>),
      (Reg => 2, Kind => Affine_S16, Factor => 0.1, Offset => -40.0, others => <>),
      (Reg => 3, Kind => Factor_U32, Factor => 0.5, others => <>)];

   package Sample_IO is new Ada_Modbus.Scaled_IO.Map
     (Sample_Record, Sample_Fields);

   procedure Test_Validity_And_Conversion (T : in out Test_Case'Class);
   procedure Test_Validity_And_Conversion (T : in out Test_Case'Class) is
      pragma Unreferenced (T);
   begin
      Assert (Valid_U16 (0), "U16 0 valid");
      Assert (Valid_U16 (16#7FFF#), "U16 0x7FFF valid (was wrongly rejected)");
      Assert (not Valid_U16 (16#FFFF#), "U16 0xFFFF invalid");

      Assert (Valid_S16 (0), "S16 0 valid");
      Assert (Valid_S16 (16#FFFF#), "S16 0xFFFF (-1) valid (was wrongly rejected)");
      Assert (not Valid_S16 (16#8000#), "S16 0x8000 invalid");

      Assert (To_Signed (16#FFFF#) = -1, "To_Signed(0xFFFF) = -1");
      Assert (To_Signed (16#8000#) = -32768, "To_Signed(0x8000) = -32768");
      Assert (To_SF (65534) = -2, "To_SF(-2) = -2");
      Assert (To_SF (100) = 0, "To_SF(out-of-range) clamps to 0");
      Assert (To_SF (65000) = 0, "To_SF(negative out-of-range) clamps to 0");
   end Test_Validity_And_Conversion;

   procedure Test_Scaling_Functions (T : in out Test_Case'Class);
   procedure Test_Scaling_Functions (T : in out Test_Case'Class) is
      pragma Unreferenced (T);
   begin
      Assert (abs (Apply (1234, -2) - 12.34) < 0.001, "Apply 1234 SF=-2");
      Assert (abs (Apply_Signed (65436, -1) - (-10.0)) < 0.001, "Apply_Signed -100 SF=-1");
      Assert (abs (Apply_U32 (1, 0, 0) - 65536.0) < 0.1, "Apply_U32 65536");
      Assert (abs (Scale (500, 0.1) - 50.0) < 0.001, "Scale 500 * 0.1");
      Assert (abs (Scale_Signed (65516, 0.5) - (-10.0)) < 0.001, "Scale_Signed -20 * 0.5");
      Assert (abs (Scale_U32 (0, 200, 2.5) - 500.0) < 0.01, "Scale_U32 200 * 2.5");
      Assert (abs (Affine (100, 0.1, 5.0) - 15.0) < 0.001, "Affine 100*0.1+5");
      Assert (abs (Affine_Signed (65436, 0.1, 10.0) - 0.0) < 0.001, "Affine_Signed -100*0.1+10");
   end Test_Scaling_Functions;

   procedure Test_Scaled_IO_Map (T : in out Test_Case'Class);
   procedure Test_Scaled_IO_Map (T : in out Test_Case'Class) is
      pragma Unreferenced (T);
      Regs : constant Register_Array (0 .. 4) :=
        [0 => 65286,   --  -250 W
         1 => 1,       --  SF = 1 -> -2500 W
         2 => 650,     --  650 * 0.1 - 40 = 25.0 C
         3 => 0,
         4 => 1000];   --  1000 * 0.5 = 500.0 Wh
      Data : Sample_Record;
   begin
      Assert (Sample_IO.Min_Required_Registers = 5, "Min_Required_Registers should be 5");
      Data := Sample_IO.From_Registers (Regs);
      Assert (abs (Data.Power_W - (-2500.0)) < 0.1, "Power_W should be -2500");
      Assert (abs (Data.Temp_C - 25.0) < 0.01, "Temp_C should be 25.0");
      Assert (abs (Data.Energy_Wh - 500.0) < 0.01, "Energy_Wh should be 500.0");
   end Test_Scaled_IO_Map;

   overriding procedure Register_Tests (T : in out Scaling_Test_Case) is
   begin
      Registration.Register_Routine (T, Test_Validity_And_Conversion'Access,
                                     "Validity & type conversions");
      Registration.Register_Routine (T, Test_Scaling_Functions'Access,
                                     "Scale/Apply/Affine functions");
      Registration.Register_Routine (T, Test_Scaled_IO_Map'Access,
                                     "Scaled_IO.Map decoding");
   end Register_Tests;

   function Suite return AUnit.Test_Suites.Access_Test_Suite is
      S : constant AUnit.Test_Suites.Access_Test_Suite :=
        new AUnit.Test_Suites.Test_Suite;
   begin
      S.Add_Test (new Scaling_Test_Case);
      return S;
   end Suite;

end Test_Scaling;
