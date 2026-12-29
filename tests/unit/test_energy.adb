--  Test_Energy - Go_E, SG_Ready, Grid_Control, Kostal, KSEM unit tests
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT

with AUnit.Assertions; use AUnit.Assertions;
with AUnit.Test_Cases; use AUnit.Test_Cases;
with Interfaces; use Interfaces;
with Ada_Modbus; use Ada_Modbus;
with Ada_Modbus.Protocol; use Ada_Modbus.Protocol;
with Ada_Modbus.Energy.Go_E;
with Ada_Modbus.Energy.SG_Ready;
with Ada_Modbus.Energy.Grid_Control;
with Ada_Modbus.Energy.Kostal;
with Ada_Modbus.Energy.KSEM;

package body Test_Energy is

   type Energy_Test_Case is new Test_Case with null record;

   overriding function Name (T : Energy_Test_Case) return AUnit.Message_String is
     (AUnit.Format ("Energy Modules Tests"));

   overriding procedure Register_Tests (T : in out Energy_Test_Case);

   package SG0 is new Ada_Modbus.Energy.SG_Ready
     (State_Register => 100, Zero_Based => True);
   package SG1 is new Ada_Modbus.Energy.SG_Ready
     (State_Register => 200, Zero_Based => False);
   package GC is new Ada_Modbus.Energy.Grid_Control
     (Power_Limit_Register   => 300,
      Power_Reading_Register => 301,
      Power_Scale            => 10);

   procedure Test_Go_E (T : in out Test_Case'Class);
   procedure Test_Go_E (T : in out Test_Case'Class) is
      pragma Unreferenced (T);
      use Ada_Modbus.Energy.Go_E;
      use type Ada_Modbus.Energy.Power_Percent;
      Buf   : PDU_Buffer := [others => 0];
      Len   : Natural;
      St    : Car_State;
      Pwr   : Power_Data;
      Res   : Status;
   begin
      --  All 6 write encoders must use FC 16 (Length = 8)
      Encode_Set_Ampere_Request (16, Buf, Len);
      Assert (Len = 8 and then Buf (0) = 16#10# and then Buf (7) = 16,
              "Go_E Set_Ampere uses FC16");

      Encode_Set_Force_State_Request (Force_On, Buf, Len);
      Assert (Len = 8 and then Buf (0) = 16#10# and then Buf (7) = 2,
              "Go_E Set_Force_State uses FC16");

      Encode_Set_Allow_Request (True, Buf, Len);
      Assert (Len = 8 and then Buf (0) = 16#10# and then Buf (7) = 1,
              "Go_E Set_Allow uses FC16");

      Encode_Set_Cable_Lock_Request (Lock_While_Car, Buf, Len);
      Assert (Len = 8 and then Buf (0) = 16#10# and then Buf (7) = 0,
              "Go_E Lock_While_Car = 0");
      Encode_Set_Cable_Lock_Request (Auto_Unlock_After_Charge, Buf, Len);
      Assert (Buf (7) = 1, "Go_E Auto_Unlock_After_Charge = 1");
      Encode_Set_Cable_Lock_Request (Lock_Always, Buf, Len);
      Assert (Buf (7) = 2, "Go_E Lock_Always = 2");

      Encode_Set_Phase_Mode_Request (Three_Phase, Buf, Len);
      Assert (Len = 8 and then Buf (0) = 16#10# and then Buf (7) = 2,
              "Go_E Set_Phase_Mode uses FC16");

      Encode_Set_LED_Brightness_Request (128, Buf, Len);
      Assert (Len = 8 and then Buf (0) = 16#10# and then Buf (7) = 128,
              "Go_E Set_LED_Brightness uses FC16");

      --  Short / zero-length responses must be rejected
      Buf := [others => 0];
      Buf (0) := 16#04#;
      Buf (1) := 0;
      Decode_Car_State_Response (Buf, 2, St, Res);
      Assert (Res = Frame_Error, "Go_E zero-length car state -> Frame_Error");

      Buf (1) := 4;
      Decode_Power_Response (Buf, 6, Pwr, Res);
      Assert (Res = Invalid_Response, "Go_E short power -> Invalid_Response");

      --  Overflow-safe Unsigned_32/Unsigned_64 helpers
      Assert (To_Watts (1_100_000) = 11_000, "Go_E To_Watts");
      Assert (To_Watts_Phase (30_000_000) = 3_000_000_000, "Go_E To_Watts_Phase no overflow");
      Assert (To_Wh (30_000_000) = 3_000_000_000, "Go_E To_Wh no overflow");
      Assert (Session_To_Wh (360_000) = 1_000, "Go_E Session_To_Wh");
   end Test_Go_E;

   procedure Test_SG_Ready (T : in out Test_Case'Class);
   procedure Test_SG_Ready (T : in out Test_Case'Class) is
      pragma Unreferenced (T);
      use type SG0.Operating_State;
      use type SG1.Operating_State;
      Buf : PDU_Buffer := [others => 0];
      Len : Natural;
      St0 : SG0.Operating_State;
      St1 : SG1.Operating_State;
      Res : Status;
   begin
      SG0.Encode_Set_State_Request (SG0.Blocked, Buf, Len);
      Assert (Len = 5 and then Buf (4) = 0, "SG0 Blocked = 0");
      SG1.Encode_Set_State_Request (SG1.Forced, Buf, Len);
      Assert (Len = 5 and then Buf (4) = 4, "SG1 Forced = 4");

      Buf := [0 => 16#03#, 1 => 2, 2 => 0, 3 => 2, others => 0];
      SG0.Decode_Get_State_Response (Buf, 4, St0, Res);
      Assert (Res = Success and then St0 = SG0.Recommended, "SG0 decode 2 -> Recommended");
      SG1.Decode_Get_State_Response (Buf, 4, St1, Res);
      Assert (Res = Success and then St1 = SG1.Normal, "SG1 decode 2 -> Normal");

      Buf := [0 => 16#03#, 1 => 0, others => 0];
      SG0.Decode_Get_State_Response (Buf, 2, St0, Res);
      Assert (Res = Frame_Error, "SG0 zero-length response -> Frame_Error");
   end Test_SG_Ready;

   procedure Test_Grid_Control (T : in out Test_Case'Class);
   procedure Test_Grid_Control (T : in out Test_Case'Class) is
      pragma Unreferenced (T);
      use type Ada_Modbus.Energy.Power_Percent;
      Buf   : PDU_Buffer := [others => 0];
      Len   : Natural;
      Limit : Ada_Modbus.Energy.Power_Percent;
      Watts : Natural;
      Res   : Status;
   begin
      GC.Encode_Set_Limit_Request (60, Buf, Len);
      Assert (Len = 5 and then Buf (0) = 16#06# and then Buf (4) = 60,
              "Grid_Control Set_Limit 60");
      GC.Encode_Release_Limit_Request (Buf, Len);
      Assert (Len = 5 and then Buf (4) = 100, "Grid_Control Release = 100");

      --  Valid limit
      Buf := [0 => 16#03#, 1 => 2, 2 => 0, 3 => 45, others => 0];
      GC.Decode_Get_Limit_Response (Buf, 4, Limit, Res);
      Assert (Res = Success and then Limit = 45, "Grid_Control decode limit 45");

      --  Limit > 100 must return Invalid_Response
      Buf (3) := 101;
      GC.Decode_Get_Limit_Response (Buf, 4, Limit, Res);
      Assert (Res = Invalid_Response, "Grid_Control limit 101 -> Invalid_Response");

      --  Power scaling divides by Power_Scale (1234 in 0.1W units -> 123 W)
      Buf (2) := Byte (1234 / 256);
      Buf (3) := Byte (1234 mod 256);
      GC.Decode_Get_Power_Response (Buf, 4, Watts, Res);
      Assert (Res = Success and then Watts = 123, "Grid_Control 1234 / 10 = 123 W");

      --  Zero-length response
      Buf := [0 => 16#03#, 1 => 0, others => 0];
      GC.Decode_Get_Power_Response (Buf, 2, Watts, Res);
      Assert (Res = Frame_Error, "Grid_Control zero-length power -> Frame_Error");
   end Test_Grid_Control;

   procedure Test_Kostal_And_KSEM (T : in out Test_Case'Class);
   procedure Test_Kostal_And_KSEM (T : in out Test_Case'Class) is
      pragma Unreferenced (T);
   begin
      Assert (Ada_Modbus.Energy.Kostal.Default_Port = 1502, "Kostal port 1502");
      Assert (Ada_Modbus.Energy.Kostal.Is_Supported_Model (103), "Kostal supports 103");
      Assert (Ada_Modbus.Energy.Kostal.Is_Supported_Model (124), "Kostal supports 124");
      Assert (not Ada_Modbus.Energy.Kostal.Is_Supported_Model (203), "Kostal excludes 203");

      Assert (Ada_Modbus.Energy.KSEM.Default_Port = 502, "KSEM port 502");
      Assert (Ada_Modbus.Energy.KSEM.Is_Supported_Model (203), "KSEM supports 203");
      Assert (not Ada_Modbus.Energy.KSEM.Is_Supported_Model (103), "KSEM excludes 103");
   end Test_Kostal_And_KSEM;

   overriding procedure Register_Tests (T : in out Energy_Test_Case) is
   begin
      Registration.Register_Routine (T, Test_Go_E'Access, "Go_E FC16, enums, helpers");
      Registration.Register_Routine (T, Test_SG_Ready'Access, "SG_Ready 0/1-based");
      Registration.Register_Routine (T, Test_Grid_Control'Access, "Grid_Control scaling & bounds");
      Registration.Register_Routine (T, Test_Kostal_And_KSEM'Access, "Kostal & KSEM profiles");
   end Register_Tests;

   function Suite return AUnit.Test_Suites.Access_Test_Suite is
      S : constant AUnit.Test_Suites.Access_Test_Suite :=
        new AUnit.Test_Suites.Test_Suite;
   begin
      S.Add_Test (new Energy_Test_Case);
      return S;
   end Suite;

end Test_Energy;
