--  Test_Runner - Main test runner for AdaModbus
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT

with AUnit; use AUnit;
with AUnit.Run;
with AUnit.Reporter.Text;
with AUnit.Test_Suites; use AUnit.Test_Suites;
with Ada.Command_Line;

with Test_CRC;
with Test_LRC;
with Test_PDU;
with Test_Utilities;
with Test_RTU;
with Test_ASCII;
with Test_TCP;
with Test_Slave;
with Test_Master;
with Test_Async;
with Test_SunSpec;
with Test_Delta_Charger;
with Test_Gateway;
with Test_Record_IO;
with Test_Scaling;
with Test_Slave_Generic;
with Test_Energy;
with Test_Serial;

procedure Test_Runner is

   function Suite return Access_Test_Suite;

   function Suite return Access_Test_Suite is
      S : constant Access_Test_Suite := new Test_Suite;
   begin
      --  Core tests
      S.Add_Test (Test_CRC.Suite);
      S.Add_Test (Test_LRC.Suite);
      S.Add_Test (Test_Utilities.Suite);

      --  Protocol tests
      S.Add_Test (Test_PDU.Suite);
      S.Add_Test (Test_RTU.Suite);
      S.Add_Test (Test_ASCII.Suite);
      S.Add_Test (Test_TCP.Suite);

      --  Integration tests with mocks
      S.Add_Test (Test_Slave.Suite);
      S.Add_Test (Test_Master.Suite);

      --  Async API tests
      S.Add_Test (Test_Async.Suite);

      --  Energy management tests
      S.Add_Test (Test_SunSpec.Suite);
      S.Add_Test (Test_Delta_Charger.Suite);

      --  Gateway tests
      S.Add_Test (Test_Gateway.Suite);

      --  Record_IO tests
      S.Add_Test (Test_Record_IO.Suite);

      --  Scaling & Scaled_IO tests
      S.Add_Test (Test_Scaling.Suite);

      --  Slave_Generic tests
      S.Add_Test (Test_Slave_Generic.Suite);

      --  Energy modules tests
      S.Add_Test (Test_Energy.Suite);

      --  Serial transport tests
      S.Add_Test (Test_Serial.Suite);

      return S;
   end Suite;

   function Run is new AUnit.Run.Test_Runner_With_Status (Suite);

   Reporter : AUnit.Reporter.Text.Text_Reporter;
   Result   : AUnit.Status;
begin
   Result := Run (Reporter);
   if Result /= AUnit.Success then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Test_Runner;
