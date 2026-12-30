--  Test_Serial - Serial transport unit tests implementation
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT

with AUnit.Assertions; use AUnit.Assertions;
with AUnit.Test_Cases; use AUnit.Test_Cases;
with Ada_Modbus; use Ada_Modbus;
with Ada_Modbus.Transport.Serial; use Ada_Modbus.Transport.Serial;

package body Test_Serial is

   type Serial_Test_Case is new Test_Case with null record;

   overriding function Name (T : Serial_Test_Case) return AUnit.Message_String is
     (AUnit.Format ("Serial Transport Tests"));

   overriding procedure Register_Tests (T : in Out Serial_Test_Case);

   procedure Test_RTU_Timings (T : in Out Test_Case'Class);
   procedure Test_RTU_Timings (T : in Out Test_Case'Class) is
      pragma Unreferenced (T);
   begin
      Assert (Get_Inter_Char_Timeout_Us (B9600) = 1718,
              "9600 baud 1.5 char time should be 1718 us");
      Assert (Get_Inter_Frame_Delay_Us (B9600) = 4010,
              "9600 baud 3.5 char time should be 4010 us");
      Assert (Get_Inter_Char_Timeout_Us (B19200) = 859,
              "19200 baud 1.5 char time should be 859 us");
      Assert (Get_Inter_Frame_Delay_Us (B19200) = 2005,
              "19200 baud 3.5 char time should be 2005 us");
      Assert (Get_Inter_Char_Timeout_Us (B38400) = 750,
              ">19200 baud 1.5 char time fixed at 750 us");
      Assert (Get_Inter_Frame_Delay_Us (B115200) = 1750,
              ">19200 baud 3.5 char time fixed at 1750 us");
   end Test_RTU_Timings;

   procedure Test_Open_Nonexistent (T : in Out Test_Case'Class);
   procedure Test_Open_Nonexistent (T : in Out Test_Case'Class) is
      pragma Unreferenced (T);
      Conn : Serial_Connection;
      Res  : Status;
   begin
      Open (Conn, "/dev/adamodbus_nonexistent_tty_xyz", Default_Config, Res);
      Assert (Res = Frame_Error, "Open nonexistent port should fail with Frame_Error");
      Assert (State (Conn) = Error, "State should be Error after failed Open");
      Assert (Last_Error (Conn)'Length > 0, "Last_Error should be populated");
      Close (Conn);
      Assert (State (Conn) = Closed, "State should be Closed after Close");
   end Test_Open_Nonexistent;

   procedure Test_Closed_Port_Operations (T : in Out Test_Case'Class);
   procedure Test_Closed_Port_Operations (T : in Out Test_Case'Class) is
      pragma Unreferenced (T);
      Conn : Serial_Connection;
      Res  : Status;
      Cfg  : constant RS485_Config := (Enabled => True, others => <>);
   begin
      Flush_Output (Conn);
      Flush_Input (Conn);
      Configure_RS485 (Conn, Cfg, Res);
      Assert (Res = Frame_Error, "Configure_RS485 on closed port should return Frame_Error");
      Assert (State (Conn) = Error, "State should be Error");
      Close (Conn);
   end Test_Closed_Port_Operations;

   overriding procedure Register_Tests (T : in Out Serial_Test_Case) is
   begin
      Registration.Register_Routine (T, Test_RTU_Timings'Access, "RTU timing calculations");
      Registration.Register_Routine (T, Test_Open_Nonexistent'Access, "Open nonexistent port");
      Registration.Register_Routine (T, Test_Closed_Port_Operations'Access, "Closed port operations");
   end Register_Tests;

   function Suite return AUnit.Test_Suites.Access_Test_Suite is
      S : constant AUnit.Test_Suites.Access_Test_Suite := new AUnit.Test_Suites.Test_Suite;
   begin
      S.Add_Test (new Serial_Test_Case);
      return S;
   end Suite;

end Test_Serial;
