--  Test_Serial - Serial transport unit tests implementation
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT

with AUnit.Assertions; use AUnit.Assertions;
with AUnit.Test_Cases; use AUnit.Test_Cases;
with Ada_Modbus; use Ada_Modbus;
with Ada_Modbus.Transport.Serial; use Ada_Modbus.Transport.Serial;
with Test_Serial_PTY;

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

   procedure Test_PTY_Roundtrip (T : in out Test_Case'Class);
   procedure Test_PTY_Roundtrip (T : in out Test_Case'Class) is
      pragma Unreferenced (T);
      PTY       : Test_Serial_PTY.PTY_Pair;
      Path      : String (1 .. 128);
      Path_Len  : Natural;
      OK        : Boolean;
      Conn      : Serial_Connection;
      Res       : Status;
      Tx_Data   : constant Byte_Array (0 .. 7) :=
        [16#01#, 16#03#, 16#00#, 16#00#, 16#00#, 16#02#, 16#C4#, 16#0B#];
      Rx_Master : Byte_Array (0 .. 7);
      Got       : Natural;
      Written   : Natural;
      Rx_Slave  : Byte_Array (0 .. 7) := [others => 0];
      Total     : Natural := 0;
      Chunk     : Byte_Array (0 .. 7);
      Garbage   : constant Byte_Array (0 .. 3) := [16#AA#, 16#BB#, 16#CC#, 16#DD#];
      RS485     : constant RS485_Config := (Enabled => True, others => <>);
   begin
      Test_Serial_PTY.Create (PTY, Path, Path_Len, OK);
      if not OK then
         --  Windows stub or PTY unavailable; skip gracefully
         return;
      end if;

      Open (Conn, Path (1 .. Path_Len), Default_Config, Res);
      Assert (Res = Success, "Serial Open on PTY slave failed: " & Last_Error (Conn));
      Assert (State (Conn) = Open, "Serial State should be Open");

      --  Send from Serial -> read from PTY master (with tcdrain via Flush_Output)
      Written := Send (Conn, Tx_Data);
      Assert (Written = Tx_Data'Length, "Serial.Send should write all 8 bytes");
      Flush_Output (Conn);
      Test_Serial_PTY.Read_Master (PTY, Rx_Master, Got, 500);
      Assert (Got = Tx_Data'Length and then Rx_Master = Tx_Data,
              "PTY master should receive exact bytes sent by Serial");

      --  Write fragmented from PTY master -> receive on Serial
      Test_Serial_PTY.Write_Master (PTY, Tx_Data (0 .. 3), Written);
      Assert (Written = 4, "PTY master first write should send 4 bytes");
      delay 0.02;
      Test_Serial_PTY.Write_Master (PTY, Tx_Data (4 .. 7), Written);
      Assert (Written = 4, "PTY master second write should send 4 bytes");

      for Attempt in 1 .. 10 loop
         exit when Total = Rx_Slave'Length;
         Got := Receive (Conn, Chunk, Rx_Slave'Length - Total, 100);
         for I in 0 .. Got - 1 loop
            Rx_Slave (Total + I) := Chunk (I);
         end loop;
         Total := Total + Got;
      end loop;
      Assert (Total = Tx_Data'Length and then Rx_Slave = Tx_Data,
              "Serial.Receive should reassemble fragmented PTY bytes");

      --  Flush_Input discards pending garbage bytes
      Test_Serial_PTY.Write_Master (PTY, Garbage, Written);
      delay 0.02;
      Flush_Input (Conn);
      Got := Receive (Conn, Chunk, Chunk'Length, 50);
      Assert (Got = 0, "Flush_Input should discard pending bytes");

      --  Configure_RS485 on PTY should fail cleanly (TIOCSRS485 unsupported)
      Configure_RS485 (Conn, RS485, Res);
      Assert (Res = Frame_Error, "Configure_RS485 on PTY should return Frame_Error");

      Close (Conn);
      Assert (State (Conn) = Closed, "State should be Closed after Close");
      Test_Serial_PTY.Close (PTY);
   end Test_PTY_Roundtrip;

   overriding procedure Register_Tests (T : in Out Serial_Test_Case) is
   begin
      Registration.Register_Routine (T, Test_RTU_Timings'Access, "RTU timing calculations");
      Registration.Register_Routine (T, Test_Open_Nonexistent'Access, "Open nonexistent port");
      Registration.Register_Routine (T, Test_Closed_Port_Operations'Access, "Closed port operations");
      Registration.Register_Routine (T, Test_PTY_Roundtrip'Access, "Linux PTY roundtrip & RS485 error");
   end Register_Tests;

   function Suite return AUnit.Test_Suites.Access_Test_Suite is
      S : constant AUnit.Test_Suites.Access_Test_Suite := new AUnit.Test_Suites.Test_Suite;
   begin
      S.Add_Test (new Serial_Test_Case);
      return S;
   end Suite;

end Test_Serial;
