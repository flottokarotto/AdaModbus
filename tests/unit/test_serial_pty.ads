--  Test_Serial_PTY - Cross-platform PTY helper for serial unit tests
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT

with Ada_Modbus; use Ada_Modbus;

package Test_Serial_PTY is

   type PTY_Pair is limited private;

   procedure Create
     (P          : out PTY_Pair;
      Slave_Path : out String;
      Path_Len   : out Natural;
      OK         : out Boolean);

   procedure Write_Master
     (P       : PTY_Pair;
      Data    : Byte_Array;
      Written : out Natural);

   procedure Read_Master
     (P          : PTY_Pair;
      Buf        : out Byte_Array;
      Got        : out Natural;
      Timeout_Ms : Natural := 500);

   procedure Close (P : in out PTY_Pair);

private

   type PTY_Pair is limited record
      Master_FD : Integer := -1;
   end record;

end Test_Serial_PTY;
