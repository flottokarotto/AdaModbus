--  Test_Serial_PTY - Windows stub implementation (PTY unavailable)
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT

package body Test_Serial_PTY is

   procedure Create
     (P          : out PTY_Pair;
      Slave_Path : out String;
      Path_Len   : out Natural;
      OK         : out Boolean)
   is
   begin
      P.Master_FD := -1;
      Slave_Path := [others => ' '];
      Path_Len := 0;
      OK := False;
   end Create;

   procedure Write_Master
     (P       : PTY_Pair;
      Data    : Byte_Array;
      Written : out Natural)
   is
      pragma Unreferenced (P, Data);
   begin
      Written := 0;
   end Write_Master;

   procedure Read_Master
     (P          : PTY_Pair;
      Buf        : out Byte_Array;
      Got        : out Natural;
      Timeout_Ms : Natural := 500)
   is
      pragma Unreferenced (P, Timeout_Ms);
   begin
      Buf := [others => 0];
      Got := 0;
   end Read_Master;

   procedure Close (P : in out PTY_Pair) is
   begin
      P.Master_FD := -1;
   end Close;

end Test_Serial_PTY;
