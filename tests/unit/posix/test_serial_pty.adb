--  Test_Serial_PTY - POSIX PTY implementation (Linux/macOS)
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT

with Interfaces;
with Interfaces.C;
with Interfaces.C.Strings;
with System;

package body Test_Serial_PTY is

   use Interfaces.C;
   use type Interfaces.Unsigned_16;
   use type Interfaces.C.Strings.chars_ptr;

   O_RDWR   : constant int := 2;
   O_NOCTTY : constant int := 16#100#;
   POLLIN   : constant short := 1;

   type Poll_FD is record
      FD      : int;
      Events  : short;
      Revents : short;
   end record
     with Convention => C;

   function C_Posix_Openpt (Oflag : int) return int
     with Import, Convention => C, External_Name => "posix_openpt";

   function C_Grantpt (FD : int) return int
     with Import, Convention => C, External_Name => "grantpt";

   function C_Unlockpt (FD : int) return int
     with Import, Convention => C, External_Name => "unlockpt";

   function C_Ptsname (FD : int) return Strings.chars_ptr
     with Import, Convention => C, External_Name => "ptsname";

   function C_Read (FD : int; Buf : System.Address; Count : size_t) return long
     with Import, Convention => C, External_Name => "read";

   function C_Write (FD : int; Buf : System.Address; Count : size_t) return long
     with Import, Convention => C, External_Name => "write";

   function C_Close (FD : int) return int
     with Import, Convention => C, External_Name => "close";

   function C_Poll
     (FDs : access Poll_FD; Nfds : unsigned_long; Timeout : int) return int
     with Import, Convention => C, External_Name => "poll";

   ------------
   -- Create --
   ------------

   procedure Create
     (P          : out PTY_Pair;
      Slave_Path : out String;
      Path_Len   : out Natural;
      OK         : out Boolean)
   is
      FD   : int;
      Name : Strings.chars_ptr;
   begin
      P.Master_FD := -1;
      Slave_Path := [others => ' '];
      Path_Len := 0;
      OK := False;

      FD := C_Posix_Openpt (O_RDWR + O_NOCTTY);
      if FD < 0 then
         return;
      end if;

      if C_Grantpt (FD) /= 0 or else C_Unlockpt (FD) /= 0 then
         declare
            Ignored : constant int := C_Close (FD);
            pragma Unreferenced (Ignored);
         begin
            return;
         end;
      end if;

      Name := C_Ptsname (FD);
      if Name = Strings.Null_Ptr then
         declare
            Ignored : constant int := C_Close (FD);
            pragma Unreferenced (Ignored);
         begin
            return;
         end;
      end if;

      declare
         S : constant String := Strings.Value (Name);
      begin
         if S'Length > Slave_Path'Length then
            declare
               Ignored : constant int := C_Close (FD);
               pragma Unreferenced (Ignored);
            begin
               return;
            end;
         end if;

         Slave_Path (Slave_Path'First .. Slave_Path'First + S'Length - 1) := S;
         Path_Len := S'Length;
         P.Master_FD := Integer (FD);
         OK := True;
      end;
   end Create;

   ------------------
   -- Write_Master --
   ------------------

   procedure Write_Master
     (P       : PTY_Pair;
      Data    : Byte_Array;
      Written : out Natural)
   is
      Total : Natural := 0;
      N     : long;
   begin
      Written := 0;
      if P.Master_FD < 0 or else Data'Length = 0 then
         return;
      end if;

      while Total < Data'Length loop
         declare
            Rem_Len : constant Natural := Data'Length - Total;
            Chunk   : Byte_Array (0 .. Rem_Len - 1);
         begin
            for I in 0 .. Rem_Len - 1 loop
               Chunk (I) := Data (Data'First + Total + I);
            end loop;
            N := C_Write (int (P.Master_FD), Chunk'Address, size_t (Rem_Len));
            exit when N <= 0;
            Total := Total + Natural (N);
         end;
      end loop;

      Written := Total;
   end Write_Master;

   -----------------
   -- Read_Master --
   -----------------

   procedure Read_Master
     (P          : PTY_Pair;
      Buf        : out Byte_Array;
      Got        : out Natural;
      Timeout_Ms : Natural := 500)
   is
      Total : Natural := 0;
      PFD   : aliased Poll_FD :=
        (FD => int (P.Master_FD), Events => POLLIN, Revents => 0);
      PR    : int;
      N     : long;
   begin
      Buf := [others => 0];
      Got := 0;
      if P.Master_FD < 0 or else Buf'Length = 0 then
         return;
      end if;

      while Total < Buf'Length loop
         PFD.Revents := 0;
         PR := C_Poll (PFD'Access, 1, int (Timeout_Ms));
         exit when PR <= 0
           or else (Interfaces.Unsigned_16 (PFD.Revents)
                    and Interfaces.Unsigned_16 (POLLIN)) = 0;

         declare
            Rem_Len : constant Natural := Buf'Length - Total;
            Chunk   : Byte_Array (0 .. Rem_Len - 1);
         begin
            N := C_Read (int (P.Master_FD), Chunk'Address, size_t (Rem_Len));
            exit when N <= 0;
            for I in 0 .. Natural (N) - 1 loop
               Buf (Buf'First + Total + I) := Chunk (I);
            end loop;
            Total := Total + Natural (N);
         end;
      end loop;

      Got := Total;
   end Read_Master;

   -----------
   -- Close --
   -----------

   procedure Close (P : in out PTY_Pair) is
   begin
      if P.Master_FD >= 0 then
         declare
            Ignored : constant int := C_Close (int (P.Master_FD));
            pragma Unreferenced (Ignored);
         begin
            P.Master_FD := -1;
         end;
      end if;
   end Close;

end Test_Serial_PTY;
