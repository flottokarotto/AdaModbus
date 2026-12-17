--  Implementation of Test_TLS_Support
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT

with Interfaces; use Interfaces;

package body Test_TLS_Support is

   Rng_Counter : Unsigned_32 := 16#2468_ACE1#;

   procedure Test_RNG (Buf : out SPARKTLS.Byte_Seq; OK : out Boolean) is
      X : Unsigned_32 := Rng_Counter;
   begin
      for I in Buf'Range loop
         X := X xor Shift_Left (X, 13);
         X := X xor Shift_Right (X, 17);
         X := X xor Shift_Left (X, 5);
         Buf (I) := SPARKTLS.Byte (X and 16#FF#);
      end loop;
      Rng_Counter := X + 1;
      OK := True;
   end Test_RNG;

   procedure Fixed_Time_2027
     (Year   : out Natural;
      Month  : out Positive;
      Day    : out Positive;
      Hour   : out Natural;
      Minute : out Natural;
      Second : out Natural;
      OK     : out Boolean)
   is
   begin
      Year   := 2027;
      Month  := 6;
      Day    := 15;
      Hour   := 12;
      Minute := 0;
      Second := 0;
      OK     := True;
   end Fixed_Time_2027;

   function Handle_Read_Holding
     (Start_Address : Register_Address;
      Quantity      : Register_Count;
      Values        : out Register_Array) return Status
   is
      Start : constant Natural := Natural (Start_Address);
      Qty   : constant Natural := Natural (Quantity);
   begin
      Values := [others => 0];
      if Start + Qty > Holding_Regs'Length then
         return Exception_Illegal_Address;
      end if;
      for I in 0 .. Qty - 1 loop
         Values (Values'First + I) := Holding_Regs (Start + I);
      end loop;
      return Success;
   end Handle_Read_Holding;

   function Handle_Write_Single
     (Address : Register_Address;
      Value   : Register_Value) return Status
   is
      Idx : constant Natural := Natural (Address);
   begin
      if Idx >= Holding_Regs'Length then
         return Exception_Illegal_Address;
      end if;
      Holding_Regs (Idx) := Value;
      return Success;
   end Handle_Write_Single;

end Test_TLS_Support;
