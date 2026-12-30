--  Spark_Master_Proof - Implementation
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT

package body Spark_Master_Proof
  with SPARK_Mode => On
is

   function Mock_Send
     (Ctx  : in out Mock_Transport;
      Data : Byte_Array) return Natural
   is
   begin
      if Ctx.Counter < Natural'Last then
         Ctx.Counter := Ctx.Counter + 1;
      end if;
      if Data'First > Data'Last then
         return 0;
      elsif Data'Last - Data'First >= Natural'Last then
         return Natural'Last;
      else
         return Data'Last - Data'First + 1;
      end if;
   end Mock_Send;

   function Mock_Receive
     (Ctx        : in out Mock_Transport;
      Buffer     : out Byte_Array;
      Max_Length : Natural;
      Timeout_Ms : Natural) return Natural
   is
      pragma Unreferenced (Max_Length, Timeout_Ms);
   begin
      if Ctx.Counter < Natural'Last then
         Ctx.Counter := Ctx.Counter + 1;
      end if;
      Buffer := [others => 0];
      return 0;
   end Mock_Receive;

   function Mock_Get_Tick_Ms return Interfaces.Unsigned_32 is
   begin
      return 0;
   end Mock_Get_Tick_Ms;

end Spark_Master_Proof;
