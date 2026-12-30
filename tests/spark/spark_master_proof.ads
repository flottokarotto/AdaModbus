--  Spark_Master_Proof - SPARK instantiation of Ada_Modbus.Master
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT

with Interfaces;
with Ada_Modbus; use Ada_Modbus;
with Ada_Modbus.Master;

package Spark_Master_Proof
  with SPARK_Mode => On
is

   type Mock_Transport is record
      Counter : Natural := 0;
   end record;

   function Mock_Send
     (Ctx  : in out Mock_Transport;
      Data : Byte_Array) return Natural
     with Side_Effects, Global => null;

   function Mock_Receive
     (Ctx        : in out Mock_Transport;
      Buffer     : out Byte_Array;
      Max_Length : Natural;
      Timeout_Ms : Natural) return Natural
     with Side_Effects, Global => null;

   function Mock_Get_Tick_Ms return Interfaces.Unsigned_32
     with Side_Effects, Global => null;

   package Master_Inst is new Ada_Modbus.Master
     (Transport_Context => Mock_Transport,
      Send              => Mock_Send,
      Receive           => Mock_Receive,
      Get_Tick_Ms       => Mock_Get_Tick_Ms);

end Spark_Master_Proof;
