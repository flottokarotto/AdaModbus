--  Library-level static state for Cortex-M TLS Modbus loopback (zero heap)
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT

with Ada_Modbus;                        use Ada_Modbus;
with Ada_Modbus.Protocol;               use Ada_Modbus.Protocol;
with Ada_Modbus.Protocol.TCP;           use Ada_Modbus.Protocol.TCP;
with Ada_Modbus.Slave_Generic;
with Ada_Modbus.Transport.TLS_Embedded; use Ada_Modbus.Transport.TLS_Embedded;
with SPARKTLS;

package Loopback_State is

   Client_Conn : TLS_Connection;
   Server_Conn : TLS_Connection;
   Trust       : aliased Trust_Store;

   Wire_Buf    : Byte_Array (0 .. 4095) := [others => 0];
   PDU_Buf     : PDU_Buffer := [others => 0];
   Req_ADU     : ADU_Buffer := [others => 0];
   Resp_ADU    : ADU_Buffer := [others => 0];

   Holding_Regs : Register_Array (0 .. 9) :=
     [0, 100, 200, 300, 400, 500, 600, 700, 800, 900];

   --  Deterministic PRNG for QEMU loopback demo ONLY (use hardware TRNG on MCU!)
   procedure Det_Rng (Buf : out SPARKTLS.Byte_Seq; OK : out Boolean);

   procedure Fixed_Time_2027
     (Year   : out Natural;
      Month  : out Positive;
      Day    : out Positive;
      Hour   : out Natural;
      Minute : out Natural;
      Second : out Natural;
      OK     : out Boolean);

   function Handle_Read_Holding
     (Start_Address : Register_Address;
      Quantity      : Register_Count;
      Values        : out Register_Array) return Status;

   function Handle_Write_Single
     (Address : Register_Address;
      Value   : Register_Value) return Status;

   package Modbus_Slave is new Ada_Modbus.Slave_Generic
     (Slave_Unit_Id          => 1,
      Read_Holding_Registers => Handle_Read_Holding,
      Write_Single_Register  => Handle_Write_Single);

end Loopback_State;
