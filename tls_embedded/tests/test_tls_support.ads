--  Library-level callbacks, trust store, and Modbus slave for Test_TLS_Embedded
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT

with Ada_Modbus;                        use Ada_Modbus;
with Ada_Modbus.Slave_Generic;
with Ada_Modbus.Transport.TLS_Embedded; use Ada_Modbus.Transport.TLS_Embedded;
with SPARKTLS;

package Test_TLS_Support is

   procedure Test_RNG (Buf : out SPARKTLS.Byte_Seq; OK : out Boolean);

   procedure Fixed_Time_2027
     (Year   : out Natural;
      Month  : out Positive;
      Day    : out Positive;
      Hour   : out Natural;
      Minute : out Natural;
      Second : out Natural;
      OK     : out Boolean);

   Trust : aliased Trust_Store;

   Holding_Regs : Register_Array (0 .. 15) :=
     [0, 100, 200, 300, 400, 500, 600, 700, 800, 900, 0, 0, 0, 0, 0, 0];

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

end Test_TLS_Support;
