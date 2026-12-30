--  Spark_Slave_Generic_Proof - SPARK instantiation of Ada_Modbus.Slave_Generic
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT

with Interfaces;
with Ada_Modbus; use Ada_Modbus;
with Ada_Modbus.Slave_Generic;

package Spark_Slave_Generic_Proof
  with SPARK_Mode => On
is

   package Default_Slave is new Ada_Modbus.Slave_Generic (Slave_Unit_Id => 1);

   function Cb_Read_Coils
     (Start_Address : Coil_Address;
      Quantity      : Coil_Count;
      Values        : out Coil_Array) return Status
     with Side_Effects, Global => null;

   function Cb_Read_Discrete_Inputs
     (Start_Address : Coil_Address;
      Quantity      : Coil_Count;
      Values        : out Coil_Array) return Status
     with Side_Effects, Global => null;

   function Cb_Read_Holding_Registers
     (Start_Address : Register_Address;
      Quantity      : Register_Count;
      Values        : out Register_Array) return Status
     with Side_Effects, Global => null;

   function Cb_Read_Input_Registers
     (Start_Address : Register_Address;
      Quantity      : Register_Count;
      Values        : out Register_Array) return Status
     with Side_Effects, Global => null;

   function Cb_Write_Single_Coil
     (Address : Coil_Address;
      Value   : Coil_Value) return Status
     with Global => null;

   function Cb_Write_Single_Register
     (Address : Register_Address;
      Value   : Register_Value) return Status
     with Global => null;

   function Cb_Write_Multiple_Coils
     (Start_Address : Coil_Address;
      Values        : Coil_Array) return Status
     with Global => null;

   function Cb_Write_Multiple_Registers
     (Start_Address : Register_Address;
      Values        : Register_Array) return Status
     with Global => null;

   function Cb_Read_Exception_Status
     (Exception_Status : out Byte) return Status
     with Side_Effects, Global => null;

   function Cb_Diagnostics
     (Sub_Function : Interfaces.Unsigned_16;
      Data_In      : Interfaces.Unsigned_16;
      Data_Out     : out Interfaces.Unsigned_16) return Status
     with Side_Effects, Global => null;

   function Cb_Report_Server_Id
     (Server_Id     : out Byte;
      Run_Indicator : out Boolean;
      Add_Data      : out Byte_Array;
      Add_Data_Len  : out Natural) return Status
     with Side_Effects, Global => null,
          Post => Add_Data_Len = 0;

   function Cb_Mask_Write_Register
     (Address  : Register_Address;
      And_Mask : Register_Value;
      Or_Mask  : Register_Value) return Status
     with Global => null;

   function Cb_Read_Write_Registers
     (Read_Start    : Register_Address;
      Read_Quantity : Register_Count;
      Read_Values   : out Register_Array;
      Write_Start   : Register_Address;
      Write_Values  : Register_Array) return Status
     with Side_Effects, Global => null;

   package Full_Slave is new Ada_Modbus.Slave_Generic
     (Slave_Unit_Id            => 1,
      Read_Coils               => Cb_Read_Coils,
      Read_Discrete_Inputs     => Cb_Read_Discrete_Inputs,
      Read_Holding_Registers   => Cb_Read_Holding_Registers,
      Read_Input_Registers     => Cb_Read_Input_Registers,
      Write_Single_Coil        => Cb_Write_Single_Coil,
      Write_Single_Register    => Cb_Write_Single_Register,
      Write_Multiple_Coils     => Cb_Write_Multiple_Coils,
      Write_Multiple_Registers => Cb_Write_Multiple_Registers,
      Read_Exception_Status    => Cb_Read_Exception_Status,
      Diagnostics              => Cb_Diagnostics,
      Report_Server_Id         => Cb_Report_Server_Id,
      Mask_Write_Register      => Cb_Mask_Write_Register,
      Read_Write_Registers     => Cb_Read_Write_Registers);

end Spark_Slave_Generic_Proof;
