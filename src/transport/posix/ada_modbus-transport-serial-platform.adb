--  Ada_Modbus.Transport.Serial.Platform - POSIX implementation
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT

with Interfaces;
with Interfaces.C;
with System;
pragma Warnings (Off, "*internal GNAT unit*");
pragma Warnings (Off, "*non-portable and version-dependent*");
with System.OS_Constants;
pragma Warnings (On, "*non-portable and version-dependent*");
pragma Warnings (On, "*internal GNAT unit*");

package body Ada_Modbus.Transport.Serial.Platform is

   use type Interfaces.C.int;
   use type Interfaces.Unsigned_32;

   --  Check whether target triple contains "linux"
   function Is_Linux return Boolean is
      Target : constant String := System.OS_Constants.Target_Name;
      Needle : constant String := "linux";
   begin
      if Target'Length < Needle'Length then
         return False;
      end if;

      for I in Target'First .. Target'Last - Needle'Length + 1 loop
         if Target (I .. I + Needle'Length - 1) = Needle then
            return True;
         end if;
      end loop;
      return False;
   end Is_Linux;

   function C_Tcdrain (FD : Interfaces.C.int) return Interfaces.C.int
     with Import, Convention => C, External_Name => "tcdrain";

   function C_Ioctl
     (FD      : Interfaces.C.int;
      Request : Interfaces.C.unsigned_long;
      Arg     : System.Address) return Interfaces.C.int
     with Import, Convention => C, External_Name => "ioctl";

   --  Linux <linux/serial.h> struct serial_rs485 layout (8 x u32 = 32 bytes)
   type Padding_Array is array (0 .. 4) of Interfaces.Unsigned_32;

   type Serial_RS485_Struct is record
      Flags                 : Interfaces.Unsigned_32 := 0;
      Delay_RTS_Before_Send : Interfaces.Unsigned_32 := 0;
      Delay_RTS_After_Send  : Interfaces.Unsigned_32 := 0;
      Padding               : Padding_Array := [others => 0];
   end record
     with Convention => C;

   --  Linux asm-generic/ioctls.h & linux/serial.h constants
   TIOCSRS485               : constant Interfaces.C.unsigned_long := 16#542F#;
   SER_RS485_ENABLED        : constant Interfaces.Unsigned_32 := 16#0001#;
   SER_RS485_RTS_ON_SEND    : constant Interfaces.Unsigned_32 := 16#0002#;
   SER_RS485_RTS_AFTER_SEND : constant Interfaces.Unsigned_32 := 16#0004#;
   SER_RS485_RX_DURING_TX   : constant Interfaces.Unsigned_32 := 16#0010#;
   SER_RS485_TERMINATE_BUS  : constant Interfaces.Unsigned_32 := 16#0020#;

   ------------------
   -- Drain_Output --
   ------------------

   function Drain_Output (Port : GSC.Serial_Port) return Boolean is
      Ret : constant Interfaces.C.int := C_Tcdrain (Interfaces.C.int (GSC.To_C (Port)));
   begin
      return Ret = 0;
   end Drain_Output;

   ---------------------
   -- Configure_RS485 --
   ---------------------

   function Configure_RS485
     (Port   : GSC.Serial_Port;
      Config : RS485_Config) return Status
   is
      RS485 : Serial_RS485_Struct;
      Flags : Interfaces.Unsigned_32 := 0;
      Ret   : Interfaces.C.int;
   begin
      if not Is_Linux then
         return Not_Implemented;
      end if;

      if Config.Enabled then
         Flags := Flags or SER_RS485_ENABLED;
      end if;
      if Config.RTS_On_Send then
         Flags := Flags or SER_RS485_RTS_ON_SEND;
      end if;
      if Config.RTS_After_Send then
         Flags := Flags or SER_RS485_RTS_AFTER_SEND;
      end if;
      if Config.RX_During_TX then
         Flags := Flags or SER_RS485_RX_DURING_TX;
      end if;
      if Config.Terminate_Bus then
         Flags := Flags or SER_RS485_TERMINATE_BUS;
      end if;

      RS485 :=
        (Flags                 => Flags,
         Delay_RTS_Before_Send => Interfaces.Unsigned_32 (Config.Delay_RTS_Before_Send),
         Delay_RTS_After_Send  => Interfaces.Unsigned_32 (Config.Delay_RTS_After_Send),
         Padding               => [others => 0]);

      Ret := C_Ioctl (Interfaces.C.int (GSC.To_C (Port)), TIOCSRS485, RS485'Address);
      return (if Ret = 0 then Success else Frame_Error);
   end Configure_RS485;

end Ada_Modbus.Transport.Serial.Platform;
