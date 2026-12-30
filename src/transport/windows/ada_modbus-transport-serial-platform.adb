--  Ada_Modbus.Transport.Serial.Platform - Windows implementation
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT

with Interfaces.C;

package body Ada_Modbus.Transport.Serial.Platform is

   use type Interfaces.C.int;

   function Flush_File_Buffers
     (H_File : GSC.Serial_Port_Descriptor) return Interfaces.C.int
     with Import, Convention => Stdcall, External_Name => "FlushFileBuffers";

   ------------------
   -- Drain_Output --
   ------------------

   function Drain_Output (Port : GSC.Serial_Port) return Boolean is
      Ret : constant Interfaces.C.int := Flush_File_Buffers (GSC.To_C (Port));
   begin
      return Ret /= 0;
   end Drain_Output;

   ---------------------
   -- Configure_RS485 --
   ---------------------

   function Configure_RS485
     (Port   : GSC.Serial_Port;
      Config : RS485_Config) return Status
   is
      pragma Unreferenced (Port, Config);
   begin
      return Not_Implemented;
   end Configure_RS485;

end Ada_Modbus.Transport.Serial.Platform;
