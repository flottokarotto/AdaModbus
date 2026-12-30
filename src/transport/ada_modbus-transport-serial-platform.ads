--  Ada_Modbus.Transport.Serial.Platform - OS-specific serial operations
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT

private package Ada_Modbus.Transport.Serial.Platform is

   --  Block until all queued TX bytes have been physically transmitted.
   --  Returns True on success, False if unsupported or on OS error.
   function Drain_Output (Port : GSC.Serial_Port) return Boolean;

   --  Configure hardware RS-485 mode (e.g. Linux TIOCSRS485).
   --  Returns Success, Not_Implemented, or Frame_Error.
   function Configure_RS485
     (Port   : GSC.Serial_Port;
      Config : RS485_Config) return Status;

end Ada_Modbus.Transport.Serial.Platform;
