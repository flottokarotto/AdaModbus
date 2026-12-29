--  Ada_Modbus.C_API.Serial - Implementation
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT

with Ada.Real_Time;
with Ada.Unchecked_Deallocation;
with Ada.Unchecked_Conversion;
with Interfaces; use Interfaces;

with Ada_Modbus.Transport.Serial;
with Ada_Modbus.Master;

package body Ada_Modbus.C_API.Serial is

   use Ada_Modbus.Transport.Serial;

   function To_Chars_Ptr is new Ada.Unchecked_Conversion
     (System.Address, Interfaces.C.Strings.chars_ptr);

   Invalid_Handle_C_Str : aliased constant char_array :=
     To_C ("Invalid handle", Append_Nul => True);

   --  Monotonic epoch for RTU_Get_Tick
   Tick_Epoch : constant Ada.Real_Time.Time := Ada.Real_Time.Clock;

   function To_C_Status (S : Status) return C_Status is
   begin
      case S is
         when Success                     => return 0;
         when Timeout                     => return 1;
         when CRC_Error                   => return 2;
         when LRC_Error                   => return 3;
         when Frame_Error                 => return 4;
         when Invalid_Response            => return 5;
         when Invalid_Request             => return 6;
         when Buffer_Too_Small            => return 7;
         when Not_Implemented             => return 8;
         when Exception_Illegal_Function  => return 9;
         when Exception_Illegal_Address   => return 10;
         when Exception_Illegal_Value     => return 11;
         when Exception_Slave_Failure     => return 12;
         when Exception_Acknowledge       => return 13;
         when Exception_Slave_Busy        => return 14;
         when Exception_Gateway_Path      => return 15;
         when Exception_Gateway_Target    => return 16;
      end case;
   end To_C_Status;

   procedure Copy_Error_To_Buf (Msg : String; Buf : out char_array) is
      Max_Len : constant Natural := Buf'Length - 1;
      Len     : constant Natural := Natural'Min (Msg'Length, Max_Len);
   begin
      Buf := [others => nul];
      for I in 0 .. Len - 1 loop
         Buf (Buf'First + size_t (I)) := char (Msg (Msg'First + I));
      end loop;
   end Copy_Error_To_Buf;

   --  Internal serial connection wrapper
   type Serial_Context is record
      Connection  : aliased Serial_Connection;
      Error_C_Buf : aliased char_array (0 .. 255) := [others => nul];
   end record;

   type Serial_Context_Access is access all Serial_Context;

   procedure Free is new Ada.Unchecked_Deallocation
     (Serial_Context, Serial_Context_Access);

   function To_Handle is new Ada.Unchecked_Conversion
     (Serial_Context_Access, C_Serial_Handle);

   function To_Context is new Ada.Unchecked_Conversion
     (C_Serial_Handle, Serial_Context_Access);

   --  RTU Master context wrapper
   type RTU_Context;
   type RTU_Context_Access is access all RTU_Context;

   --  Transport callbacks for RTU master
   function RTU_Send
     (Ctx  : in out RTU_Context_Access;
      Data : Byte_Array) return Natural;

   function RTU_Receive
     (Ctx        : in out RTU_Context_Access;
      Buffer     : out Byte_Array;
      Max_Length : Natural;
      Timeout_Ms : Natural) return Natural;

   function RTU_Get_Tick return Unsigned_32;

   package RTU_Master is new Ada_Modbus.Master
     (Transport_Context => RTU_Context_Access,
      Send              => RTU_Send,
      Receive           => RTU_Receive,
      Get_Tick_Ms       => RTU_Get_Tick);

   type RTU_Context is record
      Serial : Serial_Context_Access;
      Master : RTU_Master.Master_Context;
   end record;

   procedure Free is new Ada.Unchecked_Deallocation
     (RTU_Context, RTU_Context_Access);

   function To_RTU_Handle is new Ada.Unchecked_Conversion
     (RTU_Context_Access, C_RTU_Master_Handle);

   function To_RTU_Context is new Ada.Unchecked_Conversion
     (C_RTU_Master_Handle, RTU_Context_Access);

   --------------
   -- RTU_Send --
   --------------

   function RTU_Send
     (Ctx  : in out RTU_Context_Access;
      Data : Byte_Array) return Natural
   is
   begin
      if Ctx = null or else Ctx.Serial = null then
         return 0;
      end if;
      return Send (Ctx.Serial.Connection, Data);
   end RTU_Send;

   -----------------
   -- RTU_Receive --
   -----------------

   function RTU_Receive
     (Ctx        : in out RTU_Context_Access;
      Buffer     : out Byte_Array;
      Max_Length : Natural;
      Timeout_Ms : Natural) return Natural
   is
   begin
      if Ctx = null or else Ctx.Serial = null then
         Buffer := [others => 0];
         return 0;
      end if;
      return Receive (Ctx.Serial.Connection, Buffer, Max_Length, Timeout_Ms);
   end RTU_Receive;

   ------------------
   -- RTU_Get_Tick --
   ------------------

   function RTU_Get_Tick return Unsigned_32 is
      use Ada.Real_Time;
      Elapsed : constant Duration := To_Duration (Clock - Tick_Epoch);
      Ms      : Unsigned_64 := 0;
   begin
      if Elapsed > 0.0 then
         Ms := Unsigned_64 (Elapsed * 1000.0);
      end if;
      return Unsigned_32 (Ms and 16#FFFF_FFFF#);
   end RTU_Get_Tick;

   ---------------------------
   -- Modbus_Serial_Create --
   ---------------------------

   function Modbus_Serial_Create return C_Serial_Handle is
      Ctx : Serial_Context_Access := null;
   begin
      Ctx := new Serial_Context;
      return To_Handle (Ctx);
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         if Ctx /= null then
            Free (Ctx);
         end if;
         return System.Null_Address;
   end Modbus_Serial_Create;

   ----------------------------
   -- Modbus_Serial_Destroy --
   ----------------------------

   procedure Modbus_Serial_Destroy (Handle : C_Serial_Handle) is
      Ctx : Serial_Context_Access := To_Context (Handle);
   begin
      if Ctx /= null then
         Close (Ctx.Connection);
         Free (Ctx);
      end if;
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         null;
   end Modbus_Serial_Destroy;

   -------------------------
   -- Modbus_Serial_Open --
   -------------------------

   function Modbus_Serial_Open
     (Handle    : C_Serial_Handle;
      Port      : Interfaces.C.Strings.chars_ptr;
      Baud      : int;
      Data_Bits : int;
      Parity    : int;
      Stop_Bits : int) return C_Status
   is
      use Interfaces.C.Strings;
      Ctx    : constant Serial_Context_Access := To_Context (Handle);
      Config : Serial_Config;
      Result : Status;
   begin
      if Ctx = null or else Port = Null_Ptr then
         return C_Invalid_Request;
      end if;

      case Baud is
         when 1200   => Config.Rate := B1200;
         when 2400   => Config.Rate := B2400;
         when 4800   => Config.Rate := B4800;
         when 9600   => Config.Rate := B9600;
         when 19200  => Config.Rate := B19200;
         when 38400  => Config.Rate := B38400;
         when 57600  => Config.Rate := B57600;
         when 115200 => Config.Rate := B115200;
         when others => return C_Invalid_Request;
      end case;

      case Data_Bits is
         when 7      => Config.Data_Bits := Seven;
         when 8      => Config.Data_Bits := Eight;
         when others => return C_Invalid_Request;
      end case;

      case Parity is
         when C_Parity_None => Config.Parity := None;
         when C_Parity_Even => Config.Parity := Even;
         when C_Parity_Odd  => Config.Parity := Odd;
         when others        => return C_Invalid_Request;
      end case;

      case Stop_Bits is
         when C_Stop_1 => Config.Stop_Bits := One;
         when C_Stop_2 => Config.Stop_Bits := Two;
         when others   => return C_Invalid_Request;
      end case;

      declare
         Port_Name : constant String := Value (Port);
      begin
         Open (Ctx.Connection, Port_Name, Config, Result);
         return To_C_Status (Result);
      end;
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         return C_Frame_Error;
   end Modbus_Serial_Open;

   --------------------------
   -- Modbus_Serial_Close --
   --------------------------

   procedure Modbus_Serial_Close (Handle : C_Serial_Handle) is
      Ctx : constant Serial_Context_Access := To_Context (Handle);
   begin
      if Ctx /= null then
         Close (Ctx.Connection);
      end if;
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         null;
   end Modbus_Serial_Close;

   --------------------------
   -- Modbus_Serial_State --
   --------------------------

   function Modbus_Serial_State (Handle : C_Serial_Handle) return int is
      Ctx : constant Serial_Context_Access := To_Context (Handle);
   begin
      if Ctx = null then
         return C_Serial_Error;
      end if;

      return (case State (Ctx.Connection) is
                 when Closed => C_Serial_Disconnected,
                 when Open   => C_Serial_Connected,
                 when Error  => C_Serial_Error);
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         return C_Serial_Error;
   end Modbus_Serial_State;

   -------------------------------
   -- Modbus_Serial_Last_Error --
   -------------------------------

   function Modbus_Serial_Last_Error
     (Handle : C_Serial_Handle) return Interfaces.C.Strings.chars_ptr
   is
      Ctx : constant Serial_Context_Access := To_Context (Handle);
   begin
      if Ctx = null then
         return To_Chars_Ptr (Invalid_Handle_C_Str'Address);
      end if;

      Copy_Error_To_Buf (Last_Error (Ctx.Connection), Ctx.Error_C_Buf);
      return To_Chars_Ptr (Ctx.Error_C_Buf'Address);
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         return To_Chars_Ptr (Invalid_Handle_C_Str'Address);
   end Modbus_Serial_Last_Error;

   -------------------------------
   -- Modbus_RTU_Master_Create --
   -------------------------------

   function Modbus_RTU_Master_Create
     (Serial_Handle : C_Serial_Handle;
      Unit_Id       : unsigned_char;
      Timeout_Ms    : int) return C_RTU_Master_Handle
   is
      Serial_Ctx : constant Serial_Context_Access := To_Context (Serial_Handle);
      RTU_Ctx    : RTU_Context_Access := null;
   begin
      if Serial_Ctx = null or else Unit_Id > 247 or else Timeout_Ms < 0 then
         return System.Null_Address;
      end if;

      RTU_Ctx := new RTU_Context;
      RTU_Ctx.Serial := Serial_Ctx;

      RTU_Master.Initialize
        (RTU_Ctx.Master,
         (Mode            => RTU_Master.RTU,
          Default_Slave   => Ada_Modbus.Unit_Id (Unit_Id),
          Default_Timeout => Natural (Timeout_Ms)),
         RTU_Ctx);

      return To_RTU_Handle (RTU_Ctx);
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         if RTU_Ctx /= null then
            Free (RTU_Ctx);
         end if;
         return System.Null_Address;
   end Modbus_RTU_Master_Create;

   --------------------------------
   -- Modbus_RTU_Master_Destroy --
   --------------------------------

   procedure Modbus_RTU_Master_Destroy (Handle : C_RTU_Master_Handle) is
      Ctx : RTU_Context_Access := To_RTU_Context (Handle);
   begin
      if Ctx /= null then
         Free (Ctx);
      end if;
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         null;
   end Modbus_RTU_Master_Destroy;

   ---------------------------------------
   -- Modbus_RTU_Read_Holding_Registers --
   ---------------------------------------

   function Modbus_RTU_Read_Holding_Registers
     (Handle        : C_RTU_Master_Handle;
      Slave         : unsigned_char;
      Start_Address : unsigned_short;
      Quantity      : unsigned_short;
      Values        : access unsigned_short;
      Timeout_Ms    : int) return C_Status
   is
      Ctx : constant RTU_Context_Access := To_RTU_Context (Handle);
   begin
      if Ctx = null
        or else Values = null
        or else Slave > 247
        or else Quantity < 1
        or else Quantity > 125
        or else Timeout_Ms < 0
      then
         return C_Invalid_Request;
      end if;

      declare
         Regs   : Register_Array (0 .. Natural (Quantity) - 1);
         Result : Status;

         type U16_Array is array (Natural range <>) of aliased unsigned_short
           with Convention => C;
         C_Array : U16_Array (0 .. Natural (Quantity) - 1)
           with Import, Address => Values.all'Address;
      begin
         Result := RTU_Master.Read_Holding_Registers
           (Ctx.Master,
            Unit_Id (Slave),
            Register_Address (Start_Address),
            Register_Count (Quantity),
            Regs,
            Natural (Timeout_Ms));

         if Result = Success then
            for I in Regs'Range loop
               C_Array (I) := unsigned_short (Regs (I));
            end loop;
         end if;

         return To_C_Status (Result);
      end;
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         return C_Frame_Error;
   end Modbus_RTU_Read_Holding_Registers;

   -------------------------------------
   -- Modbus_RTU_Read_Input_Registers --
   -------------------------------------

   function Modbus_RTU_Read_Input_Registers
     (Handle        : C_RTU_Master_Handle;
      Slave         : unsigned_char;
      Start_Address : unsigned_short;
      Quantity      : unsigned_short;
      Values        : access unsigned_short;
      Timeout_Ms    : int) return C_Status
   is
      Ctx : constant RTU_Context_Access := To_RTU_Context (Handle);
   begin
      if Ctx = null
        or else Values = null
        or else Slave > 247
        or else Quantity < 1
        or else Quantity > 125
        or else Timeout_Ms < 0
      then
         return C_Invalid_Request;
      end if;

      declare
         Regs   : Register_Array (0 .. Natural (Quantity) - 1);
         Result : Status;

         type U16_Array is array (Natural range <>) of aliased unsigned_short
           with Convention => C;
         C_Array : U16_Array (0 .. Natural (Quantity) - 1)
           with Import, Address => Values.all'Address;
      begin
         Result := RTU_Master.Read_Input_Registers
           (Ctx.Master,
            Unit_Id (Slave),
            Register_Address (Start_Address),
            Register_Count (Quantity),
            Regs,
            Natural (Timeout_Ms));

         if Result = Success then
            for I in Regs'Range loop
               C_Array (I) := unsigned_short (Regs (I));
            end loop;
         end if;

         return To_C_Status (Result);
      end;
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         return C_Frame_Error;
   end Modbus_RTU_Read_Input_Registers;

   --------------------------------------
   -- Modbus_RTU_Write_Single_Register --
   --------------------------------------

   function Modbus_RTU_Write_Single_Register
     (Handle     : C_RTU_Master_Handle;
      Slave      : unsigned_char;
      Address    : unsigned_short;
      Value      : unsigned_short;
      Timeout_Ms : int) return C_Status
   is
      Ctx    : constant RTU_Context_Access := To_RTU_Context (Handle);
      Result : Status;
   begin
      if Ctx = null or else Slave > 247 or else Timeout_Ms < 0 then
         return C_Invalid_Request;
      end if;

      Result := RTU_Master.Write_Single_Register
        (Ctx.Master,
         Unit_Id (Slave),
         Register_Address (Address),
         Register_Value (Value),
         Natural (Timeout_Ms));

      return To_C_Status (Result);
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         return C_Frame_Error;
   end Modbus_RTU_Write_Single_Register;

   -----------------------------------------
   -- Modbus_RTU_Write_Multiple_Registers --
   -----------------------------------------

   function Modbus_RTU_Write_Multiple_Registers
     (Handle        : C_RTU_Master_Handle;
      Slave         : unsigned_char;
      Start_Address : unsigned_short;
      Quantity      : unsigned_short;
      Values        : access unsigned_short;
      Timeout_Ms    : int) return C_Status
   is
      Ctx : constant RTU_Context_Access := To_RTU_Context (Handle);
   begin
      if Ctx = null
        or else Values = null
        or else Slave > 247
        or else Quantity < 1
        or else Quantity > 123
        or else Timeout_Ms < 0
      then
         return C_Invalid_Request;
      end if;

      declare
         Regs   : Register_Array (0 .. Natural (Quantity) - 1);
         Result : Status;

         type U16_Array is array (Natural range <>) of aliased unsigned_short
           with Convention => C;
         C_Array : U16_Array (0 .. Natural (Quantity) - 1)
           with Import, Address => Values.all'Address;
      begin
         for I in Regs'Range loop
            Regs (I) := Register_Value (C_Array (I));
         end loop;

         Result := RTU_Master.Write_Multiple_Registers
           (Ctx.Master,
            Unit_Id (Slave),
            Register_Address (Start_Address),
            Regs,
            Natural (Timeout_Ms));

         return To_C_Status (Result);
      end;
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         return C_Frame_Error;
   end Modbus_RTU_Write_Multiple_Registers;

   --------------------------
   -- Modbus_RTU_Read_Coils --
   --------------------------

   function Modbus_RTU_Read_Coils
     (Handle        : C_RTU_Master_Handle;
      Slave         : unsigned_char;
      Start_Address : unsigned_short;
      Quantity      : unsigned_short;
      Values        : access unsigned_char;
      Timeout_Ms    : int) return C_Status
   is
      Ctx : constant RTU_Context_Access := To_RTU_Context (Handle);
   begin
      if Ctx = null
        or else Values = null
        or else Slave > 247
        or else Quantity < 1
        or else Quantity > 2000
        or else Timeout_Ms < 0
      then
         return C_Invalid_Request;
      end if;

      declare
         Num_Bytes : constant Natural := (Natural (Quantity) + 7) / 8;
         Coils     : Coil_Array (0 .. Natural (Quantity) - 1);
         Result    : Status;

         type U8_Array is array (Natural range <>) of aliased unsigned_char
           with Convention => C;
         C_Array : U8_Array (0 .. Num_Bytes - 1)
           with Import, Address => Values.all'Address;
      begin
         Result := RTU_Master.Read_Coils
           (Ctx.Master,
            Unit_Id (Slave),
            Coil_Address (Start_Address),
            Coil_Count (Quantity),
            Coils,
            Natural (Timeout_Ms));

         if Result = Success then
            declare
               Bit_Idx  : Natural := 0;
               Byte_Idx : Natural := 0;
               Byte_Val : unsigned_char := 0;
            begin
               C_Array := [others => 0];
               for I in Coils'Range loop
                  if Coils (I) then
                     Byte_Val := Byte_Val or unsigned_char (2 ** Bit_Idx);
                  end if;
                  Bit_Idx := Bit_Idx + 1;
                  if Bit_Idx = 8 then
                     C_Array (Byte_Idx) := Byte_Val;
                     Byte_Idx := Byte_Idx + 1;
                     Bit_Idx := 0;
                     Byte_Val := 0;
                  end if;
               end loop;
               if Bit_Idx > 0 then
                  C_Array (Byte_Idx) := Byte_Val;
               end if;
            end;
         end if;

         return To_C_Status (Result);
      end;
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         return C_Frame_Error;
   end Modbus_RTU_Read_Coils;

   ---------------------------------
   -- Modbus_RTU_Write_Single_Coil --
   ---------------------------------

   function Modbus_RTU_Write_Single_Coil
     (Handle     : C_RTU_Master_Handle;
      Slave      : unsigned_char;
      Address    : unsigned_short;
      Value      : int;
      Timeout_Ms : int) return C_Status
   is
      Ctx    : constant RTU_Context_Access := To_RTU_Context (Handle);
      Result : Status;
   begin
      if Ctx = null or else Slave > 247 or else Timeout_Ms < 0 then
         return C_Invalid_Request;
      end if;

      Result := RTU_Master.Write_Single_Coil
        (Ctx.Master,
         Unit_Id (Slave),
         Coil_Address (Address),
         Value /= 0,
         Natural (Timeout_Ms));

      return To_C_Status (Result);
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         return C_Frame_Error;
   end Modbus_RTU_Write_Single_Coil;

end Ada_Modbus.C_API.Serial;
