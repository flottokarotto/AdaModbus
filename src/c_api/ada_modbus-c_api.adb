--  Ada_Modbus.C_API - Implementation
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT

with Ada.Real_Time;
with Ada.Unchecked_Deallocation;
with Ada.Unchecked_Conversion;
with Interfaces; use Interfaces;
with Ada_Modbus.Transport.TCP;
with Ada_Modbus.Master;
with Ada_Modbus.Slave;

package body Ada_Modbus.C_API is

   use Ada_Modbus.Transport.TCP;

   function To_Chars_Ptr is new Ada.Unchecked_Conversion
     (System.Address, Interfaces.C.Strings.chars_ptr);

   --  Static NUL-terminated C strings (never allocate, never free)
   Version_C_Str        : aliased constant char_array :=
     To_C ("3.0.0", Append_Nul => True);
   Unknown_Status_C_Str : aliased constant char_array :=
     To_C ("Unknown Status", Append_Nul => True);
   Invalid_Handle_C_Str : aliased constant char_array :=
     To_C ("Invalid handle", Append_Nul => True);

   type Status_C_Str_Access is access constant char_array;

   S_0  : aliased constant char_array := To_C ("Success", Append_Nul => True);
   S_1  : aliased constant char_array := To_C ("Timeout", Append_Nul => True);
   S_2  : aliased constant char_array := To_C ("CRC Error", Append_Nul => True);
   S_3  : aliased constant char_array := To_C ("LRC Error", Append_Nul => True);
   S_4  : aliased constant char_array := To_C ("Frame Error", Append_Nul => True);
   S_5  : aliased constant char_array := To_C ("Invalid Response", Append_Nul => True);
   S_6  : aliased constant char_array := To_C ("Invalid Request", Append_Nul => True);
   S_7  : aliased constant char_array := To_C ("Buffer Too Small", Append_Nul => True);
   S_8  : aliased constant char_array := To_C ("Not Implemented", Append_Nul => True);
   S_9  : aliased constant char_array := To_C ("Illegal Function (01)", Append_Nul => True);
   S_10 : aliased constant char_array := To_C ("Illegal Address (02)", Append_Nul => True);
   S_11 : aliased constant char_array := To_C ("Illegal Value (03)", Append_Nul => True);
   S_12 : aliased constant char_array := To_C ("Slave Failure (04)", Append_Nul => True);
   S_13 : aliased constant char_array := To_C ("Acknowledge (05)", Append_Nul => True);
   S_14 : aliased constant char_array := To_C ("Slave Busy (06)", Append_Nul => True);
   S_15 : aliased constant char_array := To_C ("Gateway Path (10)", Append_Nul => True);
   S_16 : aliased constant char_array := To_C ("Gateway Target (11)", Append_Nul => True);

   Status_Strings : constant array (0 .. 16) of Status_C_Str_Access :=
     [0  => S_0'Access,
      1  => S_1'Access,
      2  => S_2'Access,
      3  => S_3'Access,
      4  => S_4'Access,
      5  => S_5'Access,
      6  => S_6'Access,
      7  => S_7'Access,
      8  => S_8'Access,
      9  => S_9'Access,
      10 => S_10'Access,
      11 => S_11'Access,
      12 => S_12'Access,
      13 => S_13'Access,
      14 => S_14'Access,
      15 => S_15'Access,
      16 => S_16'Access];

   --  Monotonic epoch for Get_Tick
   Tick_Epoch : constant Ada.Real_Time.Time := Ada.Real_Time.Clock;

   ---------------------
   --  Internal Types
   ---------------------

   type TCP_Connection_Wrapper is record
      Conn        : TCP_Connection;
      Error_C_Buf : aliased char_array (0 .. 255) := [others => nul];
   end record;

   type TCP_Connection_Ptr is access all TCP_Connection_Wrapper;

   procedure Free_Connection is new Ada.Unchecked_Deallocation
     (TCP_Connection_Wrapper, TCP_Connection_Ptr);

   function To_Ptr is new Ada.Unchecked_Conversion
     (C_TCP_Handle, TCP_Connection_Ptr);
   function To_Handle is new Ada.Unchecked_Conversion
     (TCP_Connection_Ptr, C_TCP_Handle);

   procedure Copy_Error_To_Buf (Msg : String; Buf : out char_array) is
      Max_Len : constant Natural := Buf'Length - 1;
      Len     : constant Natural := Natural'Min (Msg'Length, Max_Len);
   begin
      Buf := [others => nul];
      for I in 0 .. Len - 1 loop
         Buf (Buf'First + size_t (I)) := char (Msg (Msg'First + I));
      end loop;
   end Copy_Error_To_Buf;

   ---------------------
   --  Master with TCP transport
   ---------------------

   function Master_Send
     (Ctx  : in out TCP_Connection_Ptr;
      Data : Byte_Array) return Natural is
   begin
      if Ctx = null then
         return 0;
      end if;
      return Send (Ctx.Conn, Data);
   end Master_Send;

   function Master_Receive
     (Ctx        : in out TCP_Connection_Ptr;
      Buffer     : out Byte_Array;
      Max_Length : Natural;
      Timeout_Ms : Natural) return Natural is
   begin
      if Ctx = null then
         Buffer := [others => 0];
         return 0;
      end if;
      return Receive (Ctx.Conn, Buffer, Max_Length, Timeout_Ms);
   end Master_Receive;

   function Get_Tick return Unsigned_32 is
      use Ada.Real_Time;
      Elapsed : constant Duration := To_Duration (Clock - Tick_Epoch);
      Ms      : Unsigned_64 := 0;
   begin
      if Elapsed > 0.0 then
         Ms := Unsigned_64 (Elapsed * 1000.0);
      end if;
      return Unsigned_32 (Ms and 16#FFFF_FFFF#);
   end Get_Tick;

   package TCP_Master is new Ada_Modbus.Master
     (Transport_Context => TCP_Connection_Ptr,
      Send              => Master_Send,
      Receive           => Master_Receive,
      Get_Tick_Ms       => Get_Tick);

   --  Master context wrapper (for heap allocation)
   type Master_Context_Wrapper is record
      Ctx : TCP_Master.Master_Context;
   end record;

   type Master_Context_Ptr is access all Master_Context_Wrapper;

   procedure Free_Master is new Ada.Unchecked_Deallocation
     (Master_Context_Wrapper, Master_Context_Ptr);

   function To_Master_Ptr is new Ada.Unchecked_Conversion
     (C_Master_Handle, Master_Context_Ptr);
   function To_Master_Handle is new Ada.Unchecked_Conversion
     (Master_Context_Ptr, C_Master_Handle);

   --  Slave context wrapper
   type Slave_Context_Wrapper is record
      Config      : Ada_Modbus.Slave.Slave_Config;
      C_Callbacks : aliased Slave_Callbacks;
   end record;
   type Slave_Context_Ptr is access all Slave_Context_Wrapper;

   procedure Free_Slave is new Ada.Unchecked_Deallocation
     (Slave_Context_Wrapper, Slave_Context_Ptr);

   function To_Slave_Ptr is new Ada.Unchecked_Conversion
     (C_Slave_Handle, Slave_Context_Ptr);
   function To_Slave_Handle is new Ada.Unchecked_Conversion
     (Slave_Context_Ptr, C_Slave_Handle);

   ---------------------
   --  Helper Functions
   ---------------------

   function To_Slave_Ada_Status (S : C_Status) return Status is
   begin
      case S is
         when 0  => return Success;
         when 9  => return Exception_Illegal_Function;
         when 10 => return Exception_Illegal_Address;
         when 11 => return Exception_Illegal_Value;
         when 12 => return Exception_Slave_Failure;
         when 13 => return Exception_Acknowledge;
         when 14 => return Exception_Slave_Busy;
         when 15 => return Exception_Gateway_Path;
         when 16 => return Exception_Gateway_Target;
         when others => return Exception_Slave_Failure;
      end case;
   end To_Slave_Ada_Status;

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

   function Valid_Unit_For_Mode
     (Mode : C_Protocol_Mode;
      Unit : unsigned_char) return Boolean is
   begin
      if Mode = C_Mode_TCP then
         return Unit <= 247 or else Unit = 255;
      else
         return Unit <= 247;
      end if;
   end Valid_Unit_For_Mode;

   --  Pack coils into byte array
   procedure Pack_Coils
     (Coils  : Coil_Array;
      Bytes  : out Byte_Array)
   is
      Byte_Idx : Natural := Bytes'First;
      Bit_Idx  : Natural := 0;
      Current  : Byte := 0;
   begin
      Bytes := [others => 0];
      for I in Coils'Range loop
         if Coils (I) then
            Current := Current or Byte (Shift_Left (Unsigned_8 (1), Bit_Idx));
         end if;
         Bit_Idx := Bit_Idx + 1;
         if Bit_Idx = 8 then
            Bytes (Byte_Idx) := Current;
            Byte_Idx := Byte_Idx + 1;
            Bit_Idx := 0;
            Current := 0;
         end if;
      end loop;
      if Bit_Idx > 0 then
         Bytes (Byte_Idx) := Current;
      end if;
   end Pack_Coils;

   --  Unpack coils from byte array
   procedure Unpack_Coils
     (Bytes  : Byte_Array;
      Coils  : out Coil_Array)
   is
   begin
      for I in Coils'Range loop
         declare
            Idx      : constant Natural := I - Coils'First;
            Byte_Idx : constant Natural := Idx / 8;
            Bit_Idx  : constant Natural := Idx mod 8;
         begin
            Coils (I) := (Bytes (Bytes'First + Byte_Idx) and
              Byte (Shift_Left (Unsigned_8 (1), Bit_Idx))) /= 0;
         end;
      end loop;
   end Unpack_Coils;

   ---------------------
   --  TCP Connection Implementation
   ---------------------

   function Modbus_TCP_Create return C_TCP_Handle is
      Ptr : TCP_Connection_Ptr := null;
   begin
      Ptr := new TCP_Connection_Wrapper;
      return To_Handle (Ptr);
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         if Ptr /= null then
            Free_Connection (Ptr);
         end if;
         return System.Null_Address;
   end Modbus_TCP_Create;

   procedure Modbus_TCP_Destroy (Handle : C_TCP_Handle) is
      Ptr : TCP_Connection_Ptr := To_Ptr (Handle);
   begin
      if Ptr /= null then
         Disconnect (Ptr.Conn);
         Close_Server (Ptr.Conn);
         Free_Connection (Ptr);
      end if;
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         null;
   end Modbus_TCP_Destroy;

   function Modbus_TCP_Connect
     (Handle     : C_TCP_Handle;
      Host       : Interfaces.C.Strings.chars_ptr;
      Port       : int;
      Timeout_Ms : int) return C_Status
   is
      use type Interfaces.C.Strings.chars_ptr;
      Ptr : constant TCP_Connection_Ptr := To_Ptr (Handle);
   begin
      if Ptr = null
        or else Host = Interfaces.C.Strings.Null_Ptr
        or else Port < 1
        or else Port > 65535
        or else Timeout_Ms < 0
      then
         return C_Invalid_Request;
      end if;

      declare
         Host_Str    : constant String := Interfaces.C.Strings.Value (Host);
         Timeout_Dur : constant Duration := Duration (Timeout_Ms) / 1000.0;
         Result      : Status;
      begin
         Connect (Ptr.Conn, Host_Str, Natural (Port), Timeout_Dur, Result);
         return To_C_Status (Result);
      end;
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         return C_Frame_Error;
   end Modbus_TCP_Connect;

   procedure Modbus_TCP_Disconnect (Handle : C_TCP_Handle) is
      Ptr : constant TCP_Connection_Ptr := To_Ptr (Handle);
   begin
      if Ptr /= null then
         Disconnect (Ptr.Conn);
      end if;
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         null;
   end Modbus_TCP_Disconnect;

   function Modbus_TCP_Listen
     (Handle : C_TCP_Handle;
      Port   : int) return C_Status
   is
      Ptr    : constant TCP_Connection_Ptr := To_Ptr (Handle);
      Result : Status;
   begin
      if Ptr = null or else Port < 1 or else Port > 65535 then
         return C_Invalid_Request;
      end if;

      Listen (Ptr.Conn, Natural (Port), Result);
      return To_C_Status (Result);
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         return C_Frame_Error;
   end Modbus_TCP_Listen;

   function Modbus_TCP_Accept
     (Server_Handle : C_TCP_Handle;
      Client_Handle : access C_TCP_Handle) return C_Status
   is
      Server_Ptr : constant TCP_Connection_Ptr := To_Ptr (Server_Handle);
      Client_Ptr : TCP_Connection_Ptr := null;
      Result     : Status;
   begin
      if Server_Ptr = null or else Client_Handle = null then
         return C_Invalid_Request;
      end if;

      Client_Handle.all := System.Null_Address;
      Client_Ptr := new TCP_Connection_Wrapper;
      Accept_Connection (Server_Ptr.Conn, Client_Ptr.Conn, Result);

      if Result = Success then
         Client_Handle.all := To_Handle (Client_Ptr);
      else
         Free_Connection (Client_Ptr);
      end if;

      return To_C_Status (Result);
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         if Client_Ptr /= null then
            Free_Connection (Client_Ptr);
         end if;
         if Client_Handle /= null then
            Client_Handle.all := System.Null_Address;
         end if;
         return C_Frame_Error;
   end Modbus_TCP_Accept;

   procedure Modbus_TCP_Close_Server (Handle : C_TCP_Handle) is
      Ptr : constant TCP_Connection_Ptr := To_Ptr (Handle);
   begin
      if Ptr /= null then
         Close_Server (Ptr.Conn);
      end if;
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         null;
   end Modbus_TCP_Close_Server;

   function Modbus_TCP_State (Handle : C_TCP_Handle) return int is
      Ptr : constant TCP_Connection_Ptr := To_Ptr (Handle);
   begin
      if Ptr = null then
         return 3;  --  Error
      end if;

      case State (Ptr.Conn) is
         when Disconnected => return 0;
         when Connected    => return 1;
         when Listening    => return 2;
         when Error        => return 3;
      end case;
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         return 3;
   end Modbus_TCP_State;

   function Modbus_TCP_Last_Error
     (Handle : C_TCP_Handle) return Interfaces.C.Strings.chars_ptr
   is
      Ptr : constant TCP_Connection_Ptr := To_Ptr (Handle);
   begin
      if Ptr = null then
         return To_Chars_Ptr (Invalid_Handle_C_Str'Address);
      end if;

      Copy_Error_To_Buf (Last_Error (Ptr.Conn), Ptr.Error_C_Buf);
      return To_Chars_Ptr (Ptr.Error_C_Buf'Address);
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         return To_Chars_Ptr (Invalid_Handle_C_Str'Address);
   end Modbus_TCP_Last_Error;

   ---------------------
   --  Master Implementation
   ---------------------

   function Modbus_Master_Create
     (TCP_Handle : C_TCP_Handle;
      Mode       : C_Protocol_Mode;
      Unit_Id    : unsigned_char;
      Timeout_Ms : int) return C_Master_Handle
   is
      Ptr        : constant TCP_Connection_Ptr := To_Ptr (TCP_Handle);
      Master_Ptr : Master_Context_Ptr := null;
      Ada_Mode   : TCP_Master.Protocol_Mode;
   begin
      if Ptr = null or else Timeout_Ms < 0 then
         return System.Null_Address;
      end if;

      case Mode is
         when C_Mode_RTU   => Ada_Mode := TCP_Master.RTU;
         when C_Mode_ASCII => Ada_Mode := TCP_Master.ASCII;
         when C_Mode_TCP   => Ada_Mode := TCP_Master.TCP;
         when others       => return System.Null_Address;
      end case;

      if not Valid_Unit_For_Mode (Mode, Unit_Id) then
         return System.Null_Address;
      end if;

      Master_Ptr := new Master_Context_Wrapper;

      TCP_Master.Initialize
        (Master_Ptr.Ctx,
         (Mode            => Ada_Mode,
          Default_Slave   => Ada_Modbus.Unit_Id (Unit_Id),
          Default_Timeout => Natural (Timeout_Ms)),
         Ptr);

      return To_Master_Handle (Master_Ptr);
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         if Master_Ptr /= null then
            Free_Master (Master_Ptr);
         end if;
         return System.Null_Address;
   end Modbus_Master_Create;

   procedure Modbus_Master_Destroy (Handle : C_Master_Handle) is
      Ptr : Master_Context_Ptr := To_Master_Ptr (Handle);
   begin
      if Ptr /= null then
         Free_Master (Ptr);
      end if;
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         null;
   end Modbus_Master_Destroy;

   function Modbus_Read_Coils
     (Handle        : C_Master_Handle;
      Slave         : unsigned_char;
      Start_Address : unsigned_short;
      Quantity      : unsigned_short;
      Values        : access unsigned_char;
      Timeout_Ms    : int) return C_Status
   is
      Ptr : constant Master_Context_Ptr := To_Master_Ptr (Handle);
   begin
      if Ptr = null
        or else Values = null
        or else Quantity < 1
        or else Quantity > 2000
        or else Timeout_Ms < 0
      then
         return C_Invalid_Request;
      end if;

      declare
         Num_Bytes : constant Natural := (Natural (Quantity) + 7) / 8;
         Coils     : Coil_Array (0 .. Natural (Quantity) - 1);
         Bytes     : Byte_Array (0 .. Num_Bytes - 1);
         Result    : Status;

         type C_Byte_Array is array (Natural range <>) of aliased unsigned_char
           with Convention => C;
         C_Values : C_Byte_Array (0 .. Num_Bytes - 1)
           with Import, Address => Values.all'Address;
      begin
         Result := TCP_Master.Read_Coils
           (Ptr.Ctx,
            Ada_Modbus.Unit_Id (Slave),
            Coil_Address (Start_Address),
            Coil_Count (Quantity),
            Coils,
            Natural (Timeout_Ms));

         if Result = Success then
            Pack_Coils (Coils, Bytes);
            for I in Bytes'Range loop
               C_Values (I) := unsigned_char (Bytes (I));
            end loop;
         end if;

         return To_C_Status (Result);
      end;
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         return C_Frame_Error;
   end Modbus_Read_Coils;

   function Modbus_Read_Discrete_Inputs
     (Handle        : C_Master_Handle;
      Slave         : unsigned_char;
      Start_Address : unsigned_short;
      Quantity      : unsigned_short;
      Values        : access unsigned_char;
      Timeout_Ms    : int) return C_Status
   is
      Ptr : constant Master_Context_Ptr := To_Master_Ptr (Handle);
   begin
      if Ptr = null
        or else Values = null
        or else Quantity < 1
        or else Quantity > 2000
        or else Timeout_Ms < 0
      then
         return C_Invalid_Request;
      end if;

      declare
         Num_Bytes : constant Natural := (Natural (Quantity) + 7) / 8;
         Inputs    : Coil_Array (0 .. Natural (Quantity) - 1);
         Bytes     : Byte_Array (0 .. Num_Bytes - 1);
         Result    : Status;

         type C_Byte_Array is array (Natural range <>) of aliased unsigned_char
           with Convention => C;
         C_Values : C_Byte_Array (0 .. Num_Bytes - 1)
           with Import, Address => Values.all'Address;
      begin
         Result := TCP_Master.Read_Discrete_Inputs
           (Ptr.Ctx,
            Ada_Modbus.Unit_Id (Slave),
            Coil_Address (Start_Address),
            Coil_Count (Quantity),
            Inputs,
            Natural (Timeout_Ms));

         if Result = Success then
            Pack_Coils (Inputs, Bytes);
            for I in Bytes'Range loop
               C_Values (I) := unsigned_char (Bytes (I));
            end loop;
         end if;

         return To_C_Status (Result);
      end;
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         return C_Frame_Error;
   end Modbus_Read_Discrete_Inputs;

   function Modbus_Read_Holding_Registers
     (Handle        : C_Master_Handle;
      Slave         : unsigned_char;
      Start_Address : unsigned_short;
      Quantity      : unsigned_short;
      Values        : access unsigned_short;
      Timeout_Ms    : int) return C_Status
   is
      Ptr : constant Master_Context_Ptr := To_Master_Ptr (Handle);
   begin
      if Ptr = null
        or else Values = null
        or else Quantity < 1
        or else Quantity > 125
        or else Timeout_Ms < 0
      then
         return C_Invalid_Request;
      end if;

      declare
         Regs   : Register_Array (0 .. Natural (Quantity) - 1);
         Result : Status;

         type C_Reg_Array is array (Natural range <>) of aliased unsigned_short
           with Convention => C;
         C_Values : C_Reg_Array (0 .. Natural (Quantity) - 1)
           with Import, Address => Values.all'Address;
      begin
         Result := TCP_Master.Read_Holding_Registers
           (Ptr.Ctx,
            Ada_Modbus.Unit_Id (Slave),
            Register_Address (Start_Address),
            Register_Count (Quantity),
            Regs,
            Natural (Timeout_Ms));

         if Result = Success then
            for I in Regs'Range loop
               C_Values (I) := unsigned_short (Regs (I));
            end loop;
         end if;

         return To_C_Status (Result);
      end;
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         return C_Frame_Error;
   end Modbus_Read_Holding_Registers;

   function Modbus_Read_Input_Registers
     (Handle        : C_Master_Handle;
      Slave         : unsigned_char;
      Start_Address : unsigned_short;
      Quantity      : unsigned_short;
      Values        : access unsigned_short;
      Timeout_Ms    : int) return C_Status
   is
      Ptr : constant Master_Context_Ptr := To_Master_Ptr (Handle);
   begin
      if Ptr = null
        or else Values = null
        or else Quantity < 1
        or else Quantity > 125
        or else Timeout_Ms < 0
      then
         return C_Invalid_Request;
      end if;

      declare
         Regs   : Register_Array (0 .. Natural (Quantity) - 1);
         Result : Status;

         type C_Reg_Array is array (Natural range <>) of aliased unsigned_short
           with Convention => C;
         C_Values : C_Reg_Array (0 .. Natural (Quantity) - 1)
           with Import, Address => Values.all'Address;
      begin
         Result := TCP_Master.Read_Input_Registers
           (Ptr.Ctx,
            Ada_Modbus.Unit_Id (Slave),
            Register_Address (Start_Address),
            Register_Count (Quantity),
            Regs,
            Natural (Timeout_Ms));

         if Result = Success then
            for I in Regs'Range loop
               C_Values (I) := unsigned_short (Regs (I));
            end loop;
         end if;

         return To_C_Status (Result);
      end;
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         return C_Frame_Error;
   end Modbus_Read_Input_Registers;

   function Modbus_Write_Single_Coil
     (Handle     : C_Master_Handle;
      Slave      : unsigned_char;
      Address    : unsigned_short;
      Value      : int;
      Timeout_Ms : int) return C_Status
   is
      Ptr    : constant Master_Context_Ptr := To_Master_Ptr (Handle);
      Result : Status;
   begin
      if Ptr = null or else Timeout_Ms < 0 then
         return C_Invalid_Request;
      end if;

      Result := TCP_Master.Write_Single_Coil
        (Ptr.Ctx,
         Ada_Modbus.Unit_Id (Slave),
         Coil_Address (Address),
         Value /= 0,
         Natural (Timeout_Ms));

      return To_C_Status (Result);
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         return C_Frame_Error;
   end Modbus_Write_Single_Coil;

   function Modbus_Write_Single_Register
     (Handle     : C_Master_Handle;
      Slave      : unsigned_char;
      Address    : unsigned_short;
      Value      : unsigned_short;
      Timeout_Ms : int) return C_Status
   is
      Ptr    : constant Master_Context_Ptr := To_Master_Ptr (Handle);
      Result : Status;
   begin
      if Ptr = null or else Timeout_Ms < 0 then
         return C_Invalid_Request;
      end if;

      Result := TCP_Master.Write_Single_Register
        (Ptr.Ctx,
         Ada_Modbus.Unit_Id (Slave),
         Register_Address (Address),
         Register_Value (Value),
         Natural (Timeout_Ms));

      return To_C_Status (Result);
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         return C_Frame_Error;
   end Modbus_Write_Single_Register;

   function Modbus_Write_Multiple_Coils
     (Handle        : C_Master_Handle;
      Slave         : unsigned_char;
      Start_Address : unsigned_short;
      Quantity      : unsigned_short;
      Values        : access unsigned_char;
      Timeout_Ms    : int) return C_Status
   is
      Ptr : constant Master_Context_Ptr := To_Master_Ptr (Handle);
   begin
      if Ptr = null
        or else Values = null
        or else Quantity < 1
        or else Quantity > 1968
        or else Timeout_Ms < 0
      then
         return C_Invalid_Request;
      end if;

      declare
         Num_Bytes : constant Natural := (Natural (Quantity) + 7) / 8;
         Coils     : Coil_Array (0 .. Natural (Quantity) - 1);
         Bytes     : Byte_Array (0 .. Num_Bytes - 1);
         Result    : Status;

         type C_Byte_Array is array (Natural range <>) of aliased unsigned_char
           with Convention => C;
         C_Values : C_Byte_Array (0 .. Num_Bytes - 1)
           with Import, Address => Values.all'Address;
      begin
         for I in Bytes'Range loop
            Bytes (I) := Byte (C_Values (I));
         end loop;

         Unpack_Coils (Bytes, Coils);

         Result := TCP_Master.Write_Multiple_Coils
           (Ptr.Ctx,
            Ada_Modbus.Unit_Id (Slave),
            Coil_Address (Start_Address),
            Coils,
            Natural (Timeout_Ms));

         return To_C_Status (Result);
      end;
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         return C_Frame_Error;
   end Modbus_Write_Multiple_Coils;

   function Modbus_Write_Multiple_Registers
     (Handle        : C_Master_Handle;
      Slave         : unsigned_char;
      Start_Address : unsigned_short;
      Quantity      : unsigned_short;
      Values        : access unsigned_short;
      Timeout_Ms    : int) return C_Status
   is
      Ptr : constant Master_Context_Ptr := To_Master_Ptr (Handle);
   begin
      if Ptr = null
        or else Values = null
        or else Quantity < 1
        or else Quantity > 123
        or else Timeout_Ms < 0
      then
         return C_Invalid_Request;
      end if;

      declare
         Regs   : Register_Array (0 .. Natural (Quantity) - 1);
         Result : Status;

         type C_Reg_Array is array (Natural range <>) of aliased unsigned_short
           with Convention => C;
         C_Values : C_Reg_Array (0 .. Natural (Quantity) - 1)
           with Import, Address => Values.all'Address;
      begin
         for I in Regs'Range loop
            Regs (I) := Register_Value (C_Values (I));
         end loop;

         Result := TCP_Master.Write_Multiple_Registers
           (Ptr.Ctx,
            Ada_Modbus.Unit_Id (Slave),
            Register_Address (Start_Address),
            Regs,
            Natural (Timeout_Ms));

         return To_C_Status (Result);
      end;
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         return C_Frame_Error;
   end Modbus_Write_Multiple_Registers;

   ---------------------
   --  Slave Implementation
   ---------------------

   type Slave_Callbacks_Access is access all Slave_Callbacks;

   --  Thread-local callback pointer set only during Modbus_Slave_Process
   Active_Slave_Callbacks : Slave_Callbacks_Access := null
     with Thread_Local_Storage;

   function Wrap_Read_Coils
     (Start_Address : Coil_Address;
      Quantity      : Coil_Count;
      Values        : out Coil_Array) return Status
   is
      Bytes : Byte_Array (0 .. (Natural (Quantity) + 7) / 8 - 1) :=
        [others => 0];
      type C_Byte_Array is array (Natural range <>) of aliased unsigned_char
        with Convention => C;
      C_Bytes : aliased C_Byte_Array (0 .. Bytes'Last) := [others => 0];
      Res     : C_Status;
   begin
      Values := [others => False];

      if Active_Slave_Callbacks = null or else
         Active_Slave_Callbacks.Read_Coils = null
      then
         return Exception_Illegal_Function;
      end if;

      Res := Active_Slave_Callbacks.Read_Coils
        (Active_Slave_Callbacks.User_Data,
         unsigned_short (Start_Address),
         unsigned_short (Quantity),
         C_Bytes (0)'Access);

      if Res = C_Success then
         for I in Bytes'Range loop
            Bytes (I) := Byte (C_Bytes (I));
         end loop;
         Unpack_Coils (Bytes, Values);
      end if;

      return To_Slave_Ada_Status (Res);
   end Wrap_Read_Coils;

   function Wrap_Read_Discrete_Inputs
     (Start_Address : Coil_Address;
      Quantity      : Coil_Count;
      Values        : out Coil_Array) return Status
   is
      Bytes : Byte_Array (0 .. (Natural (Quantity) + 7) / 8 - 1) :=
        [others => 0];
      type C_Byte_Array is array (Natural range <>) of aliased unsigned_char
        with Convention => C;
      C_Bytes : aliased C_Byte_Array (0 .. Bytes'Last) := [others => 0];
      Res     : C_Status;
   begin
      Values := [others => False];

      if Active_Slave_Callbacks = null or else
         Active_Slave_Callbacks.Read_Discrete_Inputs = null
      then
         return Exception_Illegal_Function;
      end if;

      Res := Active_Slave_Callbacks.Read_Discrete_Inputs
        (Active_Slave_Callbacks.User_Data,
         unsigned_short (Start_Address),
         unsigned_short (Quantity),
         C_Bytes (0)'Access);

      if Res = C_Success then
         for I in Bytes'Range loop
            Bytes (I) := Byte (C_Bytes (I));
         end loop;
         Unpack_Coils (Bytes, Values);
      end if;

      return To_Slave_Ada_Status (Res);
   end Wrap_Read_Discrete_Inputs;

   function Wrap_Read_Holding_Registers
     (Start_Address : Register_Address;
      Quantity      : Register_Count;
      Values        : out Register_Array) return Status
   is
      type C_Reg_Array is array (Natural range <>) of aliased unsigned_short
        with Convention => C;
      C_Regs : aliased C_Reg_Array (0 .. Natural (Quantity) - 1) :=
        [others => 0];
      Res    : C_Status;
   begin
      Values := [others => 0];

      if Active_Slave_Callbacks = null or else
         Active_Slave_Callbacks.Read_Holding_Registers = null
      then
         return Exception_Illegal_Function;
      end if;

      Res := Active_Slave_Callbacks.Read_Holding_Registers
        (Active_Slave_Callbacks.User_Data,
         unsigned_short (Start_Address),
         unsigned_short (Quantity),
         C_Regs (0)'Access);

      if Res = C_Success then
         for I in 0 .. Natural (Quantity) - 1 loop
            Values (Values'First + I) := Register_Value (C_Regs (I));
         end loop;
      end if;

      return To_Slave_Ada_Status (Res);
   end Wrap_Read_Holding_Registers;

   function Wrap_Read_Input_Registers
     (Start_Address : Register_Address;
      Quantity      : Register_Count;
      Values        : out Register_Array) return Status
   is
      type C_Reg_Array is array (Natural range <>) of aliased unsigned_short
        with Convention => C;
      C_Regs : aliased C_Reg_Array (0 .. Natural (Quantity) - 1) :=
        [others => 0];
      Res    : C_Status;
   begin
      Values := [others => 0];

      if Active_Slave_Callbacks = null or else
         Active_Slave_Callbacks.Read_Input_Registers = null
      then
         return Exception_Illegal_Function;
      end if;

      Res := Active_Slave_Callbacks.Read_Input_Registers
        (Active_Slave_Callbacks.User_Data,
         unsigned_short (Start_Address),
         unsigned_short (Quantity),
         C_Regs (0)'Access);

      if Res = C_Success then
         for I in 0 .. Natural (Quantity) - 1 loop
            Values (Values'First + I) := Register_Value (C_Regs (I));
         end loop;
      end if;

      return To_Slave_Ada_Status (Res);
   end Wrap_Read_Input_Registers;

   function Wrap_Write_Single_Coil
     (Address : Coil_Address;
      Value   : Coil_Value) return Status
   is
      Res : C_Status;
   begin
      if Active_Slave_Callbacks = null or else
         Active_Slave_Callbacks.Write_Single_Coil = null
      then
         return Exception_Illegal_Function;
      end if;

      Res := Active_Slave_Callbacks.Write_Single_Coil
        (Active_Slave_Callbacks.User_Data,
         unsigned_short (Address),
         (if Value then 1 else 0));

      return To_Slave_Ada_Status (Res);
   end Wrap_Write_Single_Coil;

   function Wrap_Write_Single_Register
     (Address : Register_Address;
      Value   : Register_Value) return Status
   is
      Res : C_Status;
   begin
      if Active_Slave_Callbacks = null or else
         Active_Slave_Callbacks.Write_Single_Register = null
      then
         return Exception_Illegal_Function;
      end if;

      Res := Active_Slave_Callbacks.Write_Single_Register
        (Active_Slave_Callbacks.User_Data,
         unsigned_short (Address),
         unsigned_short (Value));

      return To_Slave_Ada_Status (Res);
   end Wrap_Write_Single_Register;

   function Wrap_Write_Multiple_Coils
     (Start_Address : Coil_Address;
      Values        : Coil_Array) return Status
   is
      Bytes : Byte_Array (0 .. (Values'Length + 7) / 8 - 1) := [others => 0];
      type C_Byte_Array is array (Natural range <>) of aliased unsigned_char
        with Convention => C;
      C_Bytes : aliased C_Byte_Array (0 .. Bytes'Last) := [others => 0];
      Res     : C_Status;
   begin
      if Active_Slave_Callbacks = null or else
         Active_Slave_Callbacks.Write_Multiple_Coils = null
      then
         return Exception_Illegal_Function;
      end if;

      Pack_Coils (Values, Bytes);
      for I in Bytes'Range loop
         C_Bytes (I) := unsigned_char (Bytes (I));
      end loop;

      Res := Active_Slave_Callbacks.Write_Multiple_Coils
        (Active_Slave_Callbacks.User_Data,
         unsigned_short (Start_Address),
         unsigned_short (Values'Length),
         C_Bytes (0)'Access);

      return To_Slave_Ada_Status (Res);
   end Wrap_Write_Multiple_Coils;

   function Wrap_Write_Multiple_Registers
     (Start_Address : Register_Address;
      Values        : Register_Array) return Status
   is
      type C_Reg_Array is array (Natural range <>) of aliased unsigned_short
        with Convention => C;
      C_Regs : aliased C_Reg_Array (0 .. Values'Length - 1);
      Res    : C_Status;
   begin
      if Active_Slave_Callbacks = null or else
         Active_Slave_Callbacks.Write_Multiple_Registers = null
      then
         return Exception_Illegal_Function;
      end if;

      for I in Values'Range loop
         C_Regs (I - Values'First) := unsigned_short (Values (I));
      end loop;

      Res := Active_Slave_Callbacks.Write_Multiple_Registers
        (Active_Slave_Callbacks.User_Data,
         unsigned_short (Start_Address),
         unsigned_short (Values'Length),
         C_Regs (0)'Access);

      return To_Slave_Ada_Status (Res);
   end Wrap_Write_Multiple_Registers;

   function Modbus_Slave_Create
     (Mode      : C_Protocol_Mode;
      Unit_Id   : unsigned_char;
      Callbacks : access Slave_Callbacks) return C_Slave_Handle
   is
      use Ada_Modbus.Slave;

      Ptr      : Slave_Context_Ptr := null;
      Ada_Mode : Ada_Modbus.Slave.Protocol_Mode;
   begin
      if Callbacks = null then
         return System.Null_Address;
      end if;

      case Mode is
         when C_Mode_RTU   => Ada_Mode := Ada_Modbus.Slave.RTU;
         when C_Mode_ASCII => Ada_Mode := Ada_Modbus.Slave.ASCII;
         when C_Mode_TCP   => Ada_Mode := Ada_Modbus.Slave.TCP;
         when others       => return System.Null_Address;
      end case;

      if Mode = C_Mode_TCP then
         if Unit_Id > 247 and then Unit_Id /= 255 then
            return System.Null_Address;
         end if;
      else
         if Unit_Id < 1 or else Unit_Id > 247 then
            return System.Null_Address;
         end if;
      end if;

      Ptr := new Slave_Context_Wrapper;
      Ptr.C_Callbacks := Callbacks.all;

      Ptr.Config :=
        (Mode      => Ada_Mode,
         Unit_Id   => Ada_Modbus.Unit_Id (Unit_Id),
         Callbacks =>
           (Read_Coils               => Wrap_Read_Coils'Unrestricted_Access,
            Read_Discrete_Inputs     =>
              Wrap_Read_Discrete_Inputs'Unrestricted_Access,
            Read_Holding_Registers   =>
              Wrap_Read_Holding_Registers'Unrestricted_Access,
            Read_Input_Registers     =>
              Wrap_Read_Input_Registers'Unrestricted_Access,
            Write_Single_Coil        => Wrap_Write_Single_Coil'Unrestricted_Access,
            Write_Single_Register    =>
              Wrap_Write_Single_Register'Unrestricted_Access,
            Write_Multiple_Coils     =>
              Wrap_Write_Multiple_Coils'Unrestricted_Access,
            Write_Multiple_Registers =>
              Wrap_Write_Multiple_Registers'Unrestricted_Access,
            Read_Exception_Status    => null,
            Diagnostics              => null,
            Report_Server_Id         => null,
            Mask_Write_Register      => null,
            Read_Write_Registers     => null));

      return To_Slave_Handle (Ptr);
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         if Ptr /= null then
            Free_Slave (Ptr);
         end if;
         return System.Null_Address;
   end Modbus_Slave_Create;

   procedure Modbus_Slave_Destroy (Handle : C_Slave_Handle) is
      Ptr : Slave_Context_Ptr := To_Slave_Ptr (Handle);
   begin
      if Ptr /= null then
         Free_Slave (Ptr);
      end if;
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         null;
   end Modbus_Slave_Destroy;

   function Modbus_Slave_Process
     (Handle          : C_Slave_Handle;
      Request         : access unsigned_char;
      Request_Length  : int;
      Response        : access unsigned_char;
      Response_Size   : int) return int
   is
      Ptr     : constant Slave_Context_Ptr := To_Slave_Ptr (Handle);
      Prev_CB : constant Slave_Callbacks_Access := Active_Slave_Callbacks;
   begin
      if Ptr = null
        or else Request = null
        or else Response = null
        or else Request_Length < 1
        or else Response_Size < 1
      then
         return -1;
      end if;

      declare
         Max_Frame : constant Natural :=
           (case Ptr.Config.Mode is
               when Ada_Modbus.Slave.ASCII => 513,
               when Ada_Modbus.Slave.TCP   => 260,
               when Ada_Modbus.Slave.RTU   => 256);
      begin
         if Request_Length > int (Max_Frame) then
            return -1;
         end if;

         declare
            Req_Len   : constant Natural := Natural (Request_Length);
            Req_Buf   : Byte_Array (0 .. Req_Len - 1);
            Resp_Buf  : Byte_Array (0 .. Max_Frame - 1);
            Resp_Len  : Natural := 0;
            Send_Resp : Boolean := False;

            type C_Byte_Array is array (Natural range <>) of aliased unsigned_char
              with Convention => C;
            C_Req : C_Byte_Array (0 .. Req_Len - 1)
              with Import, Address => Request.all'Address;
            C_Resp : C_Byte_Array (0 .. Natural (Response_Size) - 1)
              with Import, Address => Response.all'Address;
         begin
            for I in Req_Buf'Range loop
               Req_Buf (I) := Byte (C_Req (I));
            end loop;

            Active_Slave_Callbacks := Ptr.C_Callbacks'Unchecked_Access;  --  adalang-analyzer: ignore Function_Side_Effect -- rationale: thread-local C callback trampoline for active call
            Ada_Modbus.Slave.Process_Request
              (Ptr.Config, Req_Buf, Req_Len, Resp_Buf, Resp_Len, Send_Resp);
            Active_Slave_Callbacks := Prev_CB;  --  adalang-analyzer: ignore Function_Side_Effect -- rationale: restore previous thread-local callback trampoline

            if not Send_Resp then
               return 0;  --  Broadcast, no response
            end if;

            if Resp_Len = 0 or else Resp_Len > Natural (Response_Size) then
               return -1;
            end if;

            for I in 0 .. Resp_Len - 1 loop
               C_Resp (I) := unsigned_char (Resp_Buf (I));
            end loop;

            return int (Resp_Len);
         end;
      end;
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         Active_Slave_Callbacks := Prev_CB;  --  adalang-analyzer: ignore Function_Side_Effect -- rationale: restore previous thread-local callback trampoline
         return -1;
   end Modbus_Slave_Process;

   function Modbus_TCP_Receive_Frame
     (Handle      : C_TCP_Handle;
      Buffer      : access unsigned_char;
      Buffer_Size : int;
      Timeout_Ms  : int;
      Length      : access int) return C_Status
   is
      Ptr : constant TCP_Connection_Ptr := To_Ptr (Handle);
   begin
      if Length /= null then
         Length.all := 0;
      end if;

      if Ptr = null
        or else Buffer = null
        or else Length = null
        or else Buffer_Size < 8
        or else Timeout_Ms < 0
      then
         return C_Invalid_Request;
      end if;

      declare
         Buf_Cap : constant Natural := Natural'Min (Natural (Buffer_Size), 260);
         Ada_Buf : Byte_Array (0 .. Buf_Cap - 1);
         Ada_Len : Natural := 0;
         Result  : Status;

         type C_Byte_Array is array (Natural range <>) of aliased unsigned_char
           with Convention => C;
         C_Buf : C_Byte_Array (0 .. Buf_Cap - 1)
           with Import, Address => Buffer.all'Address;
      begin
         Receive_Frame (Ptr.Conn, Ada_Buf, Ada_Len, Natural (Timeout_Ms), Result);

         if Result = Success then
            for I in 0 .. Ada_Len - 1 loop
               C_Buf (I) := unsigned_char (Ada_Buf (I));
            end loop;
            Length.all := int (Ada_Len);
         end if;

         return To_C_Status (Result);
      end;
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         if Length /= null then
            Length.all := 0;
         end if;
         return C_Frame_Error;
   end Modbus_TCP_Receive_Frame;

   function Modbus_TCP_Send_Frame
     (Handle : C_TCP_Handle;
      Frame  : access unsigned_char;
      Length : int) return C_Status
   is
      Ptr : constant TCP_Connection_Ptr := To_Ptr (Handle);
   begin
      if Ptr = null
        or else Frame = null
        or else Length < 1
        or else Length > 260
      then
         return C_Invalid_Request;
      end if;

      declare
         Frame_Len : constant Natural := Natural (Length);
         Ada_Frame : Byte_Array (0 .. Frame_Len - 1);
         Result    : Status;

         type C_Byte_Array is array (Natural range <>) of aliased unsigned_char
           with Convention => C;
         C_Frame : C_Byte_Array (0 .. Frame_Len - 1)
           with Import, Address => Frame.all'Address;
      begin
         for I in Ada_Frame'Range loop
            Ada_Frame (I) := Byte (C_Frame (I));
         end loop;

         Send_Frame (Ptr.Conn, Ada_Frame, Result);
         return To_C_Status (Result);
      end;
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         return C_Frame_Error;
   end Modbus_TCP_Send_Frame;

   ---------------------
   --  Utility Functions
   ---------------------

   function Modbus_Status_String
     (Status : C_Status) return Interfaces.C.Strings.chars_ptr is
   begin
      if Status >= 0 and then Status <= 16 then
         return To_Chars_Ptr (Status_Strings (Integer (Status)).all'Address);
      else
         return To_Chars_Ptr (Unknown_Status_C_Str'Address);
      end if;
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         return To_Chars_Ptr (Unknown_Status_C_Str'Address);
   end Modbus_Status_String;

   function Modbus_Version return Interfaces.C.Strings.chars_ptr is
   begin
      return To_Chars_Ptr (Version_C_Str'Address);
   exception
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: C FFI boundary must not propagate Ada exceptions
         return To_Chars_Ptr (Version_C_Str'Address);
   end Modbus_Version;

end Ada_Modbus.C_API;
