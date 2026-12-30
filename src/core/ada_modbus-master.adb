--  Ada_Modbus.Master - Implementation
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT

with Ada_Modbus.Protocol.RTU;
with Ada_Modbus.Protocol.ASCII;

package body Ada_Modbus.Master
  with SPARK_Mode => On
is

   use type Interfaces.Unsigned_16;
   use type Interfaces.Unsigned_32;
   use type Protocol.TCP.Transaction_Id;

   -----------------------------------
   -- Expected_RTU_Response_Length --
   -----------------------------------

   function Expected_RTU_Response_Length
     (Buf : Protocol.RTU.ADU_Buffer;
      Len : Natural) return Natural
   is
      FC : Byte;
   begin
      if Len < 2 then
         return 0;
      end if;

      FC := Buf (1);

      --  Exception response: Addr + (FC | 0x80) + Code + CRC16 = 5 bytes
      if (FC and 16#80#) /= 0 then
         return 5;
      end if;

      case FC is
         when 1 | 2 | 3 | 4 | 17 | 23 =>
            if Len < 3 then
               return 0;
            end if;
            return Natural'Min (5 + Natural (Buf (2)), Protocol.RTU.Max_ADU_Size);
         when 5 | 6 | 8 | 15 | 16 =>
            return 8;
         when 7 =>
            return 5;
         when 22 =>
            return 10;
         when others =>
            return 0;
      end case;
   end Expected_RTU_Response_Length;

   --------------------
   -- Has_ASCII_CRLF --
   --------------------

   function Has_ASCII_CRLF
     (Buf : Protocol.ASCII.Frame_Buffer;
      Len : Natural) return Boolean
   is
   begin
      return Len >= 2
        and then Len <= Protocol.ASCII.Max_Frame_Size
        and then Buf (Len - 2) = Protocol.ASCII.Frame_CR
        and then Buf (Len - 1) = Protocol.ASCII.Frame_LF;
   end Has_ASCII_CRLF;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize
     (Ctx       : out Master_Context;
      Config    : Master_Config;
      Transport : Transport_Context)
   is
   begin
      Ctx.Config := Config;
      Ctx.Transaction_Id := 0;
      Ctx.Transport := Transport;
   end Initialize;

   ---------------------------
   -- Execute_Transaction --
   ---------------------------

   procedure Execute_Transaction
     (Ctx        : in out Master_Context;
      Slave      : Unit_Id;
      Request    : Protocol.PDU_Buffer;
      Req_Length : Natural;
      Response   : out Protocol.PDU_Buffer;
      Resp_Len   : out Protocol.PDU_Data_Length;
      Timeout_Ms : Natural;
      Result     : out Status)
   is
      Actual_Timeout : constant Natural :=
        (if Timeout_Ms > 0 then Timeout_Ms else Ctx.Config.Default_Timeout);
      Start_Time     : Interfaces.Unsigned_32;
      Bytes_Sent     : Natural;
      Bytes_Received : Natural;
      Parse_Result   : Status;

      function Receive_Exact
        (Buf    : out Byte_Array;
         Needed : Natural) return Natural
        with Side_Effects,
             Pre  => Buf'First = 0
                     and then Buf'Last < Natural'Last
                     and then Needed = Buf'Length,
             Post => Receive_Exact'Result <= Needed
      is
         Got     : Natural := 0;
         Chunk   : Natural;
         Now     : Interfaces.Unsigned_32;
         Elapsed : Interfaces.Unsigned_32;
         Rem_Ms  : Natural;
      begin
         Buf := [others => 0];
         while Got < Needed loop
            pragma Loop_Invariant (Got < Needed);
            Now := Get_Tick_Ms;
            Elapsed := Now - Start_Time;
            if Elapsed >= Interfaces.Unsigned_32 (Actual_Timeout) then
               exit;
            end if;
            Rem_Ms := Actual_Timeout - Natural (Elapsed);
            declare
               Part_Len : constant Natural := Needed - Got;
               Part     : Byte_Array (0 .. Part_Len - 1);
            begin
               Chunk := Receive (Ctx.Transport, Part, Part_Len, Rem_Ms);
               exit when Chunk = 0;
               if Chunk > Part_Len then
                  Chunk := Part_Len;
               end if;
               for I in 0 .. Chunk - 1 loop
                  pragma Loop_Invariant (Got + I < Needed);
                  Buf (Got + I) := Part (I);
               end loop;
               Got := Got + Chunk;
            end;
         end loop;
         return Got;
      end Receive_Exact;

      procedure Receive_RTU_Frame
        (Buf      : out Protocol.RTU.ADU_Buffer;
         Received : out Natural)
        with Post => Received <= Protocol.RTU.Max_ADU_Size
      is
         Got     : Natural := 0;
         Chunk   : Natural;
         Now     : Interfaces.Unsigned_32;
         Elapsed : Interfaces.Unsigned_32;
         Rem_Ms  : Natural;
         Exp_Len : Natural;
         Want    : Natural;
      begin
         Buf := [others => 0];
         while Got < Protocol.RTU.Max_ADU_Size loop
            Now := Get_Tick_Ms;
            Elapsed := Now - Start_Time;
            if Elapsed >= Interfaces.Unsigned_32 (Actual_Timeout) then
               exit;
            end if;
            Rem_Ms := Actual_Timeout - Natural (Elapsed);
            Exp_Len := Expected_RTU_Response_Length (Buf, Got);
            if Exp_Len > Got then
               Want := Natural'Min (Exp_Len - Got, Protocol.RTU.Max_ADU_Size - Got);
            else
               Want := Protocol.RTU.Max_ADU_Size - Got;
            end if;
            declare
               Part_Len : constant Natural := Want;
               Part     : Byte_Array (0 .. Part_Len - 1);
            begin
               Chunk := Receive (Ctx.Transport, Part, Part_Len, Rem_Ms);
               exit when Chunk = 0;
               if Chunk > Part_Len then
                  Chunk := Part_Len;
               end if;
               for I in 0 .. Chunk - 1 loop
                  pragma Loop_Invariant (Got + I < Protocol.RTU.Max_ADU_Size);
                  Buf (Got + I) := Part (I);
               end loop;
               Got := Got + Chunk;
            end;
            Exp_Len := Expected_RTU_Response_Length (Buf, Got);
            exit when Exp_Len > 0 and then Got >= Exp_Len;
         end loop;
         Received := Got;
      end Receive_RTU_Frame;

      procedure Receive_ASCII_Frame
        (Buf      : out Protocol.ASCII.Frame_Buffer;
         Received : out Natural)
        with Post => Received <= Protocol.ASCII.Max_Frame_Size
      is
         Got     : Natural := 0;
         Chunk   : Natural;
         Now     : Interfaces.Unsigned_32;
         Elapsed : Interfaces.Unsigned_32;
         Rem_Ms  : Natural;
         Want    : Natural;
      begin
         Buf := [others => 0];
         while Got < Protocol.ASCII.Max_Frame_Size loop
            Now := Get_Tick_Ms;
            Elapsed := Now - Start_Time;
            if Elapsed >= Interfaces.Unsigned_32 (Actual_Timeout) then
               exit;
            end if;
            Rem_Ms := Actual_Timeout - Natural (Elapsed);
            Want := Protocol.ASCII.Max_Frame_Size - Got;
            declare
               Part_Len : constant Natural := Want;
               Part     : Byte_Array (0 .. Part_Len - 1);
            begin
               Chunk := Receive (Ctx.Transport, Part, Part_Len, Rem_Ms);
               exit when Chunk = 0;
               if Chunk > Part_Len then
                  Chunk := Part_Len;
               end if;
               for I in 0 .. Chunk - 1 loop
                  pragma Loop_Invariant (Got + I < Protocol.ASCII.Max_Frame_Size);
                  Buf (Got + I) := Part (I);
               end loop;
               Got := Got + Chunk;
            end;
            exit when Has_ASCII_CRLF (Buf, Got);
         end loop;
         Received := Got;
      end Receive_ASCII_Frame;
   begin
      Response := [others => 0];
      Resp_Len := 0;
      Result := Timeout;
      Start_Time := Get_Tick_Ms;

      case Ctx.Config.Mode is
         when RTU =>
            declare
               ADU        : Protocol.RTU.ADU_Buffer;
               ADU_Len    : Natural;
               Recv_Buf   : Protocol.RTU.ADU_Buffer;
               Recv_Slave : Unit_Id;
            begin
               --  Build RTU frame
               Protocol.RTU.Build_Frame (ADU, ADU_Len, Slave, Request, Req_Length);

               --  Send frame
               Bytes_Sent := Send (Ctx.Transport, ADU (0 .. ADU_Len - 1));
               if Bytes_Sent /= ADU_Len then
                  Result := Frame_Error;
                  return;
               end if;

               --  Skip response for broadcast
               if Slave = Broadcast_Address then
                  Result := Success;
                  return;
               end if;

               --  Accumulate response frame across fragmented serial/RTOS reads
               Receive_RTU_Frame (Recv_Buf, Bytes_Received);

               if Bytes_Received = 0 then
                  Result := Timeout;
                  return;
               end if;

               --  Parse RTU frame
               Protocol.RTU.Parse_Frame
                 (Recv_Buf, Bytes_Received, Recv_Slave, Response, Resp_Len, Parse_Result);

               if Parse_Result /= Success then
                  Resp_Len := 0;
                  Result := Parse_Result;
                  return;
               end if;

               --  Verify slave address matches
               if Recv_Slave /= Slave then
                  Resp_Len := 0;
                  Result := Invalid_Response;
                  return;
               end if;

               Result := Success;
               return;
            end;

         when ASCII =>
            declare
               Frame      : Protocol.ASCII.Frame_Buffer;
               Frame_Len  : Natural;
               Recv_Buf   : Protocol.ASCII.Frame_Buffer;
               Recv_Slave : Unit_Id;
            begin
               if 1 + 2 * (1 + Req_Length) + 4 > Protocol.ASCII.Max_Frame_Size then
                  Result := Invalid_Request;
                  return;
               end if;

               --  Build ASCII frame
               Protocol.ASCII.Build_Frame (Frame, Frame_Len, Slave, Request, Req_Length);

               --  Send frame
               Bytes_Sent := Send (Ctx.Transport, Frame (0 .. Frame_Len - 1));
               if Bytes_Sent /= Frame_Len then
                  Result := Frame_Error;
                  return;
               end if;

               --  Skip response for broadcast
               if Slave = Broadcast_Address then
                  Result := Success;
                  return;
               end if;

               --  Accumulate ASCII frame until CRLF across fragmented reads
               Receive_ASCII_Frame (Recv_Buf, Bytes_Received);

               if Bytes_Received = 0 then
                  Result := Timeout;
                  return;
               end if;

               --  Parse ASCII frame
               Protocol.ASCII.Parse_Frame
                 (Recv_Buf, Bytes_Received, Recv_Slave, Response, Resp_Len, Parse_Result);

               if Parse_Result /= Success then
                  Resp_Len := 0;
                  Result := Parse_Result;
                  return;
               end if;

               --  Verify slave address matches
               if Recv_Slave /= Slave then
                  Resp_Len := 0;
                  Result := Invalid_Response;
                  return;
               end if;

               Result := Success;
               return;
            end;

         when TCP =>
            declare
               ADU        : Protocol.TCP.ADU_Buffer;
               ADU_Len    : Natural;
               Recv_Buf   : Protocol.TCP.ADU_Buffer := [others => 0];
               Recv_Trans : Protocol.TCP.Transaction_Id;
               Recv_Unit  : Unit_Id;
            begin
               --  Increment transaction ID
               Ctx.Transaction_Id := Ctx.Transaction_Id + 1;

               --  Build TCP frame
               Protocol.TCP.Build_Frame
                 (ADU, ADU_Len, Ctx.Transaction_Id, Slave, Request, Req_Length);

               --  Send frame
               Bytes_Sent := Send (Ctx.Transport, ADU (0 .. ADU_Len - 1));
               if Bytes_Sent /= ADU_Len then
                  Result := Frame_Error;
                  return;
               end if;

               --  Note: Modbus TCP has no broadcast; Unit ID 0 is a valid address.
               --  Receive MBAP header (7 bytes) using loop for partial TCP reads.
               declare
                  Header_Buf : Byte_Array (0 .. 6);
               begin
                  Bytes_Received := Receive_Exact (Header_Buf, 7);
                  if Bytes_Received < 7 then
                     Result := Timeout;
                     return;
                  end if;
                  Recv_Buf (0 .. 6) := Header_Buf;
               end;

               --  Validate MBAP Protocol ID (must be 0x0000) and frame length
               --  before computing Remaining = Expected_Len - 7.
               if Recv_Buf (2) /= 0 or else Recv_Buf (3) /= 0 then
                  Result := Frame_Error;
                  return;
               end if;

               declare
                  Expected_Len : constant Natural := Protocol.TCP.Get_Expected_Length (Recv_Buf);
               begin
                  if Expected_Len < 8 or else Expected_Len > Protocol.TCP.Max_ADU_Size then
                     Result := Frame_Error;
                     return;
                  end if;

                  declare
                     Remaining : constant Natural := Expected_Len - 7;
                     More_Buf  : Byte_Array (0 .. Remaining - 1);
                     More_Recv : Natural;
                  begin
                     More_Recv := Receive_Exact (More_Buf, Remaining);
                     if More_Recv /= Remaining then
                        Result := Timeout;
                        return;
                     end if;

                     for I in 0 .. Remaining - 1 loop
                        pragma Loop_Invariant (7 + I < Expected_Len);
                        Recv_Buf (7 + I) := More_Buf (I);
                     end loop;
                     Bytes_Received := Expected_Len;
                  end;
               end;

               --  Parse TCP frame
               Protocol.TCP.Parse_Frame
                 (Recv_Buf, Bytes_Received, Recv_Trans, Recv_Unit, Response, Resp_Len, Parse_Result);

               if Parse_Result /= Success then
                  Resp_Len := 0;
                  Result := Parse_Result;
                  return;
               end if;

               --  Verify transaction ID matches
               if Recv_Trans /= Ctx.Transaction_Id then
                  Resp_Len := 0;
                  Result := Invalid_Response;
                  return;
               end if;

               --  Accept matching unit ID (note: some TCP gateways echo Unit ID 0 or 255)
               if Recv_Unit /= Slave and then Recv_Unit /= 0 and then Recv_Unit /= 255 then
                  Resp_Len := 0;
                  Result := Invalid_Response;
                  return;
               end if;

               Result := Success;
               return;
            end;
      end case;
   end Execute_Transaction;

   ----------------
   -- Read_Coils --
   ----------------

   function Read_Coils
     (Ctx           : in out Master_Context;
      Slave         : Unit_Id;
      Start_Address : Coil_Address;
      Quantity      : Coil_Count;
      Values        : out Coil_Array;
      Timeout_Ms    : Natural := 0) return Status
   is
      Request  : Protocol.PDU_Buffer;
      Req_Len  : Natural;
      Response : Protocol.PDU_Buffer;
      Resp_Len : Protocol.PDU_Data_Length;
      Count    : Natural;
      Result   : Status;
   begin
      Values := [others => False];

      if Ctx.Config.Mode /= TCP and then Slave = Broadcast_Address then
         return Invalid_Request;
      end if;

      if Values'First > Values'Last
        or else Values'Last - Values'First < Natural (Quantity) - 1
      then
         return Buffer_Too_Small;
      end if;

      --  Build request PDU
      Protocol.Encode_Read_Bits_Request
        (Request, Req_Len, FC_Read_Coils, Start_Address, Quantity);

      --  Execute transaction
      Execute_Transaction
        (Ctx, Slave, Request, Req_Len, Response, Resp_Len, Timeout_Ms, Result);

      if Result /= Success then
         return Result;
      end if;

      --  Decode response into exact slice for Quantity
      Protocol.Decode_Read_Bits_Response
        (Response, Resp_Len,
         Values (Values'First .. Values'First + (Natural (Quantity) - 1)),
         Count, Result);

      if Result = Success then
         if Function_Code (Response (0)) /= FC_Read_Coils
           or else Count < Natural (Quantity)
         then
            return Invalid_Response;
         end if;
      end if;

      return Result;
   end Read_Coils;

   ---------------------------
   -- Read_Discrete_Inputs --
   ---------------------------

   function Read_Discrete_Inputs
     (Ctx           : in out Master_Context;
      Slave         : Unit_Id;
      Start_Address : Coil_Address;
      Quantity      : Coil_Count;
      Values        : out Coil_Array;
      Timeout_Ms    : Natural := 0) return Status
   is
      Request  : Protocol.PDU_Buffer;
      Req_Len  : Natural;
      Response : Protocol.PDU_Buffer;
      Resp_Len : Protocol.PDU_Data_Length;
      Count    : Natural;
      Result   : Status;
   begin
      Values := [others => False];

      if Ctx.Config.Mode /= TCP and then Slave = Broadcast_Address then
         return Invalid_Request;
      end if;

      if Values'First > Values'Last
        or else Values'Last - Values'First < Natural (Quantity) - 1
      then
         return Buffer_Too_Small;
      end if;

      Protocol.Encode_Read_Bits_Request
        (Request, Req_Len, FC_Read_Discrete_Inputs, Start_Address, Quantity);

      Execute_Transaction
        (Ctx, Slave, Request, Req_Len, Response, Resp_Len, Timeout_Ms, Result);

      if Result /= Success then
         return Result;
      end if;

      Protocol.Decode_Read_Bits_Response
        (Response, Resp_Len,
         Values (Values'First .. Values'First + (Natural (Quantity) - 1)),
         Count, Result);

      if Result = Success then
         if Function_Code (Response (0)) /= FC_Read_Discrete_Inputs
           or else Count < Natural (Quantity)
         then
            return Invalid_Response;
         end if;
      end if;

      return Result;
   end Read_Discrete_Inputs;

   ----------------------------
   -- Read_Holding_Registers --
   ----------------------------

   function Read_Holding_Registers
     (Ctx           : in out Master_Context;
      Slave         : Unit_Id;
      Start_Address : Register_Address;
      Quantity      : Register_Count;
      Values        : out Register_Array;
      Timeout_Ms    : Natural := 0) return Status
   is
      Request  : Protocol.PDU_Buffer;
      Req_Len  : Natural;
      Response : Protocol.PDU_Buffer;
      Resp_Len : Protocol.PDU_Data_Length;
      Count    : Natural;
      Result   : Status;
   begin
      Values := [others => 0];

      if Ctx.Config.Mode /= TCP and then Slave = Broadcast_Address then
         return Invalid_Request;
      end if;

      if Values'First > Values'Last
        or else Values'Last - Values'First < Natural (Quantity) - 1
      then
         return Buffer_Too_Small;
      end if;

      Protocol.Encode_Read_Registers_Request
        (Request, Req_Len, FC_Read_Holding_Registers, Start_Address, Quantity);

      Execute_Transaction
        (Ctx, Slave, Request, Req_Len, Response, Resp_Len, Timeout_Ms, Result);

      if Result /= Success then
         return Result;
      end if;

      Protocol.Decode_Read_Registers_Response
        (Response, Resp_Len,
         Values (Values'First .. Values'First + (Natural (Quantity) - 1)),
         Count, Result);

      if Result = Success then
         if Function_Code (Response (0)) /= FC_Read_Holding_Registers
           or else Count /= Natural (Quantity)
         then
            return Invalid_Response;
         end if;
      end if;

      return Result;
   end Read_Holding_Registers;

   --------------------------
   -- Read_Input_Registers --
   --------------------------

   function Read_Input_Registers
     (Ctx           : in out Master_Context;
      Slave         : Unit_Id;
      Start_Address : Register_Address;
      Quantity      : Register_Count;
      Values        : out Register_Array;
      Timeout_Ms    : Natural := 0) return Status
   is
      Request  : Protocol.PDU_Buffer;
      Req_Len  : Natural;
      Response : Protocol.PDU_Buffer;
      Resp_Len : Protocol.PDU_Data_Length;
      Count    : Natural;
      Result   : Status;
   begin
      Values := [others => 0];

      if Ctx.Config.Mode /= TCP and then Slave = Broadcast_Address then
         return Invalid_Request;
      end if;

      if Values'First > Values'Last
        or else Values'Last - Values'First < Natural (Quantity) - 1
      then
         return Buffer_Too_Small;
      end if;

      Protocol.Encode_Read_Registers_Request
        (Request, Req_Len, FC_Read_Input_Registers, Start_Address, Quantity);

      Execute_Transaction
        (Ctx, Slave, Request, Req_Len, Response, Resp_Len, Timeout_Ms, Result);

      if Result /= Success then
         return Result;
      end if;

      Protocol.Decode_Read_Registers_Response
        (Response, Resp_Len,
         Values (Values'First .. Values'First + (Natural (Quantity) - 1)),
         Count, Result);

      if Result = Success then
         if Function_Code (Response (0)) /= FC_Read_Input_Registers
           or else Count /= Natural (Quantity)
         then
            return Invalid_Response;
         end if;
      end if;

      return Result;
   end Read_Input_Registers;

   -----------------------
   -- Write_Single_Coil --
   -----------------------

   function Write_Single_Coil
     (Ctx        : in out Master_Context;
      Slave      : Unit_Id;
      Address    : Coil_Address;
      Value      : Coil_Value;
      Timeout_Ms : Natural := 0) return Status
   is
      Request   : Protocol.PDU_Buffer;
      Req_Len   : Natural;
      Response  : Protocol.PDU_Buffer;
      Resp_Len  : Protocol.PDU_Data_Length;
      Resp_Addr : Register_Address;
      Resp_Val  : Register_Value;
      Result    : Status;
   begin
      Protocol.Encode_Write_Single_Coil_Request (Request, Req_Len, Address, Value);

      Execute_Transaction
        (Ctx, Slave, Request, Req_Len, Response, Resp_Len, Timeout_Ms, Result);

      if Result /= Success then
         return Result;
      end if;

      --  For broadcast, no response expected
      if Ctx.Config.Mode /= TCP and then Slave = Broadcast_Address then
         return Success;
      end if;

      Protocol.Decode_Write_Single_Response (Response, Resp_Len, Resp_Addr, Resp_Val, Result);

      if Result = Success then
         if Function_Code (Response (0)) /= FC_Write_Single_Coil
           or else Resp_Addr /= Register_Address (Address)
           or else Resp_Val /= (if Value then 16#FF00# else 16#0000#)
         then
            return Invalid_Response;
         end if;
      end if;

      return Result;
   end Write_Single_Coil;

   ---------------------------
   -- Write_Single_Register --
   ---------------------------

   function Write_Single_Register
     (Ctx        : in out Master_Context;
      Slave      : Unit_Id;
      Address    : Register_Address;
      Value      : Register_Value;
      Timeout_Ms : Natural := 0) return Status
   is
      Request   : Protocol.PDU_Buffer;
      Req_Len   : Natural;
      Response  : Protocol.PDU_Buffer;
      Resp_Len  : Protocol.PDU_Data_Length;
      Resp_Addr : Register_Address;
      Resp_Val  : Register_Value;
      Result    : Status;
   begin
      Protocol.Encode_Write_Single_Register_Request (Request, Req_Len, Address, Value);

      Execute_Transaction
        (Ctx, Slave, Request, Req_Len, Response, Resp_Len, Timeout_Ms, Result);

      if Result /= Success then
         return Result;
      end if;

      if Ctx.Config.Mode /= TCP and then Slave = Broadcast_Address then
         return Success;
      end if;

      Protocol.Decode_Write_Single_Response (Response, Resp_Len, Resp_Addr, Resp_Val, Result);

      if Result = Success then
         if Function_Code (Response (0)) /= FC_Write_Single_Register
           or else Resp_Addr /= Address
           or else Resp_Val /= Value
         then
            return Invalid_Response;
         end if;
      end if;

      return Result;
   end Write_Single_Register;

   --------------------------
   -- Write_Multiple_Coils --
   --------------------------

   function Write_Multiple_Coils
     (Ctx           : in out Master_Context;
      Slave         : Unit_Id;
      Start_Address : Coil_Address;
      Values        : Coil_Array;
      Timeout_Ms    : Natural := 0) return Status
   is
      Request   : Protocol.PDU_Buffer;
      Req_Len   : Natural;
      Response  : Protocol.PDU_Buffer;
      Resp_Len  : Protocol.PDU_Data_Length;
      Resp_Addr : Register_Address;
      Resp_Qty  : Natural;
      Result    : Status;
   begin
      if Values'Length not in 1 .. 1968 then
         return Invalid_Request;
      end if;

      Protocol.Encode_Write_Multiple_Coils_Request (Request, Req_Len, Start_Address, Values);

      Execute_Transaction
        (Ctx, Slave, Request, Req_Len, Response, Resp_Len, Timeout_Ms, Result);

      if Result /= Success then
         return Result;
      end if;

      if Ctx.Config.Mode /= TCP and then Slave = Broadcast_Address then
         return Success;
      end if;

      Protocol.Decode_Write_Multiple_Response (Response, Resp_Len, Resp_Addr, Resp_Qty, Result);

      if Result = Success then
         if Function_Code (Response (0)) /= FC_Write_Multiple_Coils
           or else Resp_Addr /= Register_Address (Start_Address)
           or else Resp_Qty /= Values'Length
         then
            return Invalid_Response;
         end if;
      end if;

      return Result;
   end Write_Multiple_Coils;

   ------------------------------
   -- Write_Multiple_Registers --
   ------------------------------

   function Write_Multiple_Registers
     (Ctx           : in out Master_Context;
      Slave         : Unit_Id;
      Start_Address : Register_Address;
      Values        : Register_Array;
      Timeout_Ms    : Natural := 0) return Status
   is
      Request   : Protocol.PDU_Buffer;
      Req_Len   : Natural;
      Response  : Protocol.PDU_Buffer;
      Resp_Len  : Protocol.PDU_Data_Length;
      Resp_Addr : Register_Address;
      Resp_Qty  : Natural;
      Result    : Status;
   begin
      if Values'Length not in 1 .. 123 then
         return Invalid_Request;
      end if;

      Protocol.Encode_Write_Multiple_Registers_Request (Request, Req_Len, Start_Address, Values);

      Execute_Transaction
        (Ctx, Slave, Request, Req_Len, Response, Resp_Len, Timeout_Ms, Result);

      if Result /= Success then
         return Result;
      end if;

      if Ctx.Config.Mode /= TCP and then Slave = Broadcast_Address then
         return Success;
      end if;

      Protocol.Decode_Write_Multiple_Response (Response, Resp_Len, Resp_Addr, Resp_Qty, Result);

      if Result = Success then
         if Function_Code (Response (0)) /= FC_Write_Multiple_Registers
           or else Resp_Addr /= Start_Address
           or else Resp_Qty /= Values'Length
         then
            return Invalid_Response;
         end if;
      end if;

      return Result;
   end Write_Multiple_Registers;

   ---------------------------
   -- Read_Exception_Status --
   ---------------------------

   function Read_Exception_Status
     (Ctx              : in out Master_Context;
      Slave            : Unit_Id;
      Exception_Status : out Byte;
      Timeout_Ms       : Natural := 0) return Status
   is
      Request  : Protocol.PDU_Buffer;
      Req_Len  : Natural;
      Response : Protocol.PDU_Buffer;
      Resp_Len : Protocol.PDU_Data_Length;
      Result   : Status;
   begin
      Exception_Status := 0;

      if Ctx.Config.Mode /= TCP and then Slave = Broadcast_Address then
         return Invalid_Request;
      end if;

      Protocol.Encode_Read_Exception_Status_Request (Request, Req_Len);

      Execute_Transaction
        (Ctx, Slave, Request, Req_Len, Response, Resp_Len, Timeout_Ms, Result);

      if Result /= Success then
         return Result;
      end if;

      Protocol.Decode_Read_Exception_Status_Response
        (Response, Resp_Len, Exception_Status, Result);

      if Result = Success and then Function_Code (Response (0)) /= FC_Read_Exception_Status then
         return Invalid_Response;
      end if;

      return Result;
   end Read_Exception_Status;

   -----------------
   -- Diagnostics --
   -----------------

   function Diagnostics
     (Ctx          : in out Master_Context;
      Slave        : Unit_Id;
      Sub_Function : Interfaces.Unsigned_16;
      Data_In      : Interfaces.Unsigned_16;
      Data_Out     : out Interfaces.Unsigned_16;
      Timeout_Ms   : Natural := 0) return Status
   is
      Request  : Protocol.PDU_Buffer;
      Req_Len  : Natural;
      Response : Protocol.PDU_Buffer;
      Resp_Len : Protocol.PDU_Data_Length;
      Resp_Sub : Interfaces.Unsigned_16;
      Result   : Status;
   begin
      Data_Out := 0;

      if Ctx.Config.Mode /= TCP and then Slave = Broadcast_Address then
         return Invalid_Request;
      end if;

      Protocol.Encode_Diagnostics_Request (Request, Req_Len, Sub_Function, Data_In);

      Execute_Transaction
        (Ctx, Slave, Request, Req_Len, Response, Resp_Len, Timeout_Ms, Result);

      if Result /= Success then
         return Result;
      end if;

      Protocol.Decode_Diagnostics_Response (Response, Resp_Len, Resp_Sub, Data_Out, Result);

      if Result = Success then
         if Function_Code (Response (0)) /= FC_Diagnostics
           or else Resp_Sub /= Sub_Function
         then
            return Invalid_Response;
         end if;
      end if;

      return Result;
   end Diagnostics;

   ----------------------
   -- Report_Server_Id --
   ----------------------

   function Report_Server_Id
     (Ctx           : in out Master_Context;
      Slave         : Unit_Id;
      Server_Id     : out Byte;
      Run_Indicator : out Boolean;
      Add_Data      : out Byte_Array;
      Add_Data_Len  : out Natural;
      Timeout_Ms    : Natural := 0) return Status
   is
      Request  : Protocol.PDU_Buffer;
      Req_Len  : Natural;
      Response : Protocol.PDU_Buffer;
      Resp_Len : Protocol.PDU_Data_Length;
      Result   : Status;
   begin
      Server_Id := 0;
      Run_Indicator := False;
      Add_Data := [others => 0];
      Add_Data_Len := 0;

      if Ctx.Config.Mode /= TCP and then Slave = Broadcast_Address then
         return Invalid_Request;
      end if;

      Protocol.Encode_Report_Server_Id_Request (Request, Req_Len);

      Execute_Transaction
        (Ctx, Slave, Request, Req_Len, Response, Resp_Len, Timeout_Ms, Result);

      if Result /= Success then
         return Result;
      end if;

      if Add_Data'First > Add_Data'Last then
         declare
            Empty : Byte_Array (0 .. -1) := [];
         begin
            Protocol.Decode_Report_Server_Id_Response
              (Response, Resp_Len, Server_Id, Run_Indicator, Empty, Add_Data_Len, Result);  --  adalang-analyzer: ignore Dead_Store -- rationale: caller supplied zero-length Add_Data buffer
         end;
      else
         declare
            Span      : constant Natural := Add_Data'Last - Add_Data'First;
            Slice_Len : constant Natural :=
              (if Span >= Protocol.Max_PDU_Size - 1
               then Protocol.Max_PDU_Size
               else Span + 1);
         begin
            Protocol.Decode_Report_Server_Id_Response
              (Response, Resp_Len, Server_Id, Run_Indicator,
               Add_Data (Add_Data'First .. Add_Data'First + (Slice_Len - 1)),
               Add_Data_Len, Result);
         end;
      end if;

      if Result = Success and then Function_Code (Response (0)) /= FC_Report_Server_Id then
         return Invalid_Response;
      end if;

      return Result;
   end Report_Server_Id;

   -------------------------
   -- Mask_Write_Register --
   -------------------------

   function Mask_Write_Register
     (Ctx        : in out Master_Context;
      Slave      : Unit_Id;
      Address    : Register_Address;
      And_Mask   : Register_Value;
      Or_Mask    : Register_Value;
      Timeout_Ms : Natural := 0) return Status
   is
      Request   : Protocol.PDU_Buffer;
      Req_Len   : Natural;
      Response  : Protocol.PDU_Buffer;
      Resp_Len  : Protocol.PDU_Data_Length;
      Resp_Addr : Register_Address;
      Resp_And  : Register_Value;
      Resp_Or   : Register_Value;
      Result    : Status;
   begin
      Protocol.Encode_Mask_Write_Register_Request
        (Request, Req_Len, Address, And_Mask, Or_Mask);

      Execute_Transaction
        (Ctx, Slave, Request, Req_Len, Response, Resp_Len, Timeout_Ms, Result);

      if Result /= Success then
         return Result;
      end if;

      if Ctx.Config.Mode /= TCP and then Slave = Broadcast_Address then
         return Success;
      end if;

      Protocol.Decode_Mask_Write_Register_Response
        (Response, Resp_Len, Resp_Addr, Resp_And, Resp_Or, Result);

      if Result = Success then
         if Function_Code (Response (0)) /= FC_Mask_Write_Register
           or else Resp_Addr /= Address
           or else Resp_And /= And_Mask
           or else Resp_Or /= Or_Mask
         then
            return Invalid_Response;
         end if;
      end if;

      return Result;
   end Mask_Write_Register;

   ----------------------------------
   -- Read_Write_Multiple_Registers --
   ----------------------------------

   function Read_Write_Multiple_Registers
     (Ctx            : in out Master_Context;
      Slave          : Unit_Id;
      Read_Start     : Register_Address;
      Read_Quantity  : Register_Count;
      Read_Values    : out Register_Array;
      Write_Start    : Register_Address;
      Write_Values   : Register_Array;
      Timeout_Ms     : Natural := 0) return Status
   is
      Request  : Protocol.PDU_Buffer;
      Req_Len  : Natural;
      Response : Protocol.PDU_Buffer;
      Resp_Len : Protocol.PDU_Data_Length;
      Count    : Natural;
      Result   : Status;
   begin
      Read_Values := [others => 0];

      if Ctx.Config.Mode /= TCP and then Slave = Broadcast_Address then
         return Invalid_Request;
      end if;

      if Write_Values'Length not in 1 .. 121 then
         return Invalid_Request;
      end if;

      if Read_Values'First > Read_Values'Last
        or else Read_Values'Last - Read_Values'First < Natural (Read_Quantity) - 1
      then
         return Buffer_Too_Small;
      end if;

      Protocol.Encode_Read_Write_Registers_Request
        (Request, Req_Len, Read_Start, Read_Quantity, Write_Start, Write_Values);

      Execute_Transaction
        (Ctx, Slave, Request, Req_Len, Response, Resp_Len, Timeout_Ms, Result);

      if Result /= Success then
         return Result;
      end if;

      Protocol.Decode_Read_Write_Registers_Response
        (Response, Resp_Len,
         Read_Values (Read_Values'First .. Read_Values'First + (Natural (Read_Quantity) - 1)),
         Count, Result);

      if Result = Success then
         if Function_Code (Response (0)) /= FC_Read_Write_Multiple_Registers
           or else Count /= Natural (Read_Quantity)
         then
            return Invalid_Response;
         end if;
      end if;

      return Result;
   end Read_Write_Multiple_Registers;

end Ada_Modbus.Master;
