--  Ada_Modbus.Master.Async - Implementation
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT

with Ada_Modbus.Protocol;
with Ada_Modbus.Protocol.RTU;
with Ada_Modbus.Protocol.ASCII;
with Ada_Modbus.Protocol.TCP;

package body Ada_Modbus.Master.Async is

   use type Protocol.TCP.Transaction_Id;

   --  Forward declarations
   procedure Process_Response
     (Ctx      : in out Async_Context;
      Handle   : Request_Handle;
      PDU      : Protocol.PDU_Buffer;
      PDU_Len  : Natural;
      Result   : in out Status);

   ------------------------
   -- To_Response_Status --
   ------------------------

   function To_Response_Status (S : Status) return Response_Status is
   begin
      case S is
         when Success =>
            return Response_Success;
         when Timeout =>
            return Response_Timeout;
         when Exception_Illegal_Function |
              Exception_Illegal_Address |
              Exception_Illegal_Value |
              Exception_Slave_Failure |
              Exception_Acknowledge |
              Exception_Slave_Busy |
              Exception_Gateway_Path |
              Exception_Gateway_Target =>
            return Response_Exception;
         when others =>
            return Response_Error;
      end case;
   end To_Response_Status;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize
     (Ctx    : out Async_Context;
      Master : Master_Context)
   is
   begin
      Ctx.Master := Master;
      Ctx.Pending := [others => (State => Empty, others => <>)];
      Ctx.Recv_Buffer := [others => 0];
      Ctx.Recv_Index := 0;
   end Initialize;

   -------------------
   -- Has_Free_Slot --
   -------------------

   function Has_Free_Slot (Ctx : Async_Context) return Boolean is
   begin
      for I in Ctx.Pending'Range loop
         if Ctx.Pending (I).State = Empty then
            return True;
         end if;
      end loop;
      return False;
   end Has_Free_Slot;

   -------------------
   -- Pending_Count --
   -------------------

   function Pending_Count (Ctx : Async_Context) return Natural is
      Count : Natural := 0;
   begin
      for I in Ctx.Pending'Range loop
         if Ctx.Pending (I).State /= Empty then
            Count := Count + 1;
         end if;
      end loop;
      return Count;
   end Pending_Count;

   ----------------------
   -- Find_Free_Slot   --
   ----------------------

   function Find_Free_Slot (Ctx : Async_Context) return Request_Handle is
   begin
      for I in Ctx.Pending'Range loop
         if Ctx.Pending (I).State = Empty then
            return I;
         end if;
      end loop;
      --  No free slot - return first (caller should check Has_Free_Slot)
      return Ctx.Pending'First;
   end Find_Free_Slot;

   --------------------------------
   -- Send_Request (internal)   --
   --------------------------------

   function Send_Request
     (Ctx      : in out Async_Context;
      Slave    : Unit_Id;
      Request  : Protocol.PDU_Buffer;
      Req_Len  : Natural;
      Trans_Id : out Protocol.TCP.Transaction_Id) return Boolean
   is
      Bytes_Sent : Natural;
   begin
      Trans_Id := 0;
      case Ctx.Master.Config.Mode is
         when RTU =>
            declare
               ADU : Protocol.RTU.ADU_Buffer;
               ADU_Len : Natural;
            begin
               Protocol.RTU.Build_Frame (ADU, ADU_Len, Slave, Request, Req_Len);
               Bytes_Sent := Send (Ctx.Master.Transport, ADU (0 .. ADU_Len - 1));
               return Bytes_Sent = ADU_Len;
            end;

         when ASCII =>
            declare
               Frame : Protocol.ASCII.Frame_Buffer;
               Frame_Len : Natural;
            begin
               Protocol.ASCII.Build_Frame (Frame, Frame_Len, Slave, Request, Req_Len);
               Bytes_Sent := Send (Ctx.Master.Transport, Frame (0 .. Frame_Len - 1));
               return Bytes_Sent = Frame_Len;
            end;

         when TCP =>
            declare
               ADU : Protocol.TCP.ADU_Buffer;
               ADU_Len : Natural;
            begin
               Ctx.Master.Transaction_Id := Ctx.Master.Transaction_Id + 1;
               Trans_Id := Ctx.Master.Transaction_Id;
               Protocol.TCP.Build_Frame
                 (ADU, ADU_Len, Trans_Id, Slave, Request, Req_Len);
               Bytes_Sent := Send (Ctx.Master.Transport, ADU (0 .. ADU_Len - 1));
               return Bytes_Sent = ADU_Len;
            end;
      end case;
   end Send_Request;

   ------------------------------------
   -- Read_Holding_Registers_Async   --
   ------------------------------------

   function Read_Holding_Registers_Async
     (Ctx           : in out Async_Context;
      Slave         : Unit_Id;
      Start_Address : Register_Address;
      Quantity      : Register_Count;
      On_Response   : Read_Registers_Callback;
      Handle        : out Request_Handle;
      Timeout_Ms    : Natural := 0) return Boolean
   is
      Request  : Protocol.PDU_Buffer;
      Req_Len  : Natural;
      Trans_Id : Protocol.TCP.Transaction_Id;
      Actual_Timeout : constant Natural :=
        (if Timeout_Ms > 0 then Timeout_Ms else Ctx.Master.Config.Default_Timeout);
   begin
      Handle := Request_Handle'First;

      if Ctx.Master.Config.Mode /= TCP and then Slave = Broadcast_Address then
         return False;
      end if;

      if not Has_Free_Slot (Ctx) then
         return False;
      end if;

      Handle := Find_Free_Slot (Ctx);

      --  Build request PDU
      Protocol.Encode_Read_Registers_Request
        (Request, Req_Len, FC_Read_Holding_Registers, Start_Address, Quantity);

      --  Send request
      if not Send_Request (Ctx, Slave, Request, Req_Len, Trans_Id) then
         return False;
      end if;

      --  Store pending state
      Ctx.Pending (Handle) := (
         State          => Awaiting_Response,
         Req_Type       => Read_Holding_Regs,
         Slave          => Slave,
         Start_Time_Ms  => Get_Tick_Ms,
         Timeout_Ms     => Actual_Timeout,
         Transaction_Id => Trans_Id,
         On_Registers   => On_Response,
         On_Bits        => null,
         On_Write       => null,
         Expected_Qty   => Natural (Quantity)
      );

      return True;
   end Read_Holding_Registers_Async;

   ----------------------------------
   -- Read_Input_Registers_Async   --
   ----------------------------------

   function Read_Input_Registers_Async
     (Ctx           : in out Async_Context;
      Slave         : Unit_Id;
      Start_Address : Register_Address;
      Quantity      : Register_Count;
      On_Response   : Read_Registers_Callback;
      Handle        : out Request_Handle;
      Timeout_Ms    : Natural := 0) return Boolean
   is
      Request  : Protocol.PDU_Buffer;
      Req_Len  : Natural;
      Trans_Id : Protocol.TCP.Transaction_Id;
      Actual_Timeout : constant Natural :=
        (if Timeout_Ms > 0 then Timeout_Ms else Ctx.Master.Config.Default_Timeout);
   begin
      Handle := Request_Handle'First;

      if Ctx.Master.Config.Mode /= TCP and then Slave = Broadcast_Address then
         return False;
      end if;

      if not Has_Free_Slot (Ctx) then
         return False;
      end if;

      Handle := Find_Free_Slot (Ctx);

      Protocol.Encode_Read_Registers_Request
        (Request, Req_Len, FC_Read_Input_Registers, Start_Address, Quantity);

      if not Send_Request (Ctx, Slave, Request, Req_Len, Trans_Id) then
         return False;
      end if;

      Ctx.Pending (Handle) := (
         State          => Awaiting_Response,
         Req_Type       => Read_Input_Regs,
         Slave          => Slave,
         Start_Time_Ms  => Get_Tick_Ms,
         Timeout_Ms     => Actual_Timeout,
         Transaction_Id => Trans_Id,
         On_Registers   => On_Response,
         On_Bits        => null,
         On_Write       => null,
         Expected_Qty   => Natural (Quantity)
      );

      return True;
   end Read_Input_Registers_Async;

   -----------------------
   -- Read_Coils_Async --
   -----------------------

   function Read_Coils_Async
     (Ctx           : in out Async_Context;
      Slave         : Unit_Id;
      Start_Address : Coil_Address;
      Quantity      : Coil_Count;
      On_Response   : Read_Bits_Callback;
      Handle        : out Request_Handle;
      Timeout_Ms    : Natural := 0) return Boolean
   is
      Request  : Protocol.PDU_Buffer;
      Req_Len  : Natural;
      Trans_Id : Protocol.TCP.Transaction_Id;
      Actual_Timeout : constant Natural :=
        (if Timeout_Ms > 0 then Timeout_Ms else Ctx.Master.Config.Default_Timeout);
   begin
      Handle := Request_Handle'First;

      if Ctx.Master.Config.Mode /= TCP and then Slave = Broadcast_Address then
         return False;
      end if;

      if not Has_Free_Slot (Ctx) then
         return False;
      end if;

      Handle := Find_Free_Slot (Ctx);

      Protocol.Encode_Read_Bits_Request
        (Request, Req_Len, FC_Read_Coils, Start_Address, Quantity);

      if not Send_Request (Ctx, Slave, Request, Req_Len, Trans_Id) then
         return False;
      end if;

      Ctx.Pending (Handle) := (
         State          => Awaiting_Response,
         Req_Type       => Read_Coils_Type,
         Slave          => Slave,
         Start_Time_Ms  => Get_Tick_Ms,
         Timeout_Ms     => Actual_Timeout,
         Transaction_Id => Trans_Id,
         On_Registers   => null,
         On_Bits        => On_Response,
         On_Write       => null,
         Expected_Qty   => Natural (Quantity)
      );

      return True;
   end Read_Coils_Async;

   ---------------------------------
   -- Read_Discrete_Inputs_Async --
   ---------------------------------

   function Read_Discrete_Inputs_Async
     (Ctx           : in out Async_Context;
      Slave         : Unit_Id;
      Start_Address : Coil_Address;
      Quantity      : Coil_Count;
      On_Response   : Read_Bits_Callback;
      Handle        : out Request_Handle;
      Timeout_Ms    : Natural := 0) return Boolean
   is
      Request  : Protocol.PDU_Buffer;
      Req_Len  : Natural;
      Trans_Id : Protocol.TCP.Transaction_Id;
      Actual_Timeout : constant Natural :=
        (if Timeout_Ms > 0 then Timeout_Ms else Ctx.Master.Config.Default_Timeout);
   begin
      Handle := Request_Handle'First;

      if Ctx.Master.Config.Mode /= TCP and then Slave = Broadcast_Address then
         return False;
      end if;

      if not Has_Free_Slot (Ctx) then
         return False;
      end if;

      Handle := Find_Free_Slot (Ctx);

      Protocol.Encode_Read_Bits_Request
        (Request, Req_Len, FC_Read_Discrete_Inputs, Start_Address, Quantity);

      if not Send_Request (Ctx, Slave, Request, Req_Len, Trans_Id) then
         return False;
      end if;

      Ctx.Pending (Handle) := (
         State          => Awaiting_Response,
         Req_Type       => Read_Discrete_Type,
         Slave          => Slave,
         Start_Time_Ms  => Get_Tick_Ms,
         Timeout_Ms     => Actual_Timeout,
         Transaction_Id => Trans_Id,
         On_Registers   => null,
         On_Bits        => On_Response,
         On_Write       => null,
         Expected_Qty   => Natural (Quantity)
      );

      return True;
   end Read_Discrete_Inputs_Async;

   ------------------------------
   -- Write_Single_Coil_Async --
   ------------------------------

   function Write_Single_Coil_Async
     (Ctx        : in out Async_Context;
      Slave      : Unit_Id;
      Address    : Coil_Address;
      Value      : Coil_Value;
      On_Response : Write_Callback;
      Handle     : out Request_Handle;
      Timeout_Ms : Natural := 0) return Boolean
   is
      Request  : Protocol.PDU_Buffer;
      Req_Len  : Natural;
      Trans_Id : Protocol.TCP.Transaction_Id;
      Actual_Timeout : constant Natural :=
        (if Timeout_Ms > 0 then Timeout_Ms else Ctx.Master.Config.Default_Timeout);
   begin
      Handle := Request_Handle'First;

      if not Has_Free_Slot (Ctx) then
         return False;
      end if;

      Handle := Find_Free_Slot (Ctx);

      Protocol.Encode_Write_Single_Coil_Request (Request, Req_Len, Address, Value);

      if not Send_Request (Ctx, Slave, Request, Req_Len, Trans_Id) then
         return False;
      end if;

      --  RTU/ASCII broadcast expects no response; complete immediately.
      if Ctx.Master.Config.Mode /= TCP and then Slave = Broadcast_Address then
         if On_Response /= null then
            On_Response (Handle, Response_Success, Slave, 0);
         end if;
         return True;
      end if;

      Ctx.Pending (Handle) := (
         State          => Awaiting_Response,
         Req_Type       => Write_Single_Coil_Type,
         Slave          => Slave,
         Start_Time_Ms  => Get_Tick_Ms,
         Timeout_Ms     => Actual_Timeout,
         Transaction_Id => Trans_Id,
         On_Registers   => null,
         On_Bits        => null,
         On_Write       => On_Response,
         Expected_Qty   => 0
      );

      return True;
   end Write_Single_Coil_Async;

   ----------------------------------
   -- Write_Single_Register_Async --
   ----------------------------------

   function Write_Single_Register_Async
     (Ctx        : in out Async_Context;
      Slave      : Unit_Id;
      Address    : Register_Address;
      Value      : Register_Value;
      On_Response : Write_Callback;
      Handle     : out Request_Handle;
      Timeout_Ms : Natural := 0) return Boolean
   is
      Request  : Protocol.PDU_Buffer;
      Req_Len  : Natural;
      Trans_Id : Protocol.TCP.Transaction_Id;
      Actual_Timeout : constant Natural :=
        (if Timeout_Ms > 0 then Timeout_Ms else Ctx.Master.Config.Default_Timeout);
   begin
      Handle := Request_Handle'First;

      if not Has_Free_Slot (Ctx) then
         return False;
      end if;

      Handle := Find_Free_Slot (Ctx);

      Protocol.Encode_Write_Single_Register_Request (Request, Req_Len, Address, Value);

      if not Send_Request (Ctx, Slave, Request, Req_Len, Trans_Id) then
         return False;
      end if;

      if Ctx.Master.Config.Mode /= TCP and then Slave = Broadcast_Address then
         if On_Response /= null then
            On_Response (Handle, Response_Success, Slave, 0);
         end if;
         return True;
      end if;

      Ctx.Pending (Handle) := (
         State          => Awaiting_Response,
         Req_Type       => Write_Single_Reg,
         Slave          => Slave,
         Start_Time_Ms  => Get_Tick_Ms,
         Timeout_Ms     => Actual_Timeout,
         Transaction_Id => Trans_Id,
         On_Registers   => null,
         On_Bits        => null,
         On_Write       => On_Response,
         Expected_Qty   => 0
      );

      return True;
   end Write_Single_Register_Async;

   --------------------------------
   -- Write_Multiple_Coils_Async --
   --------------------------------

   function Write_Multiple_Coils_Async
     (Ctx           : in out Async_Context;
      Slave         : Unit_Id;
      Start_Address : Coil_Address;
      Values        : Coil_Array;
      On_Response   : Write_Callback;
      Handle        : out Request_Handle;
      Timeout_Ms    : Natural := 0) return Boolean
   is
      Request  : Protocol.PDU_Buffer;
      Req_Len  : Natural;
      Trans_Id : Protocol.TCP.Transaction_Id;
      Actual_Timeout : constant Natural :=
        (if Timeout_Ms > 0 then Timeout_Ms else Ctx.Master.Config.Default_Timeout);
   begin
      Handle := Request_Handle'First;

      if Values'Length not in 1 .. 1968 then
         return False;
      end if;

      if not Has_Free_Slot (Ctx) then
         return False;
      end if;

      Handle := Find_Free_Slot (Ctx);

      Protocol.Encode_Write_Multiple_Coils_Request (Request, Req_Len, Start_Address, Values);

      if not Send_Request (Ctx, Slave, Request, Req_Len, Trans_Id) then
         return False;
      end if;

      if Ctx.Master.Config.Mode /= TCP and then Slave = Broadcast_Address then
         if On_Response /= null then
            On_Response (Handle, Response_Success, Slave, 0);
         end if;
         return True;
      end if;

      Ctx.Pending (Handle) := (
         State          => Awaiting_Response,
         Req_Type       => Write_Multi_Coils,
         Slave          => Slave,
         Start_Time_Ms  => Get_Tick_Ms,
         Timeout_Ms     => Actual_Timeout,
         Transaction_Id => Trans_Id,
         On_Registers   => null,
         On_Bits        => null,
         On_Write       => On_Response,
         Expected_Qty   => Values'Length
      );

      return True;
   end Write_Multiple_Coils_Async;

   ------------------------------------
   -- Write_Multiple_Registers_Async --
   ------------------------------------

   function Write_Multiple_Registers_Async
     (Ctx           : in out Async_Context;
      Slave         : Unit_Id;
      Start_Address : Register_Address;
      Values        : Register_Array;
      On_Response   : Write_Callback;
      Handle        : out Request_Handle;
      Timeout_Ms    : Natural := 0) return Boolean
   is
      Request  : Protocol.PDU_Buffer;
      Req_Len  : Natural;
      Trans_Id : Protocol.TCP.Transaction_Id;
      Actual_Timeout : constant Natural :=
        (if Timeout_Ms > 0 then Timeout_Ms else Ctx.Master.Config.Default_Timeout);
   begin
      Handle := Request_Handle'First;

      if Values'Length not in 1 .. 123 then
         return False;
      end if;

      if not Has_Free_Slot (Ctx) then
         return False;
      end if;

      Handle := Find_Free_Slot (Ctx);

      Protocol.Encode_Write_Multiple_Registers_Request
        (Request, Req_Len, Start_Address, Values);

      if not Send_Request (Ctx, Slave, Request, Req_Len, Trans_Id) then
         return False;
      end if;

      if Ctx.Master.Config.Mode /= TCP and then Slave = Broadcast_Address then
         if On_Response /= null then
            On_Response (Handle, Response_Success, Slave, 0);
         end if;
         return True;
      end if;

      Ctx.Pending (Handle) := (
         State          => Awaiting_Response,
         Req_Type       => Write_Multi_Regs,
         Slave          => Slave,
         Start_Time_Ms  => Get_Tick_Ms,
         Timeout_Ms     => Actual_Timeout,
         Transaction_Id => Trans_Id,
         On_Registers   => null,
         On_Bits        => null,
         On_Write       => On_Response,
         Expected_Qty   => Values'Length
      );

      return True;
   end Write_Multiple_Registers_Async;

   ---------------------
   -- Process_Pending --
   ---------------------

   procedure Process_Pending (Ctx : in out Async_Context) is
      Current_Time : Interfaces.Unsigned_32;
      Elapsed      : Interfaces.Unsigned_32;
      Any_Pending  : Boolean := False;
      Poll_Timeout : Natural := 10;
      Bytes_Rcvd   : Natural;
      Response_PDU : Protocol.PDU_Buffer;
      Resp_Len     : Natural;
      Parse_Result : Status;
      Matched      : Boolean;
   begin
      --  Pass 1: Check timeouts (copy slot locally and clear before callback)
      for H in Ctx.Pending'Range loop
         if Ctx.Pending (H).State = Awaiting_Response then
            Current_Time := Get_Tick_Ms;
            declare
               Req : constant Pending_Request := Ctx.Pending (H);
            begin
               --  Guard against clock values from newly queued requests in callbacks
               if Current_Time >= Req.Start_Time_Ms then
                  Elapsed := Current_Time - Req.Start_Time_Ms;
               else
                  Elapsed := Current_Time - Req.Start_Time_Ms;
                  --  Treat small negative delta (callback enqueued after sample) as 0
                  if Elapsed > 16#8000_0000# then
                     Elapsed := 0;
                  end if;
               end if;

               if Elapsed >= Interfaces.Unsigned_32 (Req.Timeout_Ms) then
                  Ctx.Pending (H).State := Empty;
                  case Req.Req_Type is
                     when Read_Holding_Regs | Read_Input_Regs =>
                        if Req.On_Registers /= null then
                           declare
                              Empty_Values : Register_Array (0 .. -1);
                           begin
                              Req.On_Registers
                                (H, Response_Timeout, Req.Slave, Empty_Values, 0);
                           end;
                        end if;

                     when Read_Coils_Type | Read_Discrete_Type =>
                        if Req.On_Bits /= null then
                           declare
                              Empty_Values : Coil_Array (0 .. -1);
                           begin
                              Req.On_Bits
                                (H, Response_Timeout, Req.Slave, Empty_Values, 0);
                           end;
                        end if;

                     when Write_Single_Coil_Type | Write_Single_Reg |
                          Write_Multi_Coils | Write_Multi_Regs =>
                        if Req.On_Write /= null then
                           Req.On_Write (H, Response_Timeout, Req.Slave, 0);
                        end if;

                     when None =>
                        null;
                  end case;
               else
                  Any_Pending := True;
                  declare
                     Rem_Ms : constant Natural := Req.Timeout_Ms - Natural (Elapsed);
                  begin
                     if Rem_Ms < Poll_Timeout then
                        Poll_Timeout := Rem_Ms;
                     end if;
                  end;
               end if;
            end;
         end if;
      end loop;

      if not Any_Pending then
         Ctx.Recv_Index := 0;
         return;
      end if;

      --  Pass 2: Poll transport once and dispatch response to matching slot
      case Ctx.Master.Config.Mode is
         when RTU =>
            declare
               Recv_Buf   : Protocol.RTU.ADU_Buffer;
               Recv_Slave : Unit_Id;
            begin
               Bytes_Rcvd := Receive
                 (Ctx.Master.Transport, Recv_Buf,
                  Protocol.RTU.Max_ADU_Size, Poll_Timeout);

               if Bytes_Rcvd > 0 then
                  Protocol.RTU.Parse_Frame
                    (Recv_Buf, Bytes_Rcvd, Recv_Slave,
                     Response_PDU, Resp_Len, Parse_Result);

                  if Parse_Result = Success then
                     Matched := False;
                     for H in Ctx.Pending'Range loop
                        if not Matched
                          and then Ctx.Pending (H).State = Awaiting_Response
                          and then Ctx.Pending (H).Slave = Recv_Slave
                        then
                           Matched := True;
                           Process_Response
                             (Ctx, H, Response_PDU, Resp_Len, Parse_Result);
                        end if;
                     end loop;
                  end if;
               end if;
            end;

         when ASCII =>
            declare
               Recv_Buf   : Protocol.ASCII.Frame_Buffer;
               Recv_Slave : Unit_Id;
            begin
               Bytes_Rcvd := Receive
                 (Ctx.Master.Transport, Recv_Buf,
                  Protocol.ASCII.Max_Frame_Size, Poll_Timeout);

               if Bytes_Rcvd > 0 then
                  Protocol.ASCII.Parse_Frame
                    (Recv_Buf, Bytes_Rcvd, Recv_Slave,
                     Response_PDU, Resp_Len, Parse_Result);

                  if Parse_Result = Success then
                     Matched := False;
                     for H in Ctx.Pending'Range loop
                        if not Matched
                          and then Ctx.Pending (H).State = Awaiting_Response
                          and then Ctx.Pending (H).Slave = Recv_Slave
                        then
                           Matched := True;
                           Process_Response
                             (Ctx, H, Response_PDU, Resp_Len, Parse_Result);
                        end if;
                     end loop;
                  end if;
               end if;
            end;

         when TCP =>
            declare
               Need       : Natural;
               Expected   : Natural;
               Recv_ADU   : Protocol.TCP.ADU_Buffer := [others => 0];
               Recv_Trans : Protocol.TCP.Transaction_Id;
               Recv_Unit  : Unit_Id;
            begin
               --  Accumulate MBAP header (7 bytes) into Ctx.Recv_Buffer
               if Ctx.Recv_Index < 7 then
                  Need := 7 - Ctx.Recv_Index;
                  declare
                     Part : Byte_Array (0 .. Need - 1);
                  begin
                     Bytes_Rcvd := Receive (Ctx.Master.Transport, Part, Need, Poll_Timeout);
                     if Bytes_Rcvd > Need then
                        Bytes_Rcvd := Need;
                     end if;
                     for I in 0 .. Bytes_Rcvd - 1 loop
                        Ctx.Recv_Buffer (Ctx.Recv_Index + I) := Part (I);
                     end loop;
                     Ctx.Recv_Index := Ctx.Recv_Index + Bytes_Rcvd;
                  end;
               end if;

               if Ctx.Recv_Index >= 7 then
                  --  Validate MBAP Protocol ID and frame length before allocating
                  if Ctx.Recv_Buffer (2) /= 0 or else Ctx.Recv_Buffer (3) /= 0 then
                     Ctx.Recv_Index := 0;
                     return;
                  end if;

                  Expected :=
                    6 + Natural (Ctx.Recv_Buffer (4)) * 256
                      + Natural (Ctx.Recv_Buffer (5));

                  if Expected < 8 or else Expected > Protocol.TCP.Max_ADU_Size then
                     Ctx.Recv_Index := 0;
                     return;
                  end if;

                  if Ctx.Recv_Index < Expected then
                     Need := Expected - Ctx.Recv_Index;
                     declare
                        Part : Byte_Array (0 .. Need - 1);
                     begin
                        Bytes_Rcvd := Receive (Ctx.Master.Transport, Part, Need, Poll_Timeout);
                        if Bytes_Rcvd > Need then
                           Bytes_Rcvd := Need;
                        end if;
                        for I in 0 .. Bytes_Rcvd - 1 loop
                           Ctx.Recv_Buffer (Ctx.Recv_Index + I) := Part (I);
                        end loop;
                        Ctx.Recv_Index := Ctx.Recv_Index + Bytes_Rcvd;
                     end;
                  end if;

                  if Ctx.Recv_Index = Expected then
                     for I in 0 .. Expected - 1 loop
                        Recv_ADU (I) := Ctx.Recv_Buffer (I);
                     end loop;
                     Ctx.Recv_Index := 0;

                     Protocol.TCP.Parse_Frame
                       (Recv_ADU, Expected, Recv_Trans, Recv_Unit,  --  adalang-analyzer: ignore Dead_Store -- rationale: matched by Transaction_Id; Unit ID may differ via gateway
                        Response_PDU, Resp_Len, Parse_Result);

                     if Parse_Result = Success then
                        Matched := False;
                        for H in Ctx.Pending'Range loop
                           if not Matched
                             and then Ctx.Pending (H).State = Awaiting_Response
                             and then Ctx.Pending (H).Transaction_Id = Recv_Trans
                           then
                              Matched := True;
                              Process_Response
                                (Ctx, H, Response_PDU, Resp_Len, Parse_Result);
                           end if;
                        end loop;
                     end if;
                  end if;
               end if;
            end;
      end case;
   end Process_Pending;

   ----------------------
   -- Process_Response --
   ----------------------

   procedure Process_Response
     (Ctx      : in out Async_Context;
      Handle   : Request_Handle;
      PDU      : Protocol.PDU_Buffer;
      PDU_Len  : Natural;
      Result   : in out Status)
   is
      --  Copy slot locally and free slot BEFORE invoking user callbacks (re-entrancy safe)
      Req : constant Pending_Request := Ctx.Pending (Handle);

      function Exc_Code (St : Status) return Byte is
        (if To_Response_Status (St) = Response_Exception
         then Protocol.To_Exception_Byte (St)
         else 0);
   begin
      Ctx.Pending (Handle).State := Empty;

      case Req.Req_Type is
         when Read_Holding_Regs | Read_Input_Regs =>
            declare
               Values : Register_Array (0 .. Req.Expected_Qty - 1) := [others => 0];
               Count  : Natural;
            begin
               Protocol.Decode_Read_Registers_Response
                 (PDU, PDU_Len, Values, Count, Result);

               if Req.On_Registers /= null then
                  Req.On_Registers
                    (Handle, To_Response_Status (Result), Req.Slave,
                     Values (0 .. Count - 1), Exc_Code (Result));
               end if;
            end;

         when Read_Coils_Type | Read_Discrete_Type =>
            declare
               Values : Coil_Array (0 .. Req.Expected_Qty - 1) := [others => False];
               Count  : Natural;
            begin
               Protocol.Decode_Read_Bits_Response (PDU, PDU_Len, Values, Count, Result);

               if Req.On_Bits /= null then
                  Req.On_Bits
                    (Handle, To_Response_Status (Result), Req.Slave,
                     Values (0 .. Count - 1), Exc_Code (Result));
               end if;
            end;

         when Write_Single_Coil_Type | Write_Single_Reg =>
            declare
               Resp_Addr : Register_Address;
               Resp_Val  : Register_Value;
            begin
               Protocol.Decode_Write_Single_Response
                 (PDU, PDU_Len, Resp_Addr, Resp_Val, Result);  --  adalang-analyzer: ignore Dead_Store -- rationale: decoder validates response; echoed fields not needed

               if Req.On_Write /= null then
                  Req.On_Write
                    (Handle, To_Response_Status (Result), Req.Slave, Exc_Code (Result));
               end if;
            end;

         when Write_Multi_Coils | Write_Multi_Regs =>
            declare
               Resp_Addr : Register_Address;
               Resp_Qty  : Natural;
            begin
               Protocol.Decode_Write_Multiple_Response
                 (PDU, PDU_Len, Resp_Addr, Resp_Qty, Result);  --  adalang-analyzer: ignore Dead_Store -- rationale: decoder validates response; echoed fields not needed

               if Req.On_Write /= null then
                  Req.On_Write
                    (Handle, To_Response_Status (Result), Req.Slave, Exc_Code (Result));
               end if;
            end;

         when None =>
            null;
      end case;
   end Process_Response;

   --------------------
   -- Cancel_Request --
   --------------------

   procedure Cancel_Request
     (Ctx    : in out Async_Context;
      Handle : Request_Handle)
   is
   begin
      Ctx.Pending (Handle).State := Empty;
   end Cancel_Request;

   ----------------
   -- Cancel_All --
   ----------------

   procedure Cancel_All (Ctx : in out Async_Context) is
   begin
      for H in Ctx.Pending'Range loop
         Ctx.Pending (H).State := Empty;
      end loop;
   end Cancel_All;

end Ada_Modbus.Master.Async;
