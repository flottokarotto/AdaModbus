--  Main_Loopback_TLS - Bare-Metal Cortex-M Modbus over TLS 1.3 Loopback Test
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT
--
--  Demonstrates zero-heap, zero-C Modbus/TCP Security (mTLS) on ARM Cortex-M
--  using Ada_Modbus.Transport.TLS_Embedded + Ada_Modbus.Slave_Generic.

with Last_Chance_Handler;
with Loopback_State;                    use Loopback_State;
with Semihosting;
with Ada_Modbus;                        use Ada_Modbus;
with Ada_Modbus.Protocol;               use Ada_Modbus.Protocol;
with Ada_Modbus.Protocol.TCP;           use Ada_Modbus.Protocol.TCP;
with Ada_Modbus.Transport.TLS_Embedded; use Ada_Modbus.Transport.TLS_Embedded;
with SPARKTLS;
with SPARKTLS.Profile;
with Test_PKI;

procedure Main_Loopback_TLS is

   C_Cfg  : Client_Config;
   S_Cfg  : Server_Config;
   C_Act  : Action;
   S_Act  : Action;
   C_Done : Boolean := False;
   S_Done : Boolean := False;
   OK     : Boolean := False;
   Res    : Status;
   All_OK : Boolean := True;

   PDU_Len   : Natural := 0;
   ADU_Len   : Natural := 0;
   Req_Len   : Natural := 0;
   Resp_Len  : Natural := 0;
   Send_Resp : Boolean := False;

   procedure Check (Cond : Boolean; Label : String) is
   begin
      if Cond then
         Semihosting.Put_Line ("  [PASS] " & Label);
      else
         Semihosting.Put_Line ("  [FAIL] " & Label);
         All_OK := False;
      end if;
   end Check;

   procedure Pump_Wire
     (From : in out TLS_Connection;
      To   : in out TLS_Connection)
   is
      W_Len : Natural;
      Off   : Natural;
      Cons  : Natural;
   begin
      while Has_Wire_Output (From) loop
         Drain_Wire (From, Wire_Buf, W_Len);
         exit when W_Len = 0;
         Off := 0;
         while Off < W_Len loop
            Feed_Wire (To, Wire_Buf (Off .. W_Len - 1), Cons);
            exit when Cons = 0;
            Off := Off + Cons;
         end loop;
      end loop;
   end Pump_Wire;

   procedure Run_Server_Modbus is
   begin
      loop
         Advance_Server (Server_Conn, S_Act);
         exit when S_Act /= Frame_Ready;
         Take_Frame (Server_Conn, Req_ADU, Req_Len, Res);
         exit when Res /= Success;

         Modbus_Slave.Process_TCP_Request
           (Request_Frame   => Req_ADU,
            Request_Length  => Req_Len,
            Response_Frame  => Resp_ADU,
            Response_Length => Resp_Len,
            Send_Response   => Send_Resp);
         if Send_Resp and then Resp_Len > 0 then
            Send_Frame (Server_Conn, Resp_ADU (0 .. Resp_Len - 1), Res);
            Pump_Wire (Server_Conn, Client_Conn);
         end if;
      end loop;
   end Run_Server_Modbus;

begin
   Last_Chance_Handler.Set_Output (Semihosting.Put_Byte'Access);

   Semihosting.Put_Line ("=== AdaModbus Cortex-M TLS 1.3 Loopback ===");
   if SPARKTLS.Profile.PQ_KEX_Enabled then
      Semihosting.Put_Line ("Profile: X25519MLKEM768 (PQ Hybrid)");
   else
      Semihosting.Put_Line ("Profile: X25519 (Classic)");
   end if;

   --  Load Root CA into static Trust_Store
   Init_Trust_Store (Trust);
   declare
      CA_Bytes : Byte_Array (0 .. Test_PKI.CA_Cert_DER'Length - 1);
   begin
      for I in 0 .. CA_Bytes'Length - 1 loop
         CA_Bytes (I) := Byte (Test_PKI.CA_Cert_DER (SPARKTLS.N32 (I)));
      end loop;
      Add_Root_Cert (Trust, CA_Bytes, OK);
   end;
   Check (OK, "Trust_Store CA loaded");

   --  Configure Client (mTLS)
   C_Cfg.Rng           := Det_Rng'Access;
   C_Cfg.Get_Time      := Fixed_Time_2027'Access;
   C_Cfg.Verify        := SPARKTLS.Verify_Chain;
   C_Cfg.Trust         := Trust'Access;
   C_Cfg.Offer_AES_GCM := True;
   Set_Hostname (C_Cfg.Hostname, "localhost");
   Set_ALPN (C_Cfg.ALPN, Default_ALPN);
   C_Cfg.Identity :=
     (Enabled      => True,
      Leaf_DER     => Test_PKI.Client_Cert_DER'Unrestricted_Access,
      Interm_DER   => null,
      Ed25519_Seed => Test_PKI.Client_Key_Seed);

   --  Configure Server (mTLS required)
   S_Cfg.Rng      := Det_Rng'Access;
   S_Cfg.Get_Time := Fixed_Time_2027'Access;
   S_Cfg.Identity :=
     (Enabled      => True,
      Leaf_DER     => Test_PKI.Server_Cert_DER'Unrestricted_Access,
      Interm_DER   => null,
      Ed25519_Seed => Test_PKI.Server_Key_Seed);
   S_Cfg.Require_Client_Auth := True;
   S_Cfg.Client_Verify       := SPARKTLS.Verify_Chain;
   S_Cfg.Client_Trust        := Trust'Access;
   Set_ALPN (S_Cfg.ALPN, Default_ALPN);

   Init_Client (Client_Conn, C_Cfg, Res);
   Check (Res = Success, "Init_Client");
   Init_Server (Server_Conn, S_Cfg, Res);
   Check (Res = Success, "Init_Server");

   --  Run TLS 1.3 mTLS handshake over loopback buffer
   for Iter in 1 .. 100 loop
      if not C_Done then
         Advance_Client (Client_Conn, C_Act);
         if C_Act = Handshake_Done then
            C_Done := True;
         elsif C_Act = Error or else C_Act = Closed then
            exit;
         end if;
         Pump_Wire (Client_Conn, Server_Conn);
      end if;

      if not S_Done then
         Advance_Server (Server_Conn, S_Act);
         if S_Act = Handshake_Done then
            S_Done := True;
         elsif S_Act = Error or else S_Act = Closed then
            exit;
         end if;
         Pump_Wire (Server_Conn, Client_Conn);
      end if;

      exit when C_Done and then S_Done;
   end loop;

   Check (C_Done and then S_Done, "TLS 1.3 mTLS handshake complete");

   if C_Done and then S_Done then
      --  Modbus FC 06: Write register 2 := 16#1234#
      Encode_Write_Single_Register_Request (PDU_Buf, PDU_Len, Address => 2, Value => 16#1234#);
      Build_Frame (Req_ADU, ADU_Len, Transaction => 1, Unit => 1, PDU => PDU_Buf, PDU_Length => PDU_Len);
      Send_Frame (Client_Conn, Req_ADU (0 .. ADU_Len - 1), Res);
      Check (Res = Success, "Send Modbus FC06 over TLS");
      Pump_Wire (Client_Conn, Server_Conn);
      Run_Server_Modbus;

      Advance_Client (Client_Conn, C_Act);
      Check (C_Act = Frame_Ready, "Client Frame_Ready FC06");
      Take_Frame (Client_Conn, Resp_ADU, Resp_Len, Res);
      Check (Res = Success and then Resp_Len = 12 and then Holding_Regs (2) = 16#1234#,
             "Modbus FC06 verified");

      --  Modbus FC 03: Read holding registers 0 .. 3
      Encode_Read_Registers_Request
        (PDU_Buf, PDU_Len, FC => FC_Read_Holding_Registers, Start_Address => 0, Quantity => 4);
      Build_Frame (Req_ADU, ADU_Len, Transaction => 2, Unit => 1, PDU => PDU_Buf, PDU_Length => PDU_Len);
      Send_Frame (Client_Conn, Req_ADU (0 .. ADU_Len - 1), Res);
      Pump_Wire (Client_Conn, Server_Conn);
      Run_Server_Modbus;

      Advance_Client (Client_Conn, C_Act);
      Take_Frame (Client_Conn, Resp_ADU, Resp_Len, Res);
      Check
        (Res = Success
         and then Resp_Len = 17
         and then Natural (Resp_ADU (9)) * 256 + Natural (Resp_ADU (10)) = 0
         and then Natural (Resp_ADU (11)) * 256 + Natural (Resp_ADU (12)) = 100
         and then Natural (Resp_ADU (13)) * 256 + Natural (Resp_ADU (14)) = 16#1234#
         and then Natural (Resp_ADU (15)) * 256 + Natural (Resp_ADU (16)) = 300,
         "Modbus FC03 read-back verified");

      --  Orderly TLS close_notify
      Close (Client_Conn);
      Pump_Wire (Client_Conn, Server_Conn);
      Advance_Server (Server_Conn, S_Act);
      Pump_Wire (Server_Conn, Client_Conn);
      Advance_Server (Server_Conn, S_Act);
      Advance_Client (Client_Conn, C_Act);
      Check (C_Act = Closed and then S_Act = Closed, "Orderly close_notify");
   end if;

   Drop (Client_Conn);
   Drop (Server_Conn);

   if All_OK then
      Semihosting.Put_Line ("LOOPBACK TEST PASSED");
      Semihosting.Exit_App (0);
   else
      Semihosting.Put_Line ("LOOPBACK TEST FAILED");
      Semihosting.Exit_App (1);
   end if;
end Main_Loopback_TLS;
