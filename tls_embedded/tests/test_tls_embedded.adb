--  Test_TLS_Embedded - Native test suite for Ada_Modbus.Transport.TLS_Embedded
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT

with Ada.Command_Line;
with Ada.Text_IO;                       use Ada.Text_IO;
with Interfaces;

with Ada_Modbus;                        use Ada_Modbus;
with Ada_Modbus.Protocol;               use Ada_Modbus.Protocol;
with Ada_Modbus.Protocol.TCP;           use Ada_Modbus.Protocol.TCP;
with Ada_Modbus.Transport.TLS_Embedded; use Ada_Modbus.Transport.TLS_Embedded;
with SPARKTLS;
with SPARKTLS.Profile;
with SPARKTLS.X509;
with Test_PKI;
with Test_TLS_Support;                  use Test_TLS_Support;

procedure Test_TLS_Embedded is

   use type SPARKTLS.KEX_Group;

   Tests_Run    : Natural := 0;
   Tests_Passed : Natural := 0;
   Tests_Failed : Natural := 0;

   procedure Report (Name : String; Passed : Boolean) is
   begin
      Tests_Run := Tests_Run + 1;
      if Passed then
         Tests_Passed := Tests_Passed + 1;
         Put_Line ("  [PASS] " & Name);
      else
         Tests_Failed := Tests_Failed + 1;
         Put_Line ("  [FAIL] " & Name);
      end if;
   end Report;

   procedure Load_Test_Trust_Store is
      CA_Bytes : Byte_Array (0 .. Test_PKI.CA_Cert_DER'Length - 1);
      OK       : Boolean;
   begin
      Init_Trust_Store (Trust);
      for I in 0 .. CA_Bytes'Length - 1 loop
         CA_Bytes (I) := Byte (Test_PKI.CA_Cert_DER (SPARKTLS.N32 (I)));
      end loop;
      Add_Root_Cert (Trust, CA_Bytes, OK);
      Report ("Load CA root into Trust_Store", OK);
   end Load_Test_Trust_Store;

   procedure Pump_Wire
     (From      : in out TLS_Connection;
      To        : in out TLS_Connection;
      Chunk_Max : Natural := 4096)
   is
      Wire : Byte_Array (0 .. 4095);
      Len  : Natural;
      Off  : Natural;
      Cons : Natural;
      Take : Natural;
   begin
      while Has_Wire_Output (From) loop
         Drain_Wire (From, Wire, Len);
         exit when Len = 0;
         Off := 0;
         while Off < Len loop
            Take := Natural'Min (Chunk_Max, Len - Off);
            Feed_Wire (To, Wire (Off .. Off + Take - 1), Cons);
            exit when Cons = 0;
            Off := Off + Cons;
         end loop;
      end loop;
   end Pump_Wire;

   procedure Run_Handshake
     (Client_Conn : in out TLS_Connection;
      Server_Conn : in out TLS_Connection;
      Chunk_Max   : Natural := 4096;
      Success_Out : out Boolean)
   is
      C_Act  : Action;
      S_Act  : Action;
      C_Done : Boolean := False;
      S_Done : Boolean := False;
   begin
      Success_Out := False;
      for Iter in 1 .. 200 loop
         if not C_Done then
            Advance_Client (Client_Conn, C_Act);
            if C_Act = Handshake_Done then
               C_Done := True;
            elsif C_Act = Error or else C_Act = Closed then
               Pump_Wire (Client_Conn, Server_Conn, Chunk_Max);
               return;
            end if;
            Pump_Wire (Client_Conn, Server_Conn, Chunk_Max);
         end if;

         if not S_Done then
            Advance_Server (Server_Conn, S_Act);
            if S_Act = Handshake_Done then
               S_Done := True;
            elsif S_Act = Error or else S_Act = Closed then
               Pump_Wire (Server_Conn, Client_Conn, Chunk_Max);
               return;
            end if;
            Pump_Wire (Server_Conn, Client_Conn, Chunk_Max);
         end if;

         if C_Done and then S_Done then
            Success_Out := True;
            return;
         end if;
      end loop;
   end Run_Handshake;

   procedure Process_Server_Modbus
     (Server_Conn : in out TLS_Connection;
      Client_Conn : in out TLS_Connection;
      Chunk_Max   : Natural := 4096)
   is
      S_Act     : Action;
      Req       : Byte_Array (0 .. Max_ADU_Size - 1);
      Req_Len   : Natural;
      Req_ADU   : ADU_Buffer := [others => 0];
      Resp_ADU  : ADU_Buffer := [others => 0];
      Resp_Len  : Natural := 0;
      Send_Resp : Boolean := False;
      Res       : Status;
   begin
      loop
         Advance_Server (Server_Conn, S_Act);
         exit when S_Act /= Frame_Ready;
         Take_Frame (Server_Conn, Req, Req_Len, Res);
         exit when Res /= Success;

         Req_ADU (0 .. Req_Len - 1) := Req (0 .. Req_Len - 1);
         Modbus_Slave.Process_TCP_Request
           (Request_Frame   => Req_ADU,
            Request_Length  => Req_Len,
            Response_Frame  => Resp_ADU,
            Response_Length => Resp_Len,
            Send_Response   => Send_Resp);
         if Send_Resp and then Resp_Len > 0 then
            Send_Frame (Server_Conn, Resp_ADU (0 .. Resp_Len - 1), Res);
            Pump_Wire (Server_Conn, Client_Conn, Chunk_Max);
         end if;
      end loop;
   end Process_Server_Modbus;

   procedure Test_MTLS_And_Modbus_Roundtrip (Chunk_Max : Natural; Label : String) is
      C_Conn : TLS_Connection;
      S_Conn : TLS_Connection;
      C_Cfg  : Client_Config;
      S_Cfg  : Server_Config;
      Res    : Status;
      HS_OK  : Boolean;
      PDU    : PDU_Buffer;
      P_Len  : Natural;
      ADU    : ADU_Buffer;
      A_Len  : Natural;
      Resp   : Byte_Array (0 .. Max_ADU_Size - 1);
      R_Len  : Natural;
      C_Act  : Action;
      S_Act  : Action;
   begin
      Put_Line ("Test: " & Label);

      C_Cfg.Rng           := Test_RNG'Access;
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

      S_Cfg.Rng      := Test_RNG'Access;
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

      Init_Client (C_Conn, C_Cfg, Res);
      Report (Label & " - Init_Client", Res = Success);
      Init_Server (S_Conn, S_Cfg, Res);
      Report (Label & " - Init_Server", Res = Success);

      Run_Handshake (C_Conn, S_Conn, Chunk_Max, HS_OK);
      Report (Label & " - mTLS handshake", HS_OK);
      if not HS_OK then
         Drop (C_Conn);
         Drop (S_Conn);
         return;
      end if;

      if SPARKTLS.Profile.PQ_KEX_Enabled then
         Report
           (Label & " - negotiated X25519MLKEM768",
            Negotiated_Group (C_Conn) = SPARKTLS.Group_X25519MLKEM768);
      else
         Report
           (Label & " - negotiated X25519",
            Negotiated_Group (C_Conn) = SPARKTLS.Group_X25519);
      end if;

      --  FC 06: Write register 5 := 16#BEEF#
      Encode_Write_Single_Register_Request (PDU, P_Len, Address => 5, Value => 16#BEEF#);
      Build_Frame (ADU, A_Len, Transaction => 1, Unit => 1, PDU => PDU, PDU_Length => P_Len);
      Send_Frame (C_Conn, ADU (0 .. A_Len - 1), Res);
      Report (Label & " - Send FC06", Res = Success);
      Pump_Wire (C_Conn, S_Conn, Chunk_Max);
      Process_Server_Modbus (S_Conn, C_Conn, Chunk_Max);

      Advance_Client (C_Conn, C_Act);
      Report (Label & " - Client Frame_Ready FC06", C_Act = Frame_Ready);
      Take_Frame (C_Conn, Resp, R_Len, Res);
      Report
        (Label & " - FC06 response matches",
         Res = Success and then R_Len = 12 and then Resp (7) = 6
         and then Holding_Regs (5) = 16#BEEF#);

      --  FC 03: Read registers 3 .. 6 (4 registers)
      Encode_Read_Registers_Request
        (PDU, P_Len, FC => FC_Read_Holding_Registers, Start_Address => 3, Quantity => 4);
      Build_Frame (ADU, A_Len, Transaction => 2, Unit => 1, PDU => PDU, PDU_Length => P_Len);
      Send_Frame (C_Conn, ADU (0 .. A_Len - 1), Res);
      Pump_Wire (C_Conn, S_Conn, Chunk_Max);
      Process_Server_Modbus (S_Conn, C_Conn, Chunk_Max);

      Advance_Client (C_Conn, C_Act);
      Take_Frame (C_Conn, Resp, R_Len, Res);
      Report
        (Label & " - FC03 read-back matches",
         Res = Success
         and then R_Len = 9 + 8
         and then Natural (Resp (9)) * 256 + Natural (Resp (10)) = 300
         and then Natural (Resp (11)) * 256 + Natural (Resp (12)) = 400
         and then Natural (Resp (13)) * 256 + Natural (Resp (14)) = 16#BEEF#
         and then Natural (Resp (15)) * 256 + Natural (Resp (16)) = 600);

      --  Pipelined back-to-back frames
      Build_Frame (ADU, A_Len, Transaction => 10, Unit => 1, PDU => PDU, PDU_Length => P_Len);
      Send_Frame (C_Conn, ADU (0 .. A_Len - 1), Res);
      Pump_Wire (C_Conn, S_Conn, Chunk_Max);
      Build_Frame (ADU, A_Len, Transaction => 11, Unit => 1, PDU => PDU, PDU_Length => P_Len);
      Send_Frame (C_Conn, ADU (0 .. A_Len - 1), Res);
      Pump_Wire (C_Conn, S_Conn, Chunk_Max);

      Process_Server_Modbus (S_Conn, C_Conn, Chunk_Max);
      Advance_Client (C_Conn, C_Act);
      Report (Label & " - Pipelined frame 1 ready", C_Act = Frame_Ready);
      Take_Frame (C_Conn, Resp, R_Len, Res);
      Report (Label & " - Pipelined frame 1 Tx=10", Res = Success and then Resp (1) = 10);
      Advance_Client (C_Conn, C_Act);
      Report (Label & " - Pipelined frame 2 ready", C_Act = Frame_Ready);
      Take_Frame (C_Conn, Resp, R_Len, Res);
      Report (Label & " - Pipelined frame 2 Tx=11", Res = Success and then Resp (1) = 11);

      --  Orderly close_notify
      Close (C_Conn);
      Pump_Wire (C_Conn, S_Conn, Chunk_Max);
      Advance_Server (S_Conn, S_Act);
      Pump_Wire (S_Conn, C_Conn, Chunk_Max);
      Advance_Server (S_Conn, S_Act);
      Advance_Client (C_Conn, C_Act);
      Report (Label & " - Orderly close_notify", C_Act = Closed and then S_Act = Closed);

      Drop (C_Conn);
      Drop (S_Conn);
      Report (Label & " - Drop resets Disconnected",
              State (C_Conn) = Disconnected and then State (S_Conn) = Disconnected);
   end Test_MTLS_And_Modbus_Roundtrip;

   procedure Test_Pinned_PK is
      C_Conn   : TLS_Connection;
      S_Conn   : TLS_Connection;
      C_Cfg    : Client_Config;
      S_Cfg    : Server_Config;
      Parsed   : SPARKTLS.X509.Parsed_Cert;
      Parse_OK : Boolean;
      Res      : Status;
      HS_OK    : Boolean;
   begin
      Put_Line ("Test: Verify_Pinned_PK");

      SPARKTLS.X509.Parse_Certificate (Test_PKI.Server_Cert_DER, Parsed, Parse_OK);
      Report ("Pinned_PK - parse server cert", Parse_OK and then Parsed.PK_Is_Ed25519);

      C_Cfg.Rng       := Test_RNG'Access;
      C_Cfg.Verify    := SPARKTLS.Verify_Pinned_PK;
      C_Cfg.Pinned_PK := Parsed.Public_Key;

      S_Cfg.Rng := Test_RNG'Access;
      S_Cfg.Identity :=
        (Enabled      => True,
         Leaf_DER     => Test_PKI.Server_Cert_DER'Unrestricted_Access,
         Interm_DER   => null,
         Ed25519_Seed => Test_PKI.Server_Key_Seed);

      Init_Client (C_Conn, C_Cfg, Res);
      Init_Server (S_Conn, S_Cfg, Res);
      Run_Handshake (C_Conn, S_Conn, 4096, HS_OK);
      Report ("Pinned_PK - handshake succeeds", HS_OK);

      Drop (C_Conn);
      Drop (S_Conn);
   end Test_Pinned_PK;

   procedure Test_Negative_Cases is
      use type SPARKTLS.Alert_Code;
   begin
      Put_Line ("Test: Negative Security & MBAP Checks");

      --  1. Untrusted server cert -> Alert_Unknown_CA
      declare
         C_Conn : TLS_Connection;
         S_Conn : TLS_Connection;
         C_Cfg  : Client_Config;
         S_Cfg  : Server_Config;
         Res    : Status;
         HS_OK  : Boolean;
      begin
         C_Cfg.Rng      := Test_RNG'Access;
         C_Cfg.Get_Time := Fixed_Time_2027'Access;
         C_Cfg.Verify   := SPARKTLS.Verify_Chain;
         C_Cfg.Trust    := Trust'Access;
         Set_Hostname (C_Cfg.Hostname, "localhost");

         S_Cfg.Rng := Test_RNG'Access;
         S_Cfg.Identity :=
           (Enabled      => True,
            Leaf_DER     => Test_PKI.Untrusted_Server_Cert_DER'Unrestricted_Access,
            Interm_DER   => null,
            Ed25519_Seed => Test_PKI.Untrusted_Server_Key_Seed);

         Init_Client (C_Conn, C_Cfg, Res);
         Init_Server (S_Conn, S_Cfg, Res);
         Run_Handshake (C_Conn, S_Conn, 4096, HS_OK);
         Report
           ("Untrusted CA rejected with Alert_Unknown_CA",
            not HS_OK
            and then State (C_Conn) = Error
            and then Last_Alert (C_Conn) = SPARKTLS.Alert_Unknown_CA);
         Drop (C_Conn);
         Drop (S_Conn);
      end;

      --  2. Missing client cert when Require_Client_Auth=True -> Alert_Certificate_Required
      declare
         C_Conn : TLS_Connection;
         S_Conn : TLS_Connection;
         C_Cfg  : Client_Config;
         S_Cfg  : Server_Config;
         Res    : Status;
         HS_OK  : Boolean;
      begin
         C_Cfg.Rng      := Test_RNG'Access;
         C_Cfg.Get_Time := Fixed_Time_2027'Access;
         C_Cfg.Verify   := SPARKTLS.Verify_Chain;
         C_Cfg.Trust    := Trust'Access;
         Set_Hostname (C_Cfg.Hostname, "localhost");

         S_Cfg.Rng      := Test_RNG'Access;
         S_Cfg.Get_Time := Fixed_Time_2027'Access;
         S_Cfg.Identity :=
           (Enabled      => True,
            Leaf_DER     => Test_PKI.Server_Cert_DER'Unrestricted_Access,
            Interm_DER   => null,
            Ed25519_Seed => Test_PKI.Server_Key_Seed);
         S_Cfg.Require_Client_Auth := True;
         S_Cfg.Client_Verify       := SPARKTLS.Verify_Chain;
         S_Cfg.Client_Trust        := Trust'Access;

         Init_Client (C_Conn, C_Cfg, Res);
         Init_Server (S_Conn, S_Cfg, Res);
         Run_Handshake (C_Conn, S_Conn, 4096, HS_OK);
         Report
           ("Missing client cert rejected with Alert_Certificate_Required",
            not HS_OK
            and then Last_Alert (S_Conn) = SPARKTLS.Alert_Certificate_Required);
         Drop (C_Conn);
         Drop (S_Conn);
      end;

      --  3. Invalid MBAP length (= 0) over TLS -> Error state
      declare
         C_Conn   : TLS_Connection;
         S_Conn   : TLS_Connection;
         C_Cfg    : Client_Config;
         S_Cfg    : Server_Config;
         Res      : Status;
         HS_OK    : Boolean;
         S_Act    : Action;
         Bad_MBAP : constant Byte_Array (0 .. 6) := [0, 1, 0, 0, 0, 0, 1];
      begin
         C_Cfg.Rng    := Test_RNG'Access;
         C_Cfg.Verify := SPARKTLS.Verify_None;
         S_Cfg.Rng    := Test_RNG'Access;
         S_Cfg.Identity :=
           (Enabled      => True,
            Leaf_DER     => Test_PKI.Server_Cert_DER'Unrestricted_Access,
            Interm_DER   => null,
            Ed25519_Seed => Test_PKI.Server_Key_Seed);

         Init_Client (C_Conn, C_Cfg, Res);
         Init_Server (S_Conn, S_Cfg, Res);
         Run_Handshake (C_Conn, S_Conn, 4096, HS_OK);
         if HS_OK then
            Send_Frame (C_Conn, Bad_MBAP, Res);
            Pump_Wire (C_Conn, S_Conn, 4096);
            Advance_Server (S_Conn, S_Act);
            Report ("Invalid MBAP length=0 rejected", S_Act = Error and then State (S_Conn) = Error);

            declare
               Dummy : constant Byte_Array (0 .. 3) := [1, 2, 3, 4];
               Cons  : Natural := 99;
            begin
               Feed_Wire (S_Conn, Dummy, Cons);
               Report ("Feed_Wire in Error state consumes 0", Cons = 0);
            end;
         else
            Report ("Invalid MBAP length=0 rejected (handshake)", False);
         end if;
         Drop (C_Conn);
         Drop (S_Conn);
      end;

      --  4. Non-zero MBAP Protocol ID rejected
      declare
         C_Conn    : TLS_Connection;
         S_Conn    : TLS_Connection;
         C_Cfg     : Client_Config;
         S_Cfg     : Server_Config;
         Res       : Status;
         HS_OK     : Boolean;
         S_Act     : Action;
         Bad_Proto : constant Byte_Array (0 .. 7) := [0, 1, 0, 1, 0, 2, 1, 3];
      begin
         C_Cfg.Rng    := Test_RNG'Access;
         C_Cfg.Verify := SPARKTLS.Verify_None;
         S_Cfg.Rng    := Test_RNG'Access;
         S_Cfg.Identity :=
           (Enabled      => True,
            Leaf_DER     => Test_PKI.Server_Cert_DER'Unrestricted_Access,
            Interm_DER   => null,
            Ed25519_Seed => Test_PKI.Server_Key_Seed);

         Init_Client (C_Conn, C_Cfg, Res);
         Init_Server (S_Conn, S_Cfg, Res);
         Run_Handshake (C_Conn, S_Conn, 4096, HS_OK);
         if HS_OK then
            Send_Frame (C_Conn, Bad_Proto, Res);
            Pump_Wire (C_Conn, S_Conn, 4096);
            Advance_Server (S_Conn, S_Act);
            Report ("Invalid MBAP proto ID rejected", S_Act = Error and then State (S_Conn) = Error);
         else
            Report ("Invalid MBAP proto ID rejected (handshake)", False);
         end if;
         Drop (C_Conn);
         Drop (S_Conn);
      end;

      --  5. Take_Frame with undersized buffer returns Buffer_Too_Small and preserves frame
      declare
         C_Conn : TLS_Connection;
         S_Conn : TLS_Connection;
         C_Cfg  : Client_Config;
         S_Cfg  : Server_Config;
         Res    : Status;
         HS_OK  : Boolean;
         S_Act  : Action;
         Frame  : constant Byte_Array (0 .. 11) := [0, 5, 0, 0, 0, 6, 1, 3, 0, 0, 0, 1];
         Small  : Byte_Array (0 .. 6);
         Full   : Byte_Array (0 .. Max_ADU_Size - 1);
         Got    : Natural;
      begin
         C_Cfg.Rng    := Test_RNG'Access;
         C_Cfg.Verify := SPARKTLS.Verify_None;
         S_Cfg.Rng    := Test_RNG'Access;
         S_Cfg.Identity :=
           (Enabled      => True,
            Leaf_DER     => Test_PKI.Server_Cert_DER'Unrestricted_Access,
            Interm_DER   => null,
            Ed25519_Seed => Test_PKI.Server_Key_Seed);

         Init_Client (C_Conn, C_Cfg, Res);
         Init_Server (S_Conn, S_Cfg, Res);
         Run_Handshake (C_Conn, S_Conn, 4096, HS_OK);
         if HS_OK then
            Send_Frame (C_Conn, Frame, Res);
            Pump_Wire (C_Conn, S_Conn, 4096);
            Advance_Server (S_Conn, S_Act);
            Take_Frame (S_Conn, Small, Got, Res);
            Report
              ("Take_Frame undersized returns Buffer_Too_Small",
               S_Act = Frame_Ready and then Res = Buffer_Too_Small and then Got = 0);
            Take_Frame (S_Conn, Full, Got, Res);
            Report
              ("Take_Frame retry succeeds with preserved frame",
               Res = Success and then Got = 12 and then Full (1) = 5);
         else
            Report ("Take_Frame undersized test (handshake)", False);
         end if;
         Drop (C_Conn);
         Drop (S_Conn);
      end;

      --  6. Feed_Wire in Disconnected state consumes 0 bytes
      declare
         Conn  : TLS_Connection;
         Dummy : constant Byte_Array (0 .. 3) := [1, 2, 3, 4];
         Cons  : Natural := 99;
      begin
         Feed_Wire (Conn, Dummy, Cons);
         Report ("Feed_Wire in Disconnected state consumes 0", Cons = 0);
      end;

      --  7. Deterministic wire fuzzing against fresh Client and Server sessions
      declare
         use type Interfaces.Unsigned_64;
         Seed  : Interfaces.Unsigned_64 := 16#D1B5_4A32_D192_ED03#;
         function Next_Byte return Byte is
         begin
            Seed := Seed xor Interfaces.Shift_Left (Seed, 13);
            Seed := Seed xor Interfaces.Shift_Right (Seed, 7);
            Seed := Seed xor Interfaces.Shift_Left (Seed, 17);
            return Byte (Seed and 16#FF#);
         end Next_Byte;

         All_OK : Boolean := True;
      begin
         for I in 1 .. 500 loop
            declare
               C_Conn : TLS_Connection;
               S_Conn : TLS_Connection;
               C_Cfg  : Client_Config;
               S_Cfg  : Server_Config;
               Res    : Status;
               Act    : Action;
               Cons   : Natural;
               Len    : constant Natural := 1 + (I * 37) mod 160;
               Noise  : Byte_Array (0 .. Len - 1);
            begin
               for J in Noise'Range loop
                  Noise (J) := Next_Byte;
               end loop;
               if I mod 2 = 0 and then Noise'Length >= 5 then
                  --  TLS record header shape (Handshake/AppData, TLS 1.2 legacy version)
                  Noise (0) := (if I mod 4 = 0 then 22 else 23);
                  Noise (1) := 16#03#;
                  Noise (2) := 16#03#;
               end if;

               C_Cfg.Rng    := Test_RNG'Access;
               C_Cfg.Verify := SPARKTLS.Verify_None;
               S_Cfg.Rng    := Test_RNG'Access;
               S_Cfg.Identity :=
                 (Enabled      => True,
                  Leaf_DER     => Test_PKI.Server_Cert_DER'Unrestricted_Access,
                  Interm_DER   => null,
                  Ed25519_Seed => Test_PKI.Server_Key_Seed);

               Init_Client (C_Conn, C_Cfg, Res);
               if Res = Success then
                  Feed_Wire (C_Conn, Noise, Cons);
                  Advance_Client (C_Conn, Act);
                  if Cons > Noise'Length then
                     All_OK := False;
                  end if;
               end if;
               Drop (C_Conn);

               Init_Server (S_Conn, S_Cfg, Res);
               if Res = Success then
                  Feed_Wire (S_Conn, Noise, Cons);
                  Advance_Server (S_Conn, Act);
                  if Cons > Noise'Length then
                     All_OK := False;
                  end if;
               end if;
               Drop (S_Conn);
            end;
         end loop;
         Report ("Deterministic wire fuzz (500 client + 500 server)", All_OK);
      end;
   end Test_Negative_Cases;

begin
   Put_Line ("===========================================");
   Put_Line ("  AdaModbus TLS_Embedded Native Test Suite");
   Put_Line ("===========================================");
   Put_Line ("");

   Load_Test_Trust_Store;
   Put_Line ("");

   Test_MTLS_And_Modbus_Roundtrip (Chunk_Max => 4096, Label => "Full mTLS + Modbus");
   Put_Line ("");

   Test_MTLS_And_Modbus_Roundtrip (Chunk_Max => 3, Label => "Fragmented wire (3 B)");
   Put_Line ("");

   Test_Pinned_PK;
   Put_Line ("");

   Test_Negative_Cases;
   Put_Line ("");

   Put_Line ("===========================================");
   Put_Line ("  Summary: Total=" & Tests_Run'Image &
             " Passed=" & Tests_Passed'Image &
             " Failed=" & Tests_Failed'Image);
   Put_Line ("===========================================");

   if Tests_Failed = 0 then
      Put_Line ("TLS_EMBEDDED TESTS PASSED");
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Success);
   else
      Put_Line ("TLS_EMBEDDED TESTS FAILED");
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Test_TLS_Embedded;
