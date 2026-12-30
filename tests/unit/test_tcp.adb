--  Test_TCP - TCP/MBAP framing unit tests implementation
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT

with Ada.Streams;
with AUnit.Assertions; use AUnit.Assertions;
with AUnit.Test_Cases; use AUnit.Test_Cases;
with GNAT.Sockets;
with Ada_Modbus; use Ada_Modbus;
with Ada_Modbus.Protocol; use Ada_Modbus.Protocol;
with Ada_Modbus.Protocol.TCP; use Ada_Modbus.Protocol.TCP;
with Ada_Modbus.Transport.TCP;

package body Test_TCP is

   type TCP_Test_Case is new Test_Case with null record;

   overriding function Name (T : TCP_Test_Case) return AUnit.Message_String is
     (AUnit.Format ("TCP/MBAP Framing Tests"));

   overriding procedure Register_Tests (T : in Out TCP_Test_Case);

   --  Test: Build TCP frame
   procedure Test_Build_Frame (T : in Out Test_Case'Class);
   procedure Test_Build_Frame (T : in Out Test_Case'Class) is
      pragma Unreferenced (T);
      PDU     : PDU_Buffer := [others => 0];
      ADU     : ADU_Buffer;
      ADU_Len : Natural;
   begin
      --  FC03: 03 00 00 00 0A
      PDU (0) := 16#03#;
      PDU (1) := 16#00#;
      PDU (2) := 16#00#;
      PDU (3) := 16#00#;
      PDU (4) := 16#0A#;

      Build_Frame (ADU, ADU_Len, Transaction => 1234, Unit => 1,
                   PDU => PDU, PDU_Length => 5);

      --  MBAP: TransID(2) + ProtoID(2) + Len(2) + Unit(1) + PDU(5) = 12
      Assert (ADU_Len = 12, "ADU length should be 12");

      --  Transaction ID = 1234 = 0x04D2 (big endian)
      Assert (ADU (0) = 16#04#, "Trans ID high byte");
      Assert (ADU (1) = 16#D2#, "Trans ID low byte");

      --  Protocol ID = 0x0000
      Assert (ADU (2) = 16#00# and ADU (3) = 16#00#, "Protocol ID should be 0");

      --  Length = 6 (Unit ID + 5 PDU bytes)
      Assert (ADU (4) = 16#00# and ADU (5) = 16#06#, "Length should be 6");

      --  Unit ID
      Assert (ADU (6) = 16#01#, "Unit ID should be 1");

      --  PDU
      Assert (ADU (7) = 16#03#, "PDU FC should be 0x03");
   end Test_Build_Frame;

   --  Test: Parse valid TCP frame
   procedure Test_Parse_Valid_Frame (T : in Out Test_Case'Class);
   procedure Test_Parse_Valid_Frame (T : in Out Test_Case'Class) is
      pragma Unreferenced (T);
      ADU         : ADU_Buffer := [others => 0];
      PDU         : PDU_Buffer;
      Transaction : Transaction_Id;
      Unit        : Unit_Id;
      PDU_Len     : Natural;
      Result      : Status;
   begin
      --  Build a valid MBAP frame manually
      ADU (0) := 16#00#;  --  Trans ID high
      ADU (1) := 16#01#;  --  Trans ID low = 1
      ADU (2) := 16#00#;  --  Proto ID high
      ADU (3) := 16#00#;  --  Proto ID low
      ADU (4) := 16#00#;  --  Length high
      ADU (5) := 16#06#;  --  Length low = 6
      ADU (6) := 16#01#;  --  Unit ID
      ADU (7) := 16#03#;  --  FC
      ADU (8) := 16#00#;
      ADU (9) := 16#00#;
      ADU (10) := 16#00#;
      ADU (11) := 16#0A#;

      Parse_Frame (ADU, 12, Transaction, Unit, PDU, PDU_Len, Result);

      Assert (Result = Success, "Parse should succeed");
      Assert (Transaction = 1, "Transaction ID should be 1");
      Assert (Unit = 1, "Unit ID should be 1");
      Assert (PDU_Len = 5, "PDU length should be 5");
      Assert (PDU (0) = 16#03#, "FC should be 0x03");
   end Test_Parse_Valid_Frame;

   --  Test: Invalid protocol ID
   procedure Test_Invalid_Protocol_ID (T : in Out Test_Case'Class);
   procedure Test_Invalid_Protocol_ID (T : in Out Test_Case'Class) is
      pragma Unreferenced (T);
      ADU         : ADU_Buffer := [others => 0];
      PDU         : PDU_Buffer;
      Transaction : Transaction_Id;
      Unit        : Unit_Id;
      PDU_Len     : Natural;
      Result      : Status;
   begin
      ADU (0) := 16#00#;
      ADU (1) := 16#01#;
      ADU (2) := 16#00#;
      ADU (3) := 16#01#;  --  Wrong protocol ID
      ADU (4) := 16#00#;
      ADU (5) := 16#02#;
      ADU (6) := 16#01#;
      ADU (7) := 16#03#;

      Parse_Frame (ADU, 8, Transaction, Unit, PDU, PDU_Len, Result);

      Assert (Result = Frame_Error, "Should fail with invalid protocol ID");
   end Test_Invalid_Protocol_ID;

   --  Test: Get_Transaction_Id
   procedure Test_Get_Transaction_Id (T : in Out Test_Case'Class);
   procedure Test_Get_Transaction_Id (T : in Out Test_Case'Class) is
      pragma Unreferenced (T);
      ADU : ADU_Buffer := [others => 0];
   begin
      ADU (0) := 16#12#;
      ADU (1) := 16#34#;
      Assert (Get_Transaction_Id (ADU) = 16#1234#, "Transaction ID should be 0x1234");

      ADU (0) := 16#00#;
      ADU (1) := 16#00#;
      Assert (Get_Transaction_Id (ADU) = 0, "Transaction ID should be 0");

      ADU (0) := 16#FF#;
      ADU (1) := 16#FF#;
      Assert (Get_Transaction_Id (ADU) = 16#FFFF#, "Transaction ID should be 0xFFFF");
   end Test_Get_Transaction_Id;

   --  Test: Get_Expected_Length
   --  Returns total frame length (6 MBAP bytes before length + length field value)
   procedure Test_Get_Expected_Length (T : in Out Test_Case'Class);
   procedure Test_Get_Expected_Length (T : in Out Test_Case'Class) is
      pragma Unreferenced (T);
      ADU : ADU_Buffer := [others => 0];
   begin
      --  Length field = 6 -> total frame = 6 + 6 = 12
      ADU (4) := 16#00#;
      ADU (5) := 16#06#;
      Assert (Get_Expected_Length (ADU) = 12, "Expected length should be 12 (6 MBAP + 6)");

      --  Length field = 1 -> total frame = 6 + 1 = 7
      ADU (4) := 16#00#;
      ADU (5) := 16#01#;
      Assert (Get_Expected_Length (ADU) = 7, "Expected length should be 7 (6 MBAP + 1)");
   end Test_Get_Expected_Length;

   --  Test: Frame too short
   procedure Test_Frame_Too_Short (T : in Out Test_Case'Class);
   procedure Test_Frame_Too_Short (T : in Out Test_Case'Class) is
      pragma Unreferenced (T);
      ADU         : constant ADU_Buffer := [others => 0];
      PDU         : PDU_Buffer;
      Transaction : Transaction_Id;
      Unit        : Unit_Id;
      PDU_Len     : Natural;
      Result      : Status;
   begin
      Parse_Frame (ADU, 7, Transaction, Unit, PDU, PDU_Len, Result);  --  < 8
      Assert (Result = Frame_Error, "Frame too short should fail");
   end Test_Frame_Too_Short;

   --  Test: Length field too small (< 2)
   procedure Test_Length_Field_Too_Small (T : in Out Test_Case'Class);
   procedure Test_Length_Field_Too_Small (T : in Out Test_Case'Class) is
      pragma Unreferenced (T);
      ADU         : ADU_Buffer := [others => 0];
      PDU         : PDU_Buffer;
      Transaction : Transaction_Id;
      Unit        : Unit_Id;
      PDU_Len     : Natural;
      Result      : Status;
   begin
      ADU (0) := 16#00#;
      ADU (1) := 16#01#;
      ADU (2) := 16#00#;
      ADU (3) := 16#00#;  --  Valid protocol ID
      ADU (4) := 16#00#;
      ADU (5) := 16#01#;  --  Length = 1 (< 2, invalid)
      ADU (6) := 16#01#;
      ADU (7) := 16#03#;

      Parse_Frame (ADU, 8, Transaction, Unit, PDU, PDU_Len, Result);
      Assert (Result = Frame_Error, "Length field < 2 should fail");
   end Test_Length_Field_Too_Small;

   --  Test: Length field too large (> 254)
   procedure Test_Length_Field_Too_Large (T : in Out Test_Case'Class);
   procedure Test_Length_Field_Too_Large (T : in Out Test_Case'Class) is
      pragma Unreferenced (T);
      ADU         : ADU_Buffer := [others => 0];
      PDU         : PDU_Buffer;
      Transaction : Transaction_Id;
      Unit        : Unit_Id;
      PDU_Len     : Natural;
      Result      : Status;
   begin
      ADU (0) := 16#00#;
      ADU (1) := 16#01#;
      ADU (2) := 16#00#;
      ADU (3) := 16#00#;
      ADU (4) := 16#00#;
      ADU (5) := 16#FF#;  --  Length = 255 (> 254, invalid)
      ADU (6) := 16#01#;
      ADU (7) := 16#03#;

      Parse_Frame (ADU, 8, Transaction, Unit, PDU, PDU_Len, Result);
      Assert (Result = Frame_Error, "Length field > 254 should fail");
   end Test_Length_Field_Too_Large;

   --  Test: Length field mismatch with actual ADU length
   procedure Test_Length_Mismatch (T : in Out Test_Case'Class);
   procedure Test_Length_Mismatch (T : in Out Test_Case'Class) is
      pragma Unreferenced (T);
      ADU         : ADU_Buffer := [others => 0];
      PDU         : PDU_Buffer;
      Transaction : Transaction_Id;
      Unit        : Unit_Id;
      PDU_Len     : Natural;
      Result      : Status;
   begin
      ADU (0) := 16#00#;
      ADU (1) := 16#01#;
      ADU (2) := 16#00#;
      ADU (3) := 16#00#;
      ADU (4) := 16#00#;
      ADU (5) := 16#06#;  --  Length = 6 -> expect 12 bytes total
      ADU (6) := 16#01#;
      ADU (7) := 16#03#;

      Parse_Frame (ADU, 10, Transaction, Unit, PDU, PDU_Len, Result);  --  10 /= 12
      Assert (Result = Frame_Error, "Length mismatch should fail");
   end Test_Length_Mismatch;

   --  Test: Invalid Unit ID (> 247)
   procedure Test_Invalid_Unit_Id (T : in Out Test_Case'Class);
   procedure Test_Invalid_Unit_Id (T : in Out Test_Case'Class) is
      pragma Unreferenced (T);
      ADU         : ADU_Buffer := [others => 0];
      PDU         : PDU_Buffer;
      Transaction : Transaction_Id;
      Unit        : Unit_Id;
      PDU_Len     : Natural;
      Result      : Status;
   begin
      ADU (0) := 16#00#;
      ADU (1) := 16#01#;
      ADU (2) := 16#00#;
      ADU (3) := 16#00#;
      ADU (4) := 16#00#;
      ADU (5) := 16#02#;  --  Length = 2
      ADU (6) := 16#F8#;  --  Unit ID = 248 > 247
      ADU (7) := 16#03#;

      Parse_Frame (ADU, 8, Transaction, Unit, PDU, PDU_Len, Result);
      Assert (Result = Frame_Error, "Unit ID > 247 should fail");
   end Test_Invalid_Unit_Id;

   --  Test: Round-trip build and parse
   procedure Test_Round_Trip (T : in Out Test_Case'Class);
   procedure Test_Round_Trip (T : in Out Test_Case'Class) is
      pragma Unreferenced (T);
      PDU_In        : PDU_Buffer := [others => 0];
      PDU_Out       : PDU_Buffer;
      ADU           : ADU_Buffer;
      ADU_Len       : Natural;
      Trans_Out     : Transaction_Id;
      Unit_Out      : Unit_Id;
      PDU_Len_Out   : Natural;
      Result        : Status;
   begin
      PDU_In (0) := 16#06#;
      PDU_In (1) := 16#00#;
      PDU_In (2) := 16#10#;
      PDU_In (3) := 16#12#;
      PDU_In (4) := 16#34#;

      Build_Frame (ADU, ADU_Len, Transaction => 9999, Unit => 5,
                   PDU => PDU_In, PDU_Length => 5);
      Parse_Frame (ADU, ADU_Len, Trans_Out, Unit_Out, PDU_Out, PDU_Len_Out, Result);

      Assert (Result = Success, "Round-trip should succeed");
      Assert (Trans_Out = 9999, "Transaction ID should match");
      Assert (Unit_Out = 5, "Unit ID should match");
      Assert (PDU_Len_Out = 5, "PDU length should match");
      for I in 0 .. 4 loop
         Assert (PDU_Out (I) = PDU_In (I), "PDU byte" & I'Image & " should match");
      end loop;
   end Test_Round_Trip;

   --  Test: IPv6 loopback Listen / Connect / Send_Frame / Receive_Frame (incl. [::1])
   procedure Test_IPv6_Loopback (T : in Out Test_Case'Class);
   procedure Test_IPv6_Loopback (T : in Out Test_Case'Class) is
      pragma Unreferenced (T);
      package T_TCP renames Ada_Modbus.Transport.TCP;

      procedure Run_Once (Connect_Host : String) is
         Server : T_TCP.TCP_Connection;
         Client : T_TCP.TCP_Connection;
         Res    : Status;
         Frame  : constant Byte_Array (0 .. 11) :=
           [0, 1, 0, 0, 0, 6, 1, 3, 0, 0, 0, 2];

         task Server_Task is
            entry Start;
            entry Done (OK : out Boolean);
         end Server_Task;

         task body Server_Task is
            Peer   : T_TCP.TCP_Connection;
            Buf    : Byte_Array (0 .. 259);
            Len    : Natural := 0;
            S_Res  : Status;
            Passed : Boolean := False;
         begin
            accept Start;
            T_TCP.Accept_Connection (Server, Peer, S_Res);
            if S_Res = Success then
               T_TCP.Receive_Frame (Peer, Buf, Len, 2000, S_Res);
               if S_Res = Success and then Len = Frame'Length then
                  T_TCP.Send_Frame (Peer, Buf (0 .. Len - 1), S_Res);
                  Passed := (S_Res = Success);
               end if;
               T_TCP.Disconnect (Peer);
            end if;
            accept Done (OK : out Boolean) do
               OK := Passed;
            end Done;
         end Server_Task;

         Server_OK : Boolean := False;
         Recv      : Byte_Array (0 .. 259);
         Recv_Len  : Natural := 0;
      begin
         T_TCP.Listen (Server, "::1", 19503, Res);
         if Res /= Success then
            --  Gracefully skip on hosts without IPv6 loopback
            Server_Task.Start;
            Server_Task.Done (Server_OK);
            return;
         end if;

         Server_Task.Start;
         T_TCP.Connect (Client, Connect_Host, 19503, 2.0, Res);
         Assert (Res = Success, "IPv6 connect to " & Connect_Host & " failed");

         if Res = Success then
            T_TCP.Send_Frame (Client, Frame, Res);
            Assert (Res = Success, "IPv6 Send_Frame failed");
            T_TCP.Receive_Frame (Client, Recv, Recv_Len, 2000, Res);
            Assert (Res = Success and then Recv_Len = Frame'Length,
                    "IPv6 Receive_Frame failed");
            Assert (Recv (0 .. Recv_Len - 1) = Frame, "IPv6 frame mismatch");
         end if;

         Server_Task.Done (Server_OK);
         Assert (Server_OK, "IPv6 server echo failed");
         T_TCP.Disconnect (Client);
         T_TCP.Close_Server (Server);
      end Run_Once;
   begin
      Run_Once ("::1");
      Run_Once ("[::1]");
   end Test_IPv6_Loopback;

   --  Helper: send raw bytes on a GNAT.Sockets socket
   procedure Send_Raw
     (Sock : GNAT.Sockets.Socket_Type;
      Data : Byte_Array)
   is
      use Ada.Streams;
      Buf    : Stream_Element_Array (1 .. Stream_Element_Offset (Data'Length));
      Offset : Stream_Element_Offset := 1;
      Last   : Stream_Element_Offset;
   begin
      for I in Data'Range loop
         Buf (Stream_Element_Offset (I - Data'First + 1)) := Stream_Element (Data (I));
      end loop;
      while Offset <= Buf'Last loop
         GNAT.Sockets.Send_Socket (Sock, Buf (Offset .. Buf'Last), Last);
         exit when Last < Offset;
         Offset := Last + 1;
      end loop;
   end Send_Raw;

   --  Helper: create a listening IPv4 loopback socket on an OS-assigned port
   procedure Create_Loopback_Listener
     (Sock : out GNAT.Sockets.Socket_Type;
      Port : out Natural)
   is
      use GNAT.Sockets;
      Addr : Sock_Addr_Type;
   begin
      Create_Socket (Sock, Family_Inet, Socket_Stream);
      Set_Socket_Option (Sock, Socket_Level, (Reuse_Address, True));
      Addr := (Family => Family_Inet, Addr => Loopback_Inet_Addr, Port => 0);
      Bind_Socket (Sock, Addr);
      Listen_Socket (Sock, 1);
      Port := Natural (Get_Socket_Name (Sock).Port);
   end Create_Loopback_Listener;

   --  Test: Fragmented Receive_Frame (2-byte chunks)
   procedure Test_Fragmented_Receive_Frame (T : in out Test_Case'Class);
   procedure Test_Fragmented_Receive_Frame (T : in out Test_Case'Class) is
      pragma Unreferenced (T);
      package T_TCP renames Ada_Modbus.Transport.TCP;
      use type T_TCP.Connection_State;
      Frame  : constant Byte_Array (0 .. 11) :=
        [16#00#, 16#01#, 16#00#, 16#00#, 16#00#, 16#06#,
         16#01#, 16#03#, 16#00#, 16#00#, 16#00#, 16#0A#];
      Server : GNAT.Sockets.Socket_Type;
      Port   : Natural;
      Client : T_TCP.TCP_Connection;
      Res    : Status;
      Buf    : Byte_Array (0 .. 259);
      Len    : Natural := 0;

      task Sender is
         entry Start;
         entry Done;
      end Sender;

      task body Sender is
         Peer : GNAT.Sockets.Socket_Type;
         Addr : GNAT.Sockets.Sock_Addr_Type;
         Pos  : Natural := Frame'First;
      begin
         accept Start;
         GNAT.Sockets.Accept_Socket (Server, Peer, Addr);
         while Pos <= Frame'Last loop
            Send_Raw (Peer, Frame (Pos .. Natural'Min (Pos + 1, Frame'Last)));
            Pos := Pos + 2;
            delay 0.01;
         end loop;
         GNAT.Sockets.Close_Socket (Peer);
         accept Done;
      end Sender;
   begin
      Create_Loopback_Listener (Server, Port);
      Sender.Start;
      T_TCP.Connect (Client, "127.0.0.1", Port, 2.0, Res);
      Assert (Res = Success, "Fragmented test connect failed");
      T_TCP.Receive_Frame (Client, Buf, Len, 2000, Res);
      Assert (Res = Success, "Fragmented Receive_Frame should succeed");
      Assert (Len = Frame'Length, "Fragmented Receive_Frame length should be 12");
      Assert (Buf (0 .. Len - 1) = Frame, "Fragmented Receive_Frame payload mismatch");
      Assert (T_TCP.State (Client) = T_TCP.Connected,
              "Client should stay Connected after valid fragmented frame");
      Sender.Done;
      T_TCP.Disconnect (Client);
      GNAT.Sockets.Close_Socket (Server);
   end Test_Fragmented_Receive_Frame;

   --  Test: Peer disconnect mid-frame (4 MBAP bytes then close)
   procedure Test_Peer_Disconnect_Mid_Frame (T : in out Test_Case'Class);
   procedure Test_Peer_Disconnect_Mid_Frame (T : in out Test_Case'Class) is
      pragma Unreferenced (T);
      package T_TCP renames Ada_Modbus.Transport.TCP;
      use type T_TCP.Connection_State;
      Partial : constant Byte_Array (0 .. 3) := [16#00#, 16#01#, 16#00#, 16#00#];
      Server  : GNAT.Sockets.Socket_Type;
      Port    : Natural;
      Client  : T_TCP.TCP_Connection;
      Res     : Status;
      Buf     : Byte_Array (0 .. 259);
      Len     : Natural := 99;

      task Sender is
         entry Start;
         entry Done;
      end Sender;

      task body Sender is
         Peer : GNAT.Sockets.Socket_Type;
         Addr : GNAT.Sockets.Sock_Addr_Type;
      begin
         accept Start;
         GNAT.Sockets.Accept_Socket (Server, Peer, Addr);
         Send_Raw (Peer, Partial);
         GNAT.Sockets.Close_Socket (Peer);
         accept Done;
      end Sender;
   begin
      Create_Loopback_Listener (Server, Port);
      Sender.Start;
      T_TCP.Connect (Client, "127.0.0.1", Port, 2.0, Res);
      Assert (Res = Success, "Mid-frame disconnect connect failed");
      T_TCP.Receive_Frame (Client, Buf, Len, 2000, Res);
      Assert (Res = Frame_Error, "Mid-frame disconnect should return Frame_Error");
      Assert (Len = 0, "Length should be 0 on mid-frame disconnect");
      Assert (T_TCP.State (Client) = T_TCP.Disconnected,
              "Client should be Disconnected after peer closes mid-frame");
      Sender.Done;
      T_TCP.Disconnect (Client);
      GNAT.Sockets.Close_Socket (Server);
   end Test_Peer_Disconnect_Mid_Frame;

   --  Test: Buffer_Too_Small disconnects to prevent stream desync
   procedure Test_Buffer_Too_Small (T : in out Test_Case'Class);
   procedure Test_Buffer_Too_Small (T : in out Test_Case'Class) is
      pragma Unreferenced (T);
      package T_TCP renames Ada_Modbus.Transport.TCP;
      use type T_TCP.Connection_State;
      Frame  : constant Byte_Array (0 .. 11) :=
        [16#00#, 16#01#, 16#00#, 16#00#, 16#00#, 16#06#,
         16#01#, 16#03#, 16#00#, 16#00#, 16#00#, 16#0A#];
      Server : GNAT.Sockets.Socket_Type;
      Port   : Natural;
      Client : T_TCP.TCP_Connection;
      Res    : Status;
      Small  : Byte_Array (0 .. 7);
      Len    : Natural := 99;

      task Sender is
         entry Start;
         entry Done;
      end Sender;

      task body Sender is
         Peer : GNAT.Sockets.Socket_Type;
         Addr : GNAT.Sockets.Sock_Addr_Type;
      begin
         accept Start;
         GNAT.Sockets.Accept_Socket (Server, Peer, Addr);
         Send_Raw (Peer, Frame);
         delay 0.05;
         GNAT.Sockets.Close_Socket (Peer);
         accept Done;
      end Sender;
   begin
      Create_Loopback_Listener (Server, Port);
      Sender.Start;
      T_TCP.Connect (Client, "127.0.0.1", Port, 2.0, Res);
      Assert (Res = Success, "Buffer_Too_Small connect failed");
      T_TCP.Receive_Frame (Client, Small, Len, 2000, Res);
      Assert (Res = Buffer_Too_Small,
              "Receive_Frame with 8-byte buffer and 12-byte frame should return Buffer_Too_Small");
      Assert (Len = 0, "Length should be 0 on Buffer_Too_Small");
      Assert (T_TCP.State (Client) = T_TCP.Disconnected,
              "Client should disconnect on Buffer_Too_Small to prevent desync");
      Sender.Done;
      T_TCP.Disconnect (Client);
      GNAT.Sockets.Close_Socket (Server);
   end Test_Buffer_Too_Small;

   --  Test: Malformed MBAP headers over real sockets
   procedure Test_Malformed_MBAP_Over_Socket (T : in out Test_Case'Class);
   procedure Test_Malformed_MBAP_Over_Socket (T : in out Test_Case'Class) is
      pragma Unreferenced (T);
      package T_TCP renames Ada_Modbus.Transport.TCP;
      use type T_TCP.Connection_State;

      procedure Run_Malformed (Bad_Frame : Byte_Array; Label : String) is
         Server : GNAT.Sockets.Socket_Type;
         Port   : Natural;
         Client : T_TCP.TCP_Connection;
         Res    : Status;
         Buf    : Byte_Array (0 .. 259);
         Len    : Natural := 99;

         task Sender is
            entry Start;
            entry Done;
         end Sender;

         task body Sender is
            Peer : GNAT.Sockets.Socket_Type;
            Addr : GNAT.Sockets.Sock_Addr_Type;
         begin
            accept Start;
            GNAT.Sockets.Accept_Socket (Server, Peer, Addr);
            Send_Raw (Peer, Bad_Frame);
            delay 0.05;
            GNAT.Sockets.Close_Socket (Peer);
            accept Done;
         end Sender;
      begin
         Create_Loopback_Listener (Server, Port);
         Sender.Start;
         T_TCP.Connect (Client, "127.0.0.1", Port, 2.0, Res);
         Assert (Res = Success, Label & " connect failed");
         T_TCP.Receive_Frame (Client, Buf, Len, 2000, Res);
         Assert (Res = Frame_Error, Label & " should return Frame_Error");
         Assert (Len = 0, Label & " length should be 0");
         Assert (T_TCP.State (Client) = T_TCP.Disconnected,
                 Label & " should disconnect client");
         Sender.Done;
         T_TCP.Disconnect (Client);
         GNAT.Sockets.Close_Socket (Server);
      end Run_Malformed;
   begin
      --  Non-zero Protocol ID (0x0001)
      Run_Malformed ([16#00#, 16#01#, 16#00#, 16#01#, 16#00#, 16#06#,
                      16#01#, 16#03#, 16#00#, 16#00#, 16#00#, 16#0A#],
                     "Non-zero Protocol ID");
      --  MBAP Length < 2 (1)
      Run_Malformed ([16#00#, 16#01#, 16#00#, 16#00#, 16#00#, 16#01#,
                      16#01#, 16#03#],
                     "MBAP Length < 2");
      --  MBAP Length > 254 (255)
      Run_Malformed ([16#00#, 16#01#, 16#00#, 16#00#, 16#00#, 16#FF#,
                      16#01#, 16#03#],
                     "MBAP Length > 254");
   end Test_Malformed_MBAP_Over_Socket;

   --  Test: Connect error on closed port and I/O on disconnected handle
   procedure Test_Connect_Error_And_Disconnected_IO (T : in out Test_Case'Class);
   procedure Test_Connect_Error_And_Disconnected_IO (T : in out Test_Case'Class) is
      pragma Unreferenced (T);
      package T_TCP renames Ada_Modbus.Transport.TCP;
      use type T_TCP.Connection_State;
      Temp_Sock   : GNAT.Sockets.Socket_Type;
      Closed_Port : Natural;
      Client      : T_TCP.TCP_Connection;
      Res         : Status;
      Frame       : constant Byte_Array (0 .. 11) :=
        [16#00#, 16#01#, 16#00#, 16#00#, 16#00#, 16#06#,
         16#01#, 16#03#, 16#00#, 16#00#, 16#00#, 16#0A#];
      Buf         : Byte_Array (0 .. 259);
      Len         : Natural := 0;
   begin
      Create_Loopback_Listener (Temp_Sock, Closed_Port);
      GNAT.Sockets.Close_Socket (Temp_Sock);

      T_TCP.Connect (Client, "127.0.0.1", Closed_Port, 0.5, Res);
      Assert (Res /= Success, "Connect to closed port should fail");
      Assert (T_TCP.State (Client) = T_TCP.Error,
              "State should be Error after failed connect");
      Assert (T_TCP.Last_Error (Client)'Length > 0,
              "Last_Error should be non-empty after failed connect");
      T_TCP.Disconnect (Client);
      Assert (T_TCP.State (Client) = T_TCP.Disconnected,
              "State should be Disconnected after Disconnect");

      T_TCP.Send_Frame (Client, Frame, Res);
      Assert (Res = Frame_Error, "Send_Frame on disconnected socket should return Frame_Error");

      T_TCP.Receive_Frame (Client, Buf, Len, 100, Res);
      Assert (Res = Frame_Error, "Receive_Frame on disconnected socket should return Frame_Error");
   end Test_Connect_Error_And_Disconnected_IO;

   overriding procedure Register_Tests (T : in Out TCP_Test_Case) is
   begin
      Registration.Register_Routine (T, Test_Build_Frame'Access, "Build TCP frame");
      Registration.Register_Routine (T, Test_Parse_Valid_Frame'Access, "Parse valid frame");
      Registration.Register_Routine (T, Test_Invalid_Protocol_ID'Access, "Invalid protocol ID");
      Registration.Register_Routine (T, Test_Get_Transaction_Id'Access, "Get_Transaction_Id");
      Registration.Register_Routine (T, Test_Get_Expected_Length'Access, "Get_Expected_Length");
      Registration.Register_Routine (T, Test_Round_Trip'Access, "Round-trip");
      --  Error path tests
      Registration.Register_Routine (T, Test_Frame_Too_Short'Access, "Frame too short");
      Registration.Register_Routine (T, Test_Length_Field_Too_Small'Access, "Length field too small");
      Registration.Register_Routine (T, Test_Length_Field_Too_Large'Access, "Length field too large");
      Registration.Register_Routine (T, Test_Length_Mismatch'Access, "Length mismatch");
      Registration.Register_Routine (T, Test_Invalid_Unit_Id'Access, "Invalid Unit ID");
      Registration.Register_Routine (T, Test_IPv6_Loopback'Access, "IPv6 loopback (::1 and [::1])");
      Registration.Register_Routine (T, Test_Fragmented_Receive_Frame'Access,
                                     "Fragmented Receive_Frame");
      Registration.Register_Routine (T, Test_Peer_Disconnect_Mid_Frame'Access,
                                     "Peer disconnect mid-frame");
      Registration.Register_Routine (T, Test_Buffer_Too_Small'Access,
                                     "Buffer_Too_Small disconnect");
      Registration.Register_Routine (T, Test_Malformed_MBAP_Over_Socket'Access,
                                     "Malformed MBAP over socket");
      Registration.Register_Routine (T, Test_Connect_Error_And_Disconnected_IO'Access,
                                     "Connect error & disconnected I/O");
   end Register_Tests;

   function Suite return AUnit.Test_Suites.Access_Test_Suite is
      S : constant AUnit.Test_Suites.Access_Test_Suite := new AUnit.Test_Suites.Test_Suite;
   begin
      S.Add_Test (new TCP_Test_Case);
      return S;
   end Suite;

end Test_TCP;
