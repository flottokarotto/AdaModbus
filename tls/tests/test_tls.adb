--  Test_TLS - Self-contained Ada SPARKTLS Client/Server/mTLS Test Suite
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT
--
--  Run from repository root:
--    ./tls/bin/test_tls

with Ada.Command_Line;
with Ada.Directories;
with Ada.Strings.Unbounded;     use Ada.Strings.Unbounded;
with Ada.Text_IO;               use Ada.Text_IO;

with Ada_Modbus;                use Ada_Modbus;
with Ada_Modbus.Protocol;       use Ada_Modbus.Protocol;
with Ada_Modbus.Protocol.TCP;   use Ada_Modbus.Protocol.TCP;
with Ada_Modbus.Transport.TLS;  use Ada_Modbus.Transport.TLS;

procedure Test_TLS is

   Cert_Dir : constant String := "tests/integration/certs/";

   Tests_Run    : Natural := 0;
   Tests_Passed : Natural := 0;
   Tests_Failed : Natural := 0;

   procedure Report (Name : String; Passed : Boolean; Info : String := "") is
   begin
      Tests_Run := Tests_Run + 1;
      if Passed then
         Tests_Passed := Tests_Passed + 1;
         Put_Line ("  [PASS] " & Name);
      else
         Tests_Failed := Tests_Failed + 1;
         if Info'Length > 0 then
            Put_Line ("  [FAIL] " & Name & " (" & Info & ")");
         else
            Put_Line ("  [FAIL] " & Name);
         end if;
      end if;
   end Report;

   --  Echo/Modbus server task that serves one connection per Start call
   task type Modbus_TLS_Server_Task is
      entry Start
        (Port        : Natural;
         Verify_Peer : Boolean;
         Hold_Open   : Boolean := False);
      entry Wait_Listening (Listen_Result : out Status);
      entry Wait_Done;
   end Modbus_TLS_Server_Task;

   task body Modbus_TLS_Server_Task is
      S_Port        : Natural := 0;
      S_Verify_Peer : Boolean := False;
      S_Hold_Open   : Boolean := False;
      Server        : TLS_Connection;
      Client        : TLS_Connection;
      Cfg           : TLS_Config;
      Res           : Status;
      Req_Buf       : Byte_Array (0 .. Max_ADU_Size - 1);
      Req_Len       : Natural;
      Resp_PDU      : PDU_Buffer;
      Resp_PDU_Len  : Natural;
      Resp_ADU      : ADU_Buffer;
      Resp_ADU_Len  : Natural;
      Trans_Id      : Transaction_Id;
      Unit          : Unit_Id;
      PDU           : PDU_Buffer;
      PDU_Len       : Natural;
      Parse_Res     : Status;
   begin
      loop
         select
            accept Start
              (Port        : Natural;
               Verify_Peer : Boolean;
               Hold_Open   : Boolean := False)
            do
               S_Port        := Port;
               S_Verify_Peer := Verify_Peer;
               S_Hold_Open   := Hold_Open;
            end Start;
         or
            terminate;
         end select;

         Cfg :=
           (Certificate_File => To_Unbounded_String (Cert_Dir & "server.crt"),
            Private_Key_File => To_Unbounded_String (Cert_Dir & "server.key"),
            CA_File          => To_Unbounded_String (Cert_Dir & "ca.crt"),
            Verify_Peer      => S_Verify_Peer);

         Listen (Server, S_Port, Cfg, Res);

         accept Wait_Listening (Listen_Result : out Status) do
            Listen_Result := Res;
         end Wait_Listening;

         if Res = Success then
            Accept_Connection (Server, Client, 5000, Res);
            if Res = Success then
               --  Handle up to 4 frames until client disconnects or Hold_Open expires
               for I in 1 .. 4 loop
                  Receive_Frame (Client, Req_Buf, Req_Len, 1500, Res);
                  if Res = Timeout and then S_Hold_Open then
                     --  Wait once more so client timeout test completes cleanly
                     Receive_Frame (Client, Req_Buf, Req_Len, 1500, Res);
                  end if;
                  exit when Res /= Success;

                  Parse_Frame
                    (ADU         => Req_Buf,
                     ADU_Length  => Req_Len,
                     Transaction => Trans_Id,
                     Unit        => Unit,
                     PDU         => PDU,
                     PDU_Length  => PDU_Len,
                     Result      => Parse_Res);

                  if Parse_Res = Success and then PDU_Len >= 5
                    and then Function_Code (PDU (0)) = FC_Read_Holding_Registers
                  then
                     Resp_PDU := [others => 0];
                     Resp_PDU (0) := Byte (FC_Read_Holding_Registers);
                     Resp_PDU (1) := 6;
                     Resp_PDU (2) := 0;
                     Resp_PDU (3) := 100;
                     Resp_PDU (4) := 0;
                     Resp_PDU (5) := 200;
                     Resp_PDU (6) := 1;
                     Resp_PDU (7) := 44;  --  300 = 256 + 44
                     Resp_PDU_Len := 8;

                     Build_Frame
                       (ADU         => Resp_ADU,
                        ADU_Length  => Resp_ADU_Len,
                        Transaction => Trans_Id,
                        Unit        => Unit,
                        PDU         => Resp_PDU,
                        PDU_Length  => Resp_PDU_Len);

                     Send_Frame (Client, Resp_ADU (0 .. Resp_ADU_Len - 1), Res);
                     exit when Res /= Success;
                  end if;
               end loop;
               Disconnect (Client);
            end if;
            Close_Server (Server);
         end if;

         accept Wait_Done;
      end loop;
   end Modbus_TLS_Server_Task;

   procedure Run_Roundtrip_Test
     (Host        : String;
      Port        : Natural;
      Client_Cfg  : TLS_Config;
      Srv_Verify  : Boolean;
      Test_Label  : String)
   is
      Srv_Task   : Modbus_TLS_Server_Task;
      Srv_Status : Status;
      Conn       : TLS_Connection;
      Res        : Status;
      PDU_Buf    : PDU_Buffer;
      PDU_Len    : Natural;
      ADU_Buf    : ADU_Buffer;
      ADU_Len    : Natural;
      Resp_Buf   : Byte_Array (0 .. Max_ADU_Size - 1);
      Resp_Len   : Natural;
   begin
      Put_Line ("Test: " & Test_Label);

      Srv_Task.Start (Port => Port, Verify_Peer => Srv_Verify);
      Srv_Task.Wait_Listening (Srv_Status);
      Report (Test_Label & " - server listen", Srv_Status = Success);
      if Srv_Status /= Success then
         Srv_Task.Wait_Done;
         return;
      end if;

      Connect (Conn, Host, Port, Client_Cfg, 5000, Res);
      Report (Test_Label & " - client connect", Res = Success, Last_Error (Conn));
      if Res /= Success then
         Srv_Task.Wait_Done;
         return;
      end if;

      Encode_Read_Registers_Request
        (Buffer        => PDU_Buf,
         Length        => PDU_Len,
         FC            => FC_Read_Holding_Registers,
         Start_Address => 0,
         Quantity      => 3);
      Build_Frame
        (ADU         => ADU_Buf,
         ADU_Length  => ADU_Len,
         Transaction => 42,
         Unit        => 1,
         PDU         => PDU_Buf,
         PDU_Length  => PDU_Len);

      Send_Frame (Conn, ADU_Buf (0 .. ADU_Len - 1), Res);
      Report (Test_Label & " - send request", Res = Success, Last_Error (Conn));

      if Res = Success then
         Receive_Frame (Conn, Resp_Buf, Resp_Len, 5000, Res);
         Report (Test_Label & " - receive response", Res = Success, Last_Error (Conn));

         if Res = Success then
            declare
               OK : constant Boolean :=
                 Resp_Len = 15
                 and then Resp_Buf (7) = Byte (FC_Read_Holding_Registers)
                 and then Resp_Buf (8) = 6
                 and then Natural (Resp_Buf (9)) * 256 + Natural (Resp_Buf (10)) = 100
                 and then Natural (Resp_Buf (11)) * 256 + Natural (Resp_Buf (12)) = 200
                 and then Natural (Resp_Buf (13)) * 256 + Natural (Resp_Buf (14)) = 300;
            begin
               Report (Test_Label & " - register values match", OK);
            end;
         end if;
      end if;

      Disconnect (Conn);
      Report (Test_Label & " - disconnect", State (Conn) = Disconnected);
      Srv_Task.Wait_Done;
   end Run_Roundtrip_Test;

   procedure Test_Untrusted_CA_Rejected is
      Srv_Task   : Modbus_TLS_Server_Task;
      Srv_Status : Status;
      Conn       : TLS_Connection;
      Cfg        : TLS_Config;
      Res        : Status;
   begin
      Put_Line ("Test: Untrusted CA Rejection");

      Srv_Task.Start (Port => 18804, Verify_Peer => False);
      Srv_Task.Wait_Listening (Srv_Status);
      Report ("Untrusted CA - server listen", Srv_Status = Success);
      if Srv_Status /= Success then
         Srv_Task.Wait_Done;
         return;
      end if;

      --  Verify server.crt against client.crt as "CA" -> must fail verification
      Cfg :=
        (Certificate_File => Null_Unbounded_String,
         Private_Key_File => Null_Unbounded_String,
         CA_File          => To_Unbounded_String (Cert_Dir & "client.crt"),
         Verify_Peer      => True);

      Connect (Conn, "127.0.0.1", 18804, Cfg, 5000, Res);
      Report
        ("Untrusted CA - handshake rejected",
         Res /= Success and then State (Conn) = Error,
         Last_Error (Conn));

      Disconnect (Conn);
      Srv_Task.Wait_Done;
   end Test_Untrusted_CA_Rejected;

   procedure Test_Receive_Timeout_And_Continue is
      Srv_Task   : Modbus_TLS_Server_Task;
      Srv_Status : Status;
      Conn       : TLS_Connection;
      Cfg        : TLS_Config;
      Res        : Status;
      PDU_Buf    : PDU_Buffer;
      PDU_Len    : Natural;
      ADU_Buf    : ADU_Buffer;
      ADU_Len    : Natural;
      Resp_Buf   : Byte_Array (0 .. Max_ADU_Size - 1);
      Resp_Len   : Natural;
   begin
      Put_Line ("Test: Receive Timeout Keeps Session Usable");

      Srv_Task.Start (Port => 18805, Verify_Peer => False, Hold_Open => True);
      Srv_Task.Wait_Listening (Srv_Status);
      Report ("Receive timeout - server listen", Srv_Status = Success);
      if Srv_Status /= Success then
         Srv_Task.Wait_Done;
         return;
      end if;

      Cfg :=
        (Certificate_File => Null_Unbounded_String,
         Private_Key_File => Null_Unbounded_String,
         CA_File          => To_Unbounded_String (Cert_Dir & "ca.crt"),
         Verify_Peer      => True);

      Connect (Conn, "127.0.0.1", 18805, Cfg, 5000, Res);
      Report ("Receive timeout - client connect", Res = Success, Last_Error (Conn));
      if Res /= Success then
         Srv_Task.Wait_Done;
         return;
      end if;

      --  No request sent -> Receive_Frame must time out cleanly
      Receive_Frame (Conn, Resp_Buf, Resp_Len, 150, Res);
      Report
        ("Receive timeout - returns Timeout and stays Connected",
         Res = Timeout and then State (Conn) = Connected);

      --  Session must still work after timeout
      Encode_Read_Registers_Request
        (Buffer        => PDU_Buf,
         Length        => PDU_Len,
         FC            => FC_Read_Holding_Registers,
         Start_Address => 0,
         Quantity      => 3);
      Build_Frame
        (ADU         => ADU_Buf,
         ADU_Length  => ADU_Len,
         Transaction => 7,
         Unit        => 1,
         PDU         => PDU_Buf,
         PDU_Length  => PDU_Len);

      Send_Frame (Conn, ADU_Buf (0 .. ADU_Len - 1), Res);
      Report ("Receive timeout - send after timeout", Res = Success, Last_Error (Conn));
      if Res = Success then
         Receive_Frame (Conn, Resp_Buf, Resp_Len, 5000, Res);
         Report
           ("Receive timeout - receive after timeout",
            Res = Success and then Resp_Len = 15,
            Last_Error (Conn));
      end if;

      Disconnect (Conn);
      Srv_Task.Wait_Done;
   end Test_Receive_Timeout_And_Continue;

   procedure Test_Accept_Timeout is
      Server : TLS_Connection;
      Client : TLS_Connection;
      Cfg    : TLS_Config;
      Res    : Status;
   begin
      Put_Line ("Test: Accept_Connection Timeout");

      Cfg :=
        (Certificate_File => To_Unbounded_String (Cert_Dir & "server.crt"),
         Private_Key_File => To_Unbounded_String (Cert_Dir & "server.key"),
         CA_File          => Null_Unbounded_String,
         Verify_Peer      => False);

      Listen (Server, 18806, Cfg, Res);
      Report ("Accept timeout - server listen", Res = Success and then State (Server) = Listening, Last_Error (Server));
      if Res = Success then
         Accept_Connection (Server, Client, 150, Res);
         Report ("Accept timeout - returns Timeout", Res = Timeout);
         Close_Server (Server);
      end if;
   end Test_Accept_Timeout;

   procedure Test_Listen_Requires_CA_For_MTLS is
      Server : TLS_Connection;
      Cfg    : TLS_Config;
      Res    : Status;
   begin
      Put_Line ("Test: Listen Rejects Verify_Peer Without CA_File");

      Cfg :=
        (Certificate_File => To_Unbounded_String (Cert_Dir & "server.crt"),
         Private_Key_File => To_Unbounded_String (Cert_Dir & "server.key"),
         CA_File          => Null_Unbounded_String,
         Verify_Peer      => True);

      Listen (Server, 18808, Cfg, Res);
      Report
        ("Listen Verify_Peer without CA_File rejected",
         Res = Frame_Error and then State (Server) = Error);
      Close_Server (Server);
   end Test_Listen_Requires_CA_For_MTLS;

   procedure Test_Receive_Buffer_Too_Small is
      Srv_Task   : Modbus_TLS_Server_Task;
      Srv_Status : Status;
      Conn       : TLS_Connection;
      Cfg        : TLS_Config;
      Res        : Status;
      PDU_Buf    : PDU_Buffer;
      PDU_Len    : Natural;
      ADU_Buf    : ADU_Buffer;
      ADU_Len    : Natural;
      Small_Buf  : Byte_Array (0 .. 6);
      Full_Buf   : Byte_Array (0 .. Max_ADU_Size - 1);
      Resp_Len   : Natural;
   begin
      Put_Line ("Test: Receive_Frame Buffer_Too_Small Preserves Session");

      Srv_Task.Start (Port => 18809, Verify_Peer => False);
      Srv_Task.Wait_Listening (Srv_Status);
      Report ("Small buffer - server listen", Srv_Status = Success);
      if Srv_Status /= Success then
         Srv_Task.Wait_Done;
         return;
      end if;

      Cfg :=
        (Certificate_File => Null_Unbounded_String,
         Private_Key_File => Null_Unbounded_String,
         CA_File          => To_Unbounded_String (Cert_Dir & "ca.crt"),
         Verify_Peer      => True);

      Connect (Conn, "127.0.0.1", 18809, Cfg, 5000, Res);
      Report ("Small buffer - client connect", Res = Success, Last_Error (Conn));
      if Res /= Success then
         Srv_Task.Wait_Done;
         return;
      end if;

      Encode_Read_Registers_Request
        (Buffer        => PDU_Buf,
         Length        => PDU_Len,
         FC            => FC_Read_Holding_Registers,
         Start_Address => 0,
         Quantity      => 3);
      Build_Frame
        (ADU         => ADU_Buf,
         ADU_Length  => ADU_Len,
         Transaction => 9,
         Unit        => 1,
         PDU         => PDU_Buf,
         PDU_Length  => PDU_Len);

      Send_Frame (Conn, ADU_Buf (0 .. ADU_Len - 1), Res);
      Report ("Small buffer - send request", Res = Success, Last_Error (Conn));
      if Res = Success then
         Receive_Frame (Conn, Small_Buf, Resp_Len, 5000, Res);
         Report
           ("Small buffer - returns Buffer_Too_Small & stays Connected",
            Res = Buffer_Too_Small and then State (Conn) = Connected);

         Receive_Frame (Conn, Full_Buf, Resp_Len, 5000, Res);
         Report
           ("Small buffer - retry with full buffer succeeds",
            Res = Success and then Resp_Len = 15,
            Last_Error (Conn));
      end if;

      Disconnect (Conn);
      Srv_Task.Wait_Done;
   end Test_Receive_Buffer_Too_Small;

begin
   Put_Line ("===========================================");
   Put_Line ("  AdaModbus SPARKTLS Test Suite");
   Put_Line ("===========================================");
   Put_Line ("");

   if not Ada.Directories.Exists (Cert_Dir & "ca.crt")
     or else not Ada.Directories.Exists (Cert_Dir & "server.crt")
     or else not Ada.Directories.Exists (Cert_Dir & "client.crt")
   then
      Put_Line ("Error: Test certificates not found in " & Cert_Dir);
      Put_Line ("Run: tests/integration/certs/generate_test_certs.sh");
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
      return;
   end if;

   Run_Roundtrip_Test
     (Host       => "127.0.0.1",
      Port       => 18801,
      Client_Cfg =>
        (Certificate_File => Null_Unbounded_String,
         Private_Key_File => Null_Unbounded_String,
         CA_File          => To_Unbounded_String (Cert_Dir & "ca.crt"),
         Verify_Peer      => True),
      Srv_Verify => False,
      Test_Label => "Server-auth TLS (127.0.0.1)");
   Put_Line ("");

   Run_Roundtrip_Test
     (Host       => "localhost",
      Port       => 18802,
      Client_Cfg =>
        (Certificate_File => Null_Unbounded_String,
         Private_Key_File => Null_Unbounded_String,
         CA_File          => To_Unbounded_String (Cert_Dir & "ca.crt"),
         Verify_Peer      => True),
      Srv_Verify => False,
      Test_Label => "Server-auth TLS (localhost)");
   Put_Line ("");

   Run_Roundtrip_Test
     (Host       => "127.0.0.1",
      Port       => 18803,
      Client_Cfg =>
        (Certificate_File => To_Unbounded_String (Cert_Dir & "client.crt"),
         Private_Key_File => To_Unbounded_String (Cert_Dir & "client.key"),
         CA_File          => To_Unbounded_String (Cert_Dir & "ca.crt"),
         Verify_Peer      => True),
      Srv_Verify => True,
      Test_Label => "Mutual TLS (mTLS)");
   Put_Line ("");

   Run_Roundtrip_Test
     (Host       => "127.0.0.1",
      Port       => 18807,
      Client_Cfg =>
        (Certificate_File => Null_Unbounded_String,
         Private_Key_File => Null_Unbounded_String,
         CA_File          => Null_Unbounded_String,
         Verify_Peer      => False),
      Srv_Verify => False,
      Test_Label => "TLS without Verify_Peer");
   Put_Line ("");

   Test_Untrusted_CA_Rejected;
   Put_Line ("");

   Test_Receive_Timeout_And_Continue;
   Put_Line ("");

   Test_Accept_Timeout;
   Put_Line ("");

   Test_Listen_Requires_CA_For_MTLS;
   Put_Line ("");

   Test_Receive_Buffer_Too_Small;
   Put_Line ("");

   Put_Line ("===========================================");
   Put_Line ("  Summary: Total=" & Tests_Run'Image &
             " Passed=" & Tests_Passed'Image &
             " Failed=" & Tests_Failed'Image);
   Put_Line ("===========================================");

   if Tests_Failed = 0 then
      Put_Line ("SPARKTLS TESTS PASSED");
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Success);
   else
      Put_Line ("SPARKTLS TESTS FAILED");
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Test_TLS;
