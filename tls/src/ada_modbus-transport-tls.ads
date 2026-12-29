--  Ada_Modbus.Transport.TLS - TLS/SSL Transport Layer
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT
--
--  Provides secure Modbus/TCP communication using TLS 1.3 and TLS 1.2.
--  Uses pure-Ada/SPARK SPARKTLS and SPARKTLSCrypto (no OpenSSL or C deps).
--  Default port: 802 (Modbus/TCP Security)

with Ada.Finalization;
with Ada.Strings.Unbounded;
private with GNAT.Sockets;
private with SPARKNaCl;
private with SPARKTLS;

package Ada_Modbus.Transport.TLS is

   use Ada.Strings.Unbounded;

   type TLS_Connection is limited new Ada.Finalization.Limited_Controlled with private;

   type TLS_Config is record
      Certificate_File : Unbounded_String := Null_Unbounded_String;
      Private_Key_File : Unbounded_String := Null_Unbounded_String;
      CA_File          : Unbounded_String := Null_Unbounded_String;
      Verify_Peer      : Boolean := True;
   end record;

   Default_TLS_Port : constant := 802;  --  Modbus/TCP Security port

   --  Connection state
   type Connection_State is (Disconnected, Connected, Listening, Error);

   function State (Connection : TLS_Connection) return Connection_State;

   function Last_Error (Connection : TLS_Connection) return String;

   -----------------------
   --  Client Functions --
   -----------------------

   procedure Connect
     (Connection : in out TLS_Connection;
      Host       : String;
      Port       : Natural := Default_TLS_Port;
      Config     : TLS_Config;
      Timeout_Ms : Natural := 5000;
      Result     : out Status);
   --  Connect to a Modbus/TCP Security server

   procedure Disconnect (Connection : in out TLS_Connection);
   --  Disconnect from server

   -----------------------
   --  Server Functions --
   -----------------------

   procedure Listen
     (Connection : in out TLS_Connection;
      Port       : Natural := Default_TLS_Port;
      Config     : TLS_Config;
      Result     : out Status);
   --  Start listening for TLS connections

   procedure Accept_Connection
     (Server     : TLS_Connection;
      Client     : in out TLS_Connection;
      Timeout_Ms : Natural := 0;
      Result     : out Status);
   --  Accept incoming TLS connection (0 = wait forever)

   procedure Close_Server (Connection : in out TLS_Connection);
   --  Stop listening

   -----------------
   --  Frame I/O  --
   -----------------

   procedure Send_Frame
     (Connection : in out TLS_Connection;
      Frame      : Byte_Array;
      Result     : out Status);
   --  Send a complete Modbus frame

   procedure Receive_Frame
     (Connection : in out TLS_Connection;
      Frame      : out Byte_Array;
      Length     : out Natural;
      Timeout_Ms : Natural := 1000;
      Result     : out Status);
   --  Receive a complete Modbus frame

private

   type Client_Session_Ptr is access all SPARKTLS.Client_Session;
   type Server_Session_Ptr is access all SPARKTLS.Server_Session;
   type Handshake_Pool_Ptr is access all SPARKTLS.Handshake_Pool;
   type Identity_Ptr is access all SPARKTLS.Identity;
   type Trust_Store_Ptr is access all SPARKTLS.Trust_Store;

   Plain_Buf_Capacity : constant := 32768;
   Wire_Buf_Capacity  : constant := 4096;

   type TLS_Connection is limited new Ada.Finalization.Limited_Controlled with record
      Sock          : GNAT.Sockets.Socket_Type := GNAT.Sockets.No_Socket;
      Client_Sess   : Client_Session_Ptr := null;
      Server_Sess   : Server_Session_Ptr := null;
      TLS_Pool      : Handshake_Pool_Ptr := null;
      Own_Identity  : Identity_Ptr := null;
      Custom_Roots  : Trust_Store_Ptr := null;
      Server_Mode   : Boolean := False;
      Verify_Peer   : Boolean := True;
      Current_State : Connection_State := Disconnected;
      Error_Message : Unbounded_String := Null_Unbounded_String;
      Plain_Buf     : Byte_Array (1 .. Plain_Buf_Capacity) := [others => 0];
      Plain_Pos     : Natural := 1;
      Plain_Len     : Natural := 0;
      Wire_Buf      : SPARKNaCl.Byte_Seq (0 .. 4095) := [others => 0];
      Wire_Pos      : SPARKNaCl.N32 := 0;
      Wire_Len      : SPARKNaCl.N32 := 0;
   end record;

   overriding procedure Finalize (Connection : in out TLS_Connection);

end Ada_Modbus.Transport.TLS;
