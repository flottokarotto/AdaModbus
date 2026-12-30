--  Ada_Modbus.Transport.TLS_Embedded - Pure-Ada ZFP/light TLS 1.3 Transport
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT
--
--  Provides zero-heap, zero-tasking, transport-agnostic TLS 1.3 (RFC 8446)
--  with Ed25519 X.509/mTLS authentication and optional X25519MLKEM768 hybrid
--  post-quantum key exchange via vendored sparktls-embedded.
--  Default port: 802 (Modbus/TCP Security)

with Ada_Modbus.Protocol.TCP;
with SPARKTLS;
with SPARKTLS.Client;
with SPARKTLS.Server;
with SPARKTLS.Session;
with SPARKTLS.X509;

package Ada_Modbus.Transport.TLS_Embedded
  with SPARK_Mode => On
is

   Default_TLS_Port : constant := 802;  --  Modbus/TCP Security port
   Default_ALPN     : constant String := "modbus";

   --  Re-exported configuration & diagnostic types from sparktls-embedded
   subtype Trust_Store     is SPARKTLS.X509.Trust_Store;
   subtype Client_Config   is SPARKTLS.Client.Client_Config;
   subtype Server_Config   is SPARKTLS.Server.Server_Config;
   subtype Identity_Config is SPARKTLS.Session.Identity_Config;
   subtype DER_Ref         is SPARKTLS.Session.DER_Ref;
   subtype Trust_Store_Ref is SPARKTLS.Session.Trust_Store_Ref;

   subtype Alert_Code      is SPARKTLS.Alert_Code;
   subtype Cipher_Suite    is SPARKTLS.Cipher_Suite;
   subtype KEX_Group       is SPARKTLS.KEX_Group;
   subtype Verify_Mode     is SPARKTLS.Verify_Mode;
   subtype Random_Fn       is SPARKTLS.Random_Fn;
   subtype Time_Fn         is SPARKTLS.Time_Fn;
   subtype Hostname_Type   is SPARKTLS.Hostname_Type;
   subtype ALPN_Type       is SPARKTLS.ALPN_Type;

   procedure Set_Hostname (H : out Hostname_Type; Name : String)
     renames SPARKTLS.Set_Hostname;

   procedure Set_ALPN (A : out ALPN_Type; Proto : String)
     renames SPARKTLS.Set_ALPN;

   type Connection_State is
     (Disconnected,
      Handshaking,
      Connected,
      Closing,
      Error);

   type Action is
     (Need_Input,
      Has_Output,
      Handshake_Done,
      Frame_Ready,
      Closed,
      Error);

   type TLS_Connection is limited private;

   --------------------------
   --  Trust Store Helpers --
   --------------------------

   procedure Init_Trust_Store (Store : out Trust_Store);

   procedure Add_Root_Cert
     (Store    : in out Trust_Store;
      Root_DER : Byte_Array;
      OK       : out Boolean)
     with Pre => Root_DER'Last < Natural'Last;

   function Valid_Connection (Conn : TLS_Connection) return Boolean
     with Ghost;

   --------------------------------------------------------------
   --  Role-Separated Lifecycle (Client links zero Server code) --
   --------------------------------------------------------------

   procedure Init_Client
     (Conn   : out TLS_Connection;
      Config : Client_Config;
      Result : out Status)
     with Post => Valid_Connection (Conn);

   procedure Advance_Client
     (Conn : in out TLS_Connection;
      Act  : out Action)
     with Pre  => Valid_Connection (Conn),
          Post => Valid_Connection (Conn);

   procedure Init_Server
     (Conn   : out TLS_Connection;
      Config : Server_Config;
      Result : out Status)
     with Post => Valid_Connection (Conn);

   procedure Advance_Server
     (Conn : in out TLS_Connection;
      Act  : out Action)
     with Pre  => Valid_Connection (Conn),
          Post => Valid_Connection (Conn);

   ------------------------------------------
   --  Transport-Agnostic Wire Ciphertext  --
   ------------------------------------------

   procedure Feed_Wire
     (Conn     : in out TLS_Connection;
      Data     : Byte_Array;
      Consumed : out Natural)
     with Pre  => Valid_Connection (Conn) and then Data'Last < Natural'Last,
          Post => Valid_Connection (Conn) and then Consumed <= Data'Length;

   function Has_Wire_Output (Conn : TLS_Connection) return Boolean;

   procedure Drain_Wire
     (Conn   : in out TLS_Connection;
      Buffer : out Byte_Array;
      Length : out Natural)
     with Pre  => Valid_Connection (Conn) and then Buffer'Last < Natural'Last,
          Post => Valid_Connection (Conn) and then Length <= Buffer'Length;

   ------------------------
   --  Modbus Frame I/O  --
   ------------------------

   procedure Send_Frame
     (Conn   : in out TLS_Connection;
      Frame  : Byte_Array;
      Result : out Status)
     with Pre  => Valid_Connection (Conn),
          Post => Valid_Connection (Conn);

   function Has_Frame (Conn : TLS_Connection) return Boolean;

   procedure Take_Frame
     (Conn   : in out TLS_Connection;
      Frame  : out Byte_Array;
      Length : out Natural;
      Result : out Status)
     with Pre  => Valid_Connection (Conn) and then Frame'Last < Natural'Last,
          Post => Valid_Connection (Conn) and then Length <= Frame'Length;

   ---------------------------
   --  Shutdown & Scrubbing --
   ---------------------------

   procedure Close (Conn : in out TLS_Connection)
     with Pre  => Valid_Connection (Conn),
          Post => Valid_Connection (Conn);

   procedure Drop (Conn : in out TLS_Connection)
     with Post => Valid_Connection (Conn);

   -------------------
   --  Diagnostics  --
   -------------------

   function State (Conn : TLS_Connection) return Connection_State;

   function Last_Alert (Conn : TLS_Connection) return Alert_Code;

   function Negotiated_Suite (Conn : TLS_Connection) return Cipher_Suite;

   function Negotiated_Group (Conn : TLS_Connection) return KEX_Group;

private

   Rx_Plain_Capacity : constant := 2 * Protocol.TCP.Max_ADU_Size;

   type TLS_Connection is limited record
      Sess          : SPARKTLS.Session.TLS_Session;
      Current_State : Connection_State := Disconnected;
      Rx_Plain      : Byte_Array (0 .. Rx_Plain_Capacity - 1) := [others => 0];
      Rx_Len        : Natural range 0 .. Rx_Plain_Capacity := 0;
      Tx_Plain      : Byte_Array (0 .. Protocol.TCP.Max_ADU_Size - 1) := [others => 0];
      Tx_Off        : Natural range 0 .. Protocol.TCP.Max_ADU_Size := 0;
      Tx_Len        : Natural range 0 .. Protocol.TCP.Max_ADU_Size := 0;
      Close_Pending : Boolean := False;
   end record;

   function Valid_Connection (Conn : TLS_Connection) return Boolean is
     (SPARKTLS.Session.Session_Invariant (Conn.Sess)
      and then Conn.Tx_Off <= Conn.Tx_Len);

end Ada_Modbus.Transport.TLS_Embedded;
