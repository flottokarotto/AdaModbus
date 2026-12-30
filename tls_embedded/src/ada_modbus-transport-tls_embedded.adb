--  Ada_Modbus.Transport.TLS_Embedded - Implementation
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT

with SPARKTLS.Profile;

package body Ada_Modbus.Transport.TLS_Embedded
  with SPARK_Mode => On
is

   use type SPARKTLS.Action;
   use type SPARKTLS.N32;
   use type SPARKTLS.Session.Handshake_State;

   procedure Reset_Buffers (Conn : in out TLS_Connection)
     with Pre  => SPARKTLS.Session.Session_Invariant (Conn.Sess),
          Post => Valid_Connection (Conn)
                  and then Conn.Rx_Len = 0
                  and then Conn.Tx_Off = 0
                  and then Conn.Tx_Len = 0
                  and then not Conn.Close_Pending
   is
   begin
      Conn.Rx_Plain      := [others => 0];
      Conn.Rx_Len        := 0;
      Conn.Tx_Plain      := [others => 0];
      Conn.Tx_Off        := 0;
      Conn.Tx_Len        := 0;
      Conn.Close_Pending := False;
   end Reset_Buffers;

   procedure Fail_Connection (Conn : in out TLS_Connection)
     with Post => Valid_Connection (Conn)
   is
   begin
      SPARKTLS.Session.Drop (Conn.Sess);
      Reset_Buffers (Conn);
      Conn.Current_State := Error;
   end Fail_Connection;

   function Has_Invalid_MBAP (Conn : TLS_Connection) return Boolean is
      MBAP_Len : Natural;
   begin
      if Conn.Rx_Len < 6 then
         return False;
      end if;

      --  Protocol ID (bytes 2..3) must be 0x0000
      if Conn.Rx_Plain (2) /= 0 or else Conn.Rx_Plain (3) /= 0 then
         return True;
      end if;

      MBAP_Len := Natural (Conn.Rx_Plain (4)) * 256 + Natural (Conn.Rx_Plain (5));
      return MBAP_Len < 2 or else 6 + MBAP_Len > Protocol.TCP.Max_ADU_Size;
   end Has_Invalid_MBAP;

   procedure Read_Plain_Into_Rx
     (Conn : in out TLS_Connection;
      OK   : out Boolean)
     with Pre  => Valid_Connection (Conn),
          Post => Valid_Connection (Conn)
   is
      Free : constant Natural := Rx_Plain_Capacity - Conn.Rx_Len;
      Tmp  : SPARKTLS.Byte_Seq (0 .. SPARKTLS.N32 (Rx_Plain_Capacity) - 1) :=
        [others => 0];
      Got  : SPARKTLS.N32 := 0;
   begin
      OK := True;
      if Free = 0 then
         --  Buffer full without a complete frame (or caller has not taken frames)
         if not Has_Frame (Conn) then
            OK := False;
         end if;
         return;
      end if;

      SPARKTLS.Session.Read_Plaintext (Conn.Sess, Tmp (0 .. SPARKTLS.N32 (Free) - 1), Got);
      if Natural (Got) > Free then
         Got := SPARKTLS.N32 (Free);
      end if;
      for I in 0 .. Natural (Got) - 1 loop
         pragma Loop_Invariant (I < Free);
         pragma Loop_Invariant (Conn.Rx_Len = Conn.Rx_Len'Loop_Entry);
         Conn.Rx_Plain (Conn.Rx_Len + I) := Byte (Tmp (SPARKTLS.N32 (I)));
      end loop;
      Conn.Rx_Len := Conn.Rx_Len + Natural (Got);
      Tmp := [others => 0];  --  adalang-analyzer: ignore Dead_Store -- rationale: intentional scrub of plaintext stack buffer

      if Has_Invalid_MBAP (Conn) then
         OK := False;
      end if;
   end Read_Plain_Into_Rx;

   procedure Advance_Pending_Tx_And_Close
     (Conn    : in out TLS_Connection;
      Handled : out Boolean;
      Act     : out Action)
     with Pre  => Valid_Connection (Conn),
          Post => Valid_Connection (Conn)
   is
      Plain   : SPARKTLS.Byte_Seq (0 .. SPARKTLS.N32 (Protocol.TCP.Max_ADU_Size) - 1) :=
        [others => 0];
      Rem_Len : Natural;
      Written : SPARKTLS.N32 := 0;
      OK      : Boolean := False;
   begin
      Handled := False;
      Act     := Need_Input;

      if Conn.Tx_Off < Conn.Tx_Len then
         Handled := True;
         if Has_Wire_Output (Conn) then
            Act := Has_Output;
            return;
         end if;

         Rem_Len := Conn.Tx_Len - Conn.Tx_Off;
         for I in 0 .. Rem_Len - 1 loop
            Plain (SPARKTLS.N32 (I)) := SPARKTLS.Byte (Conn.Tx_Plain (Conn.Tx_Off + I));
         end loop;

         SPARKTLS.Session.Write_Plaintext
           (Conn.Sess, Plain (0 .. SPARKTLS.N32 (Rem_Len) - 1), Written, OK);
         Plain := [others => 0];  --  adalang-analyzer: ignore Dead_Store -- rationale: intentional scrub of plaintext stack buffer

         if not OK or else Written = 0 then
            Fail_Connection (Conn);
            Act := Error;
            return;
         end if;

         if Natural (Written) > Rem_Len then
            Written := SPARKTLS.N32 (Rem_Len);
         end if;
         Conn.Tx_Off := Conn.Tx_Off + Natural (Written);
         if Conn.Tx_Off >= Conn.Tx_Len then
            Conn.Tx_Plain := [others => 0];
            Conn.Tx_Off   := 0;
            Conn.Tx_Len   := 0;
         end if;

         Act := Has_Output;
         return;
      end if;

      if Conn.Close_Pending then
         Handled := True;
         if Has_Wire_Output (Conn) then
            Act := Has_Output;
            return;
         end if;

         SPARKTLS.Session.Close_Notify (Conn.Sess);
         Conn.Close_Pending := False;
         if Conn.Sess.Local_Closed then
            Conn.Current_State := Closing;
         end if;
         if Has_Wire_Output (Conn) then
            Act := Has_Output;
            return;
         end if;
         Handled := False;
      end if;

      if Conn.Current_State = Closing and then Has_Wire_Output (Conn) then
         Handled := True;
         Act     := Has_Output;
      end if;
   end Advance_Pending_Tx_And_Close;

   procedure Map_Raw_Action
     (Conn       : in out TLS_Connection;
      Raw_Act    : SPARKTLS.Action;
      Act        : out Action;
      Keep_Going : out Boolean)
     with Pre  => Valid_Connection (Conn),
          Post => Valid_Connection (Conn)
   is
      Read_OK : Boolean;
   begin
      Keep_Going := False;
      if Conn.Sess.Local_Closed and then Conn.Current_State = Connected then
         Conn.Current_State := Closing;
      end if;

      case Raw_Act is
         when SPARKTLS.Act_Need_Input =>
            Act := Need_Input;

         when SPARKTLS.Act_Has_Output =>
            Act := Has_Output;

         when SPARKTLS.Act_Handshake_Done =>
            Conn.Current_State := Connected;
            Act := Handshake_Done;

         when SPARKTLS.Act_Plaintext_Ready =>
            Read_Plain_Into_Rx (Conn, Read_OK);
            if not Read_OK then
               Fail_Connection (Conn);
               Act := Error;
               return;
            end if;
            if Has_Frame (Conn) then
               Act := Frame_Ready;
            else
               Keep_Going := True;
               Act := Need_Input;
            end if;

         when SPARKTLS.Act_Closed =>
            Reset_Buffers (Conn);
            Conn.Current_State := Disconnected;
            Act := Closed;

         when SPARKTLS.Act_Error =>
            --  Preserve queued fatal alert in Out_Buf and diagnostic Last_Alert;
            --  SPARKTLS already wiped secrets on transition to HS_Error.
            Reset_Buffers (Conn);
            Conn.Current_State := Error;
            Act := Error;
      end case;
   end Map_Raw_Action;

   ----------------------
   -- Init_Trust_Store --
   ----------------------

   procedure Init_Trust_Store (Store : out Trust_Store) is
   begin
      SPARKTLS.X509.Init_Trust_Store (Store);
   end Init_Trust_Store;

   -------------------
   -- Add_Root_Cert --
   -------------------

   procedure Add_Root_Cert
     (Store    : in out Trust_Store;
      Root_DER : Byte_Array;
      OK       : out Boolean)
   is
      DER : SPARKTLS.Byte_Seq (0 .. SPARKTLS.Profile.Max_Cert_DER - 1) :=
        [others => 0];
   begin
      OK := False;
      if Root_DER'Length = 0
        or else Root_DER'Length > Natural (SPARKTLS.Profile.Max_Cert_DER)
      then
         return;
      end if;

      for I in 0 .. Root_DER'Length - 1 loop
         DER (SPARKTLS.N32 (I)) := SPARKTLS.Byte (Root_DER (Root_DER'First + I));
      end loop;
      SPARKTLS.X509.Add_Root_Cert
        (Store, DER (0 .. SPARKTLS.N32 (Root_DER'Length) - 1), OK);
   end Add_Root_Cert;

   -----------------
   -- Init_Client --
   -----------------

   procedure Init_Client
     (Conn   : out TLS_Connection;
      Config : Client_Config;
      Result : out Status)
   is
      OK : Boolean := False;
   begin
      SPARKTLS.Client.Init (Conn.Sess, Config, OK);
      Conn.Rx_Plain      := [others => 0];
      Conn.Rx_Len        := 0;
      Conn.Tx_Plain      := [others => 0];
      Conn.Tx_Off        := 0;
      Conn.Tx_Len        := 0;
      Conn.Close_Pending := False;
      if OK then
         Conn.Current_State := Handshaking;
         Result := Success;
      else
         Conn.Current_State := Error;
         Result := Frame_Error;
      end if;
   end Init_Client;

   --------------------
   -- Advance_Client --
   --------------------

   procedure Advance_Client
     (Conn : in out TLS_Connection;
      Act  : out Action)
   is
      Raw_Act    : SPARKTLS.Action;
      Keep_Going : Boolean;
      Handled    : Boolean;
   begin
      if Conn.Current_State = Error then
         Act := Error;
         return;
      end if;

      if Conn.Current_State = Disconnected then
         Act := Closed;
         return;
      end if;

      if Has_Invalid_MBAP (Conn) then
         Fail_Connection (Conn);
         Act := Error;
         return;
      end if;

      Advance_Pending_Tx_And_Close (Conn, Handled, Act);
      if Handled then
         return;
      end if;

      if Has_Frame (Conn) then
         Act := Frame_Ready;
         return;
      end if;

      for Iter in 1 .. Protocol.TCP.Max_ADU_Size loop
         pragma Loop_Invariant (Valid_Connection (Conn));
         SPARKTLS.Client.Advance (Conn.Sess, Raw_Act);
         Map_Raw_Action (Conn, Raw_Act, Act, Keep_Going);
         exit when not Keep_Going;
      end loop;
   end Advance_Client;

   -----------------
   -- Init_Server --
   -----------------

   procedure Init_Server
     (Conn   : out TLS_Connection;
      Config : Server_Config;
      Result : out Status)
   is
      OK : Boolean := False;
   begin
      SPARKTLS.Server.Init (Conn.Sess, Config, OK);
      Conn.Rx_Plain      := [others => 0];
      Conn.Rx_Len        := 0;
      Conn.Tx_Plain      := [others => 0];
      Conn.Tx_Off        := 0;
      Conn.Tx_Len        := 0;
      Conn.Close_Pending := False;
      if OK then
         Conn.Current_State := Handshaking;
         Result := Success;
      else
         Conn.Current_State := Error;
         Result := Frame_Error;
      end if;
   end Init_Server;

   --------------------
   -- Advance_Server --
   --------------------

   procedure Advance_Server
     (Conn : in out TLS_Connection;
      Act  : out Action)
   is
      Raw_Act    : SPARKTLS.Action;
      Keep_Going : Boolean;
      Handled    : Boolean;
   begin
      if Conn.Current_State = Error then
         Act := Error;
         return;
      end if;

      if Conn.Current_State = Disconnected then
         Act := Closed;
         return;
      end if;

      if Has_Invalid_MBAP (Conn) then
         Fail_Connection (Conn);
         Act := Error;
         return;
      end if;

      Advance_Pending_Tx_And_Close (Conn, Handled, Act);
      if Handled then
         return;
      end if;

      if Has_Frame (Conn) then
         Act := Frame_Ready;
         return;
      end if;

      for Iter in 1 .. Protocol.TCP.Max_ADU_Size loop
         pragma Loop_Invariant (Valid_Connection (Conn));
         SPARKTLS.Server.Advance (Conn.Sess, Raw_Act);
         Map_Raw_Action (Conn, Raw_Act, Act, Keep_Going);
         exit when not Keep_Going;
      end loop;
   end Advance_Server;

   ---------------
   -- Feed_Wire --
   ---------------

   procedure Feed_Wire
     (Conn     : in out TLS_Connection;
      Data     : Byte_Array;
      Consumed : out Natural)
   is
      Chunk_Max : constant := 512;
      Buf       : SPARKTLS.Byte_Seq (0 .. Chunk_Max - 1) := [others => 0];
      Offset    : Natural := 0;
      Take      : Natural;
      Fed       : SPARKTLS.N32;
   begin
      Consumed := 0;
      if Conn.Current_State in Disconnected | Error then
         return;
      end if;

      while Offset < Data'Length loop
         pragma Loop_Invariant (Offset < Data'Length);
         pragma Loop_Invariant (Consumed = Offset);
         pragma Loop_Invariant (Valid_Connection (Conn));
         Take := Natural'Min (Chunk_Max, Data'Length - Offset);
         for I in 0 .. Take - 1 loop
            pragma Loop_Invariant (Offset + I < Data'Length);
            Buf (SPARKTLS.N32 (I)) := SPARKTLS.Byte (Data (Data'First + Offset + I));
         end loop;
         SPARKTLS.Session.Feed_Input (Conn.Sess, Buf (0 .. SPARKTLS.N32 (Take) - 1), Fed);
         if Natural (Fed) > Take then
            Fed := SPARKTLS.N32 (Take);
         end if;
         Consumed := Consumed + Natural (Fed);
         Offset   := Offset + Natural (Fed);
         exit when Natural (Fed) < Take;
      end loop;
   end Feed_Wire;

   ---------------------
   -- Has_Wire_Output --
   ---------------------

   function Has_Wire_Output (Conn : TLS_Connection) return Boolean is
   begin
      return SPARKTLS.Session.Has_Output (Conn.Sess);
   end Has_Wire_Output;

   ----------------
   -- Drain_Wire --
   ----------------

   procedure Drain_Wire
     (Conn   : in out TLS_Connection;
      Buffer : out Byte_Array;
      Length : out Natural)
   is
      Chunk_Max : constant := 512;
      Tmp       : SPARKTLS.Byte_Seq (0 .. Chunk_Max - 1) := [others => 0];
      Offset    : Natural := 0;
      Want      : Natural;
      Got       : SPARKTLS.N32;
   begin
      Length := 0;
      Buffer := [others => 0];

      while Offset < Buffer'Length and then SPARKTLS.Session.Has_Output (Conn.Sess) loop
         pragma Loop_Invariant (Offset < Buffer'Length);
         pragma Loop_Invariant (Length = Offset);
         pragma Loop_Invariant (Valid_Connection (Conn));
         Want := Natural'Min (Chunk_Max, Buffer'Length - Offset);
         SPARKTLS.Session.Drain_Output (Conn.Sess, Tmp (0 .. SPARKTLS.N32 (Want) - 1), Got);
         exit when Got = 0;
         if Natural (Got) > Want then
            Got := SPARKTLS.N32 (Want);
         end if;
         for I in 0 .. Natural (Got) - 1 loop
            pragma Loop_Invariant (Offset + I < Buffer'Length);
            Buffer (Buffer'First + Offset + I) := Byte (Tmp (SPARKTLS.N32 (I)));
         end loop;
         Offset := Offset + Natural (Got);
         Length := Offset;
      end loop;
   end Drain_Wire;

   ----------------
   -- Send_Frame --
   ----------------

   procedure Send_Frame
     (Conn   : in out TLS_Connection;
      Frame  : Byte_Array;
      Result : out Status)
   is
      Plain   : SPARKTLS.Byte_Seq (0 .. SPARKTLS.N32 (Protocol.TCP.Max_ADU_Size) - 1) :=
        [others => 0];
      Written : SPARKTLS.N32 := 0;
      OK      : Boolean := False;
      Rem_Len : Natural;
   begin
      if Conn.Current_State /= Connected
        or else Conn.Sess.State /= SPARKTLS.Session.HS_Connected
        or else Conn.Tx_Off < Conn.Tx_Len
        or else Conn.Close_Pending
        or else Has_Wire_Output (Conn)
      then
         Result := Frame_Error;
         return;
      end if;

      if Frame'Length < Protocol.TCP.MBAP_Header_Size
        or else Frame'Length > Protocol.TCP.Max_ADU_Size
      then
         Result := Frame_Error;
         return;
      end if;

      for I in 0 .. Frame'Length - 1 loop
         Plain (SPARKTLS.N32 (I)) := SPARKTLS.Byte (Frame (Frame'First + I));
      end loop;
      SPARKTLS.Session.Write_Plaintext
        (Conn.Sess, Plain (0 .. SPARKTLS.N32 (Frame'Length) - 1), Written, OK);
      Plain := [others => 0];  --  adalang-analyzer: ignore Dead_Store -- rationale: intentional scrub of plaintext stack buffer

      if not OK or else Written = 0 then
         Result := Frame_Error;
         return;
      end if;

      --  If Peer_Record_Limit forced a partial write, stage tail for Advance_*
      if Natural (Written) < Frame'Length then
         Rem_Len := Frame'Length - Natural (Written);
         for I in 0 .. Rem_Len - 1 loop
            Conn.Tx_Plain (I) := Frame (Frame'First + Natural (Written) + I);
         end loop;
         Conn.Tx_Off := 0;
         Conn.Tx_Len := Rem_Len;
      end if;

      Result := Success;
   end Send_Frame;

   ---------------
   -- Has_Frame --
   ---------------

   function Has_Frame (Conn : TLS_Connection) return Boolean is
      MBAP_Len : Natural;
   begin
      if Conn.Rx_Len < 6 or else Has_Invalid_MBAP (Conn) then
         return False;
      end if;

      MBAP_Len := Natural (Conn.Rx_Plain (4)) * 256 + Natural (Conn.Rx_Plain (5));
      return Conn.Rx_Len >= 6 + MBAP_Len;
   end Has_Frame;

   ----------------
   -- Take_Frame --
   ----------------

   procedure Take_Frame
     (Conn   : in out TLS_Connection;
      Frame  : out Byte_Array;
      Length : out Natural;
      Result : out Status)
   is
      MBAP_Len : Natural;
      Total    : Natural;
      Rem_Len  : Natural;
   begin
      Length := 0;
      Frame  := [others => 0];

      if Conn.Rx_Len < 6 or else Has_Invalid_MBAP (Conn) then
         Result := Frame_Error;
         return;
      end if;

      MBAP_Len := Natural (Conn.Rx_Plain (4)) * 256 + Natural (Conn.Rx_Plain (5));
      Total    := 6 + MBAP_Len;

      if Total < 8
        or else Total > Protocol.TCP.Max_ADU_Size
        or else Conn.Rx_Len < Total
      then
         Result := Frame_Error;
         return;
      end if;

      if Frame'Length < Total then
         Result := Buffer_Too_Small;
         return;
      end if;

      for I in 0 .. Total - 1 loop
         Frame (Frame'First + I) := Conn.Rx_Plain (I);
      end loop;

      Rem_Len := Conn.Rx_Len - Total;
      for I in 0 .. Rem_Len - 1 loop
         Conn.Rx_Plain (I) := Conn.Rx_Plain (Total + I);
      end loop;
      for I in Rem_Len .. Conn.Rx_Len - 1 loop
         Conn.Rx_Plain (I) := 0;
      end loop;
      Conn.Rx_Len := Rem_Len;

      Length := Total;
      Result := Success;
   end Take_Frame;

   -----------
   -- Close --
   -----------

   procedure Close (Conn : in out TLS_Connection) is
   begin
      if Conn.Current_State = Connected then
         if Conn.Tx_Off < Conn.Tx_Len or else Has_Wire_Output (Conn) then
            Conn.Close_Pending := True;
         else
            SPARKTLS.Session.Close_Notify (Conn.Sess);
            if Conn.Sess.Local_Closed then
               Conn.Current_State := Closing;
            end if;
         end if;
      end if;
   end Close;

   ----------
   -- Drop --
   ----------

   procedure Drop (Conn : in out TLS_Connection) is
   begin
      SPARKTLS.Session.Drop (Conn.Sess);
      Reset_Buffers (Conn);
      Conn.Current_State := Disconnected;
   end Drop;

   -----------
   -- State --
   -----------

   function State (Conn : TLS_Connection) return Connection_State is
   begin
      return Conn.Current_State;
   end State;

   ----------------
   -- Last_Alert --
   ----------------

   function Last_Alert (Conn : TLS_Connection) return Alert_Code is
   begin
      return Conn.Sess.Last_Alert;
   end Last_Alert;

   ----------------------
   -- Negotiated_Suite --
   ----------------------

   function Negotiated_Suite (Conn : TLS_Connection) return Cipher_Suite is
   begin
      return Conn.Sess.Suite;
   end Negotiated_Suite;

   ----------------------
   -- Negotiated_Group --
   ----------------------

   function Negotiated_Group (Conn : TLS_Connection) return KEX_Group is
   begin
      return Conn.Sess.Group;
   end Negotiated_Group;

end Ada_Modbus.Transport.TLS_Embedded;
