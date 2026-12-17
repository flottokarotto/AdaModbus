--  Ada_Modbus.Transport.TLS_Embedded - Implementation
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT

with SPARKTLS.Profile;

package body Ada_Modbus.Transport.TLS_Embedded is

   use type SPARKTLS.Action;
   use type SPARKTLS.N32;
   use type SPARKTLS.Session.Handshake_State;

   function Has_Invalid_MBAP (Conn : TLS_Connection) return Boolean is
      MBAP_Len : Natural;
   begin
      if Conn.Rx_Len < 6 then
         return False;
      end if;

      MBAP_Len := Natural (Conn.Rx_Plain (4)) * 256 + Natural (Conn.Rx_Plain (5));
      return MBAP_Len < 1 or else 6 + MBAP_Len > Protocol.TCP.Max_ADU_Size;
   end Has_Invalid_MBAP;

   procedure Read_Plain_Into_Rx
     (Conn : in out TLS_Connection;
      OK   : out Boolean)
   is
      Free : constant Natural := Rx_Plain_Capacity - Conn.Rx_Len;
   begin
      OK := True;
      if Free = 0 then
         --  Buffer full without a complete frame (or caller has not taken frames)
         if not Has_Frame (Conn) then
            OK := False;
         end if;
         return;
      end if;

      declare
         Tmp  : SPARKTLS.Byte_Seq (0 .. SPARKTLS.N32 (Free) - 1) := [others => 0];
         Got  : SPARKTLS.N32 := 0;
      begin
         SPARKTLS.Session.Read_Plaintext (Conn.Sess, Tmp, Got);
         for I in 0 .. Natural (Got) - 1 loop
            Conn.Rx_Plain (Conn.Rx_Len + I) := Byte (Tmp (SPARKTLS.N32 (I)));
         end loop;
         Conn.Rx_Len := Conn.Rx_Len + Natural (Got);
      end;

      if Has_Invalid_MBAP (Conn) then
         OK := False;
      end if;
   end Read_Plain_Into_Rx;

   procedure Map_Raw_Action
     (Conn    : in out TLS_Connection;
      Raw_Act : SPARKTLS.Action;
      Act     : out Action;
      Keep_Going : out Boolean)
   is
      Read_OK : Boolean;
   begin
      Keep_Going := False;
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
               Conn.Current_State := Error;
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
            Conn.Current_State := Disconnected;
            Act := Closed;

         when SPARKTLS.Act_Error =>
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
   begin
      OK := False;
      if Root_DER'Length = 0
        or else Root_DER'Length > Natural (SPARKTLS.Profile.Max_Cert_DER)
      then
         return;
      end if;

      declare
         DER : SPARKTLS.Byte_Seq (0 .. SPARKTLS.N32 (Root_DER'Length) - 1);
      begin
         for I in 0 .. Root_DER'Length - 1 loop
            DER (SPARKTLS.N32 (I)) := SPARKTLS.Byte (Root_DER (Root_DER'First + I));
         end loop;
         SPARKTLS.X509.Add_Root_Cert (Store, DER, OK);
      end;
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
      Conn.Current_State := Disconnected;
      Conn.Rx_Plain      := [others => 0];
      Conn.Rx_Len        := 0;

      SPARKTLS.Client.Init (Conn.Sess, Config, OK);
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
         Conn.Current_State := Error;
         Act := Error;
         return;
      end if;

      if Has_Frame (Conn) then
         Act := Frame_Ready;
         return;
      end if;

      for Iter in 1 .. 32 loop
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
      Conn.Current_State := Disconnected;
      Conn.Rx_Plain      := [others => 0];
      Conn.Rx_Len        := 0;

      SPARKTLS.Server.Init (Conn.Sess, Config, OK);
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
         Conn.Current_State := Error;
         Act := Error;
         return;
      end if;

      if Has_Frame (Conn) then
         Act := Frame_Ready;
         return;
      end if;

      for Iter in 1 .. 32 loop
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
      Offset    : Natural := 0;
   begin
      Consumed := 0;
      while Offset < Data'Length loop
         declare
            Take : constant Natural := Natural'Min (Chunk_Max, Data'Length - Offset);
            Buf  : SPARKTLS.Byte_Seq (0 .. SPARKTLS.N32 (Take) - 1);
            Fed  : SPARKTLS.N32 := 0;
         begin
            for I in 0 .. Take - 1 loop
               Buf (SPARKTLS.N32 (I)) := SPARKTLS.Byte (Data (Data'First + Offset + I));
            end loop;
            SPARKTLS.Session.Feed_Input (Conn.Sess, Buf, Fed);
            Consumed := Consumed + Natural (Fed);
            Offset   := Offset + Natural (Fed);
            exit when Natural (Fed) < Take;
         end;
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
      Offset    : Natural := 0;
   begin
      Length := 0;
      Buffer := [others => 0];

      while Offset < Buffer'Length and then SPARKTLS.Session.Has_Output (Conn.Sess) loop
         declare
            Want : constant Natural := Natural'Min (Chunk_Max, Buffer'Length - Offset);
            Tmp  : SPARKTLS.Byte_Seq (0 .. SPARKTLS.N32 (Want) - 1) := [others => 0];
            Got  : SPARKTLS.N32 := 0;
         begin
            SPARKTLS.Session.Drain_Output (Conn.Sess, Tmp, Got);
            exit when Got = 0;
            for I in 0 .. Natural (Got) - 1 loop
               Buffer (Buffer'First + Offset + I) := Byte (Tmp (SPARKTLS.N32 (I)));
            end loop;
            Offset := Offset + Natural (Got);
            Length := Offset;
         end;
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
   begin
      if Conn.Current_State /= Connected
        or else Conn.Sess.State /= SPARKTLS.Session.HS_Connected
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

      declare
         Plain   : SPARKTLS.Byte_Seq (0 .. SPARKTLS.N32 (Frame'Length) - 1);
         Written : SPARKTLS.N32 := 0;
         OK      : Boolean := False;
      begin
         for I in 0 .. Frame'Length - 1 loop
            Plain (SPARKTLS.N32 (I)) := SPARKTLS.Byte (Frame (Frame'First + I));
         end loop;
         SPARKTLS.Session.Write_Plaintext (Conn.Sess, Plain, Written, OK);
         if OK and then Natural (Written) = Frame'Length then
            Result := Success;
         else
            Result := Frame_Error;
         end if;
      end;
   end Send_Frame;

   ---------------
   -- Has_Frame --
   ---------------

   function Has_Frame (Conn : TLS_Connection) return Boolean is
      MBAP_Len : Natural;
   begin
      if Conn.Rx_Len < 6 then
         return False;
      end if;

      MBAP_Len := Natural (Conn.Rx_Plain (4)) * 256 + Natural (Conn.Rx_Plain (5));
      if MBAP_Len < 1 or else 6 + MBAP_Len > Protocol.TCP.Max_ADU_Size then
         return False;
      end if;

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

      if not Has_Frame (Conn) then
         Result := Frame_Error;
         return;
      end if;

      MBAP_Len := Natural (Conn.Rx_Plain (4)) * 256 + Natural (Conn.Rx_Plain (5));
      Total    := 6 + MBAP_Len;

      if Frame'Length < Total then
         Result := Frame_Error;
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
         SPARKTLS.Session.Close_Notify (Conn.Sess);
         if Conn.Sess.Local_Closed then
            Conn.Current_State := Closing;
         end if;
      end if;
   end Close;

   ----------
   -- Drop --
   ----------

   procedure Drop (Conn : in out TLS_Connection) is
   begin
      SPARKTLS.Session.Drop (Conn.Sess);
      Conn.Rx_Plain      := [others => 0];
      Conn.Rx_Len        := 0;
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
