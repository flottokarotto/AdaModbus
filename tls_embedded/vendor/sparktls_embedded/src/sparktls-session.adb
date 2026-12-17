with SPARKTLS.Crypto;
with SPARKTLS.Key_Schedule;

package body SPARKTLS.Session with
   SPARK_Mode => On
is

   procedure Init_Empty (S : out TLS_Session) is
   begin
      S.Role                := Role_None;
      S.State               := HS_None;
      S.Last_Alert          := Alert_None;
      S.Suite               := Suite_None;
      S.Group               := Group_None;
      S.Peer_Record_Limit   := Profile.Max_Record_Plaintext;
      S.Negotiated_ALPN.Data := (others => 0);
      S.Negotiated_ALPN.Len  := 0;
      S.Rng                 := null;
      S.Get_Time            := null;
      S.Verify              := Verify_Chain;
      S.Trust               := null;
      S.Pinned_PK           := (others => 0);
      S.Hostname.Data       := (others => 0);
      S.Hostname.Len        := 0;
      S.Offer_ALPN.Data     := (others => 0);
      S.Offer_ALPN.Len      := 0;
      S.Offer_AES_GCM       := True;
      S.Require_Client_Auth := False;
      S.Local_ID.Enabled      := False;
      S.Local_ID.Leaf_DER     := null;
      S.Local_ID.Interm_DER   := null;
      S.Local_ID.Ed25519_Seed := (others => 0);
      Crypto.Sanitize (S.In_Buf);
      S.In_Len              := 0;
      S.App_Plain_First     := 0;
      S.App_Plain_Len       := 0;
      S.Pending_Shift_From  := 0;
      S.Pending_Shift_Len   := 0;
      Crypto.Sanitize (S.Out_Buf);
      S.Out_Off             := 0;
      S.Out_Len             := 0;
      Crypto.Sanitize (S.HS_Scratch);
      S.HS_In_Len           := 0;
      S.HS_Out_Off          := 0;
      S.HS_Out_Len          := 0;
      Transcript.Init (S.Transcript);
      KEX.Init (S.KEX_Ctx);
      Records.Init_Keys (S.Read_Keys);
      Records.Init_Keys (S.Write_Keys);
      S.Client_Session_ID   := (others => 0);
      S.Session_ID_Len      := 0;
      S.HRR_Sent_Or_Seen    := False;
      S.Client_Auth_Req     := False;
      Crypto.Sanitize (S.CR_Context);
      S.CR_Context_Len      := 0;
      S.Peer_Leaf_PK        := (others => 0);
      S.HS_Secret           := (others => 0);
      S.Master_Secret       := (others => 0);
      S.Client_HS_Secret    := (others => 0);
      S.Server_HS_Secret    := (others => 0);
      S.Client_App_Secret   := (others => 0);
      S.Server_App_Secret   := (others => 0);
      S.Local_Closed        := False;
      S.Peer_Closed         := False;
   end Init_Empty;

   procedure Shift_In_Buf (S : in out TLS_Session; From_Pos, Rem_Len : N32) is
   begin
      if Rem_Len > 0 then
         for I in 0 .. Rem_Len - 1 loop
            S.In_Buf (I) := S.In_Buf (From_Pos + I);
         end loop;
      end if;
      for I in Rem_Len .. Records.Max_Record_Wire - 1 loop
         S.In_Buf (I) := 0;
      end loop;
      S.In_Len := Rem_Len;
   end Shift_In_Buf;

   procedure Shift_HS_Scratch (S : in out TLS_Session; Consumed : N32) is
      Rem_Len : constant N32 := S.HS_In_Len - Consumed;
   begin
      if Rem_Len > 0 then
         for I in 0 .. Rem_Len - 1 loop
            S.HS_Scratch (I) := S.HS_Scratch (Consumed + I);
         end loop;
      end if;
      for I in Rem_Len .. Profile.Max_Handshake_Msg - 1 loop
         S.HS_Scratch (I) := 0;
      end loop;
      S.HS_In_Len := Rem_Len;
   end Shift_HS_Scratch;

   procedure Append_HS_In
     (S    : in out TLS_Session;
      Data : Byte_Seq;
      OK   : out Boolean)
   is
      D_Len : constant N32 := N32 (Data'Length);
   begin
      if D_Len = 0 then
         OK := True;
         return;
      end if;
      if D_Len > Profile.Max_Handshake_Msg - S.HS_In_Len then
         OK := False;
         return;
      end if;
      for I in 0 .. D_Len - 1 loop
         S.HS_Scratch (S.HS_In_Len + I) := Data (Data'First + I);
      end loop;
      S.HS_In_Len := S.HS_In_Len + D_Len;
      OK := True;
   end Append_HS_In;

   procedure Append_HS_In_From_InBuf
     (S     : in out TLS_Session;
      First : N32;
      Len   : N32;
      OK    : out Boolean)
   with Global => null,
        Pre    => Session_Invariant (S)
                  and then First <= Records.Max_Record_Wire
                  and then Len <= Records.Max_Record_Wire - First,
        Post   => Session_Invariant (S)
   is
   begin
      if Len = 0 then
         OK := True;
         return;
      end if;
      if Len > Profile.Max_Handshake_Msg - S.HS_In_Len then
         OK := False;
         return;
      end if;
      for I in 0 .. Len - 1 loop
         S.HS_Scratch (S.HS_In_Len + I) := S.In_Buf (First + I);
      end loop;
      S.HS_In_Len := S.HS_In_Len + Len;
      OK := True;
   end Append_HS_In_From_InBuf;

   procedure Read_Next_HS_Msg
     (S         : in out TLS_Session;
      Encrypted : Boolean;
      Has_Msg   : out Boolean;
      Msg_Type  : out Byte;
      Tot_Len   : out N32;
      Act       : out Action)
   is
      Has_Rec   : Boolean := False;
      Rec_Type  : Byte := 0;
      Plain_Len : N32 := 0;
      App_OK    : Boolean := False;
   begin
      Has_Msg  := False;
      Msg_Type := 0;
      Tot_Len  := 0;
      Act      := Act_Need_Input;

      loop
         pragma Loop_Invariant (Session_Invariant (S));
         if S.HS_In_Len >= 4 then
            declare
               B_Len : constant N32 := Wire.Read_U24 (S.HS_Scratch, 1);
            begin
               if B_Len > Profile.Max_Handshake_Msg - 4 then
                  Fail_With_Alert (S, Alert_Decode_Error);
                  Act := Act_Error;
                  return;
               end if;
               if S.HS_In_Len >= 4 + B_Len then
                  Msg_Type := S.HS_Scratch (0);
                  Tot_Len  := 4 + B_Len;
                  Has_Msg  := True;
                  return;
               end if;
            end;
         end if;

         Poll_Record (S, Encrypted, Has_Rec, Rec_Type, Plain_Len, Act);
         if not Has_Rec then
            return;
         end if;

         if Rec_Type /= Records.Content_Handshake then
            Shift_In_Buf (S, S.Pending_Shift_From, S.Pending_Shift_Len);
            S.Pending_Shift_From := 0;
            S.Pending_Shift_Len  := 0;
            Fail_With_Alert (S, Alert_Unexpected_Message);
            Act := Act_Error;
            return;
         end if;

         if Plain_Len > 0 then
            Append_HS_In_From_InBuf (S, 5, Plain_Len, App_OK);
         else
            App_OK := True;
         end if;
         Shift_In_Buf (S, S.Pending_Shift_From, S.Pending_Shift_Len);
         S.Pending_Shift_From := 0;
         S.Pending_Shift_Len  := 0;

         if not App_OK then
            Fail_With_Alert (S, Alert_Decode_Error);
            Act := Act_Error;
            return;
         end if;
      end loop;
   end Read_Next_HS_Msg;

   procedure Feed_Input
     (S        : in out TLS_Session;
      Data     : Byte_Seq;
      Consumed : out N32)
   is
      D_Len : constant N32 := N32 (Data'Length);
      Space : N32;
      Take  : N32;
   begin
      Consumed := 0;
      if D_Len = 0
         or else S.App_Plain_Len > 0
         or else S.State in HS_Closed | HS_Error | HS_Dropped
      then
         return;
      end if;
      Space := Records.Max_Record_Wire - S.In_Len;
      Take  := (if D_Len <= Space then D_Len else Space);
      if Take > 0 then
         for I in 0 .. Take - 1 loop
            S.In_Buf (S.In_Len + I) := Data (Data'First + I);
         end loop;
         S.In_Len := S.In_Len + Take;
         Consumed := Take;
      end if;
   end Feed_Input;

   procedure Drain_Output
     (S       : in out TLS_Session;
      Buf     : out Byte_Seq;
      Written : out N32)
   is
      Avail : constant N32 := S.Out_Len - S.Out_Off;
      B_Len : constant N32 := N32 (Buf'Length);
      Take  : constant N32 := (if Avail <= B_Len then Avail else B_Len);
   begin
      Buf := (others => 0);
      Written := 0;
      if Take > 0 then
         for I in 0 .. Take - 1 loop
            Buf (Buf'First + I) := S.Out_Buf (S.Out_Off + I);
         end loop;
         S.Out_Off := S.Out_Off + Take;
         Written := Take;
         if S.Out_Off = S.Out_Len then
            Crypto.Sanitize (S.Out_Buf);
            S.Out_Off := 0;
            S.Out_Len := 0;
         end if;
      end if;
   end Drain_Output;

   procedure Queue_Plain_Record
     (S          : in out TLS_Session;
      Outer_Type : Byte;
      Payload    : Byte_Seq;
      OK         : out Boolean)
   is
      Rec_Len : N32 := 0;
   begin
      if S.Out_Off < S.Out_Len then
         OK := False;
         return;
      end if;
      Records.Build_Plain_Record
        (Outer_Type => Outer_Type,
         Payload    => Payload,
         Out_Buf    => S.Out_Buf,
         Out_Len    => Rec_Len,
         OK         => OK);
      if OK then
         S.Out_Off := 0;
         S.Out_Len := Rec_Len;
      end if;
   end Queue_Plain_Record;

   procedure Queue_Encrypted_Record
     (S          : in out TLS_Session;
      Inner_Type : Byte;
      Plain      : Byte_Seq;
      OK         : out Boolean)
   is
      Rec_Len : N32 := 0;
   begin
      if S.Out_Off < S.Out_Len or else not S.Write_Keys.Active then
         OK := False;
         return;
      end if;
      Records.Protect_Record
        (K          => S.Write_Keys,
         Inner_Type => Inner_Type,
         Plain      => Plain,
         Out_Buf    => S.Out_Buf,
         Out_Len    => Rec_Len,
         OK         => OK);
      if OK then
         S.Out_Off := 0;
         S.Out_Len := Rec_Len;
      end if;
   end Queue_Encrypted_Record;

   procedure Flush_Handshake_Out
     (S         : in out TLS_Session;
      Encrypted : Boolean;
      Done      : out Boolean;
      OK        : out Boolean)
   is
      Rem_Len : N32;
      Chunk   : N32;
      Rec_Len : N32 := 0;
      Limit   : constant N32 := S.Peer_Record_Limit;
   begin
      Done := False;
      OK   := True;
      if S.Out_Off < S.Out_Len then
         return;
      end if;
      if S.HS_Out_Off >= S.HS_Out_Len then
         S.HS_Out_Off := 0;
         S.HS_Out_Len := 0;
         Crypto.Sanitize (S.HS_Scratch);
         Done := True;
         return;
      end if;

      Rem_Len := S.HS_Out_Len - S.HS_Out_Off;
      Chunk := (if Rem_Len <= Limit then Rem_Len else Limit);

      if Encrypted then
         if not S.Write_Keys.Active then
            OK := False;
            return;
         end if;
         Records.Protect_Record
           (K          => S.Write_Keys,
            Inner_Type => Records.Content_Handshake,
            Plain      => S.HS_Scratch (S.HS_Out_Off .. S.HS_Out_Off + Chunk - 1),
            Out_Buf    => S.Out_Buf,
            Out_Len    => Rec_Len,
            OK         => OK);
      else
         Records.Build_Plain_Record
           (Outer_Type => Records.Content_Handshake,
            Payload    => S.HS_Scratch (S.HS_Out_Off .. S.HS_Out_Off + Chunk - 1),
            Out_Buf    => S.Out_Buf,
            Out_Len    => Rec_Len,
            OK         => OK);
      end if;

      if OK then
         S.Out_Off := 0;
         S.Out_Len := Rec_Len;
         S.HS_Out_Off := S.HS_Out_Off + Chunk;
         Done := (S.HS_Out_Off = S.HS_Out_Len);
         if Done then
            S.HS_Out_Off := 0;
            S.HS_Out_Len := 0;
            Crypto.Sanitize (S.HS_Scratch);
         end if;
      end if;
   end Flush_Handshake_Out;

   procedure Scrub_Secrets_Only (S : in out TLS_Session)
   with Global => null,
        Post   => S.Out_Off = S.Out_Off'Old
                  and then S.Out_Len = S.Out_Len'Old
                  and then S.HS_Out_Off = 0
                  and then S.HS_Out_Len = 0
                  and then S.Pending_Shift_From = S.Pending_Shift_From'Old
                  and then S.Pending_Shift_Len = S.Pending_Shift_Len'Old
                  and then S.App_Plain_First = S.App_Plain_First'Old
                  and then S.App_Plain_Len = S.App_Plain_Len'Old
   is
   begin
      Records.Wipe_Keys (S.Read_Keys);
      Records.Wipe_Keys (S.Write_Keys);
      KEX.Wipe (S.KEX_Ctx);
      Transcript.Wipe (S.Transcript);
      Crypto.Sanitize (S.HS_Scratch);
      S.HS_In_Len  := 0;
      S.HS_Out_Off := 0;
      S.HS_Out_Len := 0;
      Crypto.Sanitize (S.HS_Secret);
      Crypto.Sanitize (S.Master_Secret);
      Crypto.Sanitize (S.Client_HS_Secret);
      Crypto.Sanitize (S.Server_HS_Secret);
      Crypto.Sanitize (S.Client_App_Secret);
      Crypto.Sanitize (S.Server_App_Secret);
      Crypto.Sanitize (S.Local_ID.Ed25519_Seed);
      Crypto.Sanitize (S.CR_Context);
      S.CR_Context_Len := 0;
   end Scrub_Secrets_Only;

   procedure Fail_With_Alert
     (S          : in out TLS_Session;
      Alert      : Alert_Code;
      Send_Alert : Boolean := True)
   is
      Alert_Msg : constant Byte_Seq (0 .. 1) :=
        (0 => 2,  --  fatal
         1 => Alert_Wire_Value (Alert));
      Q_OK      : Boolean := False;
   begin
      S.Last_Alert := Alert;
      if Send_Alert and then S.Out_Off = S.Out_Len then
         if S.Write_Keys.Active then
            Queue_Encrypted_Record (S, Records.Content_Alert, Alert_Msg, Q_OK);
         else
            Queue_Plain_Record (S, Records.Content_Alert, Alert_Msg, Q_OK);
         end if;
      end if;
      Scrub_Secrets_Only (S);
      Crypto.Sanitize (S.In_Buf);
      S.In_Len             := 0;
      S.App_Plain_First    := 0;
      S.App_Plain_Len      := 0;
      S.Pending_Shift_From := 0;
      S.Pending_Shift_Len  := 0;
      S.State              := HS_Error;
   end Fail_With_Alert;

   procedure Drop (S : in out TLS_Session) is
   begin
      if S.State = HS_Dropped then
         S.In_Len             := 0;
         S.App_Plain_First    := 0;
         S.App_Plain_Len      := 0;
         S.Pending_Shift_From := 0;
         S.Pending_Shift_Len  := 0;
         S.Out_Off            := 0;
         S.Out_Len            := 0;
         S.HS_In_Len          := 0;
         S.HS_Out_Off         := 0;
         S.HS_Out_Len         := 0;
         return;
      end if;
      Scrub_Secrets_Only (S);
      Crypto.Sanitize (S.In_Buf);
      Crypto.Sanitize (S.Out_Buf);
      Crypto.Sanitize (S.Pinned_PK);
      Crypto.Sanitize (S.Peer_Leaf_PK);
      Crypto.Sanitize (S.Client_Session_ID);
      S.In_Len             := 0;
      S.App_Plain_First    := 0;
      S.App_Plain_Len      := 0;
      S.Pending_Shift_From := 0;
      S.Pending_Shift_Len  := 0;
      S.Out_Off            := 0;
      S.Out_Len            := 0;
      S.Session_ID_Len     := 0;
      S.Suite              := Suite_None;
      S.Group              := Group_None;
      S.Last_Alert         := Alert_None;
      S.State              := HS_Dropped;
   end Drop;

   procedure Poll_Record
     (S         : in out TLS_Session;
      Encrypted : Boolean;
      Has_Rec   : out Boolean;
      Rec_Type  : out Byte;
      Plain_Len : out N32;
      Act       : out Action)
   is
      Payload_Len : N32;
      Rec_Len     : N32;
      Extra       : N32;
      Unprot_OK   : Boolean := False;
      Alert       : Alert_Code := Alert_None;
   begin
      Has_Rec   := False;
      Rec_Type  := 0;
      Plain_Len := 0;
      Act       := Act_Need_Input;

      loop
         pragma Loop_Invariant (Session_Invariant (S));
         pragma Loop_Invariant (S.In_Len <= Records.Max_Record_Wire);
         if S.In_Len < Records.Record_Header_Len then
            Act := Act_Need_Input;
            return;
         end if;

         Payload_Len := N32 (Wire.Read_U16 (S.In_Buf, 3));
         if Encrypted then
            if Payload_Len > Profile.Max_Record_Plaintext + 1 + Records.AEAD_Tag_Len then
               Fail_With_Alert (S, Alert_Record_Overflow);
               Act := Act_Error;
               return;
            end if;
         else
            if Payload_Len > Profile.Max_Record_Plaintext or else Payload_Len = 0 then
               Fail_With_Alert (S, Alert_Record_Overflow);
               Act := Act_Error;
               return;
            end if;
         end if;

         Rec_Len := Records.Record_Header_Len + Payload_Len;
         if S.In_Len < Rec_Len then
            Act := Act_Need_Input;
            return;
         end if;

         Extra := S.In_Len - Rec_Len;

         if not Encrypted then
            declare
               Outer_Type : constant Byte := S.In_Buf (0);
            begin
               if S.In_Buf (1) /= 16#03# or else S.In_Buf (2) not in 16#01# .. 16#03# then
                  Fail_With_Alert (S, Alert_Protocol_Version);
                  Act := Act_Error;
                  return;
               end if;
               --  RFC 8446 Section 5: ignore valid middlebox ChangeCipherSpec (0x01)
               if Outer_Type = Records.Content_Change_Cipher_Spec then
                  if Payload_Len = 1 and then S.In_Buf (5) = 16#01# then
                     Shift_In_Buf (S, Rec_Len, Extra);
                  else
                     Fail_With_Alert (S, Alert_Unexpected_Message);
                     Act := Act_Error;
                     return;
                  end if;
               elsif Outer_Type = Records.Content_Alert then
                  if Payload_Len = 2 then
                     if S.In_Buf (6) = Alert_Wire_Value (Alert_Close_Notify) then
                        S.Last_Alert := Alert_Close_Notify;
                        Shift_In_Buf (S, Rec_Len, Extra);
                        Scrub_Secrets_Only (S);
                        S.State := HS_Closed;
                        Act := Act_Closed;
                        return;
                     else
                        Fail_With_Alert (S, Alert_From_Wire (S.In_Buf (6)), Send_Alert => False);
                        Act := Act_Error;
                        return;
                     end if;
                  else
                     Fail_With_Alert (S, Alert_Decode_Error);
                     Act := Act_Error;
                     return;
                  end if;
               elsif Outer_Type = Records.Content_Handshake then
                  Rec_Type  := Outer_Type;
                  Plain_Len := Payload_Len;
                  S.Pending_Shift_From := Rec_Len;
                  S.Pending_Shift_Len  := Extra;
                  Has_Rec := True;
                  return;
               else
                  Fail_With_Alert (S, Alert_Unexpected_Message);
                  Act := Act_Error;
                  return;
               end if;
            end;
         else
            --  Allow unencrypted ChangeCipherSpec between ServerHello and first encrypted record
            if S.In_Buf (0) = Records.Content_Change_Cipher_Spec then
               if Payload_Len = 1 and then S.In_Buf (5) = 16#01# and then S.State /= HS_Connected then
                  Shift_In_Buf (S, Rec_Len, Extra);
               else
                  Fail_With_Alert (S, Alert_Unexpected_Message);
                  Act := Act_Error;
                  return;
               end if;
            elsif S.In_Buf (0) = Records.Content_Alert and then S.State /= HS_Connected then
               --  Peer might send a plaintext alert before switching keys
               if Payload_Len = 2 then
                  Fail_With_Alert (S, Alert_From_Wire (S.In_Buf (6)), Send_Alert => False);
                  Act := Act_Error;
                  return;
               else
                  Fail_With_Alert (S, Alert_Decode_Error);
                  Act := Act_Error;
                  return;
               end if;
            else
               if Payload_Len < 1 + Records.AEAD_Tag_Len then
                  Fail_With_Alert (S, Alert_Decode_Error);
                  Act := Act_Error;
                  return;
               end if;
               if not S.Read_Keys.Active then
                  Fail_With_Alert (S, Alert_Internal_Error);
                  Act := Act_Error;
                  return;
               end if;
               Records.Unprotect_Record
                 (K          => S.Read_Keys,
                  In_Buf     => S.In_Buf,
                  Rec_Len    => Rec_Len,
                  Inner_Type => Rec_Type,
                  Plain_Len  => Plain_Len,
                  Alert      => Alert,
                  OK         => Unprot_OK);
               if not Unprot_OK then
                  Fail_With_Alert (S, Alert);
                  Act := Act_Error;
                  return;
               end if;
               S.Pending_Shift_From := Rec_Len;
               S.Pending_Shift_Len  := Extra;
               Has_Rec := True;
               return;
            end if;
         end if;
      end loop;
   end Poll_Record;

   procedure Write_Plaintext
     (S       : in out TLS_Session;
      Data    : Byte_Seq;
      Written : out N32;
      OK      : out Boolean)
   is
      D_Len : constant N32 := N32 (Data'Length);
      Take  : N32;
   begin
      Written := 0;
      OK := False;
      if S.State /= HS_Connected
         or else S.Local_Closed
         or else S.Out_Off < S.Out_Len
         or else not S.Write_Keys.Active
      then
         return;
      end if;

      Take := (if D_Len <= S.Peer_Record_Limit then D_Len else S.Peer_Record_Limit);
      Queue_Encrypted_Record
        (S          => S,
         Inner_Type => Records.Content_Application_Data,
         Plain      => Data (Data'First .. Data'First + Take - 1),
         OK         => OK);
      if OK then
         Written := Take;
      end if;
   end Write_Plaintext;

   procedure Read_Plaintext
     (S    : in out TLS_Session;
      Buf  : out Byte_Seq;
      Read : out N32)
   is
      B_Len : constant N32 := N32 (Buf'Length);
      Take  : constant N32 := (if S.App_Plain_Len <= B_Len then S.App_Plain_Len else B_Len);
   begin
      Buf := (others => 0);
      Read := 0;
      if Take > 0 then
         for I in 0 .. Take - 1 loop
            Buf (Buf'First + I) := S.In_Buf (S.App_Plain_First + I);
            S.In_Buf (S.App_Plain_First + I) := 0;
         end loop;
         S.App_Plain_First := S.App_Plain_First + Take;
         S.App_Plain_Len   := S.App_Plain_Len - Take;
         Read := Take;
         if S.App_Plain_Len = 0 then
            S.App_Plain_First := 0;
            Shift_In_Buf (S, S.Pending_Shift_From, S.Pending_Shift_Len);
            S.Pending_Shift_From := 0;
            S.Pending_Shift_Len  := 0;
         end if;
      end if;
   end Read_Plaintext;

   procedure Close_Notify (S : in out TLS_Session) is
      Close_Msg : constant Byte_Seq (0 .. 1) := (0 => 1, 1 => 0);
      Q_OK      : Boolean := False;
   begin
      if S.State /= HS_Connected
         or else S.Local_Closed
         or else S.Out_Off < S.Out_Len
         or else not S.Write_Keys.Active
      then
         return;
      end if;
      Queue_Encrypted_Record (S, Records.Content_Alert, Close_Msg, Q_OK);
      if Q_OK then
         S.Local_Closed := True;
      end if;
   end Close_Notify;

   procedure Advance_Connected
     (S   : in out TLS_Session;
      Act : out Action)
   is
      Has_Rec   : Boolean := False;
      Rec_Type  : Byte := 0;
      Plain_Len : N32 := 0;
   begin
      if S.Out_Off < S.Out_Len then
         Act := Act_Has_Output;
         return;
      end if;
      if S.Local_Closed and then S.Peer_Closed then
         Scrub_Secrets_Only (S);
         S.State := HS_Closed;
         Act := Act_Closed;
         return;
      end if;
      if S.App_Plain_Len > 0 then
         Act := Act_Plaintext_Ready;
         return;
      end if;

      loop
         pragma Loop_Invariant (Session_Invariant (S));
         pragma Loop_Invariant (S.Out_Off = S.Out_Len);
         pragma Loop_Invariant (S.App_Plain_Len = 0);
         Poll_Record (S, True, Has_Rec, Rec_Type, Plain_Len, Act);
         if not Has_Rec then
            return;
         end if;

         if Rec_Type = Records.Content_Application_Data then
            if Plain_Len > 0 then
               S.App_Plain_First := 5;
               S.App_Plain_Len   := Plain_Len;
               Act := Act_Plaintext_Ready;
               return;
            else
               Shift_In_Buf (S, S.Pending_Shift_From, S.Pending_Shift_Len);
               S.Pending_Shift_From := 0;
               S.Pending_Shift_Len  := 0;
            end if;

         elsif Rec_Type = Records.Content_Alert then
            if Plain_Len /= 2 then
               Fail_With_Alert (S, Alert_Decode_Error);
               Act := Act_Error;
               return;
            end if;
            declare
               Level : constant Byte := S.In_Buf (5);
               Desc  : constant Byte := S.In_Buf (6);
            begin
               Shift_In_Buf (S, S.Pending_Shift_From, S.Pending_Shift_Len);
               S.Pending_Shift_From := 0;
               S.Pending_Shift_Len  := 0;
               if Desc = Alert_Wire_Value (Alert_Close_Notify) then
                  S.Peer_Closed := True;
                  if not S.Local_Closed then
                     Close_Notify (S);
                     if S.Out_Off < S.Out_Len then
                        Act := Act_Has_Output;
                        return;
                     end if;
                  end if;
                  Scrub_Secrets_Only (S);
                  S.State := HS_Closed;
                  Act := Act_Closed;
                  return;
               elsif Level = 2 then
                  Fail_With_Alert (S, Alert_From_Wire (Desc), Send_Alert => False);
                  Act := Act_Error;
                  return;
               end if;
            end;

         elsif Rec_Type = Records.Content_Handshake then
            declare
               App_OK : Boolean := False;
            begin
               if Plain_Len > 0 then
                  Append_HS_In_From_InBuf (S, 5, Plain_Len, App_OK);
               else
                  App_OK := True;
               end if;
               Shift_In_Buf (S, S.Pending_Shift_From, S.Pending_Shift_Len);
               S.Pending_Shift_From := 0;
               S.Pending_Shift_Len  := 0;
               if not App_OK then
                  Fail_With_Alert (S, Alert_Decode_Error);
                  Act := Act_Error;
                  return;
               end if;

               while S.HS_In_Len >= 4 loop
                  pragma Loop_Invariant (Session_Invariant (S));
                  pragma Loop_Invariant (S.Out_Off = S.Out_Len);
                  pragma Loop_Invariant (S.App_Plain_Len = 0);
                  pragma Loop_Invariant (S.HS_In_Len <= Profile.Max_Handshake_Msg);
                  declare
                     Msg_Type : constant Byte := S.HS_Scratch (0);
                     Body_Len : constant N32 := Wire.Read_U24 (S.HS_Scratch, 1);
                     Tot_Len  : N32;
                  begin
                     if Body_Len > Profile.Max_Handshake_Msg - 4 then
                        Fail_With_Alert (S, Alert_Decode_Error);
                        Act := Act_Error;
                        return;
                     end if;
                     Tot_Len := 4 + Body_Len;
                     exit when S.HS_In_Len < Tot_Len;

                     if Msg_Type = Wire.HS_New_Session_Ticket and then S.Role = Role_Client then
                        Shift_HS_Scratch (S, Tot_Len);
                     elsif Msg_Type = Wire.HS_Key_Update then
                        if Body_Len /= 1 or else S.HS_Scratch (4) > 1 then
                           Fail_With_Alert (S, Alert_Illegal_Parameter);
                           Act := Act_Error;
                           return;
                        end if;
                        declare
                           Req       : constant Byte := S.HS_Scratch (4);
                           Next_Sec  : Bytes_32 := (others => 0);
                           Install_OK : Boolean := False;
                        begin
                           if S.Role = Role_Client then
                              Key_Schedule.Derive_Next_Traffic_Secret (S.Server_App_Secret, Next_Sec);
                              S.Server_App_Secret := Next_Sec;
                           else
                              Key_Schedule.Derive_Next_Traffic_Secret (S.Client_App_Secret, Next_Sec);
                              S.Client_App_Secret := Next_Sec;
                           end if;
                           Records.Install_Keys (S.Read_Keys, S.Suite, Next_Sec, Install_OK);
                           Crypto.Sanitize (Next_Sec);
                           if not Install_OK then
                              Fail_With_Alert (S, Alert_Internal_Error);
                              Act := Act_Error;
                              return;
                           end if;
                           Shift_HS_Scratch (S, Tot_Len);

                           if Req = 1 then
                              declare
                                 KU_Msg : constant Byte_Seq (0 .. 4) :=
                                   (Wire.HS_Key_Update, 0, 0, 1, 0);
                                 Q_OK   : Boolean := False;
                              begin
                                 if not S.Write_Keys.Active then
                                    Fail_With_Alert (S, Alert_Internal_Error);
                                    Act := Act_Error;
                                    return;
                                 end if;
                                 Queue_Encrypted_Record (S, Records.Content_Handshake, KU_Msg, Q_OK);
                                 if not Q_OK then
                                    Fail_With_Alert (S, Alert_Internal_Error);
                                    Act := Act_Error;
                                    return;
                                 end if;
                                 if S.Role = Role_Client then
                                    Key_Schedule.Derive_Next_Traffic_Secret
                                      (S.Client_App_Secret, Next_Sec);
                                    S.Client_App_Secret := Next_Sec;
                                 else
                                    Key_Schedule.Derive_Next_Traffic_Secret
                                      (S.Server_App_Secret, Next_Sec);
                                    S.Server_App_Secret := Next_Sec;
                                 end if;
                                 Records.Install_Keys (S.Write_Keys, S.Suite, Next_Sec, Install_OK);
                                 Crypto.Sanitize (Next_Sec);
                                 if not Install_OK then
                                    Fail_With_Alert (S, Alert_Internal_Error);
                                    Act := Act_Error;
                                    return;
                                 end if;
                                 Act := Act_Has_Output;
                                 return;
                              end;
                           end if;
                        end;
                     else
                        Fail_With_Alert (S, Alert_Unexpected_Message);
                        Act := Act_Error;
                        return;
                     end if;
                  end;
               end loop;
            end;

         else
            Fail_With_Alert (S, Alert_Unexpected_Message);
            Act := Act_Error;
            return;
         end if;
      end loop;
   end Advance_Connected;

   ----------------------------------------------------------------------------
   --  Thin callback & access-to-constant wrappers (SPARK_Mode => Off)
   ----------------------------------------------------------------------------

   procedure Build_Local_Certificate_Msg
     (S       : in out TLS_Session;
      Context : Byte_Seq;
      OK      : out Boolean)
   with SPARK_Mode => Off
   is
      Pos          : N32 := 0;
      List_Len_Pos : N32 := 0;
      List_Start   : N32 := 0;

      procedure Append_DER (DER : DER_Ref; Good : in out Boolean) is
         L : N32;
      begin
         if not Good or else DER = null then
            return;
         end if;
         if DER'Length = 0 or else DER'Length > Profile.Max_Cert_DER then
            Good := False;
            return;
         end if;
         L := N32 (DER'Length);
         if Pos > S.HS_Scratch'Last or else S.HS_Scratch'Last - Pos < 3 + L + 2 - 1 then
            Good := False;
            return;
         end if;
         Wire.Write_U24 (S.HS_Scratch, Pos, L);
         Pos := Pos + 3;
         for I in 0 .. L - 1 loop
            S.HS_Scratch (Pos + I) := DER (DER'First + I);
         end loop;
         Pos := Pos + L;
         Wire.Write_U16 (S.HS_Scratch, Pos, 0);  --  entry extensions_length = 0
         Pos := Pos + 2;
      end Append_DER;

      Good : Boolean := True;
   begin
      OK := False;
      S.HS_Scratch := (others => 0);
      S.HS_Scratch (0) := Wire.HS_Certificate;
      Pos := 4;
      S.HS_Scratch (Pos) := Byte (Context'Length);
      Pos := Pos + 1;
      if Context'Length > 0 then
         for I in 0 .. N32 (Context'Length) - 1 loop
            S.HS_Scratch (Pos + I) := Context (Context'First + I);
         end loop;
         Pos := Pos + N32 (Context'Length);
      end if;

      List_Len_Pos := Pos;
      Pos := Pos + 3;
      List_Start := Pos;

      if S.Local_ID.Enabled and then S.Local_ID.Leaf_DER /= null then
         Append_DER (S.Local_ID.Leaf_DER, Good);
         if S.Local_ID.Interm_DER /= null then
            Append_DER (S.Local_ID.Interm_DER, Good);
         end if;
      end if;

      if Good and then Pos >= List_Start and then Pos >= 4 then
         Wire.Write_U24 (S.HS_Scratch, List_Len_Pos, Pos - List_Start);
         Wire.Write_U24 (S.HS_Scratch, 1, Pos - 4);
         S.HS_Out_Off := 0;
         S.HS_Out_Len := Pos;
         OK := True;
      else
         S.HS_Out_Off := 0;
         S.HS_Out_Len := 0;
      end if;
   end Build_Local_Certificate_Msg;

   procedure Get_Random_Bytes
     (S   : TLS_Session;
      Buf : out Byte_Seq;
      OK  : out Boolean)
   with SPARK_Mode => Off
   is
   begin
      Buf := (others => 0);
      if S.Rng = null then
         OK := False;
      else
         S.Rng (Buf, OK);
      end if;
   end Get_Random_Bytes;

   procedure Get_Current_Time
     (S       : TLS_Session;
      Has_Now : out Boolean;
      Now     : out X509.Date_Time)
   with SPARK_Mode => Off
   is
      Y : Natural := 0;
      Mo : Positive := 1;
      D  : Positive := 1;
      H, Mi, Sec : Natural := 0;
      OK : Boolean := False;
   begin
      Now := (others => 0);
      Has_Now := False;
      if S.Get_Time /= null then
         S.Get_Time (Y, Mo, D, H, Mi, Sec, OK);
         if OK then
            Now := (Year => Y, Month => Mo, Day => D, Hour => H, Minute => Mi, Second => Sec);
            if X509.Is_Valid_Date_Time (Now) then
               Has_Now := True;
            end if;
         end if;
      end if;
   end Get_Current_Time;

end SPARKTLS.Session;
