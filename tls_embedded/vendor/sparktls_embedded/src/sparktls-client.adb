with SPARKTLS.AEAD;
with SPARKTLS.Crypto;
with SPARKTLS.KEX;
with SPARKTLS.Key_Schedule;
with SPARKTLS.Profile;
with SPARKTLS.Records;
with SPARKTLS.Transcript;
with SPARKTLS.Wire;
with SPARKTLS.X509;

package body SPARKTLS.Client with
   SPARK_Mode => On
is
   use type Session.DER_Ref;
   use type Session.Trust_Store_Ref;
   use type Session.Role_Kind;
   use type Session.Handshake_State;

   procedure Init
     (S      : out Session.TLS_Session;
      Config : Client_Config;
      OK     : out Boolean)
   is
   begin
      Session.Init_Empty (S);
      S.State         := Session.HS_None;
      S.Last_Alert    := Alert_None;
      S.Role          := Session.Role_Client;
      S.Rng           := Config.Rng;
      S.Get_Time      := Config.Get_Time;
      S.Verify        := Config.Verify;
      S.Trust         := Config.Trust;
      S.Pinned_PK     := Config.Pinned_PK;
      S.Hostname      := Config.Hostname;
      S.Offer_ALPN    := Config.ALPN;
      S.Offer_AES_GCM := Config.Offer_AES_GCM and then AEAD.AES_GCM_Supported;
      S.Local_ID      := Config.Identity;
      S.Peer_Record_Limit := Profile.Max_Record_Plaintext;
      Transcript.Init (S.Transcript);
      KEX.Init (S.KEX_Ctx);
      Records.Init_Keys (S.Read_Keys);
      Records.Init_Keys (S.Write_Keys);

      if Config.Rng = null then
         OK := False;
         return;
      end if;
      if Config.Verify = Verify_Chain and then Config.Trust = null then
         OK := False;
         return;
      end if;
      if Config.Identity.Enabled and then Config.Identity.Leaf_DER = null then
         OK := False;
         return;
      end if;

      S.State := Session.HS_Client_Start;
      OK := True;
   end Init;

   procedure Send_Client_Hello
     (S           : in out Session.TLS_Session;
      Send_PQ     : Boolean;
      Send_X25519 : Boolean;
      Cookie      : Byte_Seq;
      OK          : out Boolean)
   with Pre  => Session.Session_Invariant (S)
                and then Cookie'Last < N32'Last
                and then (if Cookie'Length > 0 then Cookie'First = 0)
                and then Cookie'Length <= 256,
        Post => Session.Session_Invariant (S)
   is
      Rand_CH   : Bytes_32 := (others => 0);
      Tmp_SID   : Bytes_32 := (others => 0);
      Rand_X    : Bytes_32 := (others => 0);
      Rand_PQ   : Byte_Seq (0 .. 95) := (others => 0);
      PQ_Share  : KEX.Client_Share_Buf := (others => 0);
      PQ_Len    : N32 := 0;
      X_Buf     : KEX.Client_Share_Buf := (others => 0);
      X_Share   : Bytes_32 := (others => 0);
      X_Len     : N32 := 0;
      R_OK      : Boolean := False;
      K_OK      : Boolean := False;
      B_OK      : Boolean := False;
   begin
      OK := False;

      Session.Get_Random_Bytes (S, Rand_CH, R_OK);
      if not R_OK then
         return;
      end if;

      if not S.HRR_Sent_Or_Seen then
         Session.Get_Random_Bytes (S, Tmp_SID, R_OK);
         if not R_OK then
            return;
         end if;
         S.Client_Session_ID := Tmp_SID;
         S.Session_ID_Len := 32;
      end if;

      if Send_PQ then
         if not Profile.PQ_KEX_Enabled then
            return;
         end if;
         Session.Get_Random_Bytes (S, Rand_PQ, R_OK);
         if not R_OK then
            return;
         end if;
         KEX.Client_Generate
           (S.KEX_Ctx, Group_X25519MLKEM768, Rand_PQ, PQ_Share, PQ_Len, K_OK);
         Crypto.Sanitize (Rand_PQ);
         if not K_OK or else PQ_Len /= 1216 then
            return;
         end if;
      end if;

      if Send_X25519 then
         Session.Get_Random_Bytes (S, Rand_X, R_OK);
         if not R_OK then
            return;
         end if;
         KEX.Client_Generate
           (S.KEX_Ctx, Group_X25519, Rand_X, X_Buf, X_Len, K_OK);
         Crypto.Sanitize (Rand_X);
         if not K_OK or else X_Len /= 32 then
            return;
         end if;
         for I in Bytes_32'Range loop
            X_Share (I) := X_Buf (I);
         end loop;
      end if;

      declare
         Empty_PQ : constant Byte_Seq (1 .. 0) := (others => 0);
      begin
         S.HS_Out_Off := 0;
         Wire.Build_Client_Hello
           (Out_Buf           => S.HS_Scratch,
            Out_Len           => S.HS_Out_Len,
            Random            => Rand_CH,
            Session_ID        => S.Client_Session_ID,
            Session_ID_Len    => S.Session_ID_Len,
            Offer_AES_GCM     => S.Offer_AES_GCM,
            Hostname          => S.Hostname,
            ALPN              => S.Offer_ALPN,
            Record_Size_Limit => Records.Local_Record_Size_Limit,
            Offer_PQ_Group    => Profile.PQ_KEX_Enabled,
            Send_PQ_Share     => Send_PQ,
            PQ_Share          => (if Send_PQ then PQ_Share (0 .. PQ_Len - 1) else Empty_PQ),
            Send_X25519_Share => Send_X25519,
            X25519_Share      => X_Share,
            Cookie            => Cookie,
            OK                => B_OK);
      end;
      if not B_OK or else S.HS_Out_Len = 0 then
         return;
      end if;

      Transcript.Update (S.Transcript, S.HS_Scratch (0 .. S.HS_Out_Len - 1));
      S.HS_Out_Off := 0;
      OK := True;
   end Send_Client_Hello;

   procedure Install_App_Traffic_Keys (S : in out Session.TLS_Session; OK : out Boolean)
   with Global => null,
        Pre    => Session.Session_Invariant (S),
        Post   => Session.Session_Invariant (S)
   is
      R_OK : Boolean := False;
      W_OK : Boolean := False;
   begin
      Records.Install_Keys (S.Read_Keys, S.Suite, S.Server_App_Secret, R_OK);
      Records.Install_Keys (S.Write_Keys, S.Suite, S.Client_App_Secret, W_OK);
      OK := R_OK and then W_OK;
   end Install_App_Traffic_Keys;

   procedure Prepare_Client_Finished (S : in out Session.TLS_Session)
   with Global => null,
        Pre    => Session.Session_Invariant (S),
        Post   => Session.Session_Invariant (S)
   is
      C_Fin_Key  : Bytes_32 := (others => 0);
      C_Fin_Hash : Bytes_32 := (others => 0);
      C_VD       : Bytes_32 := (others => 0);
   begin
      Transcript.Current_Hash (S.Transcript, C_Fin_Hash);
      Key_Schedule.Derive_Finished_Key (S.Client_HS_Secret, C_Fin_Key);
      Key_Schedule.Compute_Verify_Data (C_Fin_Key, C_Fin_Hash, C_VD);
      Crypto.Sanitize (C_Fin_Key);
      S.HS_Out_Off := 0;
      Wire.Build_Finished (S.HS_Scratch, S.HS_Out_Len, C_VD);
      Transcript.Update (S.Transcript, S.HS_Scratch (0 .. S.HS_Out_Len - 1));
      S.State := Session.HS_Client_Send_Fin;
   end Prepare_Client_Finished;

   procedure Advance
     (S   : in out Session.TLS_Session;
      Act : out Action)
   is
      Done    : Boolean := False;
      OK      : Boolean := False;
      Has_Msg : Boolean := False;
      M_Type  : Byte := 0;
      M_Len   : N32 := 0;
   begin
      if S.Role /= Session.Role_Client then
         Act := Act_Error;
         return;
      end if;
      if S.State = Session.HS_Dropped or else S.State = Session.HS_Closed then
         Act := Act_Closed;
         return;
      end if;
      if S.State = Session.HS_Error then
         Act := Act_Error;
         return;
      end if;
      if S.Out_Off < S.Out_Len then
         Act := Act_Has_Output;
         return;
      end if;

      loop
         pragma Loop_Invariant (Session.Session_Invariant (S));
         pragma Loop_Invariant (S.Out_Off = S.Out_Len);
         case S.State is
            when Session.HS_Client_Start =>
               declare
                  Empty_Cookie : constant Byte_Seq (1 .. 0) := (others => 0);
               begin
                  Send_Client_Hello
                    (S           => S,
                     Send_PQ     => Profile.PQ_KEX_Enabled,
                     Send_X25519 => True,
                     Cookie      => Empty_Cookie,
                     OK          => OK);
                  if not OK then
                     Session.Fail_With_Alert (S, Alert_Internal_Error);
                     Act := Act_Error;
                     return;
                  end if;
                  S.State := Session.HS_Client_Send_CH;
               end;

            when Session.HS_Client_Send_CH =>
               Session.Flush_Handshake_Out (S, Encrypted => False, Done => Done, OK => OK);
               if not OK then
                  Session.Fail_With_Alert (S, Alert_Internal_Error);
                  Act := Act_Error;
                  return;
               end if;
               if Done then
                  S.State := Session.HS_Client_Wait_SH;
               end if;
               if S.Out_Off < S.Out_Len then
                  Act := Act_Has_Output;
                  return;
               end if;

            when Session.HS_Client_Wait_SH =>
               Session.Read_Next_HS_Msg (S, False, Has_Msg, M_Type, M_Len, Act);
               if not Has_Msg then
                  return;
               end if;
               if M_Type /= Wire.HS_Server_Hello then
                  Session.Fail_With_Alert (S, Alert_Unexpected_Message);
                  Act := Act_Error;
                  return;
               end if;
               declare
                  SH_Info : Wire.Server_Hello_Info;
                  Alert   : Alert_Code := Alert_None;
               begin
                  Wire.Parse_Server_Hello (S.HS_Scratch (0 .. M_Len - 1), SH_Info, Alert);
                  if not SH_Info.Valid then
                     Session.Fail_With_Alert (S, Alert);
                     Act := Act_Error;
                     return;
                  end if;
                  if SH_Info.Session_ID_Len /= S.Session_ID_Len
                     or else (S.Session_ID_Len > 0
                              and then not Crypto.CT_Equal
                                (SH_Info.Session_ID (0 .. S.Session_ID_Len - 1),
                                 S.Client_Session_ID (0 .. S.Session_ID_Len - 1)))
                  then
                     Session.Fail_With_Alert (S, Alert_Illegal_Parameter);
                     Act := Act_Error;
                     return;
                  end if;
                  if SH_Info.Suite = Suite_AES_128_GCM_SHA256 and then not S.Offer_AES_GCM then
                     Session.Fail_With_Alert (S, Alert_Illegal_Parameter);
                     Act := Act_Error;
                     return;
                  end if;
                  if SH_Info.Selected_Group = Group_X25519MLKEM768
                     and then not Profile.PQ_KEX_Enabled
                  then
                     Session.Fail_With_Alert (S, Alert_Illegal_Parameter);
                     Act := Act_Error;
                     return;
                  end if;

                  if SH_Info.Is_HRR then
                     if S.HRR_Sent_Or_Seen or else S.Transcript.HRR_Done then
                        Session.Fail_With_Alert (S, Alert_Unexpected_Message);
                        Act := Act_Error;
                        return;
                     end if;
                     S.HRR_Sent_Or_Seen := True;
                     declare
                        Cookie_Buf : Byte_Seq (0 .. 255) := (others => 0);
                        C_Len      : constant N32 := SH_Info.Cookie_Len;
                        Need_PQ    : constant Boolean :=
                          (SH_Info.Selected_Group = Group_X25519MLKEM768);
                     begin
                        if SH_Info.Has_Cookie and then C_Len > 0 then
                           for I in 0 .. C_Len - 1 loop
                              Cookie_Buf (I) := S.HS_Scratch (SH_Info.Cookie_First + I);
                           end loop;
                        end if;
                        Transcript.Reset_For_HRR (S.Transcript);
                        Transcript.Update (S.Transcript, S.HS_Scratch (0 .. M_Len - 1));
                        Session.Shift_HS_Scratch (S, M_Len);
                        KEX.Wipe (S.KEX_Ctx);

                        Send_Client_Hello
                          (S           => S,
                           Send_PQ     => Need_PQ,
                           Send_X25519 => not Need_PQ,
                           Cookie      => (if SH_Info.Has_Cookie and then C_Len > 0
                                           then Cookie_Buf (0 .. C_Len - 1)
                                           else Cookie_Buf (1 .. 0)),
                           OK          => OK);
                        if not OK then
                           Session.Fail_With_Alert (S, Alert_Internal_Error);
                           Act := Act_Error;
                           return;
                        end if;
                        S.State := Session.HS_Client_Send_CH;
                     end;
                  else
                     --  Regular ServerHello
                     declare
                        Shared     : KEX.Shared_Secret_Buf := (others => 0);
                        Shared_Len : N32 := 0;
                        Early      : Bytes_32 := (others => 0);
                        Zero_PSK   : constant Bytes_32 := (others => 0);
                        Hello_Hash : Bytes_32 := (others => 0);
                        K_OK       : Boolean := False;
                        R_OK, W_OK : Boolean := False;
                     begin
                        S.Suite := SH_Info.Suite;
                        S.Group := SH_Info.Selected_Group;

                        KEX.Client_Finish
                          (S          => S.KEX_Ctx,
                           Group      => S.Group,
                           Peer_Share => (if SH_Info.Key_Share_Len > 0
                                          then S.HS_Scratch
                                            (SH_Info.Key_Share_First ..
                                             SH_Info.Key_Share_First + SH_Info.Key_Share_Len - 1)
                                          else S.HS_Scratch (1 .. 0)),
                           Shared     => Shared,
                           Shared_Len => Shared_Len,
                           OK         => K_OK);
                        KEX.Wipe (S.KEX_Ctx);

                        if not K_OK or else Shared_Len = 0 then
                           Crypto.Sanitize (Shared);
                           Session.Fail_With_Alert (S, Alert_Illegal_Parameter);
                           Act := Act_Error;
                           return;
                        end if;

                        Transcript.Update (S.Transcript, S.HS_Scratch (0 .. M_Len - 1));
                        Transcript.Current_Hash (S.Transcript, Hello_Hash);
                        Session.Shift_HS_Scratch (S, M_Len);

                        Key_Schedule.Derive_Early_Secret (Zero_PSK, Early);
                        Key_Schedule.Derive_Handshake_Secret
                          (Early, Shared (0 .. Shared_Len - 1), S.HS_Secret);
                        Crypto.Sanitize (Early);
                        Crypto.Sanitize (Shared);

                        Key_Schedule.Derive_HS_Traffic_Secrets
                          (S.HS_Secret, Hello_Hash, S.Client_HS_Secret, S.Server_HS_Secret);
                        Crypto.Sanitize (Hello_Hash);

                        Records.Install_Keys (S.Read_Keys, S.Suite, S.Server_HS_Secret, R_OK);
                        Records.Install_Keys (S.Write_Keys, S.Suite, S.Client_HS_Secret, W_OK);
                        if not R_OK or else not W_OK then
                           Session.Fail_With_Alert (S, Alert_Internal_Error);
                           Act := Act_Error;
                           return;
                        end if;
                        S.State := Session.HS_Client_Wait_EE;
                     end;
                  end if;
               end;

            when Session.HS_Client_Wait_EE =>
               Session.Read_Next_HS_Msg (S, True, Has_Msg, M_Type, M_Len, Act);
               if not Has_Msg then
                  return;
               end if;
               if M_Type /= Wire.HS_Encrypted_Ext then
                  Session.Fail_With_Alert (S, Alert_Unexpected_Message);
                  Act := Act_Error;
                  return;
               end if;
               declare
                  EE_Info : Wire.Encrypted_Ext_Info;
                  Alert   : Alert_Code := Alert_None;
               begin
                  Wire.Parse_Encrypted_Extensions (S.HS_Scratch (0 .. M_Len - 1), EE_Info, Alert);
                  if not EE_Info.Valid then
                     Session.Fail_With_Alert (S, Alert);
                     Act := Act_Error;
                     return;
                  end if;
                  if EE_Info.Has_Record_Size_Limit then
                     declare
                        Max_Plain : constant N32 := N32 (EE_Info.Record_Size_Limit) - 1;
                     begin
                        S.Peer_Record_Limit :=
                          (if Max_Plain < Profile.Max_Record_Plaintext
                           then Max_Plain else Profile.Max_Record_Plaintext);
                     end;
                  end if;
                  if EE_Info.Has_ALPN then
                     if S.Offer_ALPN.Len = 0
                        or else EE_Info.ALPN_Len /= S.Offer_ALPN.Len
                        or else not Crypto.CT_Equal
                          (S.HS_Scratch (EE_Info.ALPN_First .. EE_Info.ALPN_First + EE_Info.ALPN_Len - 1),
                           S.Offer_ALPN.Data (0 .. S.Offer_ALPN.Len - 1))
                     then
                        Session.Fail_With_Alert (S, Alert_Illegal_Parameter);
                        Act := Act_Error;
                        return;
                     end if;
                     S.Negotiated_ALPN := S.Offer_ALPN;
                  end if;
                  Transcript.Update (S.Transcript, S.HS_Scratch (0 .. M_Len - 1));
                  Session.Shift_HS_Scratch (S, M_Len);
                  S.State := Session.HS_Client_Wait_Cert_Or_CR;
               end;

            when Session.HS_Client_Wait_Cert_Or_CR | Session.HS_Client_Wait_Cert =>
               Session.Read_Next_HS_Msg (S, True, Has_Msg, M_Type, M_Len, Act);
               if not Has_Msg then
                  return;
               end if;
               if S.State = Session.HS_Client_Wait_Cert_Or_CR
                  and then M_Type = Wire.HS_Certificate_Request
               then
                  declare
                     CR_Info : Wire.Cert_Request_Info;
                     Alert   : Alert_Code := Alert_None;
                  begin
                     Wire.Parse_Certificate_Request
                       (S.HS_Scratch (0 .. M_Len - 1), CR_Info, Alert);
                     if not CR_Info.Valid then
                        Session.Fail_With_Alert (S, Alert);
                        Act := Act_Error;
                        return;
                     end if;
                     if CR_Info.Context_Len > 255 then
                        Session.Fail_With_Alert (S, Alert_Decode_Error);
                        Act := Act_Error;
                        return;
                     end if;
                     S.Client_Auth_Req := True;
                     S.CR_Context_Len  := CR_Info.Context_Len;
                     if CR_Info.Context_Len > 0 then
                        for I in 0 .. CR_Info.Context_Len - 1 loop
                           S.CR_Context (I) := S.HS_Scratch (CR_Info.Context_First + I);
                        end loop;
                     end if;
                     if not CR_Info.Supports_Ed25519 then
                        --  Decline with empty cert if server didn't offer Ed25519
                        S.Local_ID.Enabled := False;
                     end if;
                     Transcript.Update (S.Transcript, S.HS_Scratch (0 .. M_Len - 1));
                     Session.Shift_HS_Scratch (S, M_Len);
                     S.State := Session.HS_Client_Wait_Cert;
                  end;
               elsif M_Type = Wire.HS_Certificate then
                  declare
                     Cert_Info : Wire.Certificate_Info;
                     Alert     : Alert_Code := Alert_None;
                     Has_Now   : Boolean := False;
                     Now       : X509.Date_Time;
                     V_OK      : Boolean := False;
                     Empty_Store : X509.Trust_Store;
                  begin
                     Wire.Parse_Certificate (S.HS_Scratch (0 .. M_Len - 1), Cert_Info, Alert);
                     if not Cert_Info.Valid
                        or else Cert_Info.Context_Len /= 0
                        or else Cert_Info.Cert_Count = 0
                     then
                        Session.Fail_With_Alert
                          (S, (if Cert_Info.Valid then Alert_Decode_Error else Alert));
                        Act := Act_Error;
                        return;
                     end if;
                     Session.Get_Current_Time (S, Has_Now, Now);
                     if S.Trust /= null then
                        X509.Verify_Peer_Chain
                          (Msg               => S.HS_Scratch,
                           Info              => Cert_Info,
                           Mode              => S.Verify,
                           Store             => S.Trust.all,
                           Pinned_PK         => S.Pinned_PK,
                           Expected_Hostname => S.Hostname,
                           Has_Now           => Has_Now,
                           Now               => Now,
                           Leaf_PK           => S.Peer_Leaf_PK,
                           Alert             => Alert,
                           OK                => V_OK);
                     else
                        X509.Init_Trust_Store (Empty_Store);
                        X509.Verify_Peer_Chain
                          (Msg               => S.HS_Scratch,
                           Info              => Cert_Info,
                           Mode              => S.Verify,
                           Store             => Empty_Store,
                           Pinned_PK         => S.Pinned_PK,
                           Expected_Hostname => S.Hostname,
                           Has_Now           => Has_Now,
                           Now               => Now,
                           Leaf_PK           => S.Peer_Leaf_PK,
                           Alert             => Alert,
                           OK                => V_OK);
                     end if;
                     if not V_OK then
                        Session.Fail_With_Alert (S, Alert);
                        Act := Act_Error;
                        return;
                     end if;
                     Transcript.Update (S.Transcript, S.HS_Scratch (0 .. M_Len - 1));
                     Session.Shift_HS_Scratch (S, M_Len);
                     S.State := Session.HS_Client_Wait_CV;
                  end;
               else
                  Session.Fail_With_Alert (S, Alert_Unexpected_Message);
                  Act := Act_Error;
                  return;
               end if;

            when Session.HS_Client_Wait_CV =>
               Session.Read_Next_HS_Msg (S, True, Has_Msg, M_Type, M_Len, Act);
               if not Has_Msg then
                  return;
               end if;
               if M_Type /= Wire.HS_Certificate_Verify then
                  Session.Fail_With_Alert (S, Alert_Unexpected_Message);
                  Act := Act_Error;
                  return;
               end if;
               declare
                  Scheme  : Signature_Scheme := Sig_None;
                  Sig     : Bytes_64 := (others => 0);
                  Alert   : Alert_Code := Alert_None;
                  CV_Hash : Bytes_32 := (others => 0);
                  TBS     : Byte_Seq (0 .. 129) := (others => 0);
               begin
                  Wire.Parse_Certificate_Verify
                    (S.HS_Scratch (0 .. M_Len - 1), Scheme, Sig, Alert);
                  if Scheme /= Sig_Ed25519 then
                     Session.Fail_With_Alert (S, Alert);
                     Act := Act_Error;
                     return;
                  end if;
                  Transcript.Current_Hash (S.Transcript, CV_Hash);
                  Wire.Build_Certificate_Verify_Input (True, CV_Hash, TBS);
                  if not Crypto.Ed25519_Verify (S.Peer_Leaf_PK, TBS, Sig) then
                     Session.Fail_With_Alert (S, Alert_Decrypt_Error);
                     Act := Act_Error;
                     return;
                  end if;
                  Transcript.Update (S.Transcript, S.HS_Scratch (0 .. M_Len - 1));
                  Session.Shift_HS_Scratch (S, M_Len);
                  S.State := Session.HS_Client_Wait_Fin;
               end;

            when Session.HS_Client_Wait_Fin =>
               Session.Read_Next_HS_Msg (S, True, Has_Msg, M_Type, M_Len, Act);
               if not Has_Msg then
                  return;
               end if;
               if M_Type /= Wire.HS_Finished then
                  Session.Fail_With_Alert (S, Alert_Unexpected_Message);
                  Act := Act_Error;
                  return;
               end if;
               declare
                  Peer_VD   : Bytes_32 := (others => 0);
                  Exp_VD    : Bytes_32 := (others => 0);
                  Fin_Key   : Bytes_32 := (others => 0);
                  Fin_Hash  : Bytes_32 := (others => 0);
                  Alert     : Alert_Code := Alert_None;
               begin
                  Wire.Parse_Finished (S.HS_Scratch (0 .. M_Len - 1), Peer_VD, Alert);
                  if Alert /= Alert_None then
                     Session.Fail_With_Alert (S, Alert);
                     Act := Act_Error;
                     return;
                  end if;
                  Transcript.Current_Hash (S.Transcript, Fin_Hash);
                  Key_Schedule.Derive_Finished_Key (S.Server_HS_Secret, Fin_Key);
                  Key_Schedule.Compute_Verify_Data (Fin_Key, Fin_Hash, Exp_VD);
                  Crypto.Sanitize (Fin_Key);

                  if not Crypto.CT_Equal (Peer_VD, Exp_VD) then
                     Session.Fail_With_Alert (S, Alert_Decrypt_Error);
                     Act := Act_Error;
                     return;
                  end if;

                  Transcript.Update (S.Transcript, S.HS_Scratch (0 .. M_Len - 1));
                  Session.Shift_HS_Scratch (S, M_Len);
                  --  Must have no unconsumed leftover HS bytes in scratch when switching to send
                  if S.HS_In_Len /= 0 then
                     Session.Fail_With_Alert (S, Alert_Unexpected_Message);
                     Act := Act_Error;
                     return;
                  end if;

                  Transcript.Current_Hash (S.Transcript, Fin_Hash);
                  Key_Schedule.Derive_Master_Secret (S.HS_Secret, S.Master_Secret);
                  Key_Schedule.Derive_App_Traffic_Secrets
                    (S.Master_Secret, Fin_Hash, S.Client_App_Secret, S.Server_App_Secret);
                  Crypto.Sanitize (S.HS_Secret);
                  Crypto.Sanitize (S.Master_Secret);
                  Crypto.Sanitize (S.Server_HS_Secret);

                  if S.Client_Auth_Req then
                     Session.Build_Local_Certificate_Msg
                       (S,
                        (if S.CR_Context_Len > 0
                         then S.CR_Context (0 .. S.CR_Context_Len - 1)
                         else S.CR_Context (1 .. 0)),
                        OK);
                     if not OK then
                        Session.Fail_With_Alert (S, Alert_Internal_Error);
                        Act := Act_Error;
                        return;
                     end if;
                     Transcript.Update (S.Transcript, S.HS_Scratch (0 .. S.HS_Out_Len - 1));
                     S.State := Session.HS_Client_Send_Cert;
                  else
                     Prepare_Client_Finished (S);
                  end if;
               end;

            when Session.HS_Client_Send_Cert =>
               Session.Flush_Handshake_Out (S, Encrypted => True, Done => Done, OK => OK);
               if not OK then
                  Session.Fail_With_Alert (S, Alert_Internal_Error);
                  Act := Act_Error;
                  return;
               end if;
               if Done then
                  if S.Local_ID.Enabled and then S.Local_ID.Leaf_DER /= null then
                     declare
                        CV_Hash : Bytes_32 := (others => 0);
                        TBS     : Byte_Seq (0 .. 129) := (others => 0);
                        Sig     : Bytes_64 := (others => 0);
                     begin
                        Transcript.Current_Hash (S.Transcript, CV_Hash);
                        Wire.Build_Certificate_Verify_Input (False, CV_Hash, TBS);
                        Crypto.Ed25519_Sign (S.Local_ID.Ed25519_Seed, TBS, Sig);
                        Crypto.Sanitize (S.Local_ID.Ed25519_Seed);
                        S.HS_Out_Off := 0;
                        Wire.Build_Certificate_Verify (S.HS_Scratch, S.HS_Out_Len, Sig);
                        Transcript.Update (S.Transcript, S.HS_Scratch (0 .. S.HS_Out_Len - 1));
                        S.State := Session.HS_Client_Send_CV;
                     end;
                  else
                     Prepare_Client_Finished (S);
                  end if;
               end if;
               if S.Out_Off < S.Out_Len then
                  Act := Act_Has_Output;
                  return;
               end if;

            when Session.HS_Client_Send_CV =>
               Session.Flush_Handshake_Out (S, Encrypted => True, Done => Done, OK => OK);
               if not OK then
                  Session.Fail_With_Alert (S, Alert_Internal_Error);
                  Act := Act_Error;
                  return;
               end if;
               if Done then
                  Prepare_Client_Finished (S);
               end if;
               if S.Out_Off < S.Out_Len then
                  Act := Act_Has_Output;
                  return;
               end if;

            when Session.HS_Client_Send_Fin =>
               Session.Flush_Handshake_Out (S, Encrypted => True, Done => Done, OK => OK);
               if not OK then
                  Session.Fail_With_Alert (S, Alert_Internal_Error);
                  Act := Act_Error;
                  return;
               end if;
               if Done then
                  Install_App_Traffic_Keys (S, OK);
                  Crypto.Sanitize (S.Client_HS_Secret);
                  Transcript.Wipe (S.Transcript);
                  if not OK then
                     Session.Fail_With_Alert (S, Alert_Internal_Error);
                     Act := Act_Error;
                     return;
                  end if;
                  S.State := Session.HS_Client_Fin_Flushed;
               end if;
               if S.Out_Off < S.Out_Len then
                  Act := Act_Has_Output;
                  return;
               end if;

            when Session.HS_Client_Fin_Flushed =>
               S.State := Session.HS_Connected;
               Act := Act_Handshake_Done;
               return;

            when Session.HS_Connected =>
               Session.Advance_Connected (S, Act);
               return;

            when others =>
               Session.Fail_With_Alert (S, Alert_Internal_Error);
               Act := Act_Error;
               return;
         end case;
      end loop;
   end Advance;

end SPARKTLS.Client;
