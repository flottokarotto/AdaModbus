with SPARKTLS.AEAD;
with SPARKTLS.Crypto;
with SPARKTLS.KEX;
with SPARKTLS.Key_Schedule;
with SPARKTLS.Profile;
with SPARKTLS.Records;
with SPARKTLS.Transcript;
with SPARKTLS.Wire;
with SPARKTLS.X509;

package body SPARKTLS.Server with
   SPARK_Mode => On
is
   use type Session.DER_Ref;
   use type Session.Trust_Store_Ref;
   use type Session.Role_Kind;
   use type Session.Handshake_State;

   procedure Init
     (S      : out Session.TLS_Session;
      Config : Server_Config;
      OK     : out Boolean)
   is
   begin
      Session.Init_Empty (S);
      S.State               := Session.HS_None;
      S.Last_Alert          := Alert_None;
      S.Role                := Session.Role_Server;
      S.Rng                 := Config.Rng;
      S.Get_Time            := Config.Get_Time;
      S.Local_ID            := Config.Identity;
      S.Require_Client_Auth := Config.Require_Client_Auth;
      S.Verify              := Config.Client_Verify;
      S.Trust               := Config.Client_Trust;
      S.Pinned_PK           := Config.Pinned_Client_PK;
      S.Offer_ALPN          := Config.ALPN;
      S.Offer_AES_GCM       := Config.Prefer_AES_GCM and then AEAD.AES_GCM_Supported;
      S.Peer_Record_Limit   := Profile.Max_Record_Plaintext;
      Transcript.Init (S.Transcript);
      KEX.Init (S.KEX_Ctx);
      Records.Init_Keys (S.Read_Keys);
      Records.Init_Keys (S.Write_Keys);

      if Config.Rng = null
         or else not Config.Identity.Enabled
         or else Config.Identity.Leaf_DER = null
      then
         OK := False;
         return;
      end if;
      if Config.Require_Client_Auth
         and then Config.Client_Verify = Verify_Chain
         and then Config.Client_Trust = null
      then
         OK := False;
         return;
      end if;

      S.State := Session.HS_Server_Wait_CH;
      OK := True;
   end Init;

   function Select_Suite
     (CH_Info        : Wire.Client_Hello_Info;
      Prefer_AES_GCM : Boolean) return Cipher_Suite
   is
   begin
      if Prefer_AES_GCM and then AEAD.AES_GCM_Supported and then CH_Info.Offers_AES_128_GCM then
         return Suite_AES_128_GCM_SHA256;
      elsif CH_Info.Offers_ChaCha20 then
         return Suite_ChaCha20_Poly1305_SHA256;
      elsif AEAD.AES_GCM_Supported and then CH_Info.Offers_AES_128_GCM then
         return Suite_AES_128_GCM_SHA256;
      else
         return Suite_None;
      end if;
   end Select_Suite;

   function Match_ALPN
     (Msg        : Byte_Seq;
      List_First : N32;
      List_Len   : N32;
      Target     : ALPN_Type) return Boolean
   with Pre => Msg'First = 0
               and then Msg'Last < N32'Last
               and then List_First <= Msg'Last
               and then List_Len <= Msg'Last - List_First + 1
   is
      Pos      : N32 := List_First;
      List_End : constant N32 := List_First + List_Len;
      P_Len    : N32;
   begin
      if Target.Len = 0 then
         return False;
      end if;
      while Pos < List_End loop
         pragma Loop_Invariant (Pos >= List_First and then Pos < List_End);
         pragma Loop_Variant (Decreases => List_End - Pos);
         P_Len := N32 (Msg (Pos));
         Pos := Pos + 1;
         if P_Len = 0 or else P_Len > List_End - Pos then
            return False;
         end if;
         if P_Len = Target.Len
            and then Crypto.CT_Equal
              (Msg (Pos .. Pos + P_Len - 1), Target.Data (0 .. Target.Len - 1))
         then
            return True;
         end if;
         Pos := Pos + P_Len;
      end loop;
      return False;
   end Match_ALPN;

   procedure Prepare_Server_Cert_Message (S : in out Session.TLS_Session; OK : out Boolean)
   with Global => null,
        Pre    => Session.Session_Invariant (S),
        Post   => Session.Session_Invariant (S)
   is
      Empty_Ctx : constant Byte_Seq (1 .. 0) := (others => 0);
   begin
      Session.Build_Local_Certificate_Msg (S, Empty_Ctx, OK);
      if OK then
         Transcript.Update (S.Transcript, S.HS_Scratch (0 .. S.HS_Out_Len - 1));
         S.State := Session.HS_Server_Send_Cert;
      end if;
   end Prepare_Server_Cert_Message;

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
      if S.Role /= Session.Role_Server then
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
            when Session.HS_Server_Wait_CH =>
               Session.Read_Next_HS_Msg (S, False, Has_Msg, M_Type, M_Len, Act);
               if not Has_Msg then
                  return;
               end if;
               if M_Type /= Wire.HS_Client_Hello then
                  Session.Fail_With_Alert (S, Alert_Unexpected_Message);
                  Act := Act_Error;
                  return;
               end if;
               declare
                  CH_Info    : Wire.Client_Hello_Info;
                  Alert      : Alert_Code := Alert_None;
                  Sel_Suite  : Cipher_Suite := Suite_None;
                  Sel_Group  : KEX_Group := Group_None;
                  Need_HRR   : Boolean := False;
                  Client_Sh  : KEX.Client_Share_Buf := (others => 0);
                  Client_Sh_Len : N32 := 0;
               begin
                  Wire.Parse_Client_Hello (S.HS_Scratch (0 .. M_Len - 1), CH_Info, Alert);
                  if not CH_Info.Valid then
                     Session.Fail_With_Alert (S, Alert);
                     Act := Act_Error;
                     return;
                  end if;
                  if not CH_Info.Supports_TLS13 then
                     Session.Fail_With_Alert (S, Alert_Protocol_Version);
                     Act := Act_Error;
                     return;
                  end if;
                  if not CH_Info.Supports_Ed25519 then
                     Session.Fail_With_Alert (S, Alert_Handshake_Failure);
                     Act := Act_Error;
                     return;
                  end if;

                  Sel_Suite := Select_Suite (CH_Info, S.Offer_AES_GCM);
                  if Sel_Suite = Suite_None then
                     Session.Fail_With_Alert (S, Alert_Handshake_Failure);
                     Act := Act_Error;
                     return;
                  end if;

                  if Profile.PQ_KEX_Enabled and then CH_Info.Supports_X25519MLKEM768 then
                     Sel_Group := Group_X25519MLKEM768;
                     if not CH_Info.Has_PQ_Share then
                        Need_HRR := True;
                     end if;
                  elsif CH_Info.Supports_X25519 then
                     Sel_Group := Group_X25519;
                     if not CH_Info.Has_X25519_Share then
                        Need_HRR := True;
                     end if;
                  else
                     Session.Fail_With_Alert (S, Alert_Handshake_Failure);
                     Act := Act_Error;
                     return;
                  end if;

                  if CH_Info.Has_Record_Size_Limit then
                     declare
                        Max_P : constant N32 := N32 (CH_Info.Record_Size_Limit) - 1;
                     begin
                        S.Peer_Record_Limit :=
                          (if Max_P < Profile.Max_Record_Plaintext
                           then Max_P else Profile.Max_Record_Plaintext);
                     end;
                  end if;

                  if S.Offer_ALPN.Len > 0 and then CH_Info.Has_ALPN then
                     if Match_ALPN
                          (S.HS_Scratch, CH_Info.ALPN_List_First, CH_Info.ALPN_List_Len, S.Offer_ALPN)
                     then
                        S.Negotiated_ALPN := S.Offer_ALPN;
                     end if;
                  end if;

                  if S.HRR_Sent_Or_Seen then
                     if Need_HRR or else Sel_Suite /= S.Suite or else Sel_Group /= S.Group then
                        Session.Fail_With_Alert (S, Alert_Illegal_Parameter);
                        Act := Act_Error;
                        return;
                     end if;
                  else
                     S.Suite := Sel_Suite;
                     S.Group := Sel_Group;
                     S.Client_Session_ID := CH_Info.Session_ID;
                     S.Session_ID_Len    := CH_Info.Session_ID_Len;
                  end if;

                  Transcript.Update (S.Transcript, S.HS_Scratch (0 .. M_Len - 1));

                  if Need_HRR then
                     if S.Transcript.HRR_Done or else S.Suite = Suite_None or else S.Group = Group_None then
                        Session.Fail_With_Alert (S, Alert_Illegal_Parameter);
                        Act := Act_Error;
                        return;
                     end if;
                     S.HRR_Sent_Or_Seen := True;
                     Session.Shift_HS_Scratch (S, M_Len);
                     Transcript.Reset_For_HRR (S.Transcript);
                     declare
                        Zero_Rand  : constant Bytes_32 := (others => 0);
                        Empty_Sh   : constant Byte_Seq (1 .. 0) := (others => 0);
                        B_OK       : Boolean := False;
                     begin
                        S.HS_Out_Off := 0;
                        Wire.Build_Server_Hello
                          (Out_Buf        => S.HS_Scratch,
                           Out_Len        => S.HS_Out_Len,
                           Is_HRR         => True,
                           Random         => Zero_Rand,
                           Session_ID     => S.Client_Session_ID,
                           Session_ID_Len => S.Session_ID_Len,
                           Suite          => S.Suite,
                           Group          => S.Group,
                           Key_Share      => Empty_Sh,
                           OK             => B_OK);
                        if not B_OK then
                           Session.Fail_With_Alert (S, Alert_Internal_Error);
                           Act := Act_Error;
                           return;
                        end if;
                        Transcript.Update (S.Transcript, S.HS_Scratch (0 .. S.HS_Out_Len - 1));
                        S.HS_Out_Off := 0;
                        S.State := Session.HS_Server_Send_HRR;
                     end;
                  else
                     --  Copy client key_share before overwriting HS_Scratch
                     if Profile.PQ_KEX_Enabled
                        and then S.Group = Group_X25519MLKEM768
                        and then CH_Info.Has_PQ_Share
                        and then Client_Sh'Last >= 1215
                     then
                        Client_Sh_Len := 1216;
                        for I in N32 range 0 .. 1215 loop
                           Client_Sh (I) := S.HS_Scratch (CH_Info.PQ_Share_First + I);
                        end loop;
                     elsif CH_Info.Has_X25519_Share then
                        Client_Sh_Len := 32;
                        for I in N32 range 0 .. 31 loop
                           Client_Sh (I) := S.HS_Scratch (CH_Info.X25519_Share_First + I);
                        end loop;
                     else
                        Session.Fail_With_Alert (S, Alert_Handshake_Failure);
                        Act := Act_Error;
                        return;
                     end if;
                     Session.Shift_HS_Scratch (S, M_Len);

                     declare
                        Srv_Rand   : Bytes_32 := (others => 0);
                        KEX_Rand   : Byte_Seq (0 .. 63) := (others => 0);
                        Srv_Share  : KEX.Server_Share_Buf := (others => 0);
                        Srv_Sh_Len : N32 := 0;
                        Shared     : KEX.Shared_Secret_Buf := (others => 0);
                        Shared_Len : N32 := 0;
                        Early      : Bytes_32 := (others => 0);
                        Zero_PSK   : constant Bytes_32 := (others => 0);
                        Hello_Hash : Bytes_32 := (others => 0);
                        R_OK, K_OK, B_OK : Boolean := False;
                     begin
                        Session.Get_Random_Bytes (S, Srv_Rand, R_OK);
                        if not R_OK then
                           Session.Fail_With_Alert (S, Alert_Internal_Error);
                           Act := Act_Error;
                           return;
                        end if;
                        Session.Get_Random_Bytes (S, KEX_Rand, R_OK);
                        if not R_OK then
                           Crypto.Sanitize (KEX_Rand);
                           Session.Fail_With_Alert (S, Alert_Internal_Error);
                           Act := Act_Error;
                           return;
                        end if;

                        if S.Suite = Suite_None or else S.Group = Group_None or else Client_Sh_Len > 1216 then
                           Session.Fail_With_Alert (S, Alert_Internal_Error);
                           Act := Act_Error;
                           return;
                        end if;

                        KEX.Server_Respond
                          (Group        => S.Group,
                           Client_Share => Client_Sh (0 .. Client_Sh_Len - 1),
                           Rand         => KEX_Rand,
                           Server_Share => Srv_Share,
                           Share_Len    => Srv_Sh_Len,
                           Shared       => Shared,
                           Shared_Len   => Shared_Len,
                           OK           => K_OK);
                        Crypto.Sanitize (KEX_Rand);
                        Crypto.Sanitize (Client_Sh);
                        if not K_OK or else Srv_Sh_Len = 0 or else Shared_Len = 0 then
                           Crypto.Sanitize (Shared);
                           Session.Fail_With_Alert (S, Alert_Illegal_Parameter);
                           Act := Act_Error;
                           return;
                        end if;

                        S.HS_Out_Off := 0;
                        Wire.Build_Server_Hello
                          (Out_Buf        => S.HS_Scratch,
                           Out_Len        => S.HS_Out_Len,
                           Is_HRR         => False,
                           Random         => Srv_Rand,
                           Session_ID     => S.Client_Session_ID,
                           Session_ID_Len => S.Session_ID_Len,
                           Suite          => S.Suite,
                           Group          => S.Group,
                           Key_Share      => Srv_Share (0 .. Srv_Sh_Len - 1),
                           OK             => B_OK);
                        if not B_OK then
                           Crypto.Sanitize (Shared);
                           Session.Fail_With_Alert (S, Alert_Internal_Error);
                           Act := Act_Error;
                           return;
                        end if;

                        Transcript.Update (S.Transcript, S.HS_Scratch (0 .. S.HS_Out_Len - 1));
                        Transcript.Current_Hash (S.Transcript, Hello_Hash);

                        Key_Schedule.Derive_Early_Secret (Zero_PSK, Early);
                        Key_Schedule.Derive_Handshake_Secret
                          (Early, Shared (0 .. Shared_Len - 1), S.HS_Secret);
                        Crypto.Sanitize (Early);
                        Crypto.Sanitize (Shared);
                        Key_Schedule.Derive_HS_Traffic_Secrets
                          (S.HS_Secret, Hello_Hash, S.Client_HS_Secret, S.Server_HS_Secret);
                        Crypto.Sanitize (Hello_Hash);

                        S.HS_Out_Off := 0;
                        S.State := Session.HS_Server_Send_SH;
                     end;
                  end if;
               end;

            when Session.HS_Server_Send_HRR =>
               Session.Flush_Handshake_Out (S, Encrypted => False, Done => Done, OK => OK);
               if not OK then
                  Session.Fail_With_Alert (S, Alert_Internal_Error);
                  Act := Act_Error;
                  return;
               end if;
               if Done then
                  S.State := Session.HS_Server_Wait_CH;
               end if;
               if S.Out_Off < S.Out_Len then
                  Act := Act_Has_Output;
                  return;
               end if;

            when Session.HS_Server_Send_SH =>
               Session.Flush_Handshake_Out (S, Encrypted => False, Done => Done, OK => OK);
               if not OK then
                  Session.Fail_With_Alert (S, Alert_Internal_Error);
                  Act := Act_Error;
                  return;
               end if;
               if Done then
                  declare
                     R_OK, W_OK, E_OK : Boolean := False;
                  begin
                     Records.Install_Keys (S.Read_Keys, S.Suite, S.Client_HS_Secret, R_OK);
                     Records.Install_Keys (S.Write_Keys, S.Suite, S.Server_HS_Secret, W_OK);
                     if not R_OK or else not W_OK then
                        Session.Fail_With_Alert (S, Alert_Internal_Error);
                        Act := Act_Error;
                        return;
                     end if;

                     S.HS_Out_Off := 0;
                     Wire.Build_Encrypted_Extensions
                       (Out_Buf           => S.HS_Scratch,
                        Out_Len           => S.HS_Out_Len,
                        Record_Size_Limit => Records.Local_Record_Size_Limit,
                        ALPN              => S.Negotiated_ALPN,
                        OK                => E_OK);
                     if not E_OK then
                        Session.Fail_With_Alert (S, Alert_Internal_Error);
                        Act := Act_Error;
                        return;
                     end if;
                     Transcript.Update (S.Transcript, S.HS_Scratch (0 .. S.HS_Out_Len - 1));
                     S.State := Session.HS_Server_Send_EE;
                  end;
               end if;
               if S.Out_Off < S.Out_Len then
                  Act := Act_Has_Output;
                  return;
               end if;

            when Session.HS_Server_Send_EE =>
               Session.Flush_Handshake_Out (S, Encrypted => True, Done => Done, OK => OK);
               if not OK then
                  Session.Fail_With_Alert (S, Alert_Internal_Error);
                  Act := Act_Error;
                  return;
               end if;
               if Done then
                  if S.Require_Client_Auth then
                     S.HS_Out_Off := 0;
                     Wire.Build_Certificate_Request (S.HS_Scratch, S.HS_Out_Len, OK);
                     if not OK then
                        Session.Fail_With_Alert (S, Alert_Internal_Error);
                        Act := Act_Error;
                        return;
                     end if;
                     Transcript.Update (S.Transcript, S.HS_Scratch (0 .. S.HS_Out_Len - 1));
                     S.State := Session.HS_Server_Send_CR;
                  else
                     Prepare_Server_Cert_Message (S, OK);
                     if not OK then
                        Session.Fail_With_Alert (S, Alert_Internal_Error);
                        Act := Act_Error;
                        return;
                     end if;
                  end if;
               end if;
               if S.Out_Off < S.Out_Len then
                  Act := Act_Has_Output;
                  return;
               end if;

            when Session.HS_Server_Send_CR =>
               Session.Flush_Handshake_Out (S, Encrypted => True, Done => Done, OK => OK);
               if not OK then
                  Session.Fail_With_Alert (S, Alert_Internal_Error);
                  Act := Act_Error;
                  return;
               end if;
               if Done then
                  Prepare_Server_Cert_Message (S, OK);
                  if not OK then
                     Session.Fail_With_Alert (S, Alert_Internal_Error);
                     Act := Act_Error;
                     return;
                  end if;
               end if;
               if S.Out_Off < S.Out_Len then
                  Act := Act_Has_Output;
                  return;
               end if;

            when Session.HS_Server_Send_Cert =>
               Session.Flush_Handshake_Out (S, Encrypted => True, Done => Done, OK => OK);
               if not OK then
                  Session.Fail_With_Alert (S, Alert_Internal_Error);
                  Act := Act_Error;
                  return;
               end if;
               if Done then
                  declare
                     CV_Hash : Bytes_32 := (others => 0);
                     TBS     : Byte_Seq (0 .. 129) := (others => 0);
                     Sig     : Bytes_64 := (others => 0);
                  begin
                     Transcript.Current_Hash (S.Transcript, CV_Hash);
                     Wire.Build_Certificate_Verify_Input (True, CV_Hash, TBS);
                     Crypto.Ed25519_Sign (S.Local_ID.Ed25519_Seed, TBS, Sig);
                     Crypto.Sanitize (S.Local_ID.Ed25519_Seed);
                     S.HS_Out_Off := 0;
                     Wire.Build_Certificate_Verify (S.HS_Scratch, S.HS_Out_Len, Sig);
                     Transcript.Update (S.Transcript, S.HS_Scratch (0 .. S.HS_Out_Len - 1));
                     S.State := Session.HS_Server_Send_CV;
                  end;
               end if;
               if S.Out_Off < S.Out_Len then
                  Act := Act_Has_Output;
                  return;
               end if;

            when Session.HS_Server_Send_CV =>
               Session.Flush_Handshake_Out (S, Encrypted => True, Done => Done, OK => OK);
               if not OK then
                  Session.Fail_With_Alert (S, Alert_Internal_Error);
                  Act := Act_Error;
                  return;
               end if;
               if Done then
                  declare
                     S_Fin_Key  : Bytes_32 := (others => 0);
                     S_Fin_Hash : Bytes_32 := (others => 0);
                     S_VD       : Bytes_32 := (others => 0);
                  begin
                     Transcript.Current_Hash (S.Transcript, S_Fin_Hash);
                     Key_Schedule.Derive_Finished_Key (S.Server_HS_Secret, S_Fin_Key);
                     Key_Schedule.Compute_Verify_Data (S_Fin_Key, S_Fin_Hash, S_VD);
                     Crypto.Sanitize (S_Fin_Key);
                     Crypto.Sanitize (S.Server_HS_Secret);

                     S.HS_Out_Off := 0;
                     Wire.Build_Finished (S.HS_Scratch, S.HS_Out_Len, S_VD);
                     Transcript.Update (S.Transcript, S.HS_Scratch (0 .. S.HS_Out_Len - 1));

                     Transcript.Current_Hash (S.Transcript, S_Fin_Hash);
                     Key_Schedule.Derive_Master_Secret (S.HS_Secret, S.Master_Secret);
                     Key_Schedule.Derive_App_Traffic_Secrets
                       (S.Master_Secret, S_Fin_Hash, S.Client_App_Secret, S.Server_App_Secret);
                     Crypto.Sanitize (S.HS_Secret);
                     Crypto.Sanitize (S.Master_Secret);

                     S.State := Session.HS_Server_Send_Fin;
                  end;
               end if;
               if S.Out_Off < S.Out_Len then
                  Act := Act_Has_Output;
                  return;
               end if;

            when Session.HS_Server_Send_Fin =>
               Session.Flush_Handshake_Out (S, Encrypted => True, Done => Done, OK => OK);
               if not OK then
                  Session.Fail_With_Alert (S, Alert_Internal_Error);
                  Act := Act_Error;
                  return;
               end if;
               if Done then
                  Records.Install_Keys (S.Write_Keys, S.Suite, S.Server_App_Secret, OK);
                  if not OK then
                     Session.Fail_With_Alert (S, Alert_Internal_Error);
                     Act := Act_Error;
                     return;
                  end if;
                  if S.Require_Client_Auth then
                     S.State := Session.HS_Server_Wait_Client_Cert;
                  else
                     S.State := Session.HS_Server_Wait_Client_Fin;
                  end if;
               end if;
               if S.Out_Off < S.Out_Len then
                  Act := Act_Has_Output;
                  return;
               end if;

            when Session.HS_Server_Wait_Client_Cert =>
               Session.Read_Next_HS_Msg (S, True, Has_Msg, M_Type, M_Len, Act);
               if not Has_Msg then
                  return;
               end if;
               if M_Type /= Wire.HS_Certificate then
                  Session.Fail_With_Alert (S, Alert_Unexpected_Message);
                  Act := Act_Error;
                  return;
               end if;
               declare
                  Cert_Info   : Wire.Certificate_Info;
                  Alert       : Alert_Code := Alert_None;
                  Has_Now     : Boolean := False;
                  Now         : X509.Date_Time;
                  V_OK        : Boolean := False;
                  Empty_Store : X509.Trust_Store;
                  No_Host     : Hostname_Type;
               begin
                  Wire.Parse_Certificate (S.HS_Scratch (0 .. M_Len - 1), Cert_Info, Alert);
                  if not Cert_Info.Valid or else Cert_Info.Context_Len /= 0 then
                     Session.Fail_With_Alert
                       (S, (if Cert_Info.Valid then Alert_Decode_Error else Alert));
                     Act := Act_Error;
                     return;
                  end if;
                  if Cert_Info.Cert_Count = 0 then
                     Session.Fail_With_Alert (S, Alert_Certificate_Required);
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
                        Expected_Hostname => No_Host,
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
                        Expected_Hostname => No_Host,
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
                  S.State := Session.HS_Server_Wait_Client_CV;
               end;

            when Session.HS_Server_Wait_Client_CV =>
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
                  Wire.Build_Certificate_Verify_Input (False, CV_Hash, TBS);
                  if not Crypto.Ed25519_Verify (S.Peer_Leaf_PK, TBS, Sig) then
                     Session.Fail_With_Alert (S, Alert_Decrypt_Error);
                     Act := Act_Error;
                     return;
                  end if;
                  Transcript.Update (S.Transcript, S.HS_Scratch (0 .. M_Len - 1));
                  Session.Shift_HS_Scratch (S, M_Len);
                  S.State := Session.HS_Server_Wait_Client_Fin;
               end;

            when Session.HS_Server_Wait_Client_Fin =>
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
                  Peer_VD  : Bytes_32 := (others => 0);
                  Exp_VD   : Bytes_32 := (others => 0);
                  Fin_Key  : Bytes_32 := (others => 0);
                  Fin_Hash : Bytes_32 := (others => 0);
                  Alert    : Alert_Code := Alert_None;
                  R_OK     : Boolean := False;
               begin
                  Wire.Parse_Finished (S.HS_Scratch (0 .. M_Len - 1), Peer_VD, Alert);
                  if Alert /= Alert_None then
                     Session.Fail_With_Alert (S, Alert);
                     Act := Act_Error;
                     return;
                  end if;
                  Transcript.Current_Hash (S.Transcript, Fin_Hash);
                  Key_Schedule.Derive_Finished_Key (S.Client_HS_Secret, Fin_Key);
                  Key_Schedule.Compute_Verify_Data (Fin_Key, Fin_Hash, Exp_VD);
                  Crypto.Sanitize (Fin_Key);

                  if not Crypto.CT_Equal (Peer_VD, Exp_VD) then
                     Session.Fail_With_Alert (S, Alert_Decrypt_Error);
                     Act := Act_Error;
                     return;
                  end if;

                  Session.Shift_HS_Scratch (S, M_Len);
                  Crypto.Sanitize (S.Client_HS_Secret);
                  Transcript.Wipe (S.Transcript);

                  Records.Install_Keys (S.Read_Keys, S.Suite, S.Client_App_Secret, R_OK);
                  if not R_OK then
                     Session.Fail_With_Alert (S, Alert_Internal_Error);
                     Act := Act_Error;
                     return;
                  end if;

                  S.State := Session.HS_Connected;
                  Act := Act_Handshake_Done;
                  return;
               end;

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

end SPARKTLS.Server;
