with SPARKTLS.Crypto;

package body SPARKTLS.Wire with
   SPARK_Mode => On
is

   function Read_U16 (Buf : Byte_Seq; Pos : N32) return Unsigned_16 is
   begin
      return Shift_Left (Unsigned_16 (Buf (Pos)), 8)
             or Unsigned_16 (Buf (Pos + 1));
   end Read_U16;

   function Read_U24 (Buf : Byte_Seq; Pos : N32) return N32 is
   begin
      return N32 (Buf (Pos)) * 65536
             + N32 (Buf (Pos + 1)) * 256
             + N32 (Buf (Pos + 2));
   end Read_U24;

   procedure Write_U16 (Buf : in out Byte_Seq; Pos : N32; Val : Unsigned_16) is
   begin
      Buf (Pos)     := Byte (Shift_Right (Val, 8) and 16#FF#);
      Buf (Pos + 1) := Byte (Val and 16#FF#);
   end Write_U16;

   procedure Write_U24 (Buf : in out Byte_Seq; Pos : N32; Val : N32) is
   begin
      Buf (Pos)     := Byte ((Val / 65536) mod 256);
      Buf (Pos + 1) := Byte ((Val / 256) mod 256);
      Buf (Pos + 2) := Byte (Val mod 256);
   end Write_U24;

   function Has_Bytes (Msg_Len, Pos, Need : N32) return Boolean is
     (Pos <= Msg_Len and then Need <= Msg_Len - Pos);

   procedure Append_U16
     (Buf     : in out Handshake_Buffer;
      Pos     : in out N32;
      Val     : Unsigned_16;
      OK      : in out Boolean)
   with Global => null,
        Pre    => Pos <= Buf'Last + 1,
        Post   => Pos <= Buf'Last + 1
                  and then (if OK then Pos >= Pos'Old)
   is
   begin
      if not OK or else Pos > Buf'Last or else Buf'Last - Pos < 1 then
         OK := False;
         return;
      end if;
      Write_U16 (Buf, Pos, Val);
      Pos := Pos + 2;
   end Append_U16;

   procedure Append_Byte
     (Buf : in out Handshake_Buffer;
      Pos : in out N32;
      Val : Byte;
      OK  : in out Boolean)
   with Global => null,
        Pre    => Pos <= Buf'Last + 1,
        Post   => Pos <= Buf'Last + 1
                  and then (if OK then Pos >= Pos'Old)
   is
   begin
      if not OK or else Pos > Buf'Last then
         OK := False;
         return;
      end if;
      Buf (Pos) := Val;
      Pos := Pos + 1;
   end Append_Byte;

   procedure Append_Slice
     (Buf  : in out Handshake_Buffer;
      Pos  : in out N32;
      Data : Byte_Seq;
      OK   : in out Boolean)
   with Global => null,
        Pre    => Pos <= Buf'Last + 1
                  and then (if Data'Length > 0 then Data'Last < N32'Last),
        Post   => Pos <= Buf'Last + 1
                  and then (if OK then Pos >= Pos'Old)
   is
      D_Len : constant N32 := N32 (Data'Length);
   begin
      if not OK then
         return;
      end if;
      if D_Len = 0 then
         return;
      end if;
      if Pos > Buf'Last or else D_Len - 1 > Buf'Last - Pos then
         OK := False;
         return;
      end if;
      for I in 0 .. D_Len - 1 loop
         Buf (Pos + I) := Data (Data'First + I);
      end loop;
      Pos := Pos + D_Len;
   end Append_Slice;

   ----------------------------------------------------------------------------
   --  ClientHello
   ----------------------------------------------------------------------------

   procedure Build_Client_Hello
     (Out_Buf           : out Handshake_Buffer;
      Out_Len           : out N32;
      Random            : Bytes_32;
      Session_ID        : Bytes_32;
      Session_ID_Len    : N32;
      Offer_AES_GCM     : Boolean;
      Hostname          : Hostname_Type;
      ALPN              : ALPN_Type;
      Record_Size_Limit : Unsigned_16;
      Offer_PQ_Group    : Boolean;
      Send_PQ_Share     : Boolean;
      PQ_Share          : Byte_Seq;
      Send_X25519_Share : Boolean;
      X25519_Share      : Bytes_32;
      Cookie            : Byte_Seq;
      OK                : out Boolean)
   is
      Pos         : N32 := 0;
      Ext_Len_Pos : N32 := 0;
      Ext_Start   : N32 := 0;
      Shares_Len  : N32 := 0;
      Good        : Boolean := True;
   begin
      Out_Buf := (others => 0);
      Out_Len := 0;

      --  4-byte handshake header placeholder
      Append_Byte (Out_Buf, Pos, HS_Client_Hello, Good);
      Pos := 4;

      --  legacy_version = TLS 1.2 (0x0303)
      Append_U16 (Out_Buf, Pos, TLS_12_Version_Wire, Good);
      --  random (32 bytes)
      Append_Slice (Out_Buf, Pos, Random, Good);
      --  legacy_session_id
      Append_Byte (Out_Buf, Pos, Byte (Session_ID_Len), Good);
      if Session_ID_Len > 0 then
         Append_Slice (Out_Buf, Pos, Session_ID (0 .. Session_ID_Len - 1), Good);
      end if;

      --  cipher_suites
      if Offer_AES_GCM then
         Append_U16 (Out_Buf, Pos, 4, Good);
         Append_U16 (Out_Buf, Pos, Suite_ChaCha20_Poly1305_Wire, Good);
         Append_U16 (Out_Buf, Pos, Suite_AES_128_GCM_Wire, Good);
      else
         Append_U16 (Out_Buf, Pos, 2, Good);
         Append_U16 (Out_Buf, Pos, Suite_ChaCha20_Poly1305_Wire, Good);
      end if;

      --  legacy_compression_methods = { 0 }
      Append_Byte (Out_Buf, Pos, 1, Good);
      Append_Byte (Out_Buf, Pos, 0, Good);

      --  extensions total length placeholder
      Ext_Len_Pos := Pos;
      Append_U16 (Out_Buf, Pos, 0, Good);
      Ext_Start := Pos;

      --  1. server_name (SNI)
      if Hostname.Len > 0 then
         declare
            SNI_Payload_Len : constant Unsigned_16 :=
              Unsigned_16 (5 + Hostname.Len);
         begin
            Append_U16 (Out_Buf, Pos, Ext_Server_Name, Good);
            Append_U16 (Out_Buf, Pos, SNI_Payload_Len, Good);
            Append_U16 (Out_Buf, Pos, Unsigned_16 (3 + Hostname.Len), Good);
            Append_Byte (Out_Buf, Pos, 0, Good);  --  host_name
            Append_U16 (Out_Buf, Pos, Unsigned_16 (Hostname.Len), Good);
            Append_Slice
              (Out_Buf, Pos, Hostname.Data (0 .. Hostname.Len - 1), Good);
         end;
      end if;

      --  2. supported_versions (TLS 1.3 only)
      Append_U16 (Out_Buf, Pos, Ext_Supported_Versions, Good);
      Append_U16 (Out_Buf, Pos, 3, Good);
      Append_Byte (Out_Buf, Pos, 2, Good);
      Append_U16 (Out_Buf, Pos, TLS_13_Version_Wire, Good);

      --  3. supported_groups
      Append_U16 (Out_Buf, Pos, Ext_Supported_Groups, Good);
      if Offer_PQ_Group then
         Append_U16 (Out_Buf, Pos, 6, Good);
         Append_U16 (Out_Buf, Pos, 4, Good);
         Append_U16 (Out_Buf, Pos, Group_X25519MLKEM768_Wire, Good);
         Append_U16 (Out_Buf, Pos, Group_X25519_Wire, Good);
      else
         Append_U16 (Out_Buf, Pos, 4, Good);
         Append_U16 (Out_Buf, Pos, 2, Good);
         Append_U16 (Out_Buf, Pos, Group_X25519_Wire, Good);
      end if;

      --  4. signature_algorithms (Ed25519)
      Append_U16 (Out_Buf, Pos, Ext_Signature_Algorithms, Good);
      Append_U16 (Out_Buf, Pos, 4, Good);
      Append_U16 (Out_Buf, Pos, 2, Good);
      Append_U16 (Out_Buf, Pos, Sig_Ed25519_Wire, Good);

      --  5. record_size_limit (RFC 8449)
      Append_U16 (Out_Buf, Pos, Ext_Record_Size_Limit, Good);
      Append_U16 (Out_Buf, Pos, 2, Good);
      Append_U16 (Out_Buf, Pos, Record_Size_Limit, Good);

      --  6. ALPN (optional)
      if ALPN.Len > 0 and then ALPN.Len <= Max_ALPN_Len then
         declare
            List_Len : constant Unsigned_16 := Unsigned_16 (1 + ALPN.Len);
         begin
            Append_U16 (Out_Buf, Pos, Ext_ALPN, Good);
            Append_U16 (Out_Buf, Pos, List_Len + 2, Good);
            Append_U16 (Out_Buf, Pos, List_Len, Good);
            Append_Byte (Out_Buf, Pos, Byte (ALPN.Len), Good);
            Append_Slice (Out_Buf, Pos, ALPN.Data (0 .. ALPN.Len - 1), Good);
         end;
      end if;

      --  7. cookie (optional, HRR echo)
      if Cookie'Length > 0 then
         Append_U16 (Out_Buf, Pos, Ext_Cookie, Good);
         Append_U16 (Out_Buf, Pos, Unsigned_16 (2 + Cookie'Length), Good);
         Append_U16 (Out_Buf, Pos, Unsigned_16 (Cookie'Length), Good);
         Append_Slice (Out_Buf, Pos, Cookie, Good);
      end if;

      --  8. key_share
      if Send_PQ_Share then
         Shares_Len := Shares_Len + 4 + 1216;
      end if;
      if Send_X25519_Share then
         Shares_Len := Shares_Len + 4 + 32;
      end if;
      Append_U16 (Out_Buf, Pos, Ext_Key_Share, Good);
      Append_U16 (Out_Buf, Pos, Unsigned_16 (2 + Shares_Len), Good);
      Append_U16 (Out_Buf, Pos, Unsigned_16 (Shares_Len), Good);
      if Send_PQ_Share then
         Append_U16 (Out_Buf, Pos, Group_X25519MLKEM768_Wire, Good);
         Append_U16 (Out_Buf, Pos, 1216, Good);
         Append_Slice (Out_Buf, Pos, PQ_Share, Good);
      end if;
      if Send_X25519_Share then
         Append_U16 (Out_Buf, Pos, Group_X25519_Wire, Good);
         Append_U16 (Out_Buf, Pos, 32, Good);
         Append_Slice (Out_Buf, Pos, X25519_Share, Good);
      end if;

      if Good
         and then Ext_Len_Pos <= Out_Buf'Last - 1
         and then Pos >= Ext_Start
         and then Pos >= 4
         and then Pos <= Out_Buf'Last + 1
         and then Pos - Ext_Start <= 65535
         and then Pos - 4 <= 16#FF_FFFF#
      then
         Write_U16 (Out_Buf, Ext_Len_Pos, Unsigned_16 (Pos - Ext_Start));
         Write_U24 (Out_Buf, 1, Pos - 4);
         Out_Len := Pos;
         OK := True;
      else
         Out_Len := 0;
         OK := False;
      end if;
   end Build_Client_Hello;

   procedure Parse_Client_Hello
     (Msg   : Byte_Seq;
      Info  : out Client_Hello_Info;
      Alert : out Alert_Code)
   is
      Msg_Len    : constant N32 := N32 (Msg'Length);
      Pos        : N32 := 4;
      Body_Len   : N32;
      Ver        : Unsigned_16;
      SID_Len    : N32;
      CS_Len     : N32;
      Comp_Len   : N32;
      Ext_Len    : N32;
      Ext_End    : N32;
   begin
      Info := (others => <>);
      Alert := Alert_Decode_Error;

      if Msg (0) /= HS_Client_Hello then
         Alert := Alert_Unexpected_Message;
         return;
      end if;
      Body_Len := Read_U24 (Msg, 1);
      if Body_Len /= Msg_Len - 4 or else Msg_Len < 4 + 2 + 32 + 1 then
         return;
      end if;

      Ver := Read_U16 (Msg, Pos);
      if Ver /= TLS_12_Version_Wire then
         Alert := Alert_Protocol_Version;
         return;
      end if;
      Pos := Pos + 2;

      for I in Bytes_32'Range loop
         Info.Random (I) := Msg (Pos + I);
      end loop;
      Pos := Pos + 32;

      SID_Len := N32 (Msg (Pos));
      Pos := Pos + 1;
      if SID_Len > 32 or else not Has_Bytes (Msg_Len, Pos, SID_Len + 2) then
         return;
      end if;
      Info.Session_ID_Len := SID_Len;
      if SID_Len > 0 then
         for I in 0 .. SID_Len - 1 loop
            Info.Session_ID (I) := Msg (Pos + I);
         end loop;
         Pos := Pos + SID_Len;
      end if;

      CS_Len := N32 (Read_U16 (Msg, Pos));
      Pos := Pos + 2;
      if CS_Len < 2 or else CS_Len mod 2 /= 0 or else not Has_Bytes (Msg_Len, Pos, CS_Len + 1) then
         return;
      end if;
      declare
         CS_End : constant N32 := Pos + CS_Len;
      begin
         while Pos < CS_End loop
            pragma Loop_Invariant
              (Pos <= CS_End
               and then CS_End < Msg_Len
               and then (CS_End - Pos) mod 2 = 0);
            if not Has_Bytes (CS_End, Pos, 2) then
               return;
            end if;
            declare
               S : constant Unsigned_16 := Read_U16 (Msg, Pos);
            begin
               if S = Suite_AES_128_GCM_Wire then
                  Info.Offers_AES_128_GCM := True;
               elsif S = Suite_ChaCha20_Poly1305_Wire then
                  Info.Offers_ChaCha20 := True;
               end if;
               Pos := Pos + 2;
            end;
         end loop;
      end;

      Comp_Len := N32 (Msg (Pos));
      Pos := Pos + 1;
      if Comp_Len = 0 or else not Has_Bytes (Msg_Len, Pos, Comp_Len + 2) then
         return;
      end if;
      --  Skip compression methods (TLS 1.3 requires null method 0x00 present)
      declare
         Has_Null_Comp : Boolean := False;
      begin
         for I in 0 .. Comp_Len - 1 loop
            if Msg (Pos + I) = 0 then
               Has_Null_Comp := True;
            end if;
         end loop;
         if not Has_Null_Comp then
            Alert := Alert_Illegal_Parameter;
            return;
         end if;
         Pos := Pos + Comp_Len;
      end;

      Ext_Len := N32 (Read_U16 (Msg, Pos));
      Pos := Pos + 2;
      if not Has_Bytes (Msg_Len, Pos, Ext_Len) or else Pos + Ext_Len /= Msg_Len then
         return;
      end if;
      Ext_End := Pos + Ext_Len;

      while Pos < Ext_End loop
         pragma Loop_Invariant (Pos <= Ext_End and then Ext_End <= Msg_Len);
         pragma Loop_Invariant
           ((if Info.Has_X25519_Share then
                Info.X25519_Share_First <= Msg'Last
                and then Msg'Last - Info.X25519_Share_First >= 31)
            and then (if Info.Has_PQ_Share then
                         Info.PQ_Share_First <= Msg'Last
                         and then Msg'Last - Info.PQ_Share_First >= 1215)
            and then (if Info.Has_Record_Size_Limit then
                         Info.Record_Size_Limit >= 64)
            and then (if Info.Has_SNI and then Info.SNI_Len > 0 then
                         Info.SNI_First <= Msg'Last
                         and then Info.SNI_Len - 1 <= Msg'Last - Info.SNI_First)
            and then (if Info.Has_ALPN and then Info.ALPN_List_Len > 0 then
                         Info.ALPN_List_First <= Msg'Last
                         and then Info.ALPN_List_Len - 1 <= Msg'Last - Info.ALPN_List_First));
         if not Has_Bytes (Ext_End, Pos, 4) then
            return;
         end if;
         declare
            E_Type : constant Unsigned_16 := Read_U16 (Msg, Pos);
            E_Len  : constant N32 := N32 (Read_U16 (Msg, Pos + 2));
            E_Pos  : constant N32 := Pos + 4;
         begin
            if not Has_Bytes (Ext_End, E_Pos, E_Len) then
               return;
            end if;

            if E_Type = Ext_Supported_Versions then
               if E_Len < 3 then
                  return;
               end if;
               declare
                  V_Len : constant N32 := N32 (Msg (E_Pos));
                  V_Pos : N32 := E_Pos + 1;
               begin
                  if V_Len < 2 or else V_Len mod 2 /= 0 or else 1 + V_Len /= E_Len then
                     return;
                  end if;
                  while V_Pos < E_Pos + E_Len loop
                     pragma Loop_Invariant (V_Pos >= E_Pos + 1 and then V_Pos <= E_Pos + E_Len);
                     if not Has_Bytes (E_Pos + E_Len, V_Pos, 2) then
                        return;
                     end if;
                     if Read_U16 (Msg, V_Pos) = TLS_13_Version_Wire then
                        Info.Supports_TLS13 := True;
                     end if;
                     V_Pos := V_Pos + 2;
                  end loop;
               end;

            elsif E_Type = Ext_Supported_Groups then
               if E_Len < 2 then
                  return;
               end if;
               declare
                  G_Len : constant N32 := N32 (Read_U16 (Msg, E_Pos));
                  G_Pos : N32 := E_Pos + 2;
               begin
                  if G_Len mod 2 /= 0 or else 2 + G_Len /= E_Len then
                     return;
                  end if;
                  while G_Pos < E_Pos + E_Len loop
                     pragma Loop_Invariant (G_Pos >= E_Pos + 2 and then G_Pos <= E_Pos + E_Len);
                     if not Has_Bytes (E_Pos + E_Len, G_Pos, 2) then
                        return;
                     end if;
                     declare
                        G : constant Unsigned_16 := Read_U16 (Msg, G_Pos);
                     begin
                        if G = Group_X25519_Wire then
                           Info.Supports_X25519 := True;
                        elsif G = Group_X25519MLKEM768_Wire then
                           Info.Supports_X25519MLKEM768 := True;
                        end if;
                        G_Pos := G_Pos + 2;
                     end;
                  end loop;
               end;

            elsif E_Type = Ext_Signature_Algorithms then
               if E_Len < 2 then
                  return;
               end if;
               declare
                  S_Len : constant N32 := N32 (Read_U16 (Msg, E_Pos));
                  S_Pos : N32 := E_Pos + 2;
               begin
                  if S_Len mod 2 /= 0 or else 2 + S_Len /= E_Len then
                     return;
                  end if;
                  while S_Pos < E_Pos + E_Len loop
                     pragma Loop_Invariant (S_Pos >= E_Pos + 2 and then S_Pos <= E_Pos + E_Len);
                     if not Has_Bytes (E_Pos + E_Len, S_Pos, 2) then
                        return;
                     end if;
                     if Read_U16 (Msg, S_Pos) = Sig_Ed25519_Wire then
                        Info.Supports_Ed25519 := True;
                     end if;
                     S_Pos := S_Pos + 2;
                  end loop;
               end;

            elsif E_Type = Ext_Key_Share then
               if E_Len < 2 then
                  return;
               end if;
               declare
                  KS_Len : constant N32 := N32 (Read_U16 (Msg, E_Pos));
                  KS_Pos : N32 := E_Pos + 2;
               begin
                  if 2 + KS_Len /= E_Len then
                     return;
                  end if;
                  while KS_Pos < E_Pos + E_Len loop
                     pragma Loop_Invariant (KS_Pos <= E_Pos + E_Len);
                     pragma Loop_Invariant
                       ((if Info.Has_X25519_Share then
                            Info.X25519_Share_First <= Msg'Last
                            and then Msg'Last - Info.X25519_Share_First >= 31)
                        and then (if Info.Has_PQ_Share then
                                     Info.PQ_Share_First <= Msg'Last
                                     and then Msg'Last - Info.PQ_Share_First >= 1215));
                     if not Has_Bytes (E_Pos + E_Len, KS_Pos, 4) then
                        return;
                     end if;
                     declare
                        Grp : constant Unsigned_16 := Read_U16 (Msg, KS_Pos);
                        K_L : constant N32 := N32 (Read_U16 (Msg, KS_Pos + 2));
                     begin
                        if not Has_Bytes (E_Pos + E_Len, KS_Pos + 4, K_L) then
                           return;
                        end if;
                        if Grp = Group_X25519_Wire and then K_L = 32 then
                           Info.Has_X25519_Share := True;
                           Info.X25519_Share_First := KS_Pos + 4;
                        elsif Grp = Group_X25519MLKEM768_Wire and then K_L = 1216 then
                           Info.Has_PQ_Share := True;
                           Info.PQ_Share_First := KS_Pos + 4;
                        end if;
                        KS_Pos := KS_Pos + 4 + K_L;
                     end;
                  end loop;
               end;

            elsif E_Type = Ext_Record_Size_Limit then
               if E_Len /= 2 then
                  return;
               end if;
               Info.Record_Size_Limit := Read_U16 (Msg, E_Pos);
               if Info.Record_Size_Limit < 64 then
                  Alert := Alert_Illegal_Parameter;
                  return;
               end if;
               Info.Has_Record_Size_Limit := True;

            elsif E_Type = Ext_Server_Name then
               if E_Len >= 5 then
                  declare
                     L_Len : constant N32 := N32 (Read_U16 (Msg, E_Pos));
                     N_Type : constant Byte := Msg (E_Pos + 2);
                     N_Len : constant N32 := N32 (Read_U16 (Msg, E_Pos + 3));
                  begin
                     if 2 + L_Len = E_Len and then N_Type = 0 and then 3 + N_Len <= L_Len then
                        Info.Has_SNI := True;
                        Info.SNI_First := E_Pos + 5;
                        Info.SNI_Len := N_Len;
                     end if;
                  end;
               end if;

            elsif E_Type = Ext_ALPN then
               if E_Len >= 2 then
                  declare
                     L_Len : constant N32 := N32 (Read_U16 (Msg, E_Pos));
                  begin
                     if 2 + L_Len = E_Len and then L_Len >= 2 then
                        Info.Has_ALPN := True;
                        Info.ALPN_List_First := E_Pos + 2;
                        Info.ALPN_List_Len := L_Len;
                     end if;
                  end;
               end if;
            end if;

            Pos := E_Pos + E_Len;
         end;
      end loop;

      Info.Valid := True;
      Alert := Alert_None;
   end Parse_Client_Hello;

   ----------------------------------------------------------------------------
   --  ServerHello & HelloRetryRequest
   ----------------------------------------------------------------------------

   procedure Build_Server_Hello
     (Out_Buf        : out Handshake_Buffer;
      Out_Len        : out N32;
      Is_HRR         : Boolean;
      Random         : Bytes_32;
      Session_ID     : Bytes_32;
      Session_ID_Len : N32;
      Suite          : Cipher_Suite;
      Group          : KEX_Group;
      Key_Share      : Byte_Seq;
      OK             : out Boolean)
   is
      Pos         : N32 := 0;
      Ext_Len_Pos : N32 := 0;
      Ext_Start   : N32 := 0;
      Good        : Boolean := True;
      Suite_Wire  : constant Unsigned_16 :=
        (if Suite = Suite_AES_128_GCM_SHA256 then Suite_AES_128_GCM_Wire
         else Suite_ChaCha20_Poly1305_Wire);
      Group_Wire  : constant Unsigned_16 :=
        (if Group = Group_X25519MLKEM768 then Group_X25519MLKEM768_Wire
         else Group_X25519_Wire);
   begin
      Out_Buf := (others => 0);
      Out_Len := 0;

      Append_Byte (Out_Buf, Pos, HS_Server_Hello, Good);
      Pos := 4;

      --  legacy_version = 0x0303
      Append_U16 (Out_Buf, Pos, TLS_12_Version_Wire, Good);
      if Is_HRR then
         Append_Slice (Out_Buf, Pos, HRR_Magic_Random, Good);
      else
         Append_Slice (Out_Buf, Pos, Random, Good);
      end if;

      --  legacy_session_id_echo
      Append_Byte (Out_Buf, Pos, Byte (Session_ID_Len), Good);
      if Session_ID_Len > 0 and then Session_ID_Len <= 32 then
         Append_Slice (Out_Buf, Pos, Session_ID (0 .. Session_ID_Len - 1), Good);
      end if;

      --  cipher_suite & legacy_compression_method
      Append_U16 (Out_Buf, Pos, Suite_Wire, Good);
      Append_Byte (Out_Buf, Pos, 0, Good);

      --  extensions
      Ext_Len_Pos := Pos;
      Append_U16 (Out_Buf, Pos, 0, Good);
      Ext_Start := Pos;

      --  supported_versions = 0x0304
      Append_U16 (Out_Buf, Pos, Ext_Supported_Versions, Good);
      Append_U16 (Out_Buf, Pos, 2, Good);
      Append_U16 (Out_Buf, Pos, TLS_13_Version_Wire, Good);

      --  key_share
      Append_U16 (Out_Buf, Pos, Ext_Key_Share, Good);
      if Is_HRR then
         Append_U16 (Out_Buf, Pos, 2, Good);
         Append_U16 (Out_Buf, Pos, Group_Wire, Good);
      else
         Append_U16 (Out_Buf, Pos, Unsigned_16 (4 + Key_Share'Length), Good);
         Append_U16 (Out_Buf, Pos, Group_Wire, Good);
         Append_U16 (Out_Buf, Pos, Unsigned_16 (Key_Share'Length), Good);
         Append_Slice (Out_Buf, Pos, Key_Share, Good);
      end if;

      if Good
         and then Ext_Len_Pos <= Out_Buf'Last - 1
         and then Pos >= Ext_Start
         and then Pos >= 4
         and then Pos <= Out_Buf'Last + 1
         and then Pos - Ext_Start <= 65535
         and then Pos - 4 <= 16#FF_FFFF#
      then
         Write_U16 (Out_Buf, Ext_Len_Pos, Unsigned_16 (Pos - Ext_Start));
         Write_U24 (Out_Buf, 1, Pos - 4);
         Out_Len := Pos;
         OK := True;
      else
         Out_Len := 0;
         OK := False;
      end if;
   end Build_Server_Hello;

   procedure Parse_Server_Hello
     (Msg   : Byte_Seq;
      Info  : out Server_Hello_Info;
      Alert : out Alert_Code)
   is
      Msg_Len  : constant N32 := N32 (Msg'Length);
      Pos      : N32 := 4;
      Body_Len : N32;
      Ver      : Unsigned_16;
      SID_Len  : N32;
      CS_Wire  : Unsigned_16;
      Ext_Len  : N32;
      Ext_End  : N32;
   begin
      Info := (others => <>);
      Alert := Alert_Decode_Error;

      if Msg (0) /= HS_Server_Hello then
         Alert := Alert_Unexpected_Message;
         return;
      end if;
      Body_Len := Read_U24 (Msg, 1);
      if Body_Len /= Msg_Len - 4 or else Msg_Len < 4 + 2 + 32 + 1 then
         return;
      end if;

      Ver := Read_U16 (Msg, Pos);
      if Ver /= TLS_12_Version_Wire then
         Alert := Alert_Protocol_Version;
         return;
      end if;
      Pos := Pos + 2;

      for I in Bytes_32'Range loop
         Info.Random (I) := Msg (Pos + I);
      end loop;
      Info.Is_HRR := Crypto.CT_Equal (Info.Random, HRR_Magic_Random);
      Pos := Pos + 32;

      SID_Len := N32 (Msg (Pos));
      Pos := Pos + 1;
      if SID_Len > 32 or else not Has_Bytes (Msg_Len, Pos, SID_Len + 3 + 2) then
         return;
      end if;
      Info.Session_ID_Len := SID_Len;
      if SID_Len > 0 then
         for I in 0 .. SID_Len - 1 loop
            Info.Session_ID (I) := Msg (Pos + I);
         end loop;
         Pos := Pos + SID_Len;
      end if;

      CS_Wire := Read_U16 (Msg, Pos);
      Pos := Pos + 2;
      if CS_Wire = Suite_AES_128_GCM_Wire then
         Info.Suite := Suite_AES_128_GCM_SHA256;
      elsif CS_Wire = Suite_ChaCha20_Poly1305_Wire then
         Info.Suite := Suite_ChaCha20_Poly1305_SHA256;
      else
         Alert := Alert_Illegal_Parameter;
         return;
      end if;

      if Msg (Pos) /= 0 then
         Alert := Alert_Illegal_Parameter;
         return;
      end if;
      Pos := Pos + 1;

      Ext_Len := N32 (Read_U16 (Msg, Pos));
      Pos := Pos + 2;
      if not Has_Bytes (Msg_Len, Pos, Ext_Len) or else Pos + Ext_Len /= Msg_Len then
         return;
      end if;
      Ext_End := Pos + Ext_Len;

      while Pos < Ext_End loop
         pragma Loop_Invariant (Pos <= Ext_End and then Ext_End <= Msg_Len);
         pragma Loop_Invariant
           (Info.Key_Share_Len <= 1120
            and then (if not Info.Is_HRR and then Info.Key_Share_Len > 0 then
                         Info.Key_Share_First <= Msg'Last
                         and then Info.Key_Share_Len - 1 <= Msg'Last - Info.Key_Share_First)
            and then (if Info.Has_Cookie and then Info.Cookie_Len > 0 then
                         Info.Cookie_First <= Msg'Last
                         and then Info.Cookie_Len - 1 <= Msg'Last - Info.Cookie_First
                         and then Info.Cookie_Len <= 256));
         if not Has_Bytes (Ext_End, Pos, 4) then
            return;
         end if;
         declare
            E_Type : constant Unsigned_16 := Read_U16 (Msg, Pos);
            E_Len  : constant N32 := N32 (Read_U16 (Msg, Pos + 2));
            E_Pos  : constant N32 := Pos + 4;
         begin
            if not Has_Bytes (Ext_End, E_Pos, E_Len) then
               return;
            end if;

            if E_Type = Ext_Supported_Versions then
               if E_Len /= 2 then
                  return;
               end if;
               if Read_U16 (Msg, E_Pos) = TLS_13_Version_Wire then
                  Info.Supports_TLS13 := True;
               else
                  Alert := Alert_Protocol_Version;
                  return;
               end if;

            elsif E_Type = Ext_Key_Share then
               if Info.Is_HRR then
                  if E_Len /= 2 then
                     return;
                  end if;
                  declare
                     G : constant Unsigned_16 := Read_U16 (Msg, E_Pos);
                  begin
                     if G = Group_X25519_Wire then
                        Info.Selected_Group := Group_X25519;
                     elsif G = Group_X25519MLKEM768_Wire then
                        Info.Selected_Group := Group_X25519MLKEM768;
                     else
                        Alert := Alert_Illegal_Parameter;
                        return;
                     end if;
                  end;
               else
                  if E_Len < 4 then
                     return;
                  end if;
                  declare
                     G   : constant Unsigned_16 := Read_U16 (Msg, E_Pos);
                     K_L : constant N32 := N32 (Read_U16 (Msg, E_Pos + 2));
                  begin
                     if 4 + K_L /= E_Len then
                        return;
                     end if;
                     if G = Group_X25519_Wire and then K_L = 32 then
                        Info.Selected_Group := Group_X25519;
                     elsif G = Group_X25519MLKEM768_Wire and then K_L = 1120 then
                        Info.Selected_Group := Group_X25519MLKEM768;
                     else
                        Alert := Alert_Illegal_Parameter;
                        return;
                     end if;
                     Info.Key_Share_First := E_Pos + 4;
                     Info.Key_Share_Len   := K_L;
                  end;
               end if;

            elsif E_Type = Ext_Cookie then
               if not Info.Is_HRR or else E_Len < 2 then
                  Alert := Alert_Illegal_Parameter;
                  return;
               end if;
               declare
                  C_Len : constant N32 := N32 (Read_U16 (Msg, E_Pos));
               begin
                  if 2 + C_Len /= E_Len or else C_Len > 256 then
                     return;
                  end if;
                  Info.Has_Cookie := True;
                  Info.Cookie_First := E_Pos + 2;
                  Info.Cookie_Len := C_Len;
               end;

            else
               Alert := Alert_Unsupported_Extension;
               return;
            end if;

            Pos := E_Pos + E_Len;
         end;
      end loop;

      if not Info.Supports_TLS13 or else Info.Selected_Group = Group_None then
         Alert := Alert_Missing_Extension;
         return;
      end if;

      Info.Valid := True;
      Alert := Alert_None;
   end Parse_Server_Hello;

   ----------------------------------------------------------------------------
   --  EncryptedExtensions
   ----------------------------------------------------------------------------

   procedure Build_Encrypted_Extensions
     (Out_Buf           : out Handshake_Buffer;
      Out_Len           : out N32;
      Record_Size_Limit : Unsigned_16;
      ALPN              : ALPN_Type;
      OK                : out Boolean)
   is
      Pos         : N32 := 0;
      Ext_Len_Pos : N32 := 0;
      Ext_Start   : N32 := 0;
      Good        : Boolean := True;
   begin
      Out_Buf := (others => 0);
      Out_Len := 0;
      Append_Byte (Out_Buf, Pos, HS_Encrypted_Ext, Good);
      Pos := 4;

      Ext_Len_Pos := Pos;
      Append_U16 (Out_Buf, Pos, 0, Good);
      Ext_Start := Pos;

      if Record_Size_Limit >= 64 then
         Append_U16 (Out_Buf, Pos, Ext_Record_Size_Limit, Good);
         Append_U16 (Out_Buf, Pos, 2, Good);
         Append_U16 (Out_Buf, Pos, Record_Size_Limit, Good);
      end if;

      if ALPN.Len > 0 and then ALPN.Len <= Max_ALPN_Len then
         declare
            List_Len : constant Unsigned_16 := Unsigned_16 (1 + ALPN.Len);
         begin
            Append_U16 (Out_Buf, Pos, Ext_ALPN, Good);
            Append_U16 (Out_Buf, Pos, List_Len + 2, Good);
            Append_U16 (Out_Buf, Pos, List_Len, Good);
            Append_Byte (Out_Buf, Pos, Byte (ALPN.Len), Good);
            Append_Slice (Out_Buf, Pos, ALPN.Data (0 .. ALPN.Len - 1), Good);
         end;
      end if;

      if Good
         and then Ext_Len_Pos <= Out_Buf'Last - 1
         and then Pos >= Ext_Start
         and then Pos >= 4
         and then Pos <= Out_Buf'Last + 1
         and then Pos - Ext_Start <= 65535
         and then Pos - 4 <= 16#FF_FFFF#
      then
         Write_U16 (Out_Buf, Ext_Len_Pos, Unsigned_16 (Pos - Ext_Start));
         Write_U24 (Out_Buf, 1, Pos - 4);
         Out_Len := Pos;
         OK := True;
      else
         OK := False;
      end if;
   end Build_Encrypted_Extensions;

   procedure Parse_Encrypted_Extensions
     (Msg   : Byte_Seq;
      Info  : out Encrypted_Ext_Info;
      Alert : out Alert_Code)
   is
      Msg_Len  : constant N32 := N32 (Msg'Length);
      Pos      : N32 := 4;
      Body_Len : N32;
      Ext_Len  : N32;
      Ext_End  : N32;
   begin
      Info := (others => <>);
      Alert := Alert_Decode_Error;

      if Msg (0) /= HS_Encrypted_Ext then
         Alert := Alert_Unexpected_Message;
         return;
      end if;
      Body_Len := Read_U24 (Msg, 1);
      if Body_Len /= Msg_Len - 4 or else Msg_Len < 6 then
         return;
      end if;

      Ext_Len := N32 (Read_U16 (Msg, Pos));
      Pos := Pos + 2;
      if Pos + Ext_Len /= Msg_Len then
         return;
      end if;
      Ext_End := Pos + Ext_Len;

      while Pos < Ext_End loop
         pragma Loop_Invariant (Pos <= Ext_End and then Ext_End <= Msg_Len);
         pragma Loop_Invariant
           ((if Info.Has_Record_Size_Limit then
                Info.Record_Size_Limit >= 64)
            and then (if Info.Has_ALPN and then Info.ALPN_Len > 0 then
                         Info.ALPN_First <= Msg'Last
                         and then Info.ALPN_Len - 1 <= Msg'Last - Info.ALPN_First));
         if not Has_Bytes (Ext_End, Pos, 4) then
            return;
         end if;
         declare
            E_Type : constant Unsigned_16 := Read_U16 (Msg, Pos);
            E_Len  : constant N32 := N32 (Read_U16 (Msg, Pos + 2));
            E_Pos  : constant N32 := Pos + 4;
         begin
            if not Has_Bytes (Ext_End, E_Pos, E_Len) then
               return;
            end if;

            if E_Type = Ext_Record_Size_Limit then
               if E_Len /= 2 then
                  return;
               end if;
               Info.Record_Size_Limit := Read_U16 (Msg, E_Pos);
               if Info.Record_Size_Limit < 64 then
                  Alert := Alert_Illegal_Parameter;
                  return;
               end if;
               Info.Has_Record_Size_Limit := True;

            elsif E_Type = Ext_ALPN then
               if E_Len < 4 then
                  return;
               end if;
               declare
                  List_Len : constant N32 := N32 (Read_U16 (Msg, E_Pos));
                  P_Len    : constant N32 := N32 (Msg (E_Pos + 2));
               begin
                  if 2 + List_Len /= E_Len or else 1 + P_Len /= List_Len or else P_Len = 0 then
                     return;
                  end if;
                  Info.Has_ALPN := True;
                  Info.ALPN_First := E_Pos + 3;
                  Info.ALPN_Len := P_Len;
               end;

            elsif E_Type = Ext_Server_Name then
               if E_Len /= 0 then
                  return;
               end if;

            elsif E_Type = Ext_Supported_Groups then
               --  RFC 8446 Section 4.2.7: server may send supported_groups in EE; ignore safely
               null;

            else
               Alert := Alert_Unsupported_Extension;
               return;
            end if;

            Pos := E_Pos + E_Len;
         end;
      end loop;

      Info.Valid := True;
      Alert := Alert_None;
   end Parse_Encrypted_Extensions;

   ----------------------------------------------------------------------------
   --  CertificateRequest
   ----------------------------------------------------------------------------

   procedure Build_Certificate_Request
     (Out_Buf : out Handshake_Buffer;
      Out_Len : out N32;
      OK      : out Boolean)
   is
      Pos  : N32 := 0;
      Good : Boolean := True;
   begin
      Out_Buf := (others => 0);
      Out_Len := 0;
      Append_Byte (Out_Buf, Pos, HS_Certificate_Request, Good);
      Pos := 4;
      --  certificate_request_context (0 bytes)
      Append_Byte (Out_Buf, Pos, 0, Good);
      --  extensions length = 8 (signature_algorithms with Ed25519)
      Append_U16 (Out_Buf, Pos, 8, Good);
      Append_U16 (Out_Buf, Pos, Ext_Signature_Algorithms, Good);
      Append_U16 (Out_Buf, Pos, 4, Good);
      Append_U16 (Out_Buf, Pos, 2, Good);
      Append_U16 (Out_Buf, Pos, Sig_Ed25519_Wire, Good);
      if Good and then Pos >= 4 and then Pos <= Out_Buf'Last + 1 and then Pos - 4 <= 16#FF_FFFF# then
         Write_U24 (Out_Buf, 1, Pos - 4);
         Out_Len := Pos;
         OK := True;
      else
         OK := False;
      end if;
   end Build_Certificate_Request;

   procedure Parse_Certificate_Request
     (Msg   : Byte_Seq;
      Info  : out Cert_Request_Info;
      Alert : out Alert_Code)
   is
      Msg_Len  : constant N32 := N32 (Msg'Length);
      Pos      : N32 := 4;
      Body_Len : N32;
      Ctx_Len  : N32;
      Ext_Len  : N32;
      Ext_End  : N32;
   begin
      Info := (others => <>);
      Alert := Alert_Decode_Error;

      if Msg (0) /= HS_Certificate_Request then
         Alert := Alert_Unexpected_Message;
         return;
      end if;
      Body_Len := Read_U24 (Msg, 1);
      if Body_Len /= Msg_Len - 4 or else Msg_Len < 7 then
         return;
      end if;

      Ctx_Len := N32 (Msg (Pos));
      Pos := Pos + 1;
      if not Has_Bytes (Msg_Len, Pos, Ctx_Len + 2) then
         return;
      end if;
      Info.Context_First := Pos;
      Info.Context_Len := Ctx_Len;
      Pos := Pos + Ctx_Len;

      Ext_Len := N32 (Read_U16 (Msg, Pos));
      Pos := Pos + 2;
      if Pos + Ext_Len /= Msg_Len then
         return;
      end if;
      Ext_End := Pos + Ext_Len;

      while Pos < Ext_End loop
         pragma Loop_Invariant (Pos <= Ext_End and then Ext_End <= Msg_Len);
         if not Has_Bytes (Ext_End, Pos, 4) then
            return;
         end if;
         declare
            E_Type : constant Unsigned_16 := Read_U16 (Msg, Pos);
            E_Len  : constant N32 := N32 (Read_U16 (Msg, Pos + 2));
            E_Pos  : constant N32 := Pos + 4;
         begin
            if not Has_Bytes (Ext_End, E_Pos, E_Len) then
               return;
            end if;
            if E_Type = Ext_Signature_Algorithms then
               if E_Len < 2 then
                  return;
               end if;
               declare
                  S_Len : constant N32 := N32 (Read_U16 (Msg, E_Pos));
                  S_Pos : N32 := E_Pos + 2;
               begin
                  if S_Len mod 2 /= 0 or else 2 + S_Len /= E_Len then
                     return;
                  end if;
                  while S_Pos < E_Pos + E_Len loop
                     pragma Loop_Invariant (S_Pos >= E_Pos + 2 and then S_Pos <= E_Pos + E_Len);
                     if not Has_Bytes (E_Pos + E_Len, S_Pos, 2) then
                        return;
                     end if;
                     if Read_U16 (Msg, S_Pos) = Sig_Ed25519_Wire then
                        Info.Supports_Ed25519 := True;
                     end if;
                     S_Pos := S_Pos + 2;
                  end loop;
               end;
            end if;
            Pos := E_Pos + E_Len;
         end;
      end loop;

      Info.Valid := True;
      Alert := Alert_None;
   end Parse_Certificate_Request;

   ----------------------------------------------------------------------------
   --  Certificate
   ----------------------------------------------------------------------------

   procedure Build_Certificate
     (Out_Buf     : out Handshake_Buffer;
      Out_Len     : out N32;
      Context     : Byte_Seq;
      Chain       : Cert_Chain_Array;
      Chain_Count : Natural;
      OK          : out Boolean)
   is
      Pos          : N32 := 0;
      List_Len_Pos : N32 := 0;
      List_Start   : N32 := 0;
      Good         : Boolean := True;
   begin
      Out_Buf := (others => 0);
      Out_Len := 0;

      Append_Byte (Out_Buf, Pos, HS_Certificate, Good);
      Pos := 4;

      Append_Byte (Out_Buf, Pos, Byte (Context'Length), Good);
      if Context'Length > 0 then
         Append_Slice (Out_Buf, Pos, Context, Good);
      end if;

      List_Len_Pos := Pos;
      if not Good or else Pos > Out_Buf'Last or else Out_Buf'Last - Pos < 2 then
         OK := False;
         return;
      end if;
      Pos := Pos + 3;
      List_Start := Pos;

      for I in 1 .. Chain_Count loop
         pragma Loop_Invariant
           (not Good or else (Pos >= List_Start and then Pos <= Out_Buf'Last + 1));
         declare
            C_Len : constant N32 := Chain (I).Len;
         begin
            if C_Len = 0 then
               OK := False;
               return;
            end if;
            if not Good or else Pos > Out_Buf'Last or else Out_Buf'Last - Pos < 2 then
               OK := False;
               return;
            end if;
            Write_U24 (Out_Buf, Pos, C_Len);
            Pos := Pos + 3;
            Append_Slice (Out_Buf, Pos, Chain (I).Data (0 .. C_Len - 1), Good);
            Append_U16 (Out_Buf, Pos, 0, Good);  --  extensions length = 0
         end;
      end loop;

      if Good
         and then List_Len_Pos <= Out_Buf'Last - 2
         and then Pos >= List_Start
         and then Pos >= 4
         and then Pos <= Out_Buf'Last + 1
         and then Pos - List_Start <= 16#FF_FFFF#
         and then Pos - 4 <= 16#FF_FFFF#
      then
         Write_U24 (Out_Buf, List_Len_Pos, Pos - List_Start);
         Write_U24 (Out_Buf, 1, Pos - 4);
         Out_Len := Pos;
         OK := True;
      else
         Out_Len := 0;
         OK := False;
      end if;
   end Build_Certificate;

   procedure Parse_Certificate
     (Msg   : Byte_Seq;
      Info  : out Certificate_Info;
      Alert : out Alert_Code)
   is
      Msg_Len  : constant N32 := N32 (Msg'Length);
      Pos      : N32 := 4;
      Body_Len : N32;
      Ctx_Len  : N32;
      List_Len : N32;
      List_End : N32;
   begin
      Info := (others => <>);
      Alert := Alert_Decode_Error;

      if Msg (0) /= HS_Certificate then
         Alert := Alert_Unexpected_Message;
         return;
      end if;
      Body_Len := Read_U24 (Msg, 1);
      if Body_Len /= Msg_Len - 4 or else Msg_Len < 8 then
         return;
      end if;

      Ctx_Len := N32 (Msg (Pos));
      Pos := Pos + 1;
      if not Has_Bytes (Msg_Len, Pos, Ctx_Len + 3) then
         return;
      end if;
      Info.Context_First := Pos;
      Info.Context_Len := Ctx_Len;
      Pos := Pos + Ctx_Len;

      List_Len := Read_U24 (Msg, Pos);
      Pos := Pos + 3;
      if not Has_Bytes (Msg_Len, Pos, List_Len) or else Pos + List_Len /= Msg_Len then
         return;
      end if;
      List_End := Pos + List_Len;

      while Pos < List_End loop
         pragma Loop_Invariant (Pos <= List_End and then List_End <= Msg_Len);
         pragma Loop_Invariant
           (for all I in 1 .. Info.Cert_Count =>
              Info.Certs (I).Present
              and then Info.Certs (I).First <= Info.Certs (I).Last
              and then Info.Certs (I).Last < List_End);
         if not Has_Bytes (List_End, Pos, 3) then
            return;
         end if;
         declare
            C_Len : constant N32 := Read_U24 (Msg, Pos);
         begin
            Pos := Pos + 3;
            if C_Len = 0 or else not Has_Bytes (List_End, Pos, C_Len + 2) then
               return;
            end if;
            if Info.Cert_Count < Profile.Max_Chain_Depth then
               Info.Cert_Count := Info.Cert_Count + 1;
               Info.Certs (Info.Cert_Count) :=
                 (First => Pos, Last => Pos + C_Len - 1, Present => True);
            end if;
            Pos := Pos + C_Len;

            declare
               Ext_Len : constant N32 := N32 (Read_U16 (Msg, Pos));
            begin
               Pos := Pos + 2;
               if not Has_Bytes (List_End, Pos, Ext_Len) then
                  return;
               end if;
               Pos := Pos + Ext_Len;
            end;
         end;
      end loop;

      Info.Valid := True;
      Alert := Alert_None;
   end Parse_Certificate;

   ----------------------------------------------------------------------------
   --  CertificateVerify & Finished
   ----------------------------------------------------------------------------

   procedure Build_Certificate_Verify_Input
     (Is_Server       : Boolean;
      Transcript_Hash : Bytes_32;
      TBS_Buf         : out Byte_Seq)
   is
      Server_Ctx : constant String := "TLS 1.3, server CertificateVerify";
      Client_Ctx : constant String := "TLS 1.3, client CertificateVerify";
   begin
      TBS_Buf := (others => 0);
      for I in N32 range 0 .. 63 loop
         TBS_Buf (I) := 16#20#;
      end loop;
      if Is_Server then
         for I in Server_Ctx'Range loop
            TBS_Buf (64 + N32 (I - Server_Ctx'First)) := Byte (Character'Pos (Server_Ctx (I)));
         end loop;
      else
         for I in Client_Ctx'Range loop
            TBS_Buf (64 + N32 (I - Client_Ctx'First)) := Byte (Character'Pos (Client_Ctx (I)));
         end loop;
      end if;
      --  97 = 0x00 separator
      TBS_Buf (97) := 0;
      for I in Bytes_32'Range loop
         TBS_Buf (98 + I) := Transcript_Hash (I);
      end loop;
   end Build_Certificate_Verify_Input;

   procedure Build_Certificate_Verify
     (Out_Buf   : out Handshake_Buffer;
      Out_Len   : out N32;
      Signature : Bytes_64)
   is
   begin
      Out_Buf := (others => 0);
      Out_Buf (0) := HS_Certificate_Verify;
      Write_U24 (Out_Buf, 1, 68);
      Write_U16 (Out_Buf, 4, Sig_Ed25519_Wire);
      Write_U16 (Out_Buf, 6, 64);
      for I in Bytes_64'Range loop
         Out_Buf (8 + I) := Signature (I);
      end loop;
      Out_Len := 72;
   end Build_Certificate_Verify;

   procedure Parse_Certificate_Verify
     (Msg       : Byte_Seq;
      Scheme    : out Signature_Scheme;
      Signature : out Bytes_64;
      Alert     : out Alert_Code)
   is
      Msg_Len  : constant N32 := N32 (Msg'Length);
      Body_Len : N32;
      S_Wire   : Unsigned_16;
      Sig_Len  : N32;
   begin
      Scheme := Sig_None;
      Signature := (others => 0);
      Alert := Alert_Decode_Error;

      if Msg (0) /= HS_Certificate_Verify then
         Alert := Alert_Unexpected_Message;
         return;
      end if;
      Body_Len := Read_U24 (Msg, 1);
      if Body_Len /= Msg_Len - 4 or else Msg_Len < 8 then
         return;
      end if;
      S_Wire := Read_U16 (Msg, 4);
      Sig_Len := N32 (Read_U16 (Msg, 6));
      if 4 + Sig_Len /= Body_Len then
         return;
      end if;
      if S_Wire /= Sig_Ed25519_Wire or else Sig_Len /= 64 then
         Alert := Alert_Illegal_Parameter;
         return;
      end if;
      Scheme := Sig_Ed25519;
      for I in Bytes_64'Range loop
         Signature (I) := Msg (8 + I);
      end loop;
      Alert := Alert_None;
   end Parse_Certificate_Verify;

   procedure Build_Finished
     (Out_Buf     : out Handshake_Buffer;
      Out_Len     : out N32;
      Verify_Data : Bytes_32)
   is
   begin
      Out_Buf := (others => 0);
      Out_Buf (0) := HS_Finished;
      Write_U24 (Out_Buf, 1, 32);
      for I in Bytes_32'Range loop
         Out_Buf (4 + I) := Verify_Data (I);
      end loop;
      Out_Len := 36;
   end Build_Finished;

   procedure Parse_Finished
     (Msg         : Byte_Seq;
      Verify_Data : out Bytes_32;
      Alert       : out Alert_Code)
   is
      Msg_Len  : constant N32 := N32 (Msg'Length);
      Body_Len : N32;
   begin
      Verify_Data := (others => 0);
      Alert := Alert_Decode_Error;

      if Msg (0) /= HS_Finished then
         Alert := Alert_Unexpected_Message;
         return;
      end if;
      Body_Len := Read_U24 (Msg, 1);
      if Body_Len /= 32 or else Msg_Len /= 36 then
         return;
      end if;
      for I in Bytes_32'Range loop
         Verify_Data (I) := Msg (4 + I);
      end loop;
      Alert := Alert_None;
   end Parse_Finished;

end SPARKTLS.Wire;
