with SPARKTLS.Crypto;

package body SPARKTLS.X509 with
   SPARK_Mode => On
is
   TAG_BOOLEAN     : constant Byte := 16#01#;
   TAG_INTEGER     : constant Byte := 16#02#;
   TAG_BITSTRING   : constant Byte := 16#03#;
   TAG_OCTETSTRING : constant Byte := 16#04#;
   TAG_NULL        : constant Byte := 16#05#;
   TAG_OID         : constant Byte := 16#06#;
   TAG_UTF8STRING  : constant Byte := 16#0C#;
   TAG_PRINTSTRING : constant Byte := 16#13#;
   TAG_IA5STRING   : constant Byte := 16#16#;
   TAG_UTCTIME     : constant Byte := 16#17#;
   TAG_GENTIME     : constant Byte := 16#18#;
   TAG_SEQUENCE    : constant Byte := 16#30#;
   TAG_SET         : constant Byte := 16#31#;
   TAG_CTX_0       : constant Byte := 16#A0#;
   TAG_CTX_3       : constant Byte := 16#A3#;

   --  id-Ed25519: 1.3.101.112
   OID_Ed25519 : constant Byte_Seq (0 .. 2) := (16#2B#, 16#65#, 16#70#);
   --  commonName: 2.5.4.3
   OID_CommonName : constant Byte_Seq (0 .. 2) := (16#55#, 16#04#, 16#03#);
   --  keyUsage: 2.5.29.15
   OID_KeyUsage : constant Byte_Seq (0 .. 2) := (16#55#, 16#1D#, 16#0F#);
   --  subjectAltName: 2.5.29.17
   OID_SAN : constant Byte_Seq (0 .. 2) := (16#55#, 16#1D#, 16#11#);
   --  basicConstraints: 2.5.29.19
   OID_BasicConstraints : constant Byte_Seq (0 .. 2) := (16#55#, 16#1D#, 16#13#);

   function Can_Read (Buf : Byte_Seq; Pos, Need : N32) return Boolean is
     (Pos >= Buf'First
      and then Pos <= Buf'Last
      and then (if Need > 0 then Need - 1 <= Buf'Last - Pos));

   procedure Read_TLV
     (DER      : Byte_Seq;
      Pos      : in out N32;
      Limit    : N32;
      Tag      : out Byte;
      Val_Pos  : out N32;
      Val_Len  : out N32;
      OK       : in out Boolean)
   with Global => null,
        Pre    => Limit <= DER'Last and then DER'Last < N32'Last and then Limit < N32'Last,
        Post   => (if OK then
                      Pos'Old >= DER'First
                      and then Pos'Old <= Limit
                      and then Val_Pos > Pos'Old
                      and then (if Val_Len = 0 then
                                   Val_Pos - 1 <= Limit
                                   and then Pos = Val_Pos
                                else
                                   Val_Pos <= Limit
                                   and then Val_Len - 1 <= Limit - Val_Pos
                                   and then Pos = Val_Pos + Val_Len
                                   and then Can_Read (DER, Val_Pos, Val_Len)))
   is
      L_Byte : Byte;
      Len    : N32 := 0;
   begin
      Tag     := 0;
      Val_Pos := 0;
      Val_Len := 0;

      if not OK or else Pos > Limit or else Pos < DER'First then
         OK := False;
         return;
      end if;

      Tag := DER (Pos);
      Pos := Pos + 1;
      if Pos > Limit then
         OK := False;
         return;
      end if;

      L_Byte := DER (Pos);
      Pos := Pos + 1;

      if L_Byte < 16#80# then
         Len := N32 (L_Byte);
      elsif L_Byte = 16#81# then
         if Pos > Limit then
            OK := False;
            return;
         end if;
         Len := N32 (DER (Pos));
         Pos := Pos + 1;
         if Len < 128 then
            OK := False;  --  Non-minimal DER length
            return;
         end if;
      elsif L_Byte = 16#82# then
         if Pos > Limit or else Limit - Pos < 1 then
            OK := False;
            return;
         end if;
         Len := N32 (DER (Pos)) * 256 + N32 (DER (Pos + 1));
         Pos := Pos + 2;
         if Len < 256 then
            OK := False;  --  Non-minimal DER length
            return;
         end if;
      else
         OK := False;  --  Indefinite or > 65535 length rejected
         return;
      end if;

      if Pos > Limit + 1 or else Len > (Limit + 1) - Pos then
         OK := False;
         return;
      end if;

      Val_Pos := Pos;
      Val_Len := Len;
      Pos := Pos + Len;
   end Read_TLV;

   function Bytes_Equal
     (A : Byte_Seq; A_Pos, A_Len : N32;
      B : Byte_Seq; B_Pos, B_Len : N32) return Boolean
   with Global => null,
        Pre    => (if A_Len > 0 then Can_Read (A, A_Pos, A_Len))
                  and then (if B_Len > 0 then Can_Read (B, B_Pos, B_Len))
   is
   begin
      if A_Len /= B_Len then
         return False;
      end if;
      if A_Len = 0 then
         return True;
      end if;
      for I in 0 .. A_Len - 1 loop
         if A (A_Pos + I) /= B (B_Pos + I) then
            return False;
         end if;
      end loop;
      return True;
   end Bytes_Equal;

   procedure Parse_Alg_Ed25519
     (DER        : Byte_Seq;
      Pos        : in out N32;
      Limit      : N32;
      Is_Ed25519 : out Boolean;
      OK         : in out Boolean)
   with Global => null,
        Pre    => Limit <= DER'Last and then DER'Last < N32'Last,
        Post   => (if OK then Pos >= Pos'Old)
   is
      Tag, O_Tag : Byte;
      V_Pos, V_Len, O_Pos, O_Len : N32;
      Cur : N32;
   begin
      Is_Ed25519 := False;
      Read_TLV (DER, Pos, Limit, Tag, V_Pos, V_Len, OK);
      if not OK or else Tag /= TAG_SEQUENCE or else V_Len = 0 then
         OK := False;
         return;
      end if;

      Cur := V_Pos;
      Read_TLV (DER, Cur, V_Pos + V_Len - 1, O_Tag, O_Pos, O_Len, OK);
      if not OK or else O_Tag /= TAG_OID then
         OK := False;
         return;
      end if;

      if Cur = V_Pos + V_Len
         and then Bytes_Equal (DER, O_Pos, O_Len, OID_Ed25519, 0, 3)
      then
         Is_Ed25519 := True;
      elsif Cur < V_Pos + V_Len then
         --  Skip optional NULL/parameters for non-Ed25519 algorithms cleanly
         null;
      end if;
   end Parse_Alg_Ed25519;

   procedure Parse_Digit2
     (DER : Byte_Seq;
      Pos : N32;
      Val : out Natural;
      OK  : in out Boolean)
   with Global => null,
        Pre    => Pos >= DER'First and then Pos < DER'Last,
        Post   => Val <= 99 and then (if OK then OK'Old)
   is
      B0 : constant Byte := DER (Pos);
      B1 : constant Byte := DER (Pos + 1);
   begin
      Val := 0;
      if B0 not in 16#30# .. 16#39# or else B1 not in 16#30# .. 16#39# then
         OK := False;
         return;
      end if;
      Val := Natural (B0 - 16#30#) * 10 + Natural (B1 - 16#30#);
   end Parse_Digit2;

   procedure Parse_Time_TLV
     (DER   : Byte_Seq;
      Pos   : in out N32;
      Limit : N32;
      DT    : out Date_Time;
      OK    : in out Boolean)
   with Global => null,
        Pre    => Limit <= DER'Last and then DER'Last < N32'Last,
        Post   => (if OK then Pos >= Pos'Old)
   is
      Tag    : Byte;
      V_Pos  : N32;
      V_Len  : N32;
      Y_Hi, Y_Lo, Mo, D, H, Mi, S : Natural;
   begin
      DT := (others => 0);
      Read_TLV (DER, Pos, Limit, Tag, V_Pos, V_Len, OK);
      if not OK then
         return;
      end if;

      if Tag = TAG_UTCTIME then
         if V_Len /= 13 or else DER (V_Pos + 12) /= Character'Pos ('Z') then
            OK := False;
            return;
         end if;
         Parse_Digit2 (DER, V_Pos, Y_Lo, OK);
         Parse_Digit2 (DER, V_Pos + 2, Mo, OK);
         Parse_Digit2 (DER, V_Pos + 4, D, OK);
         Parse_Digit2 (DER, V_Pos + 6, H, OK);
         Parse_Digit2 (DER, V_Pos + 8, Mi, OK);
         Parse_Digit2 (DER, V_Pos + 10, S, OK);
         if not OK then
            return;
         end if;
         DT.Year := (if Y_Lo >= 50 then 1900 + Y_Lo else 2000 + Y_Lo);
         DT.Month := Mo;
         DT.Day := D;
         DT.Hour := H;
         DT.Minute := Mi;
         DT.Second := S;
      elsif Tag = TAG_GENTIME then
         if V_Len /= 15 or else DER (V_Pos + 14) /= Character'Pos ('Z') then
            OK := False;
            return;
         end if;
         Parse_Digit2 (DER, V_Pos, Y_Hi, OK);
         Parse_Digit2 (DER, V_Pos + 2, Y_Lo, OK);
         Parse_Digit2 (DER, V_Pos + 4, Mo, OK);
         Parse_Digit2 (DER, V_Pos + 6, D, OK);
         Parse_Digit2 (DER, V_Pos + 8, H, OK);
         Parse_Digit2 (DER, V_Pos + 10, Mi, OK);
         Parse_Digit2 (DER, V_Pos + 12, S, OK);
         if not OK then
            return;
         end if;
         DT.Year := Y_Hi * 100 + Y_Lo;
         DT.Month := Mo;
         DT.Day := D;
         DT.Hour := H;
         DT.Minute := Mi;
         DT.Second := S;
      else
         OK := False;
         return;
      end if;

      if not Is_Valid_Date_Time (DT) then
         OK := False;
      end if;
   end Parse_Time_TLV;

   procedure Scan_Name_For_CN
     (DER      : Byte_Seq;
      Name_Pos : N32;
      Name_Len : N32;
      CN_First : out N32;
      CN_Len   : out N32;
      OK       : in out Boolean)
   with Global => null,
        Pre    => (Name_Len = 0
                   or else (Name_Pos >= DER'First
                            and then Can_Read (DER, Name_Pos, Name_Len)))
                  and then DER'Last < N32'Last,
        Post   => (if OK and then CN_Len > 0 then
                      CN_First >= DER'First and then Can_Read (DER, CN_First, CN_Len))
   is
      Cur, Limit : N32;
      Set_Tag, Seq_Tag, OID_Tag, Val_Tag : Byte;
      Set_Pos, Set_Len, Seq_Pos, Seq_Len, O_Pos, O_Len, V_Pos, V_Len : N32;
      Set_Cur, Seq_Cur : N32;
   begin
      CN_First := 0;
      CN_Len   := 0;
      if not OK or else Name_Len = 0 then
         return;
      end if;

      Cur := Name_Pos;
      Limit := Name_Pos + Name_Len - 1;
      while Cur <= Limit and then OK loop
         pragma Loop_Invariant
           (OK
            and then Cur >= Name_Pos
            and then Limit = Name_Pos + Name_Len - 1
            and then Limit <= DER'Last
            and then (if CN_Len > 0 then
                         CN_First >= DER'First and then Can_Read (DER, CN_First, CN_Len)));
         Read_TLV (DER, Cur, Limit, Set_Tag, Set_Pos, Set_Len, OK);
         if not OK or else Set_Tag /= TAG_SET or else Set_Len = 0 then
            OK := False;
            return;
         end if;
         Set_Cur := Set_Pos;
         while Set_Cur < Set_Pos + Set_Len and then OK loop
            pragma Loop_Invariant
              (OK
               and then Set_Cur >= Set_Pos
               and then Set_Pos >= DER'First
               and then Set_Pos + Set_Len - 1 <= Limit
               and then Limit <= DER'Last
               and then (if CN_Len > 0 then
                            CN_First >= DER'First and then Can_Read (DER, CN_First, CN_Len)));
            Read_TLV (DER, Set_Cur, Set_Pos + Set_Len - 1, Seq_Tag, Seq_Pos, Seq_Len, OK);
            if not OK or else Seq_Tag /= TAG_SEQUENCE or else Seq_Len = 0 then
               OK := False;
               return;
            end if;
            Seq_Cur := Seq_Pos;
            Read_TLV (DER, Seq_Cur, Seq_Pos + Seq_Len - 1, OID_Tag, O_Pos, O_Len, OK);
            if not OK or else OID_Tag /= TAG_OID then
               OK := False;
               return;
            end if;
            Read_TLV (DER, Seq_Cur, Seq_Pos + Seq_Len - 1, Val_Tag, V_Pos, V_Len, OK);
            if not OK or else Seq_Cur /= Seq_Pos + Seq_Len then
               OK := False;
               return;
            end if;
            if Bytes_Equal (DER, O_Pos, O_Len, OID_CommonName, 0, 3) then
               CN_First := V_Pos;
               CN_Len   := V_Len;
            end if;
         end loop;
      end loop;
   end Scan_Name_For_CN;

   procedure Parse_Extensions
     (DER     : Byte_Seq;
      Ext_Pos : N32;
      Ext_Len : N32;
      Cert    : in out Parsed_Cert;
      OK      : in out Boolean)
   with Global => null,
        Pre    => Ext_Len > 0
                  and then Can_Read (DER, Ext_Pos, Ext_Len)
                  and then DER'Last < N32'Last
                  and then (if Cert.SAN_Len > 0 then
                               Cert.SAN_First >= DER'First
                               and then Can_Read (DER, Cert.SAN_First, Cert.SAN_Len)),
        Post   => Cert.TBS_First = Cert.TBS_First'Old
                  and then Cert.TBS_Len = Cert.TBS_Len'Old
                  and then Cert.Subject_First = Cert.Subject_First'Old
                  and then Cert.Subject_Len = Cert.Subject_Len'Old
                  and then (if OK and then Cert.SAN_Len > 0 then
                               Cert.SAN_First >= DER'First
                               and then Can_Read (DER, Cert.SAN_First, Cert.SAN_Len))
   is
      Cur, Limit : N32;
      Seq_Tag, E_Tag, O_Tag, C_Tag, V_Tag : Byte;
      Seq_Pos, Seq_Len, E_Pos, E_Len, O_Pos, O_Len, V_Pos, V_Len : N32;
      E_Cur      : N32;
      Crit       : Boolean;
   begin
      Cur := Ext_Pos;
      Read_TLV (DER, Cur, Ext_Pos + Ext_Len - 1, Seq_Tag, Seq_Pos, Seq_Len, OK);
      if not OK or else Seq_Tag /= TAG_SEQUENCE or else Cur /= Ext_Pos + Ext_Len then
         OK := False;
         return;
      end if;

      if Seq_Len = 0 then
         return;
      end if;

      Cur := Seq_Pos;
      Limit := Seq_Pos + Seq_Len - 1;
      while Cur <= Limit and then OK loop
         pragma Loop_Invariant
           (OK
            and then Cur >= Seq_Pos
            and then Limit = Seq_Pos + Seq_Len - 1
            and then Limit <= DER'Last
            and then Cert.TBS_First = Cert.TBS_First'Loop_Entry
            and then Cert.TBS_Len = Cert.TBS_Len'Loop_Entry
            and then Cert.Subject_First = Cert.Subject_First'Loop_Entry
            and then Cert.Subject_Len = Cert.Subject_Len'Loop_Entry
            and then (if Cert.SAN_Len > 0 then
                         Cert.SAN_First >= DER'First
                         and then Can_Read (DER, Cert.SAN_First, Cert.SAN_Len)));
         Read_TLV (DER, Cur, Limit, E_Tag, E_Pos, E_Len, OK);
         if not OK or else E_Tag /= TAG_SEQUENCE or else E_Len = 0 then
            OK := False;
            return;
         end if;

         E_Cur := E_Pos;
         Read_TLV (DER, E_Cur, E_Pos + E_Len - 1, O_Tag, O_Pos, O_Len, OK);
         if not OK or else O_Tag /= TAG_OID or else E_Cur > E_Pos + E_Len - 1 then
            OK := False;
            return;
         end if;

         Crit := False;
         if DER (E_Cur) = TAG_BOOLEAN then
            declare
               C_Pos, C_Len : N32;
            begin
               Read_TLV (DER, E_Cur, E_Pos + E_Len - 1, C_Tag, C_Pos, C_Len, OK);
               if not OK or else C_Len /= 1 then
                  OK := False;
                  return;
               end if;
               if DER (C_Pos) = 16#FF# then
                  Crit := True;
               elsif DER (C_Pos) = 16#00# then
                  Crit := False;
               else
                  OK := False;
                  return;
               end if;
            end;
         end if;

         Read_TLV (DER, E_Cur, E_Pos + E_Len - 1, V_Tag, V_Pos, V_Len, OK);
         if not OK or else V_Tag /= TAG_OCTETSTRING or else E_Cur /= E_Pos + E_Len then
            OK := False;
            return;
         end if;

         if Bytes_Equal (DER, O_Pos, O_Len, OID_BasicConstraints, 0, 3) then
            if V_Len = 0 then
               OK := False;
               return;
            end if;
            declare
               BC_Cur : N32 := V_Pos;
               BC_Tag, B_Tag, P_Tag : Byte;
               BC_Pos, BC_Len, B_Pos, B_Len, P_Pos, P_Len : N32;
               Inner_Cur : N32;
            begin
               Read_TLV (DER, BC_Cur, V_Pos + V_Len - 1, BC_Tag, BC_Pos, BC_Len, OK);
               if not OK or else BC_Tag /= TAG_SEQUENCE or else BC_Cur /= V_Pos + V_Len then
                  OK := False;
                  return;
               end if;
               Cert.Has_Basic_Constraints := True;
               Cert.Is_CA := False;
               Inner_Cur := BC_Pos;
               if BC_Len > 0 and then Inner_Cur < BC_Pos + BC_Len and then DER (Inner_Cur) = TAG_BOOLEAN then
                  Read_TLV (DER, Inner_Cur, BC_Pos + BC_Len - 1, B_Tag, B_Pos, B_Len, OK);
                  if not OK or else B_Len /= 1 then
                     OK := False;
                     return;
                  end if;
                  Cert.Is_CA := (DER (B_Pos) = 16#FF#);
               end if;
               if BC_Len > 0 and then Inner_Cur < BC_Pos + BC_Len then
                  Read_TLV (DER, Inner_Cur, BC_Pos + BC_Len - 1, P_Tag, P_Pos, P_Len, OK);
                  if not OK or else P_Tag /= TAG_INTEGER or else P_Len /= 1 or else DER (P_Pos) >= 16#80# then
                     OK := False;
                     return;
                  end if;
                  Cert.Has_Path_Len := True;
                  Cert.Path_Len := Natural (DER (P_Pos));
               end if;
               if Inner_Cur /= BC_Pos + BC_Len then
                  OK := False;
                  return;
               end if;
            end;

         elsif Bytes_Equal (DER, O_Pos, O_Len, OID_KeyUsage, 0, 3) then
            if V_Len = 0 then
               OK := False;
               return;
            end if;
            declare
               KU_Cur : N32 := V_Pos;
               KU_Tag : Byte;
               KU_Pos, KU_Len : N32;
            begin
               Read_TLV (DER, KU_Cur, V_Pos + V_Len - 1, KU_Tag, KU_Pos, KU_Len, OK);
               if not OK or else KU_Tag /= TAG_BITSTRING or else KU_Len < 2
                  or else KU_Cur /= V_Pos + V_Len
               then
                  OK := False;
                  return;
               end if;
               Cert.Has_Key_Usage := True;
               Cert.Key_Usage_Byte0 := DER (KU_Pos + 1);
            end;

         elsif Bytes_Equal (DER, O_Pos, O_Len, OID_SAN, 0, 3) then
            if V_Len = 0 then
               OK := False;
               return;
            end if;
            declare
               SAN_Cur : N32 := V_Pos;
               SAN_Tag : Byte;
               SAN_P, SAN_L : N32;
            begin
               Read_TLV (DER, SAN_Cur, V_Pos + V_Len - 1, SAN_Tag, SAN_P, SAN_L, OK);
               if not OK or else SAN_Tag /= TAG_SEQUENCE or else SAN_Cur /= V_Pos + V_Len then
                  OK := False;
                  return;
               end if;
               Cert.SAN_First := SAN_P;
               Cert.SAN_Len   := SAN_L;
            end;

         else
            if Crit then
               Cert.Ext_Unknown_Critical := True;
            end if;
         end if;
      end loop;
   end Parse_Extensions;

   procedure Parse_Certificate
     (DER  : Byte_Seq;
      Cert : out Parsed_Cert;
      OK   : out Boolean)
   is
      Pos      : N32 := DER'First;
      Top_Tag  : Byte;
      Top_Pos  : N32;
      Top_Len  : N32;
      Top_End  : N32;
      Cur      : N32;
      TBS_Start : N32;
      TBS_Tag  : Byte;
      TBS_Pos  : N32;
      TBS_Len  : N32;
      TBS_End  : N32;
      T_Cur    : N32;
      Tag      : Byte;
      V_Pos, V_Len : N32;
      Good     : Boolean := True;
   begin
      Cert := (others => <>);
      OK := False;

      Read_TLV (DER, Pos, DER'Last, Top_Tag, Top_Pos, Top_Len, Good);
      if not Good or else Top_Tag /= TAG_SEQUENCE or else Pos /= DER'Last + 1 or else Top_Len = 0 then
         return;
      end if;
      Top_End := Top_Pos + Top_Len - 1;
      Cur := Top_Pos;

      --  1. tbsCertificate
      TBS_Start := Cur;
      Read_TLV (DER, Cur, Top_End, TBS_Tag, TBS_Pos, TBS_Len, Good);
      if not Good or else TBS_Tag /= TAG_SEQUENCE or else TBS_Len = 0 then
         return;
      end if;
      Cert.TBS_First := TBS_Start;
      Cert.TBS_Len   := Cur - TBS_Start;
      TBS_End := TBS_Pos + TBS_Len - 1;
      T_Cur := TBS_Pos;

      --  1a. Optional version [0] EXPLICIT
      if T_Cur <= TBS_End and then DER (T_Cur) = TAG_CTX_0 then
         Read_TLV (DER, T_Cur, TBS_End, Tag, V_Pos, V_Len, Good);
         if not Good or else V_Len = 0 then
            return;
         end if;
         declare
            Ver_Cur : N32 := V_Pos;
            Ver_Tag : Byte;
            Ver_P, Ver_L : N32;
         begin
            Read_TLV (DER, Ver_Cur, V_Pos + V_Len - 1, Ver_Tag, Ver_P, Ver_L, Good);
            if not Good or else Ver_Tag /= TAG_INTEGER or else Ver_L /= 1
               or else DER (Ver_P) > 2 or else Ver_Cur /= V_Pos + V_Len
            then
               return;
            end if;
         end;
      end if;

      --  1b. serialNumber INTEGER
      Read_TLV (DER, T_Cur, TBS_End, Tag, V_Pos, V_Len, Good);
      if not Good or else Tag /= TAG_INTEGER or else V_Len = 0 then
         return;
      end if;

      --  1c. signature AlgorithmIdentifier
      Parse_Alg_Ed25519 (DER, T_Cur, TBS_End, Cert.Sig_Is_Ed25519, Good);
      if not Good then
         return;
      end if;

      --  1d. issuer Name (store full SEQUENCE TLV span for exact byte-level comparison)
      declare
         Iss_Start : constant N32 := T_Cur;
      begin
         Read_TLV (DER, T_Cur, TBS_End, Tag, V_Pos, V_Len, Good);
         if not Good or else Tag /= TAG_SEQUENCE then
            return;
         end if;
         Cert.Issuer_First := Iss_Start;
         Cert.Issuer_Len   := T_Cur - Iss_Start;
      end;

      --  1e. validity SEQUENCE { notBefore, notAfter }
      Read_TLV (DER, T_Cur, TBS_End, Tag, V_Pos, V_Len, Good);
      if not Good or else Tag /= TAG_SEQUENCE or else V_Len = 0 then
         return;
      end if;
      declare
         Val_Cur : N32 := V_Pos;
      begin
         Parse_Time_TLV (DER, Val_Cur, V_Pos + V_Len - 1, Cert.Not_Before, Good);
         Parse_Time_TLV (DER, Val_Cur, V_Pos + V_Len - 1, Cert.Not_After, Good);
         if not Good or else Val_Cur /= V_Pos + V_Len then
            return;
         end if;
      end;

      --  1f. subject Name
      declare
         Subj_Start : constant N32 := T_Cur;
      begin
         Read_TLV (DER, T_Cur, TBS_End, Tag, V_Pos, V_Len, Good);
         if not Good or else Tag /= TAG_SEQUENCE then
            return;
         end if;
         Cert.Subject_First := Subj_Start;
         Cert.Subject_Len   := T_Cur - Subj_Start;
         Scan_Name_For_CN (DER, V_Pos, V_Len, Cert.Subject_CN_First, Cert.Subject_CN_Len, Good);
         if not Good then
            return;
         end if;
      end;

      --  1g. subjectPublicKeyInfo SEQUENCE { algorithm, subjectPublicKey BIT STRING }
      Read_TLV (DER, T_Cur, TBS_End, Tag, V_Pos, V_Len, Good);
      if not Good or else Tag /= TAG_SEQUENCE or else V_Len = 0 then
         return;
      end if;
      declare
         SPKI_Cur : N32 := V_Pos;
         SPKI_End : constant N32 := V_Pos + V_Len - 1;
         BS_Tag   : Byte;
         BS_Pos, BS_Len : N32;
      begin
         Parse_Alg_Ed25519 (DER, SPKI_Cur, SPKI_End, Cert.PK_Is_Ed25519, Good);
         Read_TLV (DER, SPKI_Cur, SPKI_End, BS_Tag, BS_Pos, BS_Len, Good);
         if not Good or else BS_Tag /= TAG_BITSTRING or else BS_Len = 0
            or else SPKI_Cur /= SPKI_End + 1
         then
            return;
         end if;
         if Cert.PK_Is_Ed25519 then
            if BS_Len /= 33 or else DER (BS_Pos) /= 0 then
               return;
            end if;
            for I in Bytes_32'Range loop
               Cert.Public_Key (I) := DER (BS_Pos + 1 + I);
            end loop;
         end if;
      end;

      --  1h. Optional [1], [2], and [3] extensions
      while T_Cur <= TBS_End and then Good loop
         pragma Loop_Invariant
           (Good
            and then T_Cur >= TBS_Pos
            and then TBS_End <= Top_End
            and then Top_End <= DER'Last
            and then Cur <= Top_End + 1
            and then (if Cert.Subject_Len > 0 then
                         Cert.Subject_First >= DER'First
                         and then Cert.Subject_First <= DER'Last
                         and then Cert.Subject_Len - 1 <= DER'Last - Cert.Subject_First)
            and then (if Cert.TBS_Len > 0 then
                         Cert.TBS_First >= DER'First
                         and then Cert.TBS_First <= DER'Last
                         and then Cert.TBS_Len - 1 <= DER'Last - Cert.TBS_First));
         Read_TLV (DER, T_Cur, TBS_End, Tag, V_Pos, V_Len, Good);
         if not Good then
            return;
         end if;
         if Tag = TAG_CTX_3 and then V_Len > 0 then
            Parse_Extensions (DER, V_Pos, V_Len, Cert, Good);
            if not Good then
               return;
            end if;
         end if;
      end loop;

      --  2. signatureAlgorithm (must match TBS signatureAlgorithm)
      declare
         Sig2_Ed25519 : Boolean := False;
      begin
         Parse_Alg_Ed25519 (DER, Cur, Top_End, Sig2_Ed25519, Good);
         if not Good or else Sig2_Ed25519 /= Cert.Sig_Is_Ed25519 then
            return;
         end if;
      end;

      --  3. signatureValue BIT STRING
      Read_TLV (DER, Cur, Top_End, Tag, V_Pos, V_Len, Good);
      if not Good or else Tag /= TAG_BITSTRING or else V_Len = 0 or else Cur /= Top_End + 1 then
         return;
      end if;
      if Cert.Sig_Is_Ed25519 then
         if V_Len /= 65 or else DER (V_Pos) /= 0 then
            return;
         end if;
         for I in Bytes_64'Range loop
            Cert.Signature (I) := DER (V_Pos + 1 + I);
         end loop;
      end if;

      Cert.Valid := True;
      OK := True;
   end Parse_Certificate;

   ----------------------------------------------------------------------------
   --  Trust Store
   ----------------------------------------------------------------------------

   procedure Init_Trust_Store (Store : out Trust_Store) is
   begin
      Store := (Anchors => (others => <>), Count => 0);
   end Init_Trust_Store;

   procedure Add_Root_Cert
     (Store    : in out Trust_Store;
      Root_DER : Byte_Seq;
      OK       : out Boolean)
   is
      Cert     : Parsed_Cert;
      Parse_OK : Boolean := False;
      TBS_Buf  : Byte_Seq (0 .. Profile.Max_Cert_DER - 1) := (others => 0);
   begin
      OK := False;
      if Store.Count >= Profile.Max_Trust_Roots then
         return;
      end if;
      Parse_Certificate (Root_DER, Cert, Parse_OK);
      if not Parse_OK
         or else not Cert.Valid
         or else not Cert.PK_Is_Ed25519
         or else not Cert.Sig_Is_Ed25519
         or else not Cert.Is_CA
         or else Cert.Ext_Unknown_Critical
         or else Cert.Subject_Len = 0
         or else Cert.Subject_Len > Max_DN_Len
         or else Cert.TBS_Len = 0
         or else Cert.TBS_Len > Profile.Max_Cert_DER
      then
         return;
      end if;

      for I in 0 .. Cert.TBS_Len - 1 loop
         TBS_Buf (I) := Root_DER (Cert.TBS_First + I);
      end loop;
      if not Crypto.Ed25519_Verify
        (Cert.Public_Key, TBS_Buf (0 .. Cert.TBS_Len - 1), Cert.Signature)
      then
         return;
      end if;

      Store.Count := Store.Count + 1;
      Store.Anchors (Store.Count).Present := True;
      Store.Anchors (Store.Count).Subject_Len := Cert.Subject_Len;
      Store.Anchors (Store.Count).Subject_Raw := (others => 0);
      for I in 0 .. Cert.Subject_Len - 1 loop
         Store.Anchors (Store.Count).Subject_Raw (I) :=
           Root_DER (Cert.Subject_First + I);
      end loop;
      Store.Anchors (Store.Count).Public_Key := Cert.Public_Key;
      OK := True;
   end Add_Root_Cert;

   ----------------------------------------------------------------------------
   --  Hostname Matching (RFC 6125 DNS wildcard + IPv4 SAN)
   ----------------------------------------------------------------------------

   function To_Lower (B : Byte) return Byte is
     (if B in Character'Pos ('A') .. Character'Pos ('Z') then B + 32 else B);

   function Match_DNS_Pattern
     (Pattern_Buf : Byte_Seq; P_First, P_Len : N32;
      Host_Buf    : Byte_Seq; H_Len : N32) return Boolean
   with Global => null,
        Pre    => (if P_Len > 0 then Can_Read (Pattern_Buf, P_First, P_Len))
                  and then Pattern_Buf'Last < N32'Last
                  and then Host_Buf'First = 0
                  and then Host_Buf'Last < N32'Last
                  and then H_Len <= Max_Hostname_Len
                  and then (if H_Len > 0 then Host_Buf'Last >= H_Len - 1)
   is
      Star : constant Byte := Character'Pos ('*');
      Dot  : constant Byte := Character'Pos ('.');
      H_Dot : N32 := 0;
      Found_Dot : Boolean := False;
   begin
      if P_Len = 0 or else H_Len = 0 then
         return False;
      end if;

      --  Exact match (case-insensitive)
      if P_Len = H_Len then
         declare
            Same : Boolean := True;
         begin
            for I in 0 .. H_Len - 1 loop
               if To_Lower (Pattern_Buf (P_First + I)) /= To_Lower (Host_Buf (I)) then
                  Same := False;
                  exit;
               end if;
            end loop;
            if Same then
               return True;
            end if;
         end;
      end if;

      --  Leftmost single-label wildcard: "*." + suffix
      if P_Len >= 3
         and then Pattern_Buf (P_First) = Star
         and then Pattern_Buf (P_First + 1) = Dot
      then
         for I in 0 .. H_Len - 1 loop
            if Host_Buf (I) = Dot then
               H_Dot := I;
               Found_Dot := True;
               exit;
            end if;
         end loop;
         if Found_Dot and then H_Dot > 0 then
            declare
               Suffix_Len : constant N32 := P_Len - 2;
               H_Rem_Len  : constant N32 := H_Len - (H_Dot + 1);
            begin
               if Suffix_Len = H_Rem_Len then
                  for I in 0 .. Suffix_Len - 1 loop
                     if To_Lower (Pattern_Buf (P_First + 2 + I))
                        /= To_Lower (Host_Buf (H_Dot + 1 + I))
                     then
                        return False;
                     end if;
                  end loop;
                  return True;
               end if;
            end;
         end if;
      end if;

      return False;
   end Match_DNS_Pattern;

   procedure Try_Parse_IPv4
     (Host_Buf : Byte_Seq;
      H_Len    : N32;
      IP4      : out Byte_Seq;
      Is_IP4   : out Boolean)
   with Global => null,
        Pre    => H_Len <= Max_Hostname_Len
                  and then Host_Buf'First = 0
                  and then Host_Buf'Last < N32'Last
                  and then (if H_Len > 0 then Host_Buf'Last >= H_Len - 1)
                  and then IP4'First = 0 and then IP4'Length = 4
   is
      Octet     : Natural := 0;
      Has_Digit : Boolean := False;
      Idx       : N32 := 0;
   begin
      IP4 := (others => 0);
      Is_IP4 := False;
      if H_Len < 7 or else H_Len > 15 then
         return;
      end if;

      for I in 0 .. H_Len - 1 loop
         pragma Loop_Invariant (Octet <= 255 and then Idx <= 3);
         declare
            C : constant Byte := Host_Buf (I);
         begin
            if C = Character'Pos ('.') then
               if not Has_Digit or else Idx >= 3 then
                  return;
               end if;
               IP4 (Idx) := Byte (Octet);
               Idx := Idx + 1;
               Octet := 0;
               Has_Digit := False;
            elsif C in 16#30# .. 16#39# then
               Octet := Octet * 10 + Natural (C - 16#30#);
               if Octet > 255 then
                  return;
               end if;
               Has_Digit := True;
            else
               return;
            end if;
         end;
      end loop;

      if Has_Digit and then Idx = 3 then
         IP4 (3) := Byte (Octet);
         Is_IP4 := True;
      end if;
   end Try_Parse_IPv4;

   function Cert_Matches_Hostname
     (Msg      : Byte_Seq;
      Cert     : Parsed_Cert;
      Hostname : Hostname_Type) return Boolean
   with Global => null,
        Pre    => Msg'First = 0 and then Msg'Last < N32'Last
   is
      IP4    : Byte_Seq (0 .. 3);
      Is_IP4 : Boolean := False;
   begin
      if Hostname.Len = 0 then
         return True;
      end if;

      Try_Parse_IPv4 (Hostname.Data, Hostname.Len, IP4, Is_IP4);

      if Cert.SAN_Len > 0 and then Can_Read (Msg, Cert.SAN_First, Cert.SAN_Len) then
         declare
            Cur   : N32 := Cert.SAN_First;
            Limit : constant N32 := Cert.SAN_First + Cert.SAN_Len - 1;
            Tag   : Byte;
            V_Pos, V_Len : N32;
            Good  : Boolean := True;
         begin
            while Cur <= Limit and then Good loop
               pragma Loop_Invariant
                 (Good
                  and then Cur >= Cert.SAN_First
                  and then Limit = Cert.SAN_First + Cert.SAN_Len - 1
                  and then Limit <= Msg'Last);
               pragma Loop_Variant (Increases => Cur);
               Read_TLV (Msg, Cur, Limit, Tag, V_Pos, V_Len, Good);
               if not Good then
                  return False;
               end if;
               if Tag = 16#82# and then not Is_IP4 and then V_Len > 0 then
                  if Match_DNS_Pattern (Msg, V_Pos, V_Len, Hostname.Data, Hostname.Len) then
                     return True;
                  end if;
               elsif Tag = 16#87# and then Is_IP4 and then V_Len = 4 then
                  if Bytes_Equal (Msg, V_Pos, 4, IP4, 0, 4) then
                     return True;
                  end if;
               end if;
            end loop;
            return False;
         end;
      elsif Cert.Subject_CN_Len > 0
            and then Can_Read (Msg, Cert.Subject_CN_First, Cert.Subject_CN_Len)
            and then not Is_IP4
      then
         return Match_DNS_Pattern
           (Msg, Cert.Subject_CN_First, Cert.Subject_CN_Len,
            Hostname.Data, Hostname.Len);
      end if;

      return False;
   end Cert_Matches_Hostname;

   function Verify_TBS_Sig
     (Msg        : Byte_Seq;
      Cert       : Parsed_Cert;
      Issuer_PK  : Bytes_32) return Boolean
   with Global => null,
        Pre    => Msg'First = 0 and then Msg'Last < N32'Last
   is
      TBS_Buf : Byte_Seq (0 .. Profile.Max_Cert_DER - 1) := (others => 0);
   begin
      if not Cert.Sig_Is_Ed25519
         or else Cert.TBS_Len = 0
         or else Cert.TBS_Len > Profile.Max_Cert_DER
         or else not Can_Read (Msg, Cert.TBS_First, Cert.TBS_Len)
      then
         return False;
      end if;
      for I in 0 .. Cert.TBS_Len - 1 loop
         TBS_Buf (I) := Msg (Cert.TBS_First + I);
      end loop;
      return Crypto.Ed25519_Verify
        (Issuer_PK, TBS_Buf (0 .. Cert.TBS_Len - 1), Cert.Signature);
   end Verify_TBS_Sig;

   procedure Verify_Peer_Chain
     (Msg               : Byte_Seq;
      Info              : Wire.Certificate_Info;
      Mode              : Verify_Mode;
      Store             : Trust_Store;
      Pinned_PK         : Bytes_32;
      Expected_Hostname : Hostname_Type;
      Has_Now           : Boolean;
      Now               : Date_Time;
      Leaf_PK           : out Bytes_32;
      Alert             : out Alert_Code;
      OK                : out Boolean)
   is
      type Parsed_Array is array (1 .. Profile.Max_Chain_Depth) of Parsed_Cert;
      Certs    : Parsed_Array;
      Parse_OK : Boolean := False;
   begin
      Leaf_PK := (others => 0);
      Alert   := Alert_Bad_Certificate;
      OK      := False;

      for I in 1 .. Info.Cert_Count loop
         declare
            Sp : constant Wire.Cert_Span := Info.Certs (I);
         begin
            if not Sp.Present
               or else Sp.Last < Sp.First
               or else Sp.Last > Msg'Last
               or else Sp.Last - Sp.First + 1 > Profile.Max_Cert_DER
            then
               return;
            end if;
            Parse_Certificate (Msg (Sp.First .. Sp.Last), Certs (I), Parse_OK);
            if not Parse_OK or else not Certs (I).Valid then
               return;
            end if;
            if Certs (I).Ext_Unknown_Critical then
               Alert := Alert_Unsupported_Extension;
               return;
            end if;
            if Has_Now then
               if DT_Before (Now, Certs (I).Not_Before)
                  or else DT_Before (Certs (I).Not_After, Now)
               then
                  Alert := Alert_Certificate_Expired;
                  return;
               end if;
            end if;
         end;
      end loop;

      if not Certs (1).PK_Is_Ed25519 then
         Alert := Alert_Unsupported_Extension;
         return;
      end if;

      Leaf_PK := Certs (1).Public_Key;

      if Mode = Verify_None then
         Alert := Alert_None;
         OK := True;
         return;
      end if;

      if Mode = Verify_Pinned_PK then
         if Crypto.CT_Equal (Certs (1).Public_Key, Pinned_PK) then
            Alert := Alert_None;
            OK := True;
         else
            Alert := Alert_Certificate_Unknown;
            Leaf_PK := (others => 0);
         end if;
         return;
      end if;

      --  Verify_Chain: check hostname on leaf first
      if not Cert_Matches_Hostname (Msg, Certs (1), Expected_Hostname) then
         Alert := Alert_Bad_Certificate;
         Leaf_PK := (others => 0);
         return;
      end if;

      --  Walk chain from leaf up to a matching root in Store
      for I in 1 .. Info.Cert_Count loop
         --  Check if Certs(I) is issued directly by any anchor in Store
         for A_Idx in 1 .. Store.Count loop
            declare
               Anc : Trust_Anchor renames Store.Anchors (A_Idx);
            begin
               if Anc.Present
                  and then Certs (I).Issuer_Len > 0
                  and then Can_Read (Msg, Certs (I).Issuer_First, Certs (I).Issuer_Len)
                  and then Bytes_Equal
                    (Msg, Certs (I).Issuer_First, Certs (I).Issuer_Len,
                     Anc.Subject_Raw, 0, Anc.Subject_Len)
               then
                  if Verify_TBS_Sig (Msg, Certs (I), Anc.Public_Key) then
                     Alert := Alert_None;
                     OK := True;
                     return;
                  else
                     Alert := Alert_Bad_Certificate;
                     Leaf_PK := (others => 0);
                     return;
                  end if;
               end if;
            end;
         end loop;

         --  Otherwise must chain to Certs(I + 1)
         if I = Info.Cert_Count then
            Alert := Alert_Unknown_CA;
            Leaf_PK := (others => 0);
            return;
         end if;

         if not Certs (I + 1).Is_CA
            or else not Certs (I + 1).PK_Is_Ed25519
            or else (Certs (I + 1).Has_Key_Usage
                     and then (Certs (I + 1).Key_Usage_Byte0 and 16#04#) = 0)
            or else (Certs (I + 1).Has_Path_Len
                     and then I - 1 > Certs (I + 1).Path_Len)
         then
            Alert := Alert_Bad_Certificate;
            Leaf_PK := (others => 0);
            return;
         end if;

         if not Can_Read (Msg, Certs (I).Issuer_First, Certs (I).Issuer_Len)
            or else not Can_Read (Msg, Certs (I + 1).Subject_First, Certs (I + 1).Subject_Len)
            or else not Bytes_Equal
              (Msg, Certs (I).Issuer_First, Certs (I).Issuer_Len,
               Msg, Certs (I + 1).Subject_First, Certs (I + 1).Subject_Len)
         then
            Alert := Alert_Bad_Certificate;
            Leaf_PK := (others => 0);
            return;
         end if;

         if not Verify_TBS_Sig (Msg, Certs (I), Certs (I + 1).Public_Key) then
            Alert := Alert_Bad_Certificate;
            Leaf_PK := (others => 0);
            return;
         end if;
      end loop;

      Alert := Alert_Unknown_CA;
      Leaf_PK := (others => 0);
   end Verify_Peer_Chain;

end SPARKTLS.X509;
