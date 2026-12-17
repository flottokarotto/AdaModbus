with SPARKTLS.Crypto;
with SPARKTLS.Key_Schedule;

package body SPARKTLS.Records with
   SPARK_Mode => On
is

   procedure Init_Keys (K : out Traffic_Keys) is
   begin
      K.Active := False;
      AEAD.Clear (K.Ctx);
      K.IV  := (others => 0);
      K.Seq := 0;
   end Init_Keys;

   procedure Wipe_Keys (K : in out Traffic_Keys) is
   begin
      K.Active := False;
      AEAD.Clear (K.Ctx);
      Crypto.Sanitize (K.IV);
      K.Seq := 0;
   end Wipe_Keys;

   procedure Install_Keys
     (K      : out Traffic_Keys;
      Suite  : Cipher_Suite;
      Secret : Bytes_32;
      OK     : out Boolean)
   is
      Raw_Key : Bytes_32 := (others => 0);
      Prep_OK : Boolean := False;
   begin
      K.Active := False;
      K.Seq    := 0;
      K.IV     := (others => 0);
      AEAD.Clear (K.Ctx);

      if Suite = Suite_None then
         OK := False;
         return;
      end if;

      Key_Schedule.Derive_Traffic_Key_IV (Suite, Secret, Raw_Key, K.IV);
      AEAD.Prepare (K.Ctx, Suite, Raw_Key, Prep_OK);
      Crypto.Sanitize (Raw_Key);

      if Prep_OK then
         K.Active := True;
         OK := True;
      else
         Crypto.Sanitize (K.IV);
         OK := False;
      end if;
   end Install_Keys;

   procedure Make_Nonce (IV : Bytes_12; Seq : Unsigned_64; Nonce : out Bytes_12)
   with Global => null
   is
      T : Unsigned_64 := Seq;
   begin
      Nonce := IV;
      for I in reverse N32 range 4 .. 11 loop
         Nonce (I) := Nonce (I) xor Byte (T and 16#FF#);
         T := Shift_Right (T, 8);
      end loop;
   end Make_Nonce;

   procedure Build_Plain_Record
     (Outer_Type : Byte;
      Payload    : Byte_Seq;
      Out_Buf    : out Record_Buffer;
      Out_Len    : out N32;
      OK         : out Boolean)
   is
      P_Len : constant N32 := N32 (Payload'Length);
   begin
      Out_Buf := (others => 0);
      Out_Len := 0;
      if P_Len = 0 or else P_Len > Profile.Max_Record_Plaintext then
         OK := False;
         return;
      end if;
      Out_Buf (0) := Outer_Type;
      Out_Buf (1) := 16#03#;
      Out_Buf (2) := 16#03#;
      Out_Buf (3) := Byte (Shift_Right (Unsigned_16 (P_Len), 8));
      Out_Buf (4) := Byte (Unsigned_16 (P_Len) and 16#FF#);
      for I in 0 .. P_Len - 1 loop
         Out_Buf (5 + I) := Payload (Payload'First + I);
      end loop;
      Out_Len := Record_Header_Len + P_Len;
      OK := True;
   end Build_Plain_Record;

   procedure Protect_Record
     (K          : in out Traffic_Keys;
      Inner_Type : Byte;
      Plain      : Byte_Seq;
      Out_Buf    : out Record_Buffer;
      Out_Len    : out N32;
      OK         : out Boolean)
   is
      P_Len      : constant N32 := N32 (Plain'Length);
      Inner_Len  : constant N32 := P_Len + 1;
      Cipher_Len : constant N32 := Inner_Len + AEAD_Tag_Len;
      Nonce      : Bytes_12 := (others => 0);
      Tag        : Bytes_16 := (others => 0);
      AAD        : Byte_Seq (0 .. 4) := (others => 0);
   begin
      Out_Buf := (others => 0);
      Out_Len := 0;

      if K.Seq = Unsigned_64'Last or else not AEAD.Is_Ready (K.Ctx) then
         OK := False;
         return;
      end if;

      AAD :=
        (0 => Content_Application_Data,
         1 => 16#03#,
         2 => 16#03#,
         3 => Byte (Shift_Right (Unsigned_16 (Cipher_Len), 8)),
         4 => Byte (Unsigned_16 (Cipher_Len) and 16#FF#));

      for I in AAD'Range loop
         Out_Buf (I) := AAD (I);
      end loop;

      if P_Len > 0 then
         for I in 0 .. P_Len - 1 loop
            Out_Buf (5 + I) := Plain (Plain'First + I);
         end loop;
      end if;
      Out_Buf (5 + P_Len) := Inner_Type;

      Make_Nonce (K.IV, K.Seq, Nonce);
      AEAD.Encrypt_InPlace
        (Ctx => K.Ctx,
         Buf => Out_Buf (5 .. 5 + Inner_Len - 1),
         Tag => Tag,
         N   => Nonce,
         AAD => AAD);
      Crypto.Sanitize (Nonce);

      for I in Bytes_16'Range loop
         Out_Buf (5 + Inner_Len + I) := Tag (I);
      end loop;
      Crypto.Sanitize (Tag);

      K.Seq := K.Seq + 1;
      Out_Len := Record_Header_Len + Cipher_Len;
      OK := True;
   end Protect_Record;

   procedure Unprotect_Record
     (K          : in out Traffic_Keys;
      In_Buf     : in out Record_Buffer;
      Rec_Len    : N32;
      Inner_Type : out Byte;
      Plain_Len  : out N32;
      Alert      : out Alert_Code;
      OK         : out Boolean)
   is
      Cipher_Len : constant N32 := Rec_Len - Record_Header_Len;
      Inner_Len  : constant N32 := Cipher_Len - AEAD_Tag_Len;
      Nonce      : Bytes_12 := (others => 0);
      Tag        : Bytes_16 := (others => 0);
      AAD        : Byte_Seq (0 .. 4) := (others => 0);
      Dec_OK     : Boolean := False;
      Scan_Len   : N32;
   begin
      Inner_Type := 0;
      Plain_Len  := 0;
      Alert      := Alert_None;
      OK         := False;

      if K.Seq = Unsigned_64'Last or else not AEAD.Is_Ready (K.Ctx) then
         Alert := Alert_Internal_Error;
         return;
      end if;

      if In_Buf (0) /= Content_Application_Data then
         Alert := Alert_Unexpected_Message;
         return;
      end if;
      if In_Buf (1) /= 16#03# or else In_Buf (2) /= 16#03# then
         Alert := Alert_Protocol_Version;
         return;
      end if;

      for I in AAD'Range loop
         AAD (I) := In_Buf (I);
      end loop;
      for I in Bytes_16'Range loop
         Tag (I) := In_Buf (5 + Inner_Len + I);
      end loop;

      Make_Nonce (K.IV, K.Seq, Nonce);
      AEAD.Decrypt_InPlace
        (Ctx    => K.Ctx,
         Buf    => In_Buf (5 .. 5 + Inner_Len - 1),
         Status => Dec_OK,
         Tag    => Tag,
         N      => Nonce,
         AAD    => AAD);
      Crypto.Sanitize (Nonce);
      Crypto.Sanitize (Tag);

      if not Dec_OK then
         Alert := Alert_Bad_Record_Mac;
         return;
      end if;

      --  RFC 8446 Section 5.4: strip trailing 0x00 padding to locate inner ContentType
      Scan_Len := Inner_Len;
      while Scan_Len > 0 and then In_Buf (5 + Scan_Len - 1) = 0 loop
         pragma Loop_Invariant (Scan_Len <= Inner_Len);
         Scan_Len := Scan_Len - 1;
      end loop;

      if Scan_Len = 0 then
         Alert := Alert_Unexpected_Message;
         return;
      end if;

      Inner_Type := In_Buf (5 + Scan_Len - 1);
      Plain_Len  := Scan_Len - 1;
      K.Seq      := K.Seq + 1;
      OK         := True;
   end Unprotect_Record;

end SPARKTLS.Records;
