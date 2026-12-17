with Interfaces; use Interfaces;
with SPARKTLS.Crypto;

package body SPARKTLS.Key_Schedule with
   SPARK_Mode => On
is
   --  SHA-256("") = e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855
   Empty_SHA256 : constant Bytes_32 :=
     (16#E3#, 16#B0#, 16#C4#, 16#42#, 16#98#, 16#FC#, 16#1C#, 16#14#,
      16#9A#, 16#FB#, 16#F4#, 16#C8#, 16#99#, 16#6F#, 16#B9#, 16#24#,
      16#27#, 16#AE#, 16#41#, 16#E4#, 16#64#, 16#9B#, 16#93#, 16#4C#,
      16#A4#, 16#95#, 16#99#, 16#1B#, 16#78#, 16#52#, 16#B8#, 16#55#);

   procedure Expand_Label
     (PRK     : Bytes_32;
      Label   : String;
      Context : Byte_Seq;
      OKM     : out Byte_Seq)
   is
      Prefix     : constant String := "tls13 ";
      Full_Len   : constant N32 := N32 (Prefix'Length + Label'Length);
      Ctx_Len    : constant N32 := N32 (Context'Length);
      Total_Len  : constant N32 := 2 + 1 + Full_Len + 1 + Ctx_Len;
      --  Max Total_Len = 2 + 1 + 251 + 1 + 255 = 510 bytes
      Hkdf_Label : Byte_Seq (0 .. 511) := (others => 0);
      Pos        : N32 := 0;
   begin
      --  uint16 length
      Hkdf_Label (0) := Byte (Shift_Right (Unsigned_16 (OKM'Length), 8));
      Hkdf_Label (1) := Byte (Unsigned_16 (OKM'Length) and 16#FF#);
      --  opaque label<7..255> = "tls13 " || Label
      Hkdf_Label (2) := Byte (Full_Len);
      for I in Prefix'Range loop
         Hkdf_Label (3 + N32 (I - Prefix'First)) := Byte (Character'Pos (Prefix (I)));
      end loop;
      Pos := 9;
      for I in Label'Range loop
         pragma Loop_Invariant (Pos = 9 + N32 (I - Label'First));
         pragma Loop_Invariant (Pos < 254);
         Hkdf_Label (Pos) := Byte (Character'Pos (Label (I)));
         Pos := Pos + 1;
      end loop;
      --  opaque context<0..255>
      Hkdf_Label (Pos) := Byte (Ctx_Len);
      Pos := Pos + 1;
      if Ctx_Len > 0 then
         for I in 0 .. Ctx_Len - 1 loop
            Hkdf_Label (Pos + I) := Context (I);
         end loop;
      end if;

      Crypto.HKDF_Expand (PRK, Hkdf_Label (0 .. Total_Len - 1), OKM);
      Crypto.Sanitize (Hkdf_Label);
   end Expand_Label;

   procedure Derive_Secret
     (PRK             : Bytes_32;
      Label           : String;
      Transcript_Hash : Bytes_32;
      Secret          : out Bytes_32)
   is
   begin
      Expand_Label (PRK, Label, Transcript_Hash, Secret);
   end Derive_Secret;

   procedure Derive_Early_Secret (PSK : Bytes_32; Early : out Bytes_32) is
      Zeros : constant Bytes_32 := (others => 0);
   begin
      Crypto.HKDF_Extract (Salt => Zeros, IKM => PSK, PRK => Early);
   end Derive_Early_Secret;

   procedure Derive_Handshake_Secret
     (Early     : Bytes_32;
      Shared    : Byte_Seq;
      HS_Secret : out Bytes_32)
   is
      Derived : Bytes_32 := (others => 0);
   begin
      Derive_Secret (Early, "derived", Empty_SHA256, Derived);
      Crypto.HKDF_Extract (Salt => Derived, IKM => Shared, PRK => HS_Secret);
      Crypto.Sanitize (Derived);
   end Derive_Handshake_Secret;

   procedure Derive_HS_Traffic_Secrets
     (HS_Secret  : Bytes_32;
      Hello_Hash : Bytes_32;
      Client_HS  : out Bytes_32;
      Server_HS  : out Bytes_32)
   is
   begin
      Derive_Secret (HS_Secret, "c hs traffic", Hello_Hash, Client_HS);
      Derive_Secret (HS_Secret, "s hs traffic", Hello_Hash, Server_HS);
   end Derive_HS_Traffic_Secrets;

   procedure Derive_Master_Secret
     (HS_Secret : Bytes_32;
      Master    : out Bytes_32)
   is
      Derived : Bytes_32 := (others => 0);
      Zeros   : constant Bytes_32 := (others => 0);
   begin
      Derive_Secret (HS_Secret, "derived", Empty_SHA256, Derived);
      Crypto.HKDF_Extract (Salt => Derived, IKM => Zeros, PRK => Master);
      Crypto.Sanitize (Derived);
   end Derive_Master_Secret;

   procedure Derive_App_Traffic_Secrets
     (Master     : Bytes_32;
      Fin_Hash   : Bytes_32;
      Client_App : out Bytes_32;
      Server_App : out Bytes_32)
   is
   begin
      Derive_Secret (Master, "c ap traffic", Fin_Hash, Client_App);
      Derive_Secret (Master, "s ap traffic", Fin_Hash, Server_App);
   end Derive_App_Traffic_Secrets;

   procedure Derive_Traffic_Key_IV
     (Suite  : Cipher_Suite;
      Secret : Bytes_32;
      Key    : out Bytes_32;
      IV     : out Bytes_12)
   is
      Empty_Ctx : constant Byte_Seq (1 .. 0) := (others => 0);
   begin
      Key := (others => 0);
      if Suite = Suite_AES_128_GCM_SHA256 then
         declare
            K16 : Bytes_16 := (others => 0);
         begin
            Expand_Label (Secret, "key", Empty_Ctx, K16);
            for I in Bytes_16'Range loop
               Key (I) := K16 (I);
            end loop;
            Crypto.Sanitize (K16);
         end;
      else
         Expand_Label (Secret, "key", Empty_Ctx, Key);
      end if;
      Expand_Label (Secret, "iv", Empty_Ctx, IV);
   end Derive_Traffic_Key_IV;

   procedure Derive_Finished_Key
     (Base_Secret  : Bytes_32;
      Finished_Key : out Bytes_32)
   is
      Empty_Ctx : constant Byte_Seq (1 .. 0) := (others => 0);
   begin
      Expand_Label (Base_Secret, "finished", Empty_Ctx, Finished_Key);
   end Derive_Finished_Key;

   procedure Compute_Verify_Data
     (Finished_Key    : Bytes_32;
      Transcript_Hash : Bytes_32;
      Verify_Data     : out Bytes_32)
   is
   begin
      Crypto.HMAC_SHA256 (Finished_Key, Transcript_Hash, Verify_Data);
   end Compute_Verify_Data;

   procedure Derive_Next_Traffic_Secret
     (Secret      : Bytes_32;
      Next_Secret : out Bytes_32)
   is
      Empty_Ctx : constant Byte_Seq (1 .. 0) := (others => 0);
   begin
      Expand_Label (Secret, "traffic upd", Empty_Ctx, Next_Secret);
   end Derive_Next_Traffic_Secret;

end SPARKTLS.Key_Schedule;
