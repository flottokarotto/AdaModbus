with SPARKNaCl;
with SPARKNaCl.AES;
with SPARKTLS.ChaCha20;

package body SPARKTLS.AEAD with
   SPARK_Mode => On
is

   procedure Prepare
     (Ctx   : out Key_Context;
      Suite : Cipher_Suite;
      Key   : Bytes_32;
      OK    : out Boolean)
   is
      Raw16 : Bytes_16 := (others => 0);
      K128  : SPARKNaCl.AES.AES128_Key;
   begin
      Ctx.AES_Key := SPARKTLSCrypto.AES_GCM.Unprepared_Key;
      Ctx.Raw_K   := (others => 0);

      case Suite is
         when Suite_ChaCha20_Poly1305_SHA256 =>
            Ctx.Suite := Suite;
            Ctx.Raw_K := Key;
            OK := True;

         when Suite_AES_128_GCM_SHA256 =>
            for I in Raw16'Range loop
               Raw16 (I) := Key (I);
            end loop;
            SPARKNaCl.AES.Construct (K128, Raw16);
            SPARKNaCl.Sanitize (Raw16);
            SPARKTLSCrypto.AES_GCM.Prepare_128 (Ctx.AES_Key, K128);
            SPARKNaCl.AES.Sanitize (K128);
            Ctx.Suite := Suite;
            OK := True;

         when Suite_None =>
            Ctx.Suite := Suite_None;
            OK := False;
      end case;
   end Prepare;

   procedure Clear (Ctx : out Key_Context) is
   begin
      Ctx.Suite := Suite_None;
      SPARKNaCl.Sanitize (Ctx.Raw_K);
      SPARKTLSCrypto.AES_GCM.Clear (Ctx.AES_Key);
   end Clear;

   procedure Encrypt_InPlace
     (Ctx : Key_Context;
      Buf : in out Byte_Seq;
      Tag : out Bytes_16;
      N   : Bytes_12;
      AAD : Byte_Seq)
   is
   begin
      if Ctx.Suite = Suite_ChaCha20_Poly1305_SHA256 then
         SPARKTLS.ChaCha20.Encrypt_InPlace (Buf, Tag, N, Ctx.Raw_K, AAD);
      else
         SPARKTLSCrypto.AES_GCM.Encrypt_Prepared
           (Buf     => Buf,
            Tag     => Tag,
            N       => N,
            Context => Ctx.AES_Key,
            AAD     => AAD);
      end if;
   end Encrypt_InPlace;

   procedure Decrypt_InPlace
     (Ctx    : Key_Context;
      Buf    : in out Byte_Seq;
      Status : out Boolean;
      Tag    : Bytes_16;
      N      : Bytes_12;
      AAD    : Byte_Seq)
   is
   begin
      if Ctx.Suite = Suite_ChaCha20_Poly1305_SHA256 then
         SPARKTLS.ChaCha20.Decrypt_InPlace (Buf, Status, Tag, N, Ctx.Raw_K, AAD);
      else
         SPARKTLSCrypto.AES_GCM.Decrypt_Prepared
           (Buf     => Buf,
            Status  => Status,
            Tag     => Tag,
            N       => N,
            Context => Ctx.AES_Key,
            AAD     => AAD);
      end if;
   end Decrypt_InPlace;

end SPARKTLS.AEAD;
