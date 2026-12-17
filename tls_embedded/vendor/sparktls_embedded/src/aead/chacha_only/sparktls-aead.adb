with SPARKNaCl;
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
   begin
      if Suite = Suite_ChaCha20_Poly1305_SHA256 then
         Ctx.Suite := Suite;
         Ctx.Raw_K := Key;
         OK := True;
      else
         Ctx.Suite := Suite_None;
         Ctx.Raw_K := (others => 0);
         OK := False;
      end if;
   end Prepare;

   procedure Clear (Ctx : out Key_Context) is
   begin
      Ctx.Suite := Suite_None;
      SPARKNaCl.Sanitize (Ctx.Raw_K);
   end Clear;

   procedure Encrypt_InPlace
     (Ctx : Key_Context;
      Buf : in out Byte_Seq;
      Tag : out Bytes_16;
      N   : Bytes_12;
      AAD : Byte_Seq)
   is
   begin
      SPARKTLS.ChaCha20.Encrypt_InPlace (Buf, Tag, N, Ctx.Raw_K, AAD);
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
      SPARKTLS.ChaCha20.Decrypt_InPlace (Buf, Status, Tag, N, Ctx.Raw_K, AAD);
   end Decrypt_InPlace;

end SPARKTLS.AEAD;
