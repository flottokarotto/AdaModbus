--  SPARKTLS.AEAD (ChaCha20-Poly1305 + AES-128-GCM variant, TLS_CIPHER_AES_GCM=enabled)

with SPARKTLSCrypto.AES_GCM;
with SPARKTLS.Profile;

package SPARKTLS.AEAD with
   SPARK_Mode => On
is
   AES_GCM_Supported : constant Boolean := True;

   Max_AEAD_Buf : constant N32 := Profile.Max_Record_Plaintext + 1;

   type Key_Context is record
      Suite   : Cipher_Suite := Suite_None;
      Raw_K   : Bytes_32 := (others => 0);
      AES_Key : SPARKTLSCrypto.AES_GCM.Prepared_Key :=
        SPARKTLSCrypto.AES_GCM.Unprepared_Key;
   end record;

   function Is_Ready (Ctx : Key_Context) return Boolean is
     (Ctx.Suite = Suite_ChaCha20_Poly1305_SHA256
      or else (Ctx.Suite = Suite_AES_128_GCM_SHA256
               and then SPARKTLSCrypto.AES_GCM.Is_Prepared (Ctx.AES_Key)));

   procedure Prepare
     (Ctx   : out Key_Context;
      Suite : Cipher_Suite;
      Key   : Bytes_32;
      OK    : out Boolean)
   with Global => null,
        Post   => (if OK then Is_Ready (Ctx) else not Is_Ready (Ctx));

   procedure Clear (Ctx : out Key_Context)
   with Global => null,
        Post   => not Is_Ready (Ctx);

   procedure Encrypt_InPlace
     (Ctx : Key_Context;
      Buf : in out Byte_Seq;
      Tag : out Bytes_16;
      N   : Bytes_12;
      AAD : Byte_Seq)
   with Global => null,
        Pre    => Is_Ready (Ctx)
                  and then Buf'Last < N32'Last
                  and then Buf'Length > 0
                  and then Buf'Length <= Max_AEAD_Buf
                  and then AAD'First = 0
                  and then AAD'Length <= 32;

   procedure Decrypt_InPlace
     (Ctx    : Key_Context;
      Buf    : in out Byte_Seq;
      Status : out Boolean;
      Tag    : Bytes_16;
      N      : Bytes_12;
      AAD    : Byte_Seq)
   with Global => null,
        Pre    => Is_Ready (Ctx)
                  and then Buf'Last < N32'Last
                  and then Buf'Length > 0
                  and then Buf'Length <= Max_AEAD_Buf
                  and then AAD'First = 0
                  and then AAD'Length <= 32,
        Post   => (if not Status then (for all I in Buf'Range => Buf (I) = 0));

end SPARKTLS.AEAD;
