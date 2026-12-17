--  SPARKTLS.ChaCha20 - Zero-secondary-stack ChaCha20-Poly1305 AEAD (RFC 8439)

with SPARKTLS.Profile;

package SPARKTLS.ChaCha20 with
   SPARK_Mode => On
is
   --  Maximum payload length supported in-place (record plaintext + 1 byte inner type)
   Max_AEAD_Buf : constant N32 := Profile.Max_Record_Plaintext + 1;

   procedure Encrypt_InPlace
     (Buf : in out Byte_Seq;
      Tag : out Bytes_16;
      N   : Bytes_12;
      K   : Bytes_32;
      AAD : Byte_Seq)
   with Global => null,
        Pre    => Buf'Last < N32'Last
                  and then Buf'Length > 0
                  and then Buf'Length <= Max_AEAD_Buf
                  and then AAD'First = 0
                  and then AAD'Length <= 32;

   procedure Decrypt_InPlace
     (Buf    : in out Byte_Seq;
      Status : out Boolean;
      Tag    : Bytes_16;
      N      : Bytes_12;
      K      : Bytes_32;
      AAD    : Byte_Seq)
   with Global => null,
        Pre    => Buf'Last < N32'Last
                  and then Buf'Length > 0
                  and then Buf'Length <= Max_AEAD_Buf
                  and then AAD'First = 0
                  and then AAD'Length <= 32,
        Post   => (if not Status then (for all I in Buf'Range => Buf (I) = 0));

end SPARKTLS.ChaCha20;
