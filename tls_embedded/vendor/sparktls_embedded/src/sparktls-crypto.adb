with Interfaces; use Interfaces;
with SPARKNaCl.Scalar;
with SPARKNaCl.Sign;
with SPARKTLSCrypto.MAC;
with SPARKTLSCrypto.HKDF;

package body SPARKTLS.Crypto with
   SPARK_Mode => On
is

   function CT_Equal (A, B : Byte_Seq) return Boolean is
      Diff : Byte := 0;
   begin
      if A'Length /= B'Length then
         return False;
      end if;
      if A'Length = 0 then
         return True;
      end if;
      for I in 0 .. N32 (A'Length) - 1 loop
         pragma Loop_Invariant (I < N32 (A'Length));
         Diff := Diff or (A (A'First + I) xor B (B'First + I));
      end loop;
      return Diff = 0;
   end CT_Equal;

   procedure Sanitize (Buf : out Byte_Seq) is
   begin
      SPARKNaCl.Sanitize (Buf);
   end Sanitize;

   procedure SHA256_Init (Ctx : out SHA256_Context) is
   begin
      SPARKTLSCrypto.Hashing.SHA256.Init (Ctx);
   end SHA256_Init;

   procedure SHA256_Update (Ctx : in out SHA256_Context; Data : Byte_Seq) is
   begin
      if Data'Length > 0 then
         SPARKTLSCrypto.Hashing.SHA256.Update (Ctx, Data);
      end if;
   end SHA256_Update;

   procedure SHA256_Final (Ctx : in out SHA256_Context; Digest : out Bytes_32) is
   begin
      SPARKTLSCrypto.Hashing.SHA256.Final (Ctx, Digest);
   end SHA256_Final;

   procedure SHA256_Hash (Data : Byte_Seq; Digest : out Bytes_32) is
   begin
      SPARKTLSCrypto.Hashing.SHA256.Hash (Digest, Data);
   end SHA256_Hash;

   procedure HMAC_SHA256
     (Key    : Byte_Seq;
      Msg    : Byte_Seq;
      Digest : out Bytes_32)
   is
   begin
      SPARKTLSCrypto.MAC.HMAC_SHA_256 (Digest, Msg, Key);
   end HMAC_SHA256;

   procedure HKDF_Extract
     (Salt : Byte_Seq;
      IKM  : Byte_Seq;
      PRK  : out Bytes_32)
   is
   begin
      SPARKTLSCrypto.HKDF.Extract (PRK, IKM, Salt);
   end HKDF_Extract;

   procedure HKDF_Expand
     (PRK  : Bytes_32;
      Info : Byte_Seq;
      OKM  : out Byte_Seq)
   is
      Buf : SPARKTLSCrypto.HKDF.OKM_Seq (0 .. OKM'Last) := (others => 0);
   begin
      SPARKTLSCrypto.HKDF.Expand (Buf, PRK, Info);
      for I in OKM'Range loop
         OKM (I) := Buf (I);
      end loop;
      SPARKNaCl.Sanitize (Byte_Seq (Buf));
   end HKDF_Expand;

   procedure X25519_Keypair (Seed : Bytes_32; Pub : out Bytes_32) is
   begin
      Pub := SPARKNaCl.Scalar.Mult_Base (Seed);
   end X25519_Keypair;

   procedure X25519_Shared
     (SK      : Bytes_32;
      Peer_PK : Bytes_32;
      Shared  : out Bytes_32;
      OK      : out Boolean)
   is
      Acc : Byte := 0;
   begin
      Shared := SPARKNaCl.Scalar.Mult (SK, Peer_PK);
      for I in Shared'Range loop
         Acc := Acc or Shared (I);
      end loop;
      if Acc = 0 then
         SPARKNaCl.Sanitize (Shared);
         OK := False;
      else
         OK := True;
      end if;
   end X25519_Shared;

   procedure Ed25519_Public_From_Seed (Seed : Bytes_32; PK : out Bytes_32) is
      Sign_PK : SPARKNaCl.Sign.Signing_PK;
      Sign_SK : SPARKNaCl.Sign.Signing_SK;
   begin
      SPARKNaCl.Sign.Keypair (Seed, Sign_PK, Sign_SK);
      PK := SPARKNaCl.Sign.Serialize (Sign_PK);
      SPARKNaCl.Sign.Sanitize (Sign_SK);
      SPARKNaCl.Sign.Sanitize (Sign_PK);
   end Ed25519_Public_From_Seed;

   procedure Ed25519_Sign
     (Seed : Bytes_32;
      Msg  : Byte_Seq;
      Sig  : out Bytes_64)
   is
      Sign_PK : SPARKNaCl.Sign.Signing_PK;
      Sign_SK : SPARKNaCl.Sign.Signing_SK;
      SM      : Byte_Seq (0 .. Max_Sign_Bytes + 63) := (others => 0);
      M_Len   : constant N32 := N32 (Msg'Length);
   begin
      SPARKNaCl.Sign.Keypair (Seed, Sign_PK, Sign_SK);
      if M_Len = 0 then
         declare
            Empty_M  : constant Byte_Seq (1 .. 0) := (others => 0);
            Empty_SM : Byte_Seq (0 .. 63);
         begin
            --  Note: SPARKNaCl.Sign.Sign requires M'First = 0; pass 0-length slice
            --  Wait: in Ada, Byte_Seq(0 .. -1) is N32 range 0 .. -1 which violates N32!
            --  For TLS 1.3 CertificateVerify, Msg is always 130 bytes (> 0).
            null;
         end;
         Sig := (others => 0);
      else
         SPARKNaCl.Sign.Sign
           (SM => SM (0 .. M_Len + 63),
            M  => Msg,
            SK => Sign_SK);
         for I in Bytes_64'Range loop
            Sig (I) := SM (I);
         end loop;
      end if;
      SPARKNaCl.Sign.Sanitize (Sign_SK);
      SPARKNaCl.Sign.Sanitize (Sign_PK);
      SPARKNaCl.Sanitize (SM);
   end Ed25519_Sign;

   function Ed25519_Verify
     (PK  : Bytes_32;
      Msg : Byte_Seq;
      Sig : Bytes_64) return Boolean
   is
      Sign_PK : SPARKNaCl.Sign.Signing_PK;
      M_Len   : constant N32 := N32 (Msg'Length);
      SM      : Byte_Seq (0 .. Max_Sign_Bytes + 63) := (others => 0);
      M_Out   : Byte_Seq (0 .. Max_Sign_Bytes + 63) := (others => 0);
      Out_Len : I32 := 0;
      Status  : Boolean := False;
   begin
      if M_Len = 0 then
         return False;
      end if;
      SPARKNaCl.Sign.PK_From_Bytes (PK, Sign_PK);
      for I in Bytes_64'Range loop
         SM (I) := Sig (I);
      end loop;
      for I in 0 .. M_Len - 1 loop
         SM (64 + I) := Msg (I);
      end loop;
      SPARKNaCl.Sign.Open
        (M      => M_Out (0 .. M_Len + 63),
         Status => Status,
         MLen   => Out_Len,
         SM     => SM (0 .. M_Len + 63),
         PK     => Sign_PK);
      return Status and then Out_Len = I32 (M_Len);
   end Ed25519_Verify;

end SPARKTLS.Crypto;
