with Interfaces; use Interfaces;
with SPARKNaCl;
with SPARKNaCl.Core;
with SPARKNaCl.Stream;
with SPARKNaCl.MAC;
with SPARKTLSCrypto.Poly1305;

package body SPARKTLS.ChaCha20 with
   SPARK_Mode => On
is

   function Pad16_Len (Len : N32) return N32
   with Post => Pad16_Len'Result < 16
   is
      R : constant N32 := Len mod 16;
   begin
      if R = 0 then
         return 0;
      else
         return 16 - R;
      end if;
   end Pad16_Len;

   procedure Write_LE64 (Buf : in out Byte_Seq; Pos : N32; Val : Unsigned_64)
   with Pre => Buf'First = 0 and then Pos <= Buf'Last and then Buf'Last - Pos >= 7
   is
      T : Unsigned_64 := Val;
   begin
      for I in N32 range 0 .. 7 loop
         Buf (Pos + I) := Byte (T mod 256);
         T := Shift_Right (T, 8);
      end loop;
   end Write_LE64;

   procedure Compute_Poly1305_Tag
     (Tag : out Bytes_16;
      C   : Byte_Seq;
      AAD : Byte_Seq;
      OTK : SPARKNaCl.MAC.Poly_1305_Key)
   with Pre => C'Last < N32'Last
               and then C'Length > 0
               and then C'Length <= Max_AEAD_Buf
               and then AAD'First = 0
               and then AAD'Length <= 32
   is
      AAD_Len  : constant N32 := N32 (AAD'Length);
      C_Len    : constant N32 := N32 (C'Length);
      AAD_Pad  : constant N32 := Pad16_Len (AAD_Len);
      C_Pad    : constant N32 := Pad16_Len (C_Len);
      Total    : constant N32 := AAD_Len + AAD_Pad + C_Len + C_Pad + 16;
      --  Max Total = 32 + 15 + (Max_Record_Plaintext + 1) + 15 + 16 <= Max_AEAD_Buf + 78
      Auth_Msg : Byte_Seq (0 .. Max_AEAD_Buf + 95) := (others => 0);
      Pos      : N32 := 0;
   begin
      if AAD_Len > 0 then
         for I in 0 .. AAD_Len - 1 loop
            Auth_Msg (Pos + I) := AAD (I);
         end loop;
      end if;
      Pos := Pos + AAD_Len + AAD_Pad;

      for I in 0 .. C_Len - 1 loop
         Auth_Msg (Pos + I) := C (C'First + I);
      end loop;
      Pos := Pos + C_Len + C_Pad;

      Write_LE64 (Auth_Msg, Pos, Unsigned_64 (AAD_Len));
      Write_LE64 (Auth_Msg, Pos + 8, Unsigned_64 (C_Len));

      SPARKTLSCrypto.Poly1305.Onetimeauth (Tag, Auth_Msg (0 .. Total - 1), OTK);
      SPARKNaCl.Sanitize (Auth_Msg);
   end Compute_Poly1305_Tag;

   procedure XOR_Keystream_InPlace
     (Buf : in out Byte_Seq;
      N   : SPARKNaCl.Core.ChaCha20_IETF_Nonce;
      K   : SPARKNaCl.Core.ChaCha20_Key)
   with Pre => Buf'Last < N32'Last
               and then Buf'Length > 0
               and then Buf'Length <= Max_AEAD_Buf
   is
      KS      : Bytes_64 := (others => 0);
      Pos     : N32 := 0;
      Counter : SPARKNaCl.U32 := 1;
      Rem_Len : N32;
      Chunk   : N32;
   begin
      while Pos < N32 (Buf'Length) loop
         pragma Loop_Invariant (Pos < N32 (Buf'Length));
         pragma Loop_Invariant (Pos mod 64 = 0);
         pragma Loop_Invariant (Counter = 1 + SPARKNaCl.U32 (Pos / 64));
         SPARKNaCl.Stream.ChaCha20_IETF (KS, N, K, Counter);
         Rem_Len := N32 (Buf'Length) - Pos;
         Chunk := (if Rem_Len >= 64 then 64 else Rem_Len);
         for I in 0 .. Chunk - 1 loop
            Buf (Buf'First + Pos + I) := Buf (Buf'First + Pos + I) xor KS (I);
         end loop;
         Pos := Pos + Chunk;
         Counter := Counter + 1;
      end loop;
      SPARKNaCl.Sanitize (KS);
   end XOR_Keystream_InPlace;

   procedure Encrypt_InPlace
     (Buf : in out Byte_Seq;
      Tag : out Bytes_16;
      N   : Bytes_12;
      K   : Bytes_32;
      AAD : Byte_Seq)
   is
      Key_Obj   : SPARKNaCl.Core.ChaCha20_Key;
      Nonce_Obj : constant SPARKNaCl.Core.ChaCha20_IETF_Nonce :=
        SPARKNaCl.Core.ChaCha20_IETF_Nonce (N);
      OTK_Bytes : Bytes_32 := (others => 0);
      OTK       : SPARKNaCl.MAC.Poly_1305_Key;
   begin
      SPARKNaCl.Core.Construct (Key_Obj, K);
      SPARKNaCl.Stream.ChaCha20_IETF (OTK_Bytes, Nonce_Obj, Key_Obj, 0);
      SPARKNaCl.MAC.Construct (OTK, OTK_Bytes);
      SPARKNaCl.Sanitize (OTK_Bytes);

      XOR_Keystream_InPlace (Buf, Nonce_Obj, Key_Obj);
      Compute_Poly1305_Tag (Tag, Buf, AAD, OTK);

      SPARKNaCl.MAC.Sanitize (OTK);
      SPARKNaCl.Core.Sanitize (Key_Obj);
   end Encrypt_InPlace;

   procedure Decrypt_InPlace
     (Buf    : in out Byte_Seq;
      Status : out Boolean;
      Tag    : Bytes_16;
      N      : Bytes_12;
      K      : Bytes_32;
      AAD    : Byte_Seq)
   is
      Key_Obj      : SPARKNaCl.Core.ChaCha20_Key;
      Nonce_Obj    : constant SPARKNaCl.Core.ChaCha20_IETF_Nonce :=
        SPARKNaCl.Core.ChaCha20_IETF_Nonce (N);
      OTK_Bytes    : Bytes_32 := (others => 0);
      OTK          : SPARKNaCl.MAC.Poly_1305_Key;
      Expected_Tag : Bytes_16 := (others => 0);
      Diff         : Byte := 0;
      Mask         : Byte;
   begin
      SPARKNaCl.Core.Construct (Key_Obj, K);
      SPARKNaCl.Stream.ChaCha20_IETF (OTK_Bytes, Nonce_Obj, Key_Obj, 0);
      SPARKNaCl.MAC.Construct (OTK, OTK_Bytes);
      SPARKNaCl.Sanitize (OTK_Bytes);

      Compute_Poly1305_Tag (Expected_Tag, Buf, AAD, OTK);
      for I in Bytes_16'Range loop
         Diff := Diff or (Expected_Tag (I) xor Tag (I));
      end loop;

      if Diff = 0 then
         XOR_Keystream_InPlace (Buf, Nonce_Obj, Key_Obj);
         Status := True;
      else
         --  Constant-shape full buffer zeroing on auth failure
         Mask := 0;
         for I in Buf'Range loop
            Buf (I) := Buf (I) and Mask;
            pragma Loop_Invariant
              (for all J in Buf'First .. I => Buf (J) = 0);
         end loop;
         Status := False;
      end if;

      SPARKNaCl.Sanitize (Expected_Tag);
      SPARKNaCl.MAC.Sanitize (OTK);
      SPARKNaCl.Core.Sanitize (Key_Obj);
   end Decrypt_InPlace;

end SPARKTLS.ChaCha20;
