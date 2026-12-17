--  SPARKTLS.Records - TLS 1.3 Record Layer (RFC 8446 Section 5 + RFC 8449)

with Interfaces; use Interfaces;
with SPARKTLS.AEAD;
with SPARKTLS.Profile;

package SPARKTLS.Records with
   SPARK_Mode => On
is
   Content_Change_Cipher_Spec : constant Byte := 20;  --  0x14
   Content_Alert              : constant Byte := 21;  --  0x15
   Content_Handshake          : constant Byte := 22;  --  0x16
   Content_Application_Data   : constant Byte := 23;  --  0x17

   Record_Header_Len  : constant N32 := 5;
   AEAD_Tag_Len       : constant N32 := 16;
   Max_Record_Wire    : constant N32 :=
     Record_Header_Len + Profile.Max_Record_Plaintext + 1 + AEAD_Tag_Len;

   --  RFC 8449 advertised record_size_limit includes the 1-byte inner ContentType.
   Local_Record_Size_Limit : constant Unsigned_16 :=
     Unsigned_16 (Profile.Max_Record_Plaintext + 1);

   subtype Record_Buffer is Byte_Seq (0 .. Max_Record_Wire - 1);

   type Traffic_Keys is record
      Active : Boolean := False;
      Ctx    : AEAD.Key_Context;
      IV     : Bytes_12 := (others => 0);
      Seq    : Unsigned_64 := 0;
   end record;

   function Keys_Ready (K : Traffic_Keys) return Boolean is
     (not K.Active or else AEAD.Is_Ready (K.Ctx));

   procedure Init_Keys (K : out Traffic_Keys)
   with Global => null,
        Post   => not K.Active;

   procedure Wipe_Keys (K : in out Traffic_Keys)
   with Global => null,
        Post   => not K.Active;

   procedure Install_Keys
     (K      : out Traffic_Keys;
      Suite  : Cipher_Suite;
      Secret : Bytes_32;
      OK     : out Boolean)
   with Global => null,
        Post   => (if OK then K.Active and then AEAD.Is_Ready (K.Ctx)
                   else not K.Active);

   --  Build an unencrypted TLS 1.3 record (CH, SH, HRR, CCS, or plaintext Alert).
   procedure Build_Plain_Record
     (Outer_Type : Byte;
      Payload    : Byte_Seq;
      Out_Buf    : out Record_Buffer;
      Out_Len    : out N32;
      OK         : out Boolean)
   with Global => null,
        Pre    => Payload'Last < N32'Last
                  and then Payload'Length > 0
                  and then Payload'Length <= Profile.Max_Record_Plaintext,
        Post   => (if OK then Out_Len > Record_Header_Len
                             and then Out_Len <= Max_Record_Wire);

   --  Encrypt and frame a TLS 1.3 inner record in Out_Buf.
   procedure Protect_Record
     (K          : in out Traffic_Keys;
      Inner_Type : Byte;
      Plain      : Byte_Seq;
      Out_Buf    : out Record_Buffer;
      Out_Len    : out N32;
      OK         : out Boolean)
   with Global => null,
        Pre    => K.Active
                  and then Plain'Last < N32'Last
                  and then Plain'Length <= Profile.Max_Record_Plaintext,
        Post   => (if OK then Out_Len >= Record_Header_Len + 1 + AEAD_Tag_Len
                             and then Out_Len <= Max_Record_Wire);

   --  Decrypt an incoming TLS 1.3 encrypted record in-place inside In_Buf.
   --  On success, plaintext resides in In_Buf (5 .. 5 + Plain_Len - 1).
   procedure Unprotect_Record
     (K          : in out Traffic_Keys;
      In_Buf     : in out Record_Buffer;
      Rec_Len    : N32;
      Inner_Type : out Byte;
      Plain_Len  : out N32;
      Alert      : out Alert_Code;
      OK         : out Boolean)
   with Global => null,
        Pre    => K.Active
                  and then Rec_Len >= Record_Header_Len + 1 + AEAD_Tag_Len
                  and then Rec_Len <= Max_Record_Wire,
        Post   => (if OK then Plain_Len <= Profile.Max_Record_Plaintext);

end SPARKTLS.Records;
