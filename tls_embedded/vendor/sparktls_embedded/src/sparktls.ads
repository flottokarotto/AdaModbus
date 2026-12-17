--  SPARKTLS Embedded - Core public types, constants, and callbacks
--  100% Pure Ada 2022 / SPARK, ZFP/light runtime compatible (zero heap, zero tasking).

with Interfaces; use Interfaces;
with SPARKNaCl;

package SPARKTLS with
   SPARK_Mode => On
is
   subtype Byte is SPARKNaCl.Byte;
   subtype N32  is SPARKNaCl.N32;
   subtype I32  is SPARKNaCl.I32;
   subtype Byte_Seq is SPARKNaCl.Byte_Seq;

   subtype Bytes_12 is Byte_Seq (0 .. 11);
   subtype Bytes_16 is SPARKNaCl.Bytes_16;
   subtype Bytes_32 is SPARKNaCl.Bytes_32;
   subtype Bytes_64 is SPARKNaCl.Bytes_64;

   ----------------------------------------------------------------------------
   --  Negotiated cryptographic parameters
   ----------------------------------------------------------------------------

   type Cipher_Suite is
     (Suite_None,
      Suite_AES_128_GCM_SHA256,       --  0x1301
      Suite_ChaCha20_Poly1305_SHA256  --  0x1303
     );

   type KEX_Group is
     (Group_None,
      Group_X25519,         --  0x001D
      Group_X25519MLKEM768  --  0x11EC
     );

   type Signature_Scheme is
     (Sig_None,
      Sig_Ed25519  --  0x0807
     );

   ----------------------------------------------------------------------------
   --  TLS 1.3 Alerts (RFC 8446 Section 6.2)
   ----------------------------------------------------------------------------

   type Alert_Code is
     (Alert_None,
      Alert_Close_Notify,         --  0
      Alert_Unexpected_Message,   --  10
      Alert_Bad_Record_Mac,       --  20
      Alert_Record_Overflow,      --  22
      Alert_Handshake_Failure,    --  40
      Alert_Bad_Certificate,      --  42
      Alert_Certificate_Expired,  --  45
      Alert_Certificate_Unknown,  --  46
      Alert_Illegal_Parameter,    --  47
      Alert_Unknown_CA,           --  48
      Alert_Decode_Error,         --  50
      Alert_Decrypt_Error,        --  51
      Alert_Protocol_Version,     --  70
      Alert_Internal_Error,       --  80
      Alert_Missing_Extension,    --  109
      Alert_Unsupported_Extension,--  110
      Alert_Certificate_Required  --  116
     );

   function Alert_Wire_Value (A : Alert_Code) return Byte
   with Global => null;

   function Alert_From_Wire (B : Byte) return Alert_Code
   with Global => null;

   ----------------------------------------------------------------------------
   --  State machine actions
   ----------------------------------------------------------------------------

   type Action is
     (Act_Need_Input,
      Act_Has_Output,
      Act_Handshake_Done,
      Act_Plaintext_Ready,
      Act_Closed,
      Act_Error);

   ----------------------------------------------------------------------------
   --  Peer certificate verification mode
   ----------------------------------------------------------------------------

   type Verify_Mode is
     (Verify_Chain,      --  Validate X.509 Ed25519 chain against Trust_Store
      Verify_Pinned_PK,  --  Match leaf Ed25519 public key against Pinned_PK
      Verify_None);      --  Skip certificate verification (testing only)

   ----------------------------------------------------------------------------
   --  Hardware / platform callbacks (no OS dependencies in library)
   ----------------------------------------------------------------------------

   --  Hardware TRNG hook: fills Buf with cryptographically strong random bytes.
   --  Sets OK := False on RNG failure (aborts handshake and scrubs secrets).
   type Random_Fn is access procedure (Buf : out Byte_Seq; OK : out Boolean);

   --  Optional UTC wall-clock hook for certificate validity checks.
   --  If null, validity dates are not checked (for MCUs without an RTC).
   type Time_Fn is access procedure
     (Year   : out Natural;
      Month  : out Positive;
      Day    : out Positive;
      Hour   : out Natural;
      Minute : out Natural;
      Second : out Natural;
      OK     : out Boolean);

   ----------------------------------------------------------------------------
   --  Fixed-size SNI hostname and ALPN buffers (zero heap)
   ----------------------------------------------------------------------------

   Max_Hostname_Len : constant := 128;
   Max_ALPN_Len     : constant := 32;

   subtype Hostname_Buffer is Byte_Seq (0 .. Max_Hostname_Len - 1);
   type Hostname_Type is record
      Data : Hostname_Buffer := (others => 0);
      Len  : N32 range 0 .. Max_Hostname_Len := 0;
   end record;

   subtype ALPN_Buffer is Byte_Seq (0 .. Max_ALPN_Len - 1);
   type ALPN_Type is record
      Data : ALPN_Buffer := (others => 0);
      Len  : N32 range 0 .. Max_ALPN_Len := 0;
   end record;

   procedure Set_Hostname (H : out Hostname_Type; Name : String)
   with Global => null,
        Pre    => Name'Length <= Max_Hostname_Len;

   procedure Set_ALPN (A : out ALPN_Type; Proto : String)
   with Global => null,
        Pre    => Proto'Length <= Max_ALPN_Len;

   ----------------------------------------------------------------------------
   --  Protocol wire constants
   ----------------------------------------------------------------------------

   Suite_AES_128_GCM_Wire      : constant Unsigned_16 := 16#1301#;
   Suite_ChaCha20_Poly1305_Wire : constant Unsigned_16 := 16#1303#;

   Group_X25519_Wire           : constant Unsigned_16 := 16#001D#;
   Group_X25519MLKEM768_Wire   : constant Unsigned_16 := 16#11EC#;

   Sig_Ed25519_Wire            : constant Unsigned_16 := 16#0807#;

   TLS_12_Version_Wire         : constant Unsigned_16 := 16#0303#;
   TLS_13_Version_Wire         : constant Unsigned_16 := 16#0304#;

end SPARKTLS;
