--  SPARKTLS.Key_Schedule - TLS 1.3 Key Schedule (RFC 8446 Section 7, SHA-256)

package SPARKTLS.Key_Schedule with
   SPARK_Mode => On
is
   --  RFC 8446 Section 7.1: HKDF-Expand-Label(Secret, Label, Context, Length)
   procedure Expand_Label
     (PRK     : Bytes_32;
      Label   : String;
      Context : Byte_Seq;
      OKM     : out Byte_Seq)
   with Global => null,
        Pre    => Label'Length > 0
                  and then Label'Length <= 245
                  and then Context'Last < N32'Last
                  and then Context'Length <= 255
                  and then (if Context'Length > 0 then Context'First = 0)
                  and then OKM'First = 0
                  and then OKM'Last < N32'Last
                  and then OKM'Length > 0
                  and then OKM'Length <= 255;

   procedure Derive_Secret
     (PRK             : Bytes_32;
      Label           : String;
      Transcript_Hash : Bytes_32;
      Secret          : out Bytes_32)
   with Global => null,
        Pre    => Label'Length > 0 and then Label'Length <= 245;

   --  Early Secret = HKDF-Extract(0, PSK)
   procedure Derive_Early_Secret (PSK : Bytes_32; Early : out Bytes_32)
   with Global => null;

   --  Handshake Secret = HKDF-Extract(Derive-Secret(Early, "derived", ""), Shared)
   procedure Derive_Handshake_Secret
     (Early     : Bytes_32;
      Shared    : Byte_Seq;
      HS_Secret : out Bytes_32)
   with Global => null,
        Pre    => Shared'First = 0
                  and then Shared'Length > 0
                  and then Shared'Length <= 64;

   procedure Derive_HS_Traffic_Secrets
     (HS_Secret  : Bytes_32;
      Hello_Hash : Bytes_32;
      Client_HS  : out Bytes_32;
      Server_HS  : out Bytes_32)
   with Global => null;

   --  Master Secret = HKDF-Extract(Derive-Secret(HS, "derived", ""), 0^32)
   procedure Derive_Master_Secret
     (HS_Secret : Bytes_32;
      Master    : out Bytes_32)
   with Global => null;

   procedure Derive_App_Traffic_Secrets
     (Master     : Bytes_32;
      Fin_Hash   : Bytes_32;
      Client_App : out Bytes_32;
      Server_App : out Bytes_32)
   with Global => null;

   --  Key = 16 bytes for AES-128-GCM (padded to Bytes_32), 32 bytes for ChaCha20-Poly1305.
   procedure Derive_Traffic_Key_IV
     (Suite  : Cipher_Suite;
      Secret : Bytes_32;
      Key    : out Bytes_32;
      IV     : out Bytes_12)
   with Global => null,
        Pre    => Suite /= Suite_None;

   --  RFC 8446 Section 4.4.4: Finished key & verify_data
   procedure Derive_Finished_Key
     (Base_Secret  : Bytes_32;
      Finished_Key : out Bytes_32)
   with Global => null;

   procedure Compute_Verify_Data
     (Finished_Key    : Bytes_32;
      Transcript_Hash : Bytes_32;
      Verify_Data     : out Bytes_32)
   with Global => null;

   --  RFC 8446 Section 7.2: KeyUpdate next application traffic secret
   procedure Derive_Next_Traffic_Secret
     (Secret      : Bytes_32;
      Next_Secret : out Bytes_32)
   with Global => null;

end SPARKTLS.Key_Schedule;
