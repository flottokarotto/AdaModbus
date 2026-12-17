--  SPARKTLS.Wire - Pure-SPARK TLS 1.3 handshake message builder and parser

with Interfaces; use Interfaces;
with SPARKTLS.Profile;

package SPARKTLS.Wire with
   SPARK_Mode => On
is
   HS_Client_Hello        : constant Byte := 1;
   HS_Server_Hello        : constant Byte := 2;
   HS_New_Session_Ticket  : constant Byte := 4;
   HS_Encrypted_Ext       : constant Byte := 8;
   HS_Certificate         : constant Byte := 11;
   HS_Certificate_Request : constant Byte := 13;
   HS_Certificate_Verify  : constant Byte := 15;
   HS_Finished            : constant Byte := 20;
   HS_Key_Update          : constant Byte := 24;

   Ext_Server_Name          : constant Unsigned_16 := 16#0000#;
   Ext_Supported_Groups     : constant Unsigned_16 := 16#000A#;
   Ext_Signature_Algorithms : constant Unsigned_16 := 16#000D#;
   Ext_ALPN                 : constant Unsigned_16 := 16#0010#;
   Ext_Record_Size_Limit    : constant Unsigned_16 := 16#001C#;
   Ext_Supported_Versions   : constant Unsigned_16 := 16#002B#;
   Ext_Cookie               : constant Unsigned_16 := 16#002C#;
   Ext_Key_Share            : constant Unsigned_16 := 16#0033#;

   --  RFC 8446 Section 4.1.3 SHA-256("HelloRetryRequest")
   HRR_Magic_Random : constant Bytes_32 :=
     (16#CF#, 16#21#, 16#AD#, 16#74#, 16#E5#, 16#9A#, 16#61#, 16#11#,
      16#BE#, 16#1D#, 16#8C#, 16#02#, 16#1E#, 16#65#, 16#B8#, 16#91#,
      16#C2#, 16#A2#, 16#11#, 16#16#, 16#7A#, 16#BB#, 16#8C#, 16#5E#,
      16#07#, 16#9E#, 16#09#, 16#E2#, 16#C8#, 16#A8#, 16#33#, 16#9C#);

   subtype Handshake_Buffer is Byte_Seq (0 .. Profile.Max_Handshake_Msg - 1);

   ----------------------------------------------------------------------------
   --  Parsed message views (use spans into Msg buffer to avoid large copies)
   ----------------------------------------------------------------------------

   type Client_Hello_Info is record
      Valid                    : Boolean := False;
      Random                   : Bytes_32 := (others => 0);
      Session_ID               : Bytes_32 := (others => 0);
      Session_ID_Len           : N32 range 0 .. 32 := 0;
      Offers_AES_128_GCM       : Boolean := False;
      Offers_ChaCha20          : Boolean := False;
      Supports_TLS13           : Boolean := False;
      Supports_X25519          : Boolean := False;
      Supports_X25519MLKEM768  : Boolean := False;
      Supports_Ed25519         : Boolean := False;
      Has_X25519_Share         : Boolean := False;
      X25519_Share_First       : N32 := 0;
      Has_PQ_Share             : Boolean := False;
      PQ_Share_First           : N32 := 0;
      Has_Record_Size_Limit    : Boolean := False;
      Record_Size_Limit        : Unsigned_16 := 0;
      Has_SNI                  : Boolean := False;
      SNI_First                : N32 := 0;
      SNI_Len                  : N32 := 0;
      Has_ALPN                 : Boolean := False;
      ALPN_List_First          : N32 := 0;
      ALPN_List_Len            : N32 := 0;
   end record;

   type Server_Hello_Info is record
      Valid             : Boolean := False;
      Is_HRR            : Boolean := False;
      Random            : Bytes_32 := (others => 0);
      Session_ID        : Bytes_32 := (others => 0);
      Session_ID_Len    : N32 range 0 .. 32 := 0;
      Suite             : Cipher_Suite := Suite_None;
      Supports_TLS13    : Boolean := False;
      Selected_Group    : KEX_Group := Group_None;
      Key_Share_First   : N32 := 0;
      Key_Share_Len     : N32 := 0;
      Has_Cookie        : Boolean := False;
      Cookie_First      : N32 := 0;
      Cookie_Len        : N32 := 0;
   end record;

   type Encrypted_Ext_Info is record
      Valid                 : Boolean := False;
      Has_Record_Size_Limit : Boolean := False;
      Record_Size_Limit     : Unsigned_16 := 0;
      Has_ALPN              : Boolean := False;
      ALPN_First            : N32 := 0;
      ALPN_Len              : N32 := 0;
   end record;

   type Cert_Span is record
      First   : N32 := 0;
      Last    : N32 := 0;
      Present : Boolean := False;
   end record;

   type Cert_Span_Array is array (1 .. Profile.Max_Chain_Depth) of Cert_Span;

   type Certificate_Info is record
      Valid         : Boolean := False;
      Context_First : N32 := 0;
      Context_Len   : N32 := 0;
      Cert_Count    : Natural range 0 .. Profile.Max_Chain_Depth := 0;
      Certs         : Cert_Span_Array;
   end record;

   type Cert_Request_Info is record
      Valid            : Boolean := False;
      Context_First    : N32 := 0;
      Context_Len      : N32 := 0;
      Supports_Ed25519 : Boolean := False;
   end record;

   ----------------------------------------------------------------------------
   --  Integer serialization helpers
   ----------------------------------------------------------------------------

   function Read_U16 (Buf : Byte_Seq; Pos : N32) return Unsigned_16
   with Global => null,
        Pre    => Pos >= Buf'First
                  and then Pos <= Buf'Last
                  and then Buf'Last - Pos >= 1;

   function Read_U24 (Buf : Byte_Seq; Pos : N32) return N32
   with Global => null,
        Pre    => Pos >= Buf'First
                  and then Pos <= Buf'Last
                  and then Buf'Last - Pos >= 2,
        Post   => Read_U24'Result <= 16#FF_FFFF#;

   procedure Write_U16 (Buf : in out Byte_Seq; Pos : N32; Val : Unsigned_16)
   with Global => null,
        Pre    => Pos >= Buf'First
                  and then Pos <= Buf'Last
                  and then Buf'Last - Pos >= 1;

   procedure Write_U24 (Buf : in out Byte_Seq; Pos : N32; Val : N32)
   with Global => null,
        Pre    => Pos >= Buf'First
                  and then Pos <= Buf'Last
                  and then Buf'Last - Pos >= 2
                  and then Val <= 16#FF_FFFF#;

   ----------------------------------------------------------------------------
   --  ClientHello
   ----------------------------------------------------------------------------

   procedure Build_Client_Hello
     (Out_Buf           : out Handshake_Buffer;
      Out_Len           : out N32;
      Random            : Bytes_32;
      Session_ID        : Bytes_32;
      Session_ID_Len    : N32;
      Offer_AES_GCM     : Boolean;
      Hostname          : Hostname_Type;
      ALPN              : ALPN_Type;
      Record_Size_Limit : Unsigned_16;
      Offer_PQ_Group    : Boolean;
      Send_PQ_Share     : Boolean;
      PQ_Share          : Byte_Seq;
      Send_X25519_Share : Boolean;
      X25519_Share      : Bytes_32;
      Cookie            : Byte_Seq;
      OK                : out Boolean)
   with Global => null,
        Pre    => Session_ID_Len <= 32
                  and then (if Send_PQ_Share then
                               PQ_Share'First = 0 and then PQ_Share'Length = 1216)
                  and then Cookie'Last < N32'Last
                  and then (if Cookie'Length > 0 then Cookie'First = 0)
                  and then Cookie'Length <= 256,
        Post   => (if OK then Out_Len >= 4 and then Out_Len <= Profile.Max_Handshake_Msg
                   else Out_Len = 0);

   procedure Parse_Client_Hello
     (Msg   : Byte_Seq;
      Info  : out Client_Hello_Info;
      Alert : out Alert_Code)
   with Global => null,
        Pre    => Msg'First = 0 and then Msg'Length >= 4 and then Msg'Last < N32'Last,
        Post   => (if Info.Valid then
                     (if Info.Has_X25519_Share then
                         Info.X25519_Share_First <= Msg'Last
                         and then Msg'Last - Info.X25519_Share_First >= 31)
                     and then (if Info.Has_PQ_Share then
                                  Info.PQ_Share_First <= Msg'Last
                                  and then Msg'Last - Info.PQ_Share_First >= 1215)
                     and then (if Info.Has_Record_Size_Limit then
                                  Info.Record_Size_Limit >= 64)
                     and then (if Info.Has_SNI and then Info.SNI_Len > 0 then
                                  Info.SNI_First <= Msg'Last
                                  and then Info.SNI_Len - 1 <= Msg'Last - Info.SNI_First)
                     and then (if Info.Has_ALPN and then Info.ALPN_List_Len > 0 then
                                  Info.ALPN_List_First <= Msg'Last
                                  and then Info.ALPN_List_Len - 1 <= Msg'Last - Info.ALPN_List_First));

   ----------------------------------------------------------------------------
   --  ServerHello & HelloRetryRequest
   ----------------------------------------------------------------------------

   procedure Build_Server_Hello
     (Out_Buf        : out Handshake_Buffer;
      Out_Len        : out N32;
      Is_HRR         : Boolean;
      Random         : Bytes_32;
      Session_ID     : Bytes_32;
      Session_ID_Len : N32;
      Suite          : Cipher_Suite;
      Group          : KEX_Group;
      Key_Share      : Byte_Seq;
      OK             : out Boolean)
   with Global => null,
        Pre    => Session_ID_Len <= 32
                  and then Suite /= Suite_None
                  and then Group /= Group_None
                  and then (if not Is_HRR then
                               Key_Share'Last < N32'Last
                               and then Key_Share'First = 0
                               and then Key_Share'Length <= 1120),
        Post   => (if OK then Out_Len >= 4 and then Out_Len <= Profile.Max_Handshake_Msg
                   else Out_Len = 0);

   procedure Parse_Server_Hello
     (Msg   : Byte_Seq;
      Info  : out Server_Hello_Info;
      Alert : out Alert_Code)
   with Global => null,
        Pre    => Msg'First = 0 and then Msg'Length >= 4 and then Msg'Last < N32'Last,
        Post   => (if Info.Valid then
                     Info.Key_Share_Len <= 1120
                     and then (if not Info.Is_HRR and then Info.Key_Share_Len > 0 then
                                  Info.Key_Share_First <= Msg'Last
                                  and then Info.Key_Share_Len - 1 <= Msg'Last - Info.Key_Share_First)
                     and then (if Info.Has_Cookie and then Info.Cookie_Len > 0 then
                                  Info.Cookie_First <= Msg'Last
                                  and then Info.Cookie_Len - 1 <= Msg'Last - Info.Cookie_First
                                  and then Info.Cookie_Len <= 256));

   ----------------------------------------------------------------------------
   --  EncryptedExtensions
   ----------------------------------------------------------------------------

   procedure Build_Encrypted_Extensions
     (Out_Buf           : out Handshake_Buffer;
      Out_Len           : out N32;
      Record_Size_Limit : Unsigned_16;
      ALPN              : ALPN_Type;
      OK                : out Boolean)
   with Global => null,
        Post   => (if OK then Out_Len >= 4 and then Out_Len <= Profile.Max_Handshake_Msg
                   else Out_Len = 0);

   procedure Parse_Encrypted_Extensions
     (Msg   : Byte_Seq;
      Info  : out Encrypted_Ext_Info;
      Alert : out Alert_Code)
   with Global => null,
        Pre    => Msg'First = 0 and then Msg'Length >= 4 and then Msg'Last < N32'Last,
        Post   => (if Info.Valid then
                     (if Info.Has_Record_Size_Limit then
                         Info.Record_Size_Limit >= 64)
                     and then (if Info.Has_ALPN and then Info.ALPN_Len > 0 then
                                  Info.ALPN_First <= Msg'Last
                                  and then Info.ALPN_Len - 1 <= Msg'Last - Info.ALPN_First));

   ----------------------------------------------------------------------------
   --  CertificateRequest
   ----------------------------------------------------------------------------

   procedure Build_Certificate_Request
     (Out_Buf : out Handshake_Buffer;
      Out_Len : out N32;
      OK      : out Boolean)
   with Global => null,
        Post   => (if OK then Out_Len >= 4 and then Out_Len <= Profile.Max_Handshake_Msg
                   else Out_Len = 0);

   procedure Parse_Certificate_Request
     (Msg   : Byte_Seq;
      Info  : out Cert_Request_Info;
      Alert : out Alert_Code)
   with Global => null,
        Pre    => Msg'First = 0 and then Msg'Length >= 4 and then Msg'Last < N32'Last,
        Post   => (if Info.Valid and then Info.Context_Len > 0 then
                     Info.Context_First <= Msg'Last
                     and then Info.Context_Len - 1 <= Msg'Last - Info.Context_First
                     and then Info.Context_Len <= 255);

   ----------------------------------------------------------------------------
   --  Certificate (1 .. Max_Chain_Depth DER certificates)
   ----------------------------------------------------------------------------

   type Cert_DER_Entry is record
      Data : Byte_Seq (0 .. Profile.Max_Cert_DER - 1) := (others => 0);
      Len  : N32 range 0 .. Profile.Max_Cert_DER := 0;
   end record;

   type Cert_Chain_Array is array (1 .. Profile.Max_Chain_Depth) of Cert_DER_Entry;

   procedure Build_Certificate
     (Out_Buf     : out Handshake_Buffer;
      Out_Len     : out N32;
      Context     : Byte_Seq;
      Chain       : Cert_Chain_Array;
      Chain_Count : Natural;
      OK          : out Boolean)
   with Global => null,
        Pre    => Chain_Count <= Profile.Max_Chain_Depth
                  and then Context'Last < N32'Last
                  and then Context'Length <= 255
                  and then (if Context'Length > 0 then Context'First = 0),
        Post   => (if OK then Out_Len >= 4 and then Out_Len <= Profile.Max_Handshake_Msg
                   else Out_Len = 0);

   procedure Parse_Certificate
     (Msg   : Byte_Seq;
      Info  : out Certificate_Info;
      Alert : out Alert_Code)
   with Global => null,
        Pre    => Msg'First = 0 and then Msg'Length >= 4 and then Msg'Last < N32'Last,
        Post   => (if Info.Valid then
                     (for all I in 1 .. Info.Cert_Count =>
                        Info.Certs (I).Present
                        and then Info.Certs (I).First <= Info.Certs (I).Last
                        and then Info.Certs (I).Last <= Msg'Last)
                     and then (if Info.Context_Len > 0 then
                                  Info.Context_First <= Msg'Last
                                  and then Info.Context_Len - 1 <= Msg'Last - Info.Context_First
                                  and then Info.Context_Len <= 255));

   ----------------------------------------------------------------------------
   --  CertificateVerify & Finished & KeyUpdate
   ----------------------------------------------------------------------------

   procedure Build_Certificate_Verify_Input
     (Is_Server       : Boolean;
      Transcript_Hash : Bytes_32;
      TBS_Buf         : out Byte_Seq)
   with Global => null,
        Pre    => TBS_Buf'First = 0 and then TBS_Buf'Length = 130;

   procedure Build_Certificate_Verify
     (Out_Buf   : out Handshake_Buffer;
      Out_Len   : out N32;
      Signature : Bytes_64)
   with Global => null,
        Post   => Out_Len >= 4 and then Out_Len <= Profile.Max_Handshake_Msg;

   procedure Parse_Certificate_Verify
     (Msg       : Byte_Seq;
      Scheme    : out Signature_Scheme;
      Signature : out Bytes_64;
      Alert     : out Alert_Code)
   with Global => null,
        Pre    => Msg'First = 0 and then Msg'Length >= 4 and then Msg'Last < N32'Last;

   procedure Build_Finished
     (Out_Buf     : out Handshake_Buffer;
      Out_Len     : out N32;
      Verify_Data : Bytes_32)
   with Global => null,
        Post   => Out_Len >= 4 and then Out_Len <= Profile.Max_Handshake_Msg;

   procedure Parse_Finished
     (Msg         : Byte_Seq;
      Verify_Data : out Bytes_32;
      Alert       : out Alert_Code)
   with Global => null,
        Pre    => Msg'First = 0 and then Msg'Length >= 4 and then Msg'Last < N32'Last;

end SPARKTLS.Wire;
