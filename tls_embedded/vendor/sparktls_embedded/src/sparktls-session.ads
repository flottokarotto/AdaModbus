--  SPARKTLS.Session - Static zero-heap TLS 1.3 session state & record I/O

with Interfaces; use Interfaces;
with SPARKTLS.KEX;
with SPARKTLS.Profile;
with SPARKTLS.Records;
with SPARKTLS.Transcript;
with SPARKTLS.Wire;
with SPARKTLS.X509;

package SPARKTLS.Session with
   SPARK_Mode => On
is
   type DER_Ref is access constant Byte_Seq;
   type Trust_Store_Ref is access constant X509.Trust_Store;

   type Identity_Config is record
      Enabled      : Boolean := False;
      Leaf_DER     : DER_Ref := null;
      Interm_DER   : DER_Ref := null;
      Ed25519_Seed : Bytes_32 := (others => 0);
   end record;

   type Role_Kind is (Role_None, Role_Client, Role_Server);

   type Handshake_State is
     (HS_None,
      --  Client states
      HS_Client_Start,
      HS_Client_Send_CH,
      HS_Client_Wait_SH,
      HS_Client_Wait_EE,
      HS_Client_Wait_Cert_Or_CR,
      HS_Client_Wait_Cert,
      HS_Client_Wait_CV,
      HS_Client_Wait_Fin,
      HS_Client_Send_Cert,
      HS_Client_Send_CV,
      HS_Client_Send_Fin,
      HS_Client_Fin_Flushed,
      --  Server states
      HS_Server_Wait_CH,
      HS_Server_Send_HRR,
      HS_Server_Send_SH,
      HS_Server_Send_EE,
      HS_Server_Send_CR,
      HS_Server_Send_Cert,
      HS_Server_Send_CV,
      HS_Server_Send_Fin,
      HS_Server_Wait_Client_Cert,
      HS_Server_Wait_Client_CV,
      HS_Server_Wait_Client_Fin,
      --  Terminal / steady states
      HS_Connected,
      HS_Closed,
      HS_Error,
      HS_Dropped);

   type TLS_Session is record
      Role              : Role_Kind := Role_None;
      State             : Handshake_State := HS_None;
      Last_Alert        : Alert_Code := Alert_None;

      --  Negotiated parameters
      Suite             : Cipher_Suite := Suite_None;
      Group             : KEX_Group := Group_None;
      Peer_Record_Limit : N32 range 63 .. Profile.Max_Record_Plaintext :=
        Profile.Max_Record_Plaintext;
      Negotiated_ALPN   : ALPN_Type;

      --  Callbacks & identity/verification config
      Rng               : Random_Fn := null;
      Get_Time          : Time_Fn := null;
      Verify            : Verify_Mode := Verify_Chain;
      Trust             : Trust_Store_Ref := null;
      Pinned_PK         : Bytes_32 := (others => 0);
      Hostname          : Hostname_Type;
      Offer_ALPN        : ALPN_Type;
      Offer_AES_GCM     : Boolean := True;
      Require_Client_Auth : Boolean := False;
      Local_ID          : Identity_Config;

      --  I/O record buffers (in-place plaintext inside In_Buf saves 2 KB RAM)
      In_Buf            : Records.Record_Buffer := (others => 0);
      In_Len            : N32 range 0 .. Records.Max_Record_Wire := 0;
      App_Plain_First   : N32 range 0 .. Records.Max_Record_Wire := 0;
      App_Plain_Len     : N32 range 0 .. Records.Max_Record_Wire := 0;
      Pending_Shift_From : N32 range 0 .. Records.Max_Record_Wire := 0;
      Pending_Shift_Len  : N32 range 0 .. Records.Max_Record_Wire := 0;

      Out_Buf           : Records.Record_Buffer := (others => 0);
      Out_Off           : N32 range 0 .. Records.Max_Record_Wire := 0;
      Out_Len           : N32 range 0 .. Records.Max_Record_Wire := 0;

      --  Reusable handshake scratch buffer (used for HS_In or HS_Out, never both)
      HS_Scratch        : Wire.Handshake_Buffer := (others => 0);
      HS_In_Len         : N32 range 0 .. Profile.Max_Handshake_Msg := 0;
      HS_Out_Off        : N32 range 0 .. Profile.Max_Handshake_Msg := 0;
      HS_Out_Len        : N32 range 0 .. Profile.Max_Handshake_Msg := 0;

      --  Handshake state & crypto
      Transcript        : SPARKTLS.Transcript.Transcript_State;
      KEX_Ctx           : KEX.KEX_State;
      Read_Keys         : Records.Traffic_Keys;
      Write_Keys        : Records.Traffic_Keys;

      Client_Session_ID : Bytes_32 := (others => 0);
      Session_ID_Len    : N32 range 0 .. 32 := 0;
      HRR_Sent_Or_Seen  : Boolean := False;
      Client_Auth_Req   : Boolean := False;
      CR_Context        : Byte_Seq (0 .. 255) := (others => 0);
      CR_Context_Len    : N32 range 0 .. 255 := 0;
      Peer_Leaf_PK      : Bytes_32 := (others => 0);

      --  Secrets (scrubbed on handshake completion / Drop / error)
      HS_Secret         : Bytes_32 := (others => 0);
      Master_Secret     : Bytes_32 := (others => 0);
      Client_HS_Secret  : Bytes_32 := (others => 0);
      Server_HS_Secret  : Bytes_32 := (others => 0);
      Client_App_Secret : Bytes_32 := (others => 0);
      Server_App_Secret : Bytes_32 := (others => 0);

      Local_Closed      : Boolean := False;
      Peer_Closed       : Boolean := False;
   end record;

   function Session_Invariant (S : TLS_Session) return Boolean is
     (S.Out_Off <= S.Out_Len
      and then S.HS_Out_Off <= S.HS_Out_Len
      and then S.Pending_Shift_From <= Records.Max_Record_Wire
      and then S.Pending_Shift_Len <= Records.Max_Record_Wire - S.Pending_Shift_From
      and then (if S.App_Plain_Len > 0 then
                   S.App_Plain_First <= Records.Max_Record_Wire - S.App_Plain_Len));

   procedure Init_Empty (S : out TLS_Session)
   with Global => null,
        Post   => Session_Invariant (S);

   ----------------------------------------------------------------------------
   --  Shared transport-agnostische Buffer- & Post-Handshake-Operationen
   ----------------------------------------------------------------------------

   --  Feed incoming transport ciphertext bytes into S.In_Buf.
   procedure Feed_Input
     (S        : in out TLS_Session;
      Data     : Byte_Seq;
      Consumed : out N32)
   with Global => null,
        Pre    => Session_Invariant (S)
                  and then Data'Last < N32'Last,
        Post   => Session_Invariant (S);

   --  Check whether S has outgoing bytes ready for Drain_Output.
   function Has_Output (S : TLS_Session) return Boolean is
     (S.Out_Off < S.Out_Len);

   --  Drain outgoing ciphertext bytes from S.Out_Buf into Buf.
   procedure Drain_Output
     (S       : in out TLS_Session;
      Buf     : out Byte_Seq;
      Written : out N32)
   with Global => null,
        Pre    => Session_Invariant (S)
                  and then Buf'Last < N32'Last
                  and then Buf'Length > 0,
        Post   => Session_Invariant (S);

   --  Queue application plaintext (up to Peer_Record_Limit per record).
   procedure Write_Plaintext
     (S       : in out TLS_Session;
      Data    : Byte_Seq;
      Written : out N32;
      OK      : out Boolean)
   with Global => null,
        Pre    => Session_Invariant (S)
                  and then Data'Last < N32'Last
                  and then Data'Length > 0,
        Post   => Session_Invariant (S);

   --  Read decrypted application plaintext from S.
   procedure Read_Plaintext
     (S    : in out TLS_Session;
      Buf  : out Byte_Seq;
      Read : out N32)
   with Global => null,
        Pre    => Session_Invariant (S)
                  and then Buf'Last < N32'Last
                  and then Buf'Length > 0,
        Post   => Session_Invariant (S);

   --  Queue close_notify alert and begin orderly shutdown.
   procedure Close_Notify (S : in out TLS_Session)
   with Global => null,
        Pre    => Session_Invariant (S),
        Post   => Session_Invariant (S);

   --  Idempotent full wipe of all key material, secrets, and buffers.
   procedure Drop (S : in out TLS_Session)
   with Global => null,
        Post   => Session_Invariant (S);

   ----------------------------------------------------------------------------
   --  Internal helpers shared by Client and Server
   ----------------------------------------------------------------------------

   procedure Fail_With_Alert
     (S            : in out TLS_Session;
      Alert        : Alert_Code;
      Send_Alert   : Boolean := True)
   with Global => null,
        Pre    => Session_Invariant (S),
        Post   => Session_Invariant (S);

   procedure Flush_Handshake_Out
     (S         : in out TLS_Session;
      Encrypted : Boolean;
      Done      : out Boolean;
      OK        : out Boolean)
   with Global => null,
        Pre    => Session_Invariant (S),
        Post   => Session_Invariant (S);

   procedure Queue_Plain_Record
     (S          : in out TLS_Session;
      Outer_Type : Byte;
      Payload    : Byte_Seq;
      OK         : out Boolean)
   with Global => null,
        Pre    => Session_Invariant (S)
                  and then Payload'Last < N32'Last
                  and then Payload'Length > 0
                  and then Payload'Length <= Profile.Max_Record_Plaintext,
        Post   => Session_Invariant (S);

   procedure Queue_Encrypted_Record
     (S          : in out TLS_Session;
      Inner_Type : Byte;
      Plain      : Byte_Seq;
      OK         : out Boolean)
   with Global => null,
        Pre    => Session_Invariant (S)
                  and then S.Write_Keys.Active
                  and then Plain'Last < N32'Last
                  and then Plain'Length <= Profile.Max_Record_Plaintext,
        Post   => Session_Invariant (S);

   --  Pull next complete TLS record from S.In_Buf.
   --  Returns Has_Rec => True if a full record is available (and decrypted if Encrypted).
   --  Automatically skips valid middlebox ChangeCipherSpec during handshake.
   procedure Poll_Record
     (S          : in out TLS_Session;
      Encrypted  : Boolean;
      Has_Rec    : out Boolean;
      Rec_Type   : out Byte;
      Plain_Len  : out N32;
      Act        : out Action)
   with Global => null,
        Pre    => Session_Invariant (S),
        Post   => Session_Invariant (S)
                  and then (if Has_Rec then
                               Plain_Len <= Profile.Max_Record_Plaintext
                               and then 5 + Plain_Len <= Records.Max_Record_Wire
                               and then S.Out_Off = S.Out_Off'Old
                               and then S.Out_Len = S.Out_Len'Old
                               and then S.App_Plain_Len = S.App_Plain_Len'Old);

   --  Consume pending Pending_Shift inside In_Buf after copying decrypted data out.
   procedure Shift_In_Buf (S : in out TLS_Session; From_Pos, Rem_Len : N32)
   with Global => null,
        Pre    => Session_Invariant (S)
                  and then From_Pos <= Records.Max_Record_Wire
                  and then Rem_Len <= Records.Max_Record_Wire - From_Pos,
        Post   => Session_Invariant (S);

   --  Shift consumed bytes out of HS_Scratch.
   procedure Shift_HS_Scratch (S : in out TLS_Session; Consumed : N32)
   with Global => null,
        Pre    => Session_Invariant (S) and then Consumed <= S.HS_In_Len,
        Post   => Session_Invariant (S);

   --  Append bytes into HS_Scratch (for incoming handshake reassembly).
   procedure Append_HS_In
     (S    : in out TLS_Session;
      Data : Byte_Seq;
      OK   : out Boolean)
   with Global => null,
        Pre    => Session_Invariant (S) and then Data'Last < N32'Last,
        Post   => Session_Invariant (S);

   --  Reassemble and return the next complete TLS handshake message into HS_Scratch.
   procedure Read_Next_HS_Msg
     (S         : in out TLS_Session;
      Encrypted : Boolean;
      Has_Msg   : out Boolean;
      Msg_Type  : out Byte;
      Tot_Len   : out N32;
      Act       : out Action)
   with Global => null,
        Pre    => Session_Invariant (S),
        Post   => Session_Invariant (S)
                  and then (if Has_Msg then
                               Tot_Len >= 4
                               and then Tot_Len <= S.HS_In_Len
                               and then Tot_Len <= Profile.Max_Handshake_Msg);

   --  Process connected steady-state records (AppData, Alerts, KeyUpdate, NewSessionTicket).
   procedure Advance_Connected
     (S   : in out TLS_Session;
      Act : out Action)
   with Global => null,
        Pre    => Session_Invariant (S),
        Post   => Session_Invariant (S);

   --  Helper to populate Cert_Chain_Array from Identity_Config (with SPARK_Mode => Off
   --  only for reading access-to-constant DER_Ref if needed, or SPARK-compatible).
   procedure Build_Local_Certificate_Msg
     (S       : in out TLS_Session;
      Context : Byte_Seq;
      OK      : out Boolean)
   with Global => null,
        Pre    => Session_Invariant (S)
                  and then Context'Last < N32'Last
                  and then Context'Length <= 255
                  and then (if Context'Length > 0 then Context'First = 0),
        Post   => Session_Invariant (S);

   --  Helper to call S.Rng cleanly.
   procedure Get_Random_Bytes
     (S   : TLS_Session;
      Buf : out Byte_Seq;
      OK  : out Boolean)
   with Global => null,
        Pre    => Buf'Last < N32'Last and then Buf'Length > 0;

   --  Helper to call optional S.Get_Time cleanly.
   procedure Get_Current_Time
     (S       : TLS_Session;
      Has_Now : out Boolean;
      Now     : out X509.Date_Time)
   with Global => null;

end SPARKTLS.Session;
