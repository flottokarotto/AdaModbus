--  SPARKTLS.Client - Modular TLS 1.3 Client (links zero server code)

with SPARKTLS.Session;

package SPARKTLS.Client with
   SPARK_Mode => On
is
   type Client_Config is record
      Rng           : Random_Fn := null;
      Get_Time      : Time_Fn := null;
      Verify        : Verify_Mode := Verify_Chain;
      Trust         : Session.Trust_Store_Ref := null;
      Pinned_PK     : Bytes_32 := (others => 0);
      Hostname      : Hostname_Type;
      ALPN          : ALPN_Type;
      Offer_AES_GCM : Boolean := True;
      Identity      : Session.Identity_Config;  --  Optional mTLS client identity
   end record;

   procedure Init
     (S      : out Session.TLS_Session;
      Config : Client_Config;
      OK     : out Boolean)
   with Global => null,
        Post   => Session.Session_Invariant (S);

   procedure Advance
     (S   : in out Session.TLS_Session;
      Act : out Action)
   with Global => null,
        Pre    => Session.Session_Invariant (S),
        Post   => Session.Session_Invariant (S);

   procedure Feed_Input
     (S        : in out Session.TLS_Session;
      Data     : Byte_Seq;
      Consumed : out N32) renames Session.Feed_Input;

   function Has_Output (S : Session.TLS_Session) return Boolean
     renames Session.Has_Output;

   procedure Drain_Output
     (S       : in out Session.TLS_Session;
      Buf     : out Byte_Seq;
      Written : out N32) renames Session.Drain_Output;

   procedure Write_Plaintext
     (S       : in out Session.TLS_Session;
      Data    : Byte_Seq;
      Written : out N32;
      OK      : out Boolean) renames Session.Write_Plaintext;

   procedure Read_Plaintext
     (S    : in out Session.TLS_Session;
      Buf  : out Byte_Seq;
      Read : out N32) renames Session.Read_Plaintext;

   procedure Close_Notify (S : in out Session.TLS_Session)
     renames Session.Close_Notify;

   procedure Drop (S : in out Session.TLS_Session)
     renames Session.Drop;

   function Negotiated_Suite (S : Session.TLS_Session) return Cipher_Suite is
     (S.Suite);

   function Negotiated_Group (S : Session.TLS_Session) return KEX_Group is
     (S.Group);

   function Last_Alert (S : Session.TLS_Session) return Alert_Code is
     (S.Last_Alert);

end SPARKTLS.Client;
