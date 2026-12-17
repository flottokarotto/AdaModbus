--  SPARKTLS.Server - Modular TLS 1.3 Server (links zero client code)

with SPARKTLS.Session;

package SPARKTLS.Server with
   SPARK_Mode => On
is
   type Server_Config is record
      Rng                 : Random_Fn := null;
      Get_Time            : Time_Fn := null;
      Identity            : Session.Identity_Config;
      Require_Client_Auth : Boolean := False;
      Client_Verify       : Verify_Mode := Verify_Chain;
      Client_Trust        : Session.Trust_Store_Ref := null;
      Pinned_Client_PK    : Bytes_32 := (others => 0);
      ALPN                : ALPN_Type;
      Prefer_AES_GCM      : Boolean := False;
   end record;

   procedure Init
     (S      : out Session.TLS_Session;
      Config : Server_Config;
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

   function Negotiated_ALPN (S : Session.TLS_Session) return ALPN_Type is
     (S.Negotiated_ALPN);

   function Last_Alert (S : Session.TLS_Session) return Alert_Code is
     (S.Last_Alert);

end SPARKTLS.Server;
