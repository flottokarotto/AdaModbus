--  SPARKTLS.KEX - Hybrid X25519MLKEM768 + Classic X25519 (TLS_PQ_KEX=enabled)

with MLKEM.ML_KEM_768;

package SPARKTLS.KEX with
   SPARK_Mode => On
is
   Max_Client_Share_Len  : constant N32 := 1216;
   Max_Server_Share_Len  : constant N32 := 1120;
   Max_Shared_Secret_Len : constant N32 := 64;

   subtype Client_Share_Buf  is Byte_Seq (0 .. Max_Client_Share_Len - 1);
   subtype Server_Share_Buf  is Byte_Seq (0 .. Max_Server_Share_Len - 1);
   subtype Shared_Secret_Buf is Byte_Seq (0 .. Max_Shared_Secret_Len - 1);

   type KEX_State is private;

   procedure Init (S : out KEX_State)
   with Global => null;

   procedure Wipe (S : in out KEX_State)
   with Global => null;

   procedure Client_Generate
     (S         : in out KEX_State;
      Group     : KEX_Group;
      Rand      : Byte_Seq;
      Share     : out Client_Share_Buf;
      Share_Len : out N32;
      OK        : out Boolean)
   with Global => null,
        Pre    => Rand'First = 0
                  and then ((Group = Group_X25519 and then Rand'Length >= 32)
                            or else (Group = Group_X25519MLKEM768 and then Rand'Length >= 96));

   procedure Client_Finish
     (S          : in out KEX_State;
      Group      : KEX_Group;
      Peer_Share : Byte_Seq;
      Shared     : out Shared_Secret_Buf;
      Shared_Len : out N32;
      OK         : out Boolean)
   with Global => null,
        Pre    => Peer_Share'Last < N32'Last
                  and then Peer_Share'Length <= Max_Server_Share_Len,
        Post   => (if OK then Shared_Len > 0 and then Shared_Len <= Max_Shared_Secret_Len);

   procedure Server_Respond
     (Group        : KEX_Group;
      Client_Share : Byte_Seq;
      Rand         : Byte_Seq;
      Server_Share : out Server_Share_Buf;
      Share_Len    : out N32;
      Shared       : out Shared_Secret_Buf;
      Shared_Len   : out N32;
      OK           : out Boolean)
   with Global => null,
        Pre    => Client_Share'Last < N32'Last
                  and then Client_Share'Length <= Max_Client_Share_Len
                  and then Rand'First = 0
                  and then ((Group = Group_X25519 and then Rand'Length >= 32)
                            or else (Group = Group_X25519MLKEM768 and then Rand'Length >= 64)),
        Post   => (if OK then
                      Share_Len > 0 and then Share_Len <= Max_Server_Share_Len
                      and then Shared_Len > 0 and then Shared_Len <= Max_Shared_Secret_Len);

private
   type KEX_State is record
      X25519_SK     : Bytes_32 := (others => 0);
      X25519_PK     : Bytes_32 := (others => 0);
      Has_X25519    : Boolean := False;
      MLKEM_DK      : MLKEM.ML_KEM_768.MLKEM_Decapsulation_Key := (others => 0);
      Hybrid_X25519_SK : Bytes_32 := (others => 0);
      Has_Hybrid    : Boolean := False;
   end record;

end SPARKTLS.KEX;
