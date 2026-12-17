with SPARKTLS.Crypto;

package body SPARKTLS.KEX with
   SPARK_Mode => On
is

   procedure Init (S : out KEX_State) is
   begin
      S.X25519_SK  := (others => 0);
      S.X25519_PK  := (others => 0);
      S.Has_X25519 := False;
   end Init;

   procedure Wipe (S : in out KEX_State) is
   begin
      Crypto.Sanitize (S.X25519_SK);
      Crypto.Sanitize (S.X25519_PK);
      S.Has_X25519 := False;
   end Wipe;

   procedure Client_Generate
     (S         : in out KEX_State;
      Group     : KEX_Group;
      Rand      : Byte_Seq;
      Share     : out Client_Share_Buf;
      Share_Len : out N32;
      OK        : out Boolean)
   is
   begin
      Share := (others => 0);
      Share_Len := 0;
      if Group /= Group_X25519 then
         OK := False;
         return;
      end if;
      for I in Bytes_32'Range loop
         S.X25519_SK (I) := Rand (I);
      end loop;
      Crypto.X25519_Keypair (S.X25519_SK, S.X25519_PK);
      S.Has_X25519 := True;
      Share := S.X25519_PK;
      Share_Len := 32;
      OK := True;
   end Client_Generate;

   procedure Client_Finish
     (S          : in out KEX_State;
      Group      : KEX_Group;
      Peer_Share : Byte_Seq;
      Shared     : out Shared_Secret_Buf;
      Shared_Len : out N32;
      OK         : out Boolean)
   is
      Peer_PK : Bytes_32;
   begin
      Shared := (others => 0);
      Shared_Len := 0;
      if Group /= Group_X25519
         or else not S.Has_X25519
         or else Peer_Share'Length /= 32
      then
         OK := False;
         return;
      end if;
      for I in Bytes_32'Range loop
         Peer_PK (I) := Peer_Share (Peer_Share'First + I);
      end loop;
      Crypto.X25519_Shared (S.X25519_SK, Peer_PK, Shared, OK);
      if OK then
         Shared_Len := 32;
      end if;
   end Client_Finish;

   procedure Server_Respond
     (Group        : KEX_Group;
      Client_Share : Byte_Seq;
      Rand         : Byte_Seq;
      Server_Share : out Server_Share_Buf;
      Share_Len    : out N32;
      Shared       : out Shared_Secret_Buf;
      Shared_Len   : out N32;
      OK           : out Boolean)
   is
      SK      : Bytes_32;
      PK      : Bytes_32;
      Peer_PK : Bytes_32;
   begin
      Server_Share := (others => 0);
      Share_Len := 0;
      Shared := (others => 0);
      Shared_Len := 0;
      if Group /= Group_X25519 or else Client_Share'Length /= 32 then
         OK := False;
         return;
      end if;
      for I in Bytes_32'Range loop
         SK (I) := Rand (I);
         Peer_PK (I) := Client_Share (Client_Share'First + I);
      end loop;
      Crypto.X25519_Keypair (SK, PK);
      Crypto.X25519_Shared (SK, Peer_PK, Shared, OK);
      Crypto.Sanitize (SK);
      if OK then
         Server_Share := PK;
         Share_Len := 32;
         Shared_Len := 32;
      end if;
   end Server_Respond;

end SPARKTLS.KEX;
