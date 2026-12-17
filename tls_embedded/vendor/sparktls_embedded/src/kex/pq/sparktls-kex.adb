with MLKEM;
with SPARKTLS.Crypto;

package body SPARKTLS.KEX with
   SPARK_Mode => On
is

   procedure Init (S : out KEX_State) is
   begin
      S.X25519_SK        := (others => 0);
      S.X25519_PK        := (others => 0);
      S.Has_X25519       := False;
      S.MLKEM_DK         := (others => 0);
      S.Hybrid_X25519_SK := (others => 0);
      S.Has_Hybrid       := False;
   end Init;

   procedure Wipe (S : in out KEX_State) is
   begin
      Crypto.Sanitize (S.X25519_SK);
      Crypto.Sanitize (S.X25519_PK);
      S.Has_X25519 := False;
      for I in S.MLKEM_DK'Range loop
         S.MLKEM_DK (I) := 0;
      end loop;
      Crypto.Sanitize (S.Hybrid_X25519_SK);
      S.Has_Hybrid := False;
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

      case Group is
         when Group_None =>
            OK := False;

         when Group_X25519 =>
            for I in Bytes_32'Range loop
               S.X25519_SK (I) := Rand (I);
            end loop;
            Crypto.X25519_Keypair (S.X25519_SK, S.X25519_PK);
            S.Has_X25519 := True;
            for I in Bytes_32'Range loop
               Share (I) := S.X25519_PK (I);
            end loop;
            Share_Len := 32;
            OK := True;

         when Group_X25519MLKEM768 =>
            declare
               D   : MLKEM.Bytes_32 := (others => 0);
               Z   : MLKEM.Bytes_32 := (others => 0);
               Key : MLKEM.ML_KEM_768.MLKEM_Key;
               XPK : Bytes_32;
            begin
               for I in 0 .. 31 loop
                  D (MLKEM.I32 (I)) := MLKEM.Byte (Rand (N32 (I)));
                  Z (MLKEM.I32 (I)) := MLKEM.Byte (Rand (N32 (32 + I)));
                  S.Hybrid_X25519_SK (N32 (I)) := Rand (N32 (64 + I));
               end loop;
               MLKEM.ML_KEM_768.MLKEM_KeyGen (D, Z, Key);
               for I in Key.EK'Range loop
                  Share (N32 (I)) := Byte (Key.EK (I));
               end loop;
               S.MLKEM_DK := Key.DK;
               Crypto.X25519_Keypair (S.Hybrid_X25519_SK, XPK);
               for I in Bytes_32'Range loop
                  Share (1184 + I) := XPK (I);
               end loop;
               --  Scrub temporary secrets
               for I in D'Range loop
                  D (I) := 0;
                  Z (I) := 0;
               end loop;
               for I in Key.DK'Range loop
                  Key.DK (I) := 0;
               end loop;
               S.Has_Hybrid := True;
               Share_Len := 1216;
               OK := True;
            end;
      end case;
   end Client_Generate;

   procedure Client_Finish
     (S          : in out KEX_State;
      Group      : KEX_Group;
      Peer_Share : Byte_Seq;
      Shared     : out Shared_Secret_Buf;
      Shared_Len : out N32;
      OK         : out Boolean)
   is
   begin
      Shared := (others => 0);
      Shared_Len := 0;

      case Group is
         when Group_None =>
            OK := False;

         when Group_X25519 =>
            declare
               Peer_PK : Bytes_32;
               SS      : Bytes_32;
            begin
               if not S.Has_X25519 or else Peer_Share'Length /= 32 then
                  OK := False;
                  return;
               end if;
               for I in Bytes_32'Range loop
                  Peer_PK (I) := Peer_Share (Peer_Share'First + I);
               end loop;
               Crypto.X25519_Shared (S.X25519_SK, Peer_PK, SS, OK);
               if OK then
                  for I in Bytes_32'Range loop
                     Shared (I) := SS (I);
                  end loop;
                  Shared_Len := 32;
               end if;
               Crypto.Sanitize (SS);
            end;

         when Group_X25519MLKEM768 =>
            declare
               CT      : MLKEM.ML_KEM_768.Ciphertext := (others => 0);
               ML_SS   : MLKEM.Bytes_32 := (others => 0);
               Peer_PK : Bytes_32;
               X_SS    : Bytes_32;
               X_OK    : Boolean := False;
            begin
               if not S.Has_Hybrid or else Peer_Share'Length /= 1120 then
                  OK := False;
                  return;
               end if;
               if not MLKEM.ML_KEM_768.DK_Valid_For_Decaps (S.MLKEM_DK) then
                  OK := False;
                  return;
               end if;
               for I in CT'Range loop
                  CT (I) := MLKEM.Byte (Peer_Share (Peer_Share'First + N32 (I)));
               end loop;
               for I in Bytes_32'Range loop
                  Peer_PK (I) := Peer_Share (Peer_Share'First + 1088 + I);
               end loop;
               MLKEM.ML_KEM_768.MLKEM_Decaps (CT, S.MLKEM_DK, ML_SS);
               Crypto.X25519_Shared (S.Hybrid_X25519_SK, Peer_PK, X_SS, X_OK);
               if X_OK then
                  for I in 0 .. 31 loop
                     Shared (N32 (I)) := Byte (ML_SS (MLKEM.I32 (I)));
                     Shared (N32 (32 + I)) := X_SS (N32 (I));
                  end loop;
                  Shared_Len := 64;
                  OK := True;
               else
                  OK := False;
               end if;
               for I in ML_SS'Range loop
                  ML_SS (I) := 0;
               end loop;
               Crypto.Sanitize (X_SS);
            end;
      end case;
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
   begin
      Server_Share := (others => 0);
      Share_Len := 0;
      Shared := (others => 0);
      Shared_Len := 0;

      case Group is
         when Group_None =>
            OK := False;

         when Group_X25519 =>
            declare
               SK      : Bytes_32;
               PK      : Bytes_32;
               Peer_PK : Bytes_32;
               SS      : Bytes_32;
            begin
               if Client_Share'Length /= 32 then
                  OK := False;
                  return;
               end if;
               for I in Bytes_32'Range loop
                  SK (I) := Rand (I);
                  Peer_PK (I) := Client_Share (Client_Share'First + I);
               end loop;
               Crypto.X25519_Keypair (SK, PK);
               Crypto.X25519_Shared (SK, Peer_PK, SS, OK);
               Crypto.Sanitize (SK);
               if OK then
                  for I in Bytes_32'Range loop
                     Server_Share (I) := PK (I);
                     Shared (I) := SS (I);
                  end loop;
                  Share_Len := 32;
                  Shared_Len := 32;
               end if;
               Crypto.Sanitize (SS);
            end;

         when Group_X25519MLKEM768 =>
            declare
               EK      : MLKEM.ML_KEM_768.MLKEM_Encapsulation_Key := (others => 0);
               M_Rand  : MLKEM.Bytes_32 := (others => 0);
               ML_SS   : MLKEM.Bytes_32 := (others => 0);
               CT      : MLKEM.ML_KEM_768.Ciphertext := (others => 0);
               X_SK    : Bytes_32 := (others => 0);
               X_PK    : Bytes_32 := (others => 0);
               Peer_PK : Bytes_32 := (others => 0);
               X_SS    : Bytes_32 := (others => 0);
               X_OK    : Boolean := False;
            begin
               if Client_Share'Length /= 1216 then
                  OK := False;
                  return;
               end if;
               for I in EK'Range loop
                  EK (I) := MLKEM.Byte (Client_Share (Client_Share'First + N32 (I)));
               end loop;
               if not MLKEM.ML_KEM_768.EK_Valid_For_Encaps (EK) then
                  OK := False;
                  return;
               end if;
               for I in 0 .. 31 loop
                  M_Rand (MLKEM.I32 (I)) := MLKEM.Byte (Rand (N32 (I)));
                  X_SK (N32 (I)) := Rand (N32 (32 + I));
                  Peer_PK (N32 (I)) := Client_Share (Client_Share'First + 1184 + N32 (I));
               end loop;

               MLKEM.ML_KEM_768.MLKEM_Encaps (EK, M_Rand, ML_SS, CT);
               Crypto.X25519_Keypair (X_SK, X_PK);
               Crypto.X25519_Shared (X_SK, Peer_PK, X_SS, X_OK);

               for I in M_Rand'Range loop
                  M_Rand (I) := 0;
               end loop;
               Crypto.Sanitize (X_SK);

               if X_OK then
                  for I in CT'Range loop
                     Server_Share (N32 (I)) := Byte (CT (I));
                  end loop;
                  for I in Bytes_32'Range loop
                     Server_Share (1088 + I) := X_PK (I);
                     Shared (I) := Byte (ML_SS (MLKEM.I32 (I)));
                     Shared (32 + I) := X_SS (I);
                  end loop;
                  Share_Len := 1120;
                  Shared_Len := 64;
                  OK := True;
               else
                  OK := False;
               end if;

               for I in ML_SS'Range loop
                  ML_SS (I) := 0;
               end loop;
               Crypto.Sanitize (X_SS);
            end;
      end case;
   end Server_Respond;

end SPARKTLS.KEX;
