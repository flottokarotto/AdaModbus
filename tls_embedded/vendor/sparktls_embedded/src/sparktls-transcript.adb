package body SPARKTLS.Transcript with
   SPARK_Mode => On
is

   procedure Init (TS : out Transcript_State) is
   begin
      Crypto.SHA256_Init (TS.Ctx);
      TS.Has_Data := False;
      TS.HRR_Done := False;
   end Init;

   procedure Update (TS : in out Transcript_State; Data : Byte_Seq) is
   begin
      if Data'Length > 0 then
         Crypto.SHA256_Update (TS.Ctx, Data);
         TS.Has_Data := True;
      end if;
   end Update;

   procedure Current_Hash (TS : Transcript_State; Digest : out Bytes_32) is
      Tmp : Crypto.SHA256_Context := TS.Ctx;
   begin
      Crypto.SHA256_Final (Tmp, Digest);
   end Current_Hash;

   procedure Reset_For_HRR (TS : in out Transcript_State) is
      CH1_Hash : Bytes_32 := (others => 0);
      Msg_Hash : Byte_Seq (0 .. 35) := (others => 0);
   begin
      Current_Hash (TS, CH1_Hash);
      Msg_Hash (0) := 16#FE#;  --  HandshakeType message_hash (254)
      Msg_Hash (1) := 16#00#;
      Msg_Hash (2) := 16#00#;
      Msg_Hash (3) := 16#20#;  --  SHA-256 length = 32
      for I in Bytes_32'Range loop
         Msg_Hash (4 + I) := CH1_Hash (I);
      end loop;

      Crypto.SHA256_Init (TS.Ctx);
      Crypto.SHA256_Update (TS.Ctx, Msg_Hash);
      TS.Has_Data := True;
      TS.HRR_Done := True;
      Crypto.Sanitize (CH1_Hash);
      Crypto.Sanitize (Msg_Hash);
   end Reset_For_HRR;

   procedure Wipe (TS : in out Transcript_State) is
   begin
      Crypto.SHA256_Init (TS.Ctx);
      TS.Has_Data := False;
      TS.HRR_Done := False;
   end Wipe;

end SPARKTLS.Transcript;
