--  SPARKTLS.Transcript - Streaming SHA-256 handshake transcript (~112 B RAM)

with SPARKTLS.Crypto;

package SPARKTLS.Transcript with
   SPARK_Mode => On
is
   type Transcript_State is record
      Ctx      : Crypto.SHA256_Context;
      Has_Data : Boolean := False;
      HRR_Done : Boolean := False;
   end record;

   procedure Init (TS : out Transcript_State)
   with Global => null,
        Post   => not TS.Has_Data and then not TS.HRR_Done;

   procedure Update (TS : in out Transcript_State; Data : Byte_Seq)
   with Global => null,
        Pre    => Data'Last < N32'Last - 128,
        Post   => TS.HRR_Done = TS.HRR_Done'Old;

   --  Clone-and-finalize: leaves TS.Ctx intact so updates can continue.
   procedure Current_Hash (TS : Transcript_State; Digest : out Bytes_32)
   with Global => null;

   --  RFC 8446 Section 4.4.1:
   --  Replace transcript with message_hash = 0xFE 0x00 0x00 0x20 || Hash(CH1).
   procedure Reset_For_HRR (TS : in out Transcript_State)
   with Global => null,
        Pre    => not TS.HRR_Done,
        Post   => TS.Has_Data and then TS.HRR_Done;

   procedure Wipe (TS : in out Transcript_State)
   with Global => null;

end SPARKTLS.Transcript;
