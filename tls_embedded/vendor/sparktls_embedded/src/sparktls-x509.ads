--  SPARKTLS.X509 - Minimal SPARK-verified X.509 DER parser & Ed25519 chain verifier

with Interfaces; use Interfaces;
with SPARKTLS.Profile;
with SPARKTLS.Wire;

package SPARKTLS.X509 with
   SPARK_Mode => On
is
   Max_DN_Len : constant N32 := 256;

   type Date_Time is record
      Year   : Natural := 0;
      Month  : Natural := 0;
      Day    : Natural := 0;
      Hour   : Natural := 0;
      Minute : Natural := 0;
      Second : Natural := 0;
   end record;

   function Is_Leap_Year (Y : Natural) return Boolean is
     ((Y mod 4 = 0 and then Y mod 100 /= 0) or else Y mod 400 = 0);

   function Days_In_Month (Y, M : Natural) return Natural is
     (case M is
         when 1 | 3 | 5 | 7 | 8 | 10 | 12 => 31,
         when 4 | 6 | 9 | 11              => 30,
         when 2                           => (if Is_Leap_Year (Y) then 29 else 28),
         when others                      => 0);

   function Is_Valid_Date_Time (T : Date_Time) return Boolean is
     (T.Month in 1 .. 12
      and then T.Day in 1 .. Days_In_Month (T.Year, T.Month)
      and then T.Hour <= 23
      and then T.Minute <= 59
      and then T.Second <= 59);

   function DT_Before (A, B : Date_Time) return Boolean is
     (A.Year < B.Year
      or else (A.Year = B.Year and then A.Month < B.Month)
      or else (A.Year = B.Year and then A.Month = B.Month and then A.Day < B.Day)
      or else (A.Year = B.Year and then A.Month = B.Month and then A.Day = B.Day
               and then A.Hour < B.Hour)
      or else (A.Year = B.Year and then A.Month = B.Month and then A.Day = B.Day
               and then A.Hour = B.Hour and then A.Minute < B.Minute)
      or else (A.Year = B.Year and then A.Month = B.Month and then A.Day = B.Day
               and then A.Hour = B.Hour and then A.Minute = B.Minute
               and then A.Second < B.Second));

   type Parsed_Cert is record
      Valid                 : Boolean := False;
      TBS_First             : N32 := 0;
      TBS_Len               : N32 := 0;
      Issuer_First          : N32 := 0;
      Issuer_Len            : N32 := 0;
      Subject_First         : N32 := 0;
      Subject_Len           : N32 := 0;
      Subject_CN_First      : N32 := 0;
      Subject_CN_Len        : N32 := 0;
      SAN_First             : N32 := 0;
      SAN_Len               : N32 := 0;
      Not_Before            : Date_Time;
      Not_After             : Date_Time;
      Has_Basic_Constraints : Boolean := False;
      Is_CA                 : Boolean := False;
      Has_Path_Len          : Boolean := False;
      Path_Len              : Natural := 0;
      Has_Key_Usage         : Boolean := False;
      Key_Usage_Byte0       : Byte := 0;
      Ext_Unknown_Critical  : Boolean := False;
      PK_Is_Ed25519         : Boolean := False;
      Public_Key            : Bytes_32 := (others => 0);
      Sig_Is_Ed25519        : Boolean := False;
      Signature             : Bytes_64 := (others => 0);
   end record;

   procedure Parse_Certificate
     (DER  : Byte_Seq;
      Cert : out Parsed_Cert;
      OK   : out Boolean)
   with Global => null,
        Pre    => DER'Last < N32'Last
                  and then DER'Length > 0
                  and then DER'Length <= Profile.Max_Cert_DER,
        Post   => (if OK then
                     Cert.Valid
                     and then (if Cert.TBS_Len > 0 then
                                  Cert.TBS_First >= DER'First
                                  and then Cert.TBS_First <= DER'Last
                                  and then Cert.TBS_Len - 1 <= DER'Last - Cert.TBS_First)
                     and then (if Cert.Subject_Len > 0 then
                                  Cert.Subject_First >= DER'First
                                  and then Cert.Subject_First <= DER'Last
                                  and then Cert.Subject_Len - 1 <= DER'Last - Cert.Subject_First));

   ----------------------------------------------------------------------------
   --  Static Trust Store (1 .. Profile.Max_Trust_Roots CA anchors)
   ----------------------------------------------------------------------------

   type Trust_Anchor is record
      Present     : Boolean := False;
      Subject_Raw : Byte_Seq (0 .. Max_DN_Len - 1) := (others => 0);
      Subject_Len : N32 range 0 .. Max_DN_Len := 0;
      Public_Key  : Bytes_32 := (others => 0);
   end record;

   type Trust_Anchor_Array is array (1 .. Profile.Max_Trust_Roots) of Trust_Anchor;

   type Trust_Store is record
      Anchors : Trust_Anchor_Array;
      Count   : Natural range 0 .. Profile.Max_Trust_Roots := 0;
   end record;

   procedure Init_Trust_Store (Store : out Trust_Store)
   with Global => null;

   --  Parses a self-signed Ed25519 Root CA DER certificate, verifies its
   --  self-signature, and adds its Subject DN + Public Key to Store.
   procedure Add_Root_Cert
     (Store    : in out Trust_Store;
      Root_DER : Byte_Seq;
      OK       : out Boolean)
   with Global => null,
        Pre    => Root_DER'Last < N32'Last
                  and then Root_DER'Length > 0
                  and then Root_DER'Length <= Profile.Max_Cert_DER;

   --  Verify a TLS Certificate chain stored in Msg (at Info.Certs spans).
   --  On success, Leaf_PK receives the leaf's Ed25519 public key.
   procedure Verify_Peer_Chain
     (Msg               : Byte_Seq;
      Info              : Wire.Certificate_Info;
      Mode              : Verify_Mode;
      Store             : Trust_Store;
      Pinned_PK         : Bytes_32;
      Expected_Hostname : Hostname_Type;
      Has_Now           : Boolean;
      Now               : Date_Time;
      Leaf_PK           : out Bytes_32;
      Alert             : out Alert_Code;
      OK                : out Boolean)
   with Global => null,
        Pre    => Msg'First = 0
                  and then Msg'Last < N32'Last
                  and then Info.Valid
                  and then Info.Cert_Count >= 1
                  and then Info.Cert_Count <= Profile.Max_Chain_Depth;

end SPARKTLS.X509;
