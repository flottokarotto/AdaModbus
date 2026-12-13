-------------------------------------------------------------------------------
--  Copyright (c) 2026 Jon Andrew
--  SPDX-License-Identifier: BSD-3-Clause
--
--  Generic FIPS 204 ML-DSA body (Algorithms 1-3, 6-8, 20-28, 32-34).
-------------------------------------------------------------------------------

package body MLDSA.Generic_DSA
  with SPARK_Mode => On
is
   Gamma1 : constant I32 := (if Gamma1_Bits = 17 then 131_072 else 524_288);
   Beta   : constant I32 := I32 (Tau) * Eta;
   M_Max  : constant I32 := (if Gamma2 = 95_232 then 44 else 16);
   Magic  : constant U64 := (if Gamma2 = 95_232 then 22_549 else 8_199);

   package Decomp is new Generic_Decompose
     (Gamma2 => Gamma2,
      Magic  => Magic,
      M_Max  => M_Max);

   subtype K_Index is I32 range 0 .. K - 1;
   subtype L_Index is I32 range 0 .. L - 1;

   type Poly_Vec_K     is array (K_Index) of Poly_Zq;
   type Poly_Vec_L     is array (L_Index) of Poly_Zq;
   type NTT_Poly_Vec_K is array (K_Index) of NTT_Poly_Zq;
   type NTT_Poly_Vec_L is array (L_Index) of NTT_Poly_Zq;
   type NTT_Poly_Mat   is array (K_Index, L_Index) of NTT_Poly_Zq;
   type T1_Vec_K       is array (K_Index) of Poly_T1;
   type W1_Vec_K       is array (K_Index) of Poly_W1;
   type Hint_Vec_K     is array (K_Index) of Poly_Hints;

   subtype C_Tilde_Bytes_T is Byte_Seq (0 .. C_Tilde_Len - 1);
   subtype W1_Encoded_T    is Byte_Seq (0 .. K * W1_Poly_Bytes - 1);
   subtype Hint_Encoded_T  is Byte_Seq (0 .. I32 (Omega) + K - 1);

   --  Upper bound on signing rejection iterations: 8192 * L <= 57344 < 65536
   --  so U16 nonces never overflow and termination is statically guaranteed.
   Max_Sign_Attempts : constant := 8_192;

   ----------------------------------------------------------------------------
   --  Vector sanitisation helpers
   ----------------------------------------------------------------------------

   procedure Sanitize_Vec_K (V : out Poly_Vec_K)
     with No_Inline, Global => null
   is
   begin
      for I in K_Index loop
         Sanitize (V (I));
      end loop;
   end Sanitize_Vec_K;

   procedure Sanitize_Vec_L (V : out Poly_Vec_L)
     with No_Inline, Global => null
   is
   begin
      for I in L_Index loop
         Sanitize (V (I));
      end loop;
   end Sanitize_Vec_L;

   procedure Sanitize_NTT_Vec_K (V : out NTT_Poly_Vec_K)
     with No_Inline, Global => null
   is
   begin
      for I in K_Index loop
         Sanitize (V (I));
      end loop;
   end Sanitize_NTT_Vec_K;

   procedure Sanitize_NTT_Vec_L (V : out NTT_Poly_Vec_L)
     with No_Inline, Global => null
   is
   begin
      for I in L_Index loop
         Sanitize (V (I));
      end loop;
   end Sanitize_NTT_Vec_L;

   procedure Sanitize_Hints_K (V : out Hint_Vec_K)
     with No_Inline, Global => null
   is
   begin
      for I in K_Index loop
         Sanitize (V (I));
      end loop;
   end Sanitize_Hints_K;

   ----------------------------------------------------------------------------
   --  Parameter-dispatched pack/unpack helpers
   ----------------------------------------------------------------------------

   procedure Pack_Eta (S : in Poly_Zq; Out_B : out Byte_Seq)
     with Global => null,
          Pre    => Out_B'First = 0 and Out_B'Length = Eta_Poly_Bytes
   is
   begin
      if Eta = 2 then
         Pack_Eta2 (S, Out_B);
      else
         Pack_Eta4 (S, Out_B);
      end if;
   end Pack_Eta;

   procedure Unpack_Eta (In_B : in Byte_Seq; S : out Poly_Zq; Valid : out Boolean)
     with Global => null,
          Pre    => In_B'First = 0 and In_B'Length = Eta_Poly_Bytes
   is
   begin
      if Eta = 2 then
         Unpack_Eta2 (In_B, S, Valid);
      else
         Unpack_Eta4 (In_B, S, Valid);
      end if;
   end Unpack_Eta;

   procedure Pack_Z (Z : in Poly_Zq; Out_B : out Byte_Seq)
     with Global => null,
          Pre    => Out_B'First = 0 and Out_B'Length = Z_Poly_Bytes
   is
   begin
      if Gamma1_Bits = 17 then
         Pack_Z18 (Z, Out_B);
      else
         Pack_Z20 (Z, Out_B);
      end if;
   end Pack_Z;

   procedure Unpack_Z (In_B : in Byte_Seq; Z : out Poly_Zq)
     with Global => null,
          Pre    => In_B'First = 0 and In_B'Length = Z_Poly_Bytes
   is
   begin
      if Gamma1_Bits = 17 then
         Unpack_Z18 (In_B, Z);
      else
         Unpack_Z20 (In_B, Z);
      end if;
   end Unpack_Z;

   procedure Encode_W1 (W1 : in W1_Vec_K; Out_B : out W1_Encoded_T)
     with Global => null
   is
      Off : I32;
   begin
      Out_B := (others => 0);
      for I in K_Index loop
         Off := I * W1_Poly_Bytes;
         if Gamma2 = 95_232 then
            declare
               Chunk : Bytes_192;
            begin
               Pack_W1_6 (W1 (I), Chunk);
               Out_B (Off .. Off + 191) := Chunk;
            end;
         else
            declare
               Chunk : Bytes_128;
            begin
               Pack_W1_4 (W1 (I), Chunk);
               Out_B (Off .. Off + 127) := Chunk;
            end;
         end if;
      end loop;
   end Encode_W1;

   ----------------------------------------------------------------------------
   --  HintBitPack / HintBitUnpack (FIPS 204 Algorithms 20 & 21)
   ----------------------------------------------------------------------------

   procedure HintBitPack (H : in Hint_Vec_K; Y : out Hint_Encoded_T; OK : out Boolean)
     with Global => null
   is
      Idx : Natural := 0;
   begin
      Y := (others => 0);
      for I in K_Index loop
         pragma Loop_Invariant (Idx <= Omega);
         for J in Index_256 loop
            pragma Loop_Invariant (Idx <= Omega);
            if H (I) (J) = 1 then
               if Idx >= Omega then
                  OK := False;
                  return;
               end if;
               Y (I32 (Idx)) := Byte (J);
               Idx := Idx + 1;
            end if;
         end loop;
         Y (I32 (Omega) + I) := Byte (Idx);
      end loop;
      OK := True;
   end HintBitPack;

   procedure HintBitUnpack (Y : in Hint_Encoded_T; H : out Hint_Vec_K; OK : out Boolean)
     with Global => null
   is
      Idx   : Natural := 0;
      First : Natural;
      Limit : Natural;
   begin
      H := (others => (others => 0));
      for I in K_Index loop
         pragma Loop_Invariant (Idx <= Omega);
         Limit := Natural (Y (I32 (Omega) + I));
         if Limit < Idx or Limit > Omega then
            OK := False;
            return;
         end if;
         First := Idx;
         while Idx < Limit loop
            pragma Loop_Invariant (Idx in First .. Limit);
            pragma Loop_Variant (Increases => Idx);
            if Idx > First and then Y (I32 (Idx)) <= Y (I32 (Idx - 1)) then
               OK := False;
               return;
            end if;
            H (I) (Index_256 (Y (I32 (Idx)))) := 1;
            Idx := Idx + 1;
         end loop;
      end loop;

      for J in Natural range Idx .. Omega - 1 loop
         if Y (I32 (J)) /= 0 then
            OK := False;
            return;
         end if;
      end loop;
      OK := True;
   end HintBitUnpack;

   ----------------------------------------------------------------------------
   --  Key & Signature Encoding / Decoding (Algorithms 22-27)
   ----------------------------------------------------------------------------

   procedure PK_Encode (Rho : in Bytes_32; T1 : in T1_Vec_K; PK : out Public_Key)
     with Global => null
   is
      Chunk : Bytes_320;
      Off   : I32;
   begin
      PK := (others => 0);
      PK (0 .. 31) := Rho;
      for I in K_Index loop
         Pack_T1 (T1 (I), Chunk);
         Off := 32 + I * 320;
         PK (Off .. Off + 319) := Chunk;
      end loop;
   end PK_Encode;

   procedure PK_Decode (PK : in Public_Key; Rho : out Bytes_32; T1 : out T1_Vec_K)
     with Global => null
   is
      Chunk : Bytes_320;
      Off   : I32;
   begin
      Rho := PK (0 .. 31);
      for I in K_Index loop
         Off := 32 + I * 320;
         Chunk := PK (Off .. Off + 319);
         Unpack_T1 (Chunk, T1 (I));
      end loop;
   end PK_Decode;

   procedure SK_Encode
     (Rho   : in  Bytes_32;
      Key_K : in  Bytes_32;
      TR    : in  Bytes_64;
      S1    : in  Poly_Vec_L;
      S2    : in  Poly_Vec_K;
      T0    : in  Poly_Vec_K;
      SK    : out Secret_Key)
     with Global => null
   is
      Off       : I32;
      Eta_Chunk : Byte_Seq (0 .. Eta_Poly_Bytes - 1);
      T0_Chunk  : Bytes_416;
   begin
      SK := (others => 0);
      SK (0 .. 31)   := Rho;
      SK (32 .. 63)  := Key_K;
      SK (64 .. 127) := TR;

      Off := 128;
      for I in L_Index loop
         pragma Loop_Invariant (Off = 128 + I * Eta_Poly_Bytes);
         Pack_Eta (S1 (I), Eta_Chunk);
         SK (Off .. Off + Eta_Poly_Bytes - 1) := Eta_Chunk;
         Off := Off + Eta_Poly_Bytes;
      end loop;

      for I in K_Index loop
         pragma Loop_Invariant (Off = 128 + (L + I) * Eta_Poly_Bytes);
         Pack_Eta (S2 (I), Eta_Chunk);
         SK (Off .. Off + Eta_Poly_Bytes - 1) := Eta_Chunk;
         Off := Off + Eta_Poly_Bytes;
      end loop;

      for I in K_Index loop
         pragma Loop_Invariant (Off = 128 + (L + K) * Eta_Poly_Bytes + I * 416);
         Pack_T0 (T0 (I), T0_Chunk);
         SK (Off .. Off + 415) := T0_Chunk;
         Off := Off + 416;
      end loop;

      pragma Warnings (GNATprove, Off, "statement has no effect");
      pragma Warnings (GNATprove, Off, "unused assignment");
      pragma Warnings (GNATprove, Off, "*not used after the call");
      Sanitize (Eta_Chunk);
      Sanitize (T0_Chunk);
      pragma Warnings (GNATprove, On, "*not used after the call");
      pragma Warnings (GNATprove, On, "unused assignment");
      pragma Warnings (GNATprove, On, "statement has no effect");
   end SK_Encode;

   procedure SK_Decode
     (SK    : in  Secret_Key;
      Rho   : out Bytes_32;
      Key_K : out Bytes_32;
      TR    : out Bytes_64;
      S1    : out Poly_Vec_L;
      S2    : out Poly_Vec_K;
      T0    : out Poly_Vec_K;
      Valid : out Boolean)
     with Global => null
   is
      Off       : I32;
      Eta_Chunk : Byte_Seq (0 .. Eta_Poly_Bytes - 1);
      T0_Chunk  : Bytes_416;
      Poly_OK   : Boolean;
      All_OK    : Boolean := True;
   begin
      Rho   := SK (0 .. 31);
      Key_K := SK (32 .. 63);
      TR    := SK (64 .. 127);

      Off := 128;
      for I in L_Index loop
         pragma Loop_Invariant (Off = 128 + I * Eta_Poly_Bytes);
         Eta_Chunk := SK (Off .. Off + Eta_Poly_Bytes - 1);
         Unpack_Eta (Eta_Chunk, S1 (I), Poly_OK);
         All_OK := All_OK and Poly_OK;
         Off := Off + Eta_Poly_Bytes;
      end loop;

      for I in K_Index loop
         pragma Loop_Invariant (Off = 128 + (L + I) * Eta_Poly_Bytes);
         Eta_Chunk := SK (Off .. Off + Eta_Poly_Bytes - 1);
         Unpack_Eta (Eta_Chunk, S2 (I), Poly_OK);
         All_OK := All_OK and Poly_OK;
         Off := Off + Eta_Poly_Bytes;
      end loop;

      for I in K_Index loop
         pragma Loop_Invariant (Off = 128 + (L + K) * Eta_Poly_Bytes + I * 416);
         T0_Chunk := SK (Off .. Off + 415);
         Unpack_T0 (T0_Chunk, T0 (I));
         Off := Off + 416;
      end loop;

      Valid := All_OK;

      pragma Warnings (GNATprove, Off, "statement has no effect");
      pragma Warnings (GNATprove, Off, "unused assignment");
      pragma Warnings (GNATprove, Off, "*not used after the call");
      Sanitize (Eta_Chunk);
      Sanitize (T0_Chunk);
      pragma Warnings (GNATprove, On, "*not used after the call");
      pragma Warnings (GNATprove, On, "unused assignment");
      pragma Warnings (GNATprove, On, "statement has no effect");
   end SK_Decode;

   procedure Expand_Mask_Vec
     (RPP   : in  Bytes_64;
      Kappa : in  U16;
      Y     : out Poly_Vec_L)
     with Global => null,
          Pre    => Natural (Kappa) + Natural (L) <= 65_535
   is
      Buf18 : Bytes_576 := (others => 0);
      Buf20 : Bytes_640 := (others => 0);
   begin
      for R in L_Index loop
         declare
            Nonce : constant U16 := Kappa + U16 (R);
         begin
            if Gamma1_Bits = 17 then
               H_Mask_18 (RPP, Nonce, Buf18);
               Unpack_Z18 (Buf18, Y (R));
            else
               H_Mask_20 (RPP, Nonce, Buf20);
               Unpack_Z20 (Buf20, Y (R));
            end if;
         end;
      end loop;

      pragma Warnings (GNATprove, Off, "statement has no effect");
      pragma Warnings (GNATprove, Off, "unused assignment");
      pragma Warnings (GNATprove, Off, "*not used after the call");
      Sanitize (Buf18);
      Sanitize (Buf20);
      pragma Warnings (GNATprove, On, "*not used after the call");
      pragma Warnings (GNATprove, On, "unused assignment");
      pragma Warnings (GNATprove, On, "statement has no effect");
   end Expand_Mask_Vec;

   --  Precompute the public matrix A_Hat once before the signing rejection
   --  loop so repeated attempts avoid re-running K * L SHAKE128 expansions.
   procedure Expand_A
     (Rho   : in  Bytes_32;
      A_Hat : out NTT_Poly_Mat)
     with Global => null
   is
      A_IJ : NTT_Poly_Zq;
   begin
      A_Hat := (others => (others => (others => 0)));
      for I in K_Index loop
         for J in L_Index loop
            RejNTTPoly (Rho, Col => Byte (J), Row => Byte (I), A => A_IJ);
            A_Hat (I, J) := A_IJ;
         end loop;
      end loop;
   end Expand_A;

   procedure Mat_Vec_Mul_Precomp
     (A_Hat : in  NTT_Poly_Mat;
      V_Hat : in  NTT_Poly_Vec_L;
      Res   : out NTT_Poly_Vec_K)
     with Global => null
   is
      Prod : NTT_Poly_Zq;
      Acc  : NTT_Poly_Zq;
   begin
      for I in K_Index loop
         Acc := (others => 0);
         for J in L_Index loop
            Multiply_NTT (A_Hat (I, J), V_Hat (J), Prod);
            Add_To (Acc, Prod);
         end loop;
         Res (I) := Acc;
      end loop;

      pragma Warnings (GNATprove, Off, "statement has no effect");
      pragma Warnings (GNATprove, Off, "unused assignment");
      pragma Warnings (GNATprove, Off, "*not used after the call");
      Sanitize (Prod);
      Sanitize (Acc);
      pragma Warnings (GNATprove, On, "*not used after the call");
      pragma Warnings (GNATprove, On, "unused assignment");
      pragma Warnings (GNATprove, On, "statement has no effect");
   end Mat_Vec_Mul_Precomp;

   --  Matrix-vector product in NTT domain, computing A_Hat row-by-row on the
   --  fly (used by KeyGen/Verify which only multiply by A_Hat once).
   procedure Mat_Vec_Mul_NTT
     (Rho    : in  Bytes_32;
      V_Hat  : in  NTT_Poly_Vec_L;
      Res    : out NTT_Poly_Vec_K)
     with Global => null
   is
      A_IJ : NTT_Poly_Zq;
      Prod : NTT_Poly_Zq;
      Acc  : NTT_Poly_Zq;
   begin
      for I in K_Index loop
         Acc := (others => 0);
         for J in L_Index loop
            RejNTTPoly (Rho, Col => Byte (J), Row => Byte (I), A => A_IJ);
            Multiply_NTT (A_IJ, V_Hat (J), Prod);
            Add_To (Acc, Prod);
         end loop;
         Res (I) := Acc;
      end loop;

      pragma Warnings (GNATprove, Off, "statement has no effect");
      pragma Warnings (GNATprove, Off, "unused assignment");
      pragma Warnings (GNATprove, Off, "*not used after the call");
      Sanitize (Prod);
      Sanitize (Acc);
      pragma Warnings (GNATprove, On, "*not used after the call");
      pragma Warnings (GNATprove, On, "unused assignment");
      pragma Warnings (GNATprove, On, "statement has no effect");
   end Mat_Vec_Mul_NTT;

   ----------------------------------------------------------------------------
   --  Key Generation & Validation (FIPS 204 Algorithm 6)
   ----------------------------------------------------------------------------

   procedure KeyGen_Internal
     (Xi : in  Bytes_32;
      PK : out Public_Key;
      SK : out Secret_Key)
   is
      Rho       : Bytes_32;
      Rho_Prime : Bytes_64;
      Key_K     : Bytes_32;
      TR        : Bytes_64;
      S1        : Poly_Vec_L;
      S1_Hat    : NTT_Poly_Vec_L;
      S2        : Poly_Vec_K;
      AS1_Hat   : NTT_Poly_Vec_K;
      T_Poly    : Poly_Zq;
      T_Sum     : Poly_Zq;
      T1        : T1_Vec_K;
      T0        : Poly_Vec_K;
   begin
      H_KeyGen (Xi, Byte (K), Byte (L), Rho, Rho_Prime, Key_K);

      --  ExpandS (Algorithm 33): s1 uses nonces 0 .. L-1, s2 uses L .. L+K-1.
      for I in L_Index loop
         if Eta = 2 then
            RejBoundedPoly_Eta2 (Rho_Prime, U16 (I), S1 (I));
         else
            RejBoundedPoly_Eta4 (Rho_Prime, U16 (I), S1 (I));
         end if;
      end loop;

      for I in K_Index loop
         if Eta = 2 then
            RejBoundedPoly_Eta2 (Rho_Prime, U16 (L + I), S2 (I));
         else
            RejBoundedPoly_Eta4 (Rho_Prime, U16 (L + I), S2 (I));
         end if;
      end loop;

      --  t = NTT_Inv (A_Hat * NTT(s1)) + s2
      for I in L_Index loop
         NTT (S1 (I), S1_Hat (I));
      end loop;

      Mat_Vec_Mul_NTT (Rho, S1_Hat, AS1_Hat);

      for I in K_Index loop
         NTT_Inv (AS1_Hat (I), T_Poly);
         Add (T_Poly, S2 (I), T_Sum);
         Power2Round_Poly (T_Sum, T1 (I), T0 (I));
      end loop;

      PK_Encode (Rho, T1, PK);
      H_TR (PK, TR);
      SK_Encode (Rho, Key_K, TR, S1, S2, T0, SK);

      pragma Warnings (GNATprove, Off, "statement has no effect");
      pragma Warnings (GNATprove, Off, "unused assignment");
      pragma Warnings (GNATprove, Off, "*not used after the call");
      Sanitize (Rho_Prime);
      Sanitize (Key_K);
      Sanitize_Vec_L (S1);
      Sanitize_NTT_Vec_L (S1_Hat);
      Sanitize_Vec_K (S2);
      Sanitize_NTT_Vec_K (AS1_Hat);
      Sanitize (T_Poly);
      Sanitize (T_Sum);
      Sanitize_Vec_K (T0);
      pragma Warnings (GNATprove, On, "*not used after the call");
      pragma Warnings (GNATprove, On, "unused assignment");
      pragma Warnings (GNATprove, On, "statement has no effect");
   end KeyGen_Internal;

   function SK_Valid (SK : in Secret_Key) return Boolean is
      Rho   : Bytes_32;
      Key_K : Bytes_32;
      TR    : Bytes_64;
      S1    : Poly_Vec_L;
      S2    : Poly_Vec_K;
      T0    : Poly_Vec_K;
      Valid : Boolean;
   begin
      SK_Decode (SK, Rho, Key_K, TR, S1, S2, T0, Valid);

      pragma Warnings (GNATprove, Off, "statement has no effect");
      pragma Warnings (GNATprove, Off, "unused assignment");
      pragma Warnings (GNATprove, Off, "*not used after the call");
      Sanitize (Key_K);
      Sanitize_Vec_L (S1);
      Sanitize_Vec_K (S2);
      Sanitize_Vec_K (T0);
      pragma Warnings (GNATprove, On, "*not used after the call");
      pragma Warnings (GNATprove, On, "unused assignment");
      pragma Warnings (GNATprove, On, "statement has no effect");

      return Valid;
   end SK_Valid;

   procedure Derive_Public_Key
     (SK : in  Secret_Key;
      PK : out Public_Key;
      OK : out Boolean)
   is
      Rho      : Bytes_32;
      Key_K    : Bytes_32;
      TR       : Bytes_64;
      TR_Check : Bytes_64;
      S1       : Poly_Vec_L;
      S1_Hat   : NTT_Poly_Vec_L;
      S2       : Poly_Vec_K;
      T0       : Poly_Vec_K;
      AS1_Hat  : NTT_Poly_Vec_K;
      T_Poly   : Poly_Zq;
      T_Sum    : Poly_Zq;
      T1_Calc  : T1_Vec_K;
      T0_Calc  : Poly_Vec_K;
      T0_Diff  : U32 := 0;
      Valid    : Boolean;
   begin
      PK := (others => 0);
      OK := False;

      SK_Decode (SK, Rho, Key_K, TR, S1, S2, T0, Valid);

      if Valid then
         for I in L_Index loop
            NTT (S1 (I), S1_Hat (I));
         end loop;
         Mat_Vec_Mul_NTT (Rho, S1_Hat, AS1_Hat);
         for I in K_Index loop
            NTT_Inv (AS1_Hat (I), T_Poly);
            Add (T_Poly, S2 (I), T_Sum);
            Power2Round_Poly (T_Sum, T1_Calc (I), T0_Calc (I));
         end loop;
         for I in K_Index loop
            for J in Index_256 loop
               T0_Diff := T0_Diff or (U32 (T0 (I) (J)) xor U32 (T0_Calc (I) (J)));
            end loop;
         end loop;
         PK_Encode (Rho, T1_Calc, PK);
         H_TR (PK, TR_Check);
         OK := Byte_Seq_Equal (TR, TR_Check) and (T0_Diff = 0);
         if not OK then
            PK := (others => 0);
         end if;
      end if;

      pragma Warnings (GNATprove, Off, "statement has no effect");
      pragma Warnings (GNATprove, Off, "unused assignment");
      pragma Warnings (GNATprove, Off, "*not used after the call");
      Sanitize (Key_K);
      Sanitize_Vec_L (S1);
      Sanitize_NTT_Vec_L (S1_Hat);
      Sanitize_Vec_K (S2);
      Sanitize_Vec_K (T0);
      Sanitize_NTT_Vec_K (AS1_Hat);
      Sanitize (T_Poly);
      Sanitize (T_Sum);
      Sanitize_Vec_K (T0_Calc);
      pragma Warnings (GNATprove, On, "*not used after the call");
      pragma Warnings (GNATprove, On, "unused assignment");
      pragma Warnings (GNATprove, On, "statement has no effect");
   end Derive_Public_Key;

   function Public_Key_Matches_SK
     (PK : in Public_Key;
      SK : in Secret_Key) return Boolean
   is
      PK_Calc : Public_Key;
      OK      : Boolean;
   begin
      Derive_Public_Key (SK, PK_Calc, OK);
      return OK and then Byte_Seq_Equal (PK, PK_Calc);
   end Public_Key_Matches_SK;

   ----------------------------------------------------------------------------
   --  Signing (FIPS 204 Algorithms 2 & 7)
   ----------------------------------------------------------------------------

   --  Decode SK and transform S1, S2, T0 to NTT domain in a separate frame so
   --  the non-NTT vectors (~23 KB in ML-DSA-87) are scrubbed and popped before
   --  the rejection loop runs.
   procedure Prepare_Sign_Key
     (SK     : in  Secret_Key;
      Mu     : in  Bytes_64;
      Rnd    : in  Bytes_32;
      Rho    : out Bytes_32;
      RPP    : out Bytes_64;
      S1_Hat : out NTT_Poly_Vec_L;
      S2_Hat : out NTT_Poly_Vec_K;
      T0_Hat : out NTT_Poly_Vec_K;
      OK     : out Boolean)
     with Global => null, No_Inline
   is
      Key_K : Bytes_32;
      TR    : Bytes_64;
      S1    : Poly_Vec_L;
      S2    : Poly_Vec_K;
      T0    : Poly_Vec_K;
   begin
      Rho    := (others => 0);
      RPP    := (others => 0);
      S1_Hat := (others => (others => 0));
      S2_Hat := (others => (others => 0));
      T0_Hat := (others => (others => 0));

      SK_Decode (SK, Rho, Key_K, TR, S1, S2, T0, OK);
      if OK then
         H_Rho_Prime_Prime (Key_K, Rnd, Mu, RPP);
         for I in L_Index loop
            NTT (S1 (I), S1_Hat (I));
         end loop;
         for I in K_Index loop
            NTT (S2 (I), S2_Hat (I));
            NTT (T0 (I), T0_Hat (I));
         end loop;
      end if;

      pragma Warnings (GNATprove, Off, "statement has no effect");
      pragma Warnings (GNATprove, Off, "unused assignment");
      pragma Warnings (GNATprove, Off, "*not used after the call");
      Sanitize (Key_K);
      Sanitize_Vec_L (S1);
      Sanitize_Vec_K (S2);
      Sanitize_Vec_K (T0);
      pragma Warnings (GNATprove, On, "*not used after the call");
      pragma Warnings (GNATprove, On, "unused assignment");
      pragma Warnings (GNATprove, On, "statement has no effect");
   end Prepare_Sign_Key;

   procedure Sign_Mu
     (SK  : in  Secret_Key;
      Mu  : in  Bytes_64;
      Rnd : in  Bytes_32;
      Sig : out Signature;
      OK  : out Boolean)
   is
      Rho     : Bytes_32;
      RPP     : Bytes_64;
      S1_Hat  : NTT_Poly_Vec_L;
      S2_Hat  : NTT_Poly_Vec_K;
      T0_Hat  : NTT_Poly_Vec_K;
      A_Hat   : NTT_Poly_Mat;

      Y       : Poly_Vec_L;
      Y_Hat   : NTT_Poly_Vec_L;
      W_Hat   : NTT_Poly_Vec_K;
      W       : Poly_Vec_K;
      W1      : W1_Vec_K;
      W1_Enc  : W1_Encoded_T;
      C_Tilde : C_Tilde_Bytes_T;
      C_Poly  : Poly_Zq;
      C_Hat   : NTT_Poly_Zq;

      Prod_H  : NTT_Poly_Zq;
      CS1     : Poly_Zq;
      CS2     : Poly_Vec_K;
      CT0     : Poly_Zq;
      Z       : Poly_Vec_L;
      W_Minus : Poly_Zq;
      Neg_CT0 : Poly_Zq;
      Hint_R  : Poly_Zq;
      Hints   : Hint_Vec_K;
      H_Enc   : Hint_Encoded_T;
      Z_Chunk : Byte_Seq (0 .. Z_Poly_Bytes - 1);

      SK_OK   : Boolean;
      H_OK    : Boolean;
      Kappa   : U16 := 0;
   begin
      Sig := (others => 0);
      OK  := False;

      Prepare_Sign_Key (SK, Mu, Rnd, Rho, RPP, S1_Hat, S2_Hat, T0_Hat, SK_OK);
      if not SK_OK then
         return;
      end if;

      Expand_A (Rho, A_Hat);

      for Attempt in Positive range 1 .. Max_Sign_Attempts loop
         pragma Loop_Invariant (Natural (Kappa) = (Attempt - 1) * Natural (L));

         Expand_Mask_Vec (RPP, Kappa, Y);
         Kappa := Kappa + U16 (L);

         for I in L_Index loop
            NTT (Y (I), Y_Hat (I));
         end loop;

         Mat_Vec_Mul_Precomp (A_Hat, Y_Hat, W_Hat);

         for I in K_Index loop
            NTT_Inv (W_Hat (I), W (I));
            Decomp.HighBits_Poly (W (I), W1 (I));
         end loop;

         Encode_W1 (W1, W1_Enc);
         H_Challenge (Mu, W1_Enc, C_Tilde);
         SampleInBall (C_Tilde, Tau, C_Poly);
         NTT (C_Poly, C_Hat);

         --  Compute z = y + c*s1 and max norm branchlessly across all L polys.
         declare
            Z_Max   : Zq.Centered_Mag := 0;
            R0_Max  : Zq.Centered_Mag := 0;
            P_Norm  : Zq.Centered_Mag;
            Gt      : I32;
            Reject1 : Boolean;
         begin
            for I in L_Index loop
               Multiply_NTT (C_Hat, S1_Hat (I), Prod_H);
               NTT_Inv (Prod_H, CS1);
               Add (Y (I), CS1, Z (I));
               Infinity_Norm (Z (I), P_Norm);
               Gt := Boolean'Pos (P_Norm > Z_Max);
               Z_Max := Z_Max + Gt * (P_Norm - Z_Max);
            end loop;

            --  Compute c*s2 and LowBits(w - c*s2) max norm across all K polys.
            for I in K_Index loop
               Multiply_NTT (C_Hat, S2_Hat (I), Prod_H);
               NTT_Inv (Prod_H, CS2 (I));
               Sub (W (I), CS2 (I), W_Minus);
               Decomp.LowBits_Norm (W_Minus, P_Norm);
               Gt := Boolean'Pos (P_Norm > R0_Max);
               R0_Max := R0_Max + Gt * (P_Norm - R0_Max);
            end loop;

            declare
               M1 : constant U32 :=
                 U32'Mod (Gamma1 - Beta - 1 - Z_Max)
                 or U32'Mod (Gamma2 - Beta - 1 - R0_Max);
            begin
               Reject1 := Shift_Right (M1, 31) /= 0;
            end;

            if not Reject1 then
               declare
                  CT0_Max : Zq.Centered_Mag := 0;
                  H_Total : Natural := 0;
                  H_Poly  : Natural;
                  Reject2 : Boolean;
               begin
                  for I in K_Index loop
                     pragma Loop_Invariant (H_Total <= Natural (I) * 256);
                     Multiply_NTT (C_Hat, T0_Hat (I), Prod_H);
                     NTT_Inv (Prod_H, CT0);
                     Infinity_Norm (CT0, P_Norm);
                     Gt := Boolean'Pos (P_Norm > CT0_Max);
                     CT0_Max := CT0_Max + Gt * (P_Norm - CT0_Max);

                     Neg (CT0, Neg_CT0);
                     Sub (W (I), CS2 (I), W_Minus);
                     Add (W_Minus, CT0, Hint_R);
                     Decomp.MakeHint_Poly (Neg_CT0, Hint_R, Hints (I), H_Poly);
                     H_Total := H_Total + H_Poly;
                  end loop;

                  declare
                     M2 : constant U32 :=
                       U32'Mod (Gamma2 - 1 - CT0_Max)
                       or U32'Mod (I32 (Omega) - I32 (H_Total));
                  begin
                     Reject2 := Shift_Right (M2, 31) /= 0;
                  end;

                  if not Reject2 then
                     --  Encode signature: c_tilde || z || hint (Algorithm 26)
                     Sig (0 .. C_Tilde_Len - 1) := C_Tilde;
                     declare
                        Off : I32 := C_Tilde_Len;
                     begin
                        for I in L_Index loop
                           pragma Loop_Invariant (Off = C_Tilde_Len + I * Z_Poly_Bytes);
                           Pack_Z (Z (I), Z_Chunk);
                           Sig (Off .. Off + Z_Poly_Bytes - 1) := Z_Chunk;
                           Off := Off + Z_Poly_Bytes;
                        end loop;
                        HintBitPack (Hints, H_Enc, H_OK);
                        if H_OK then
                           Sig (Off .. Off + I32 (Omega) + K - 1) := H_Enc;
                           OK := True;
                           exit;
                        end if;
                     end;
                  end if;
               end;
            end if;
         end;
      end loop;

      --  Scrub every secret intermediate before returning.
      pragma Warnings (GNATprove, Off, "statement has no effect");
      pragma Warnings (GNATprove, Off, "unused assignment");
      pragma Warnings (GNATprove, Off, "*not used after the call");
      Sanitize (RPP);
      Sanitize_NTT_Vec_L (S1_Hat);
      Sanitize_NTT_Vec_K (S2_Hat);
      Sanitize_NTT_Vec_K (T0_Hat);
      Sanitize_Vec_L (Y);
      Sanitize_NTT_Vec_L (Y_Hat);
      Sanitize_NTT_Vec_K (W_Hat);
      Sanitize_Vec_K (W);
      Sanitize (Prod_H);
      Sanitize (CS1);
      Sanitize_Vec_K (CS2);
      Sanitize (CT0);
      Sanitize_Vec_L (Z);
      Sanitize (W_Minus);
      Sanitize (Neg_CT0);
      Sanitize (Hint_R);
      Sanitize_Hints_K (Hints);
      Sanitize (Z_Chunk);
      Sanitize (W1_Enc);
      Sanitize (C_Tilde);
      Sanitize (C_Poly);
      Sanitize (C_Hat);
      for I in K_Index loop
         W1 (I) := (others => 0);
      end loop;
      pragma Inspection_Point (W1);
      pragma Warnings (GNATprove, On, "*not used after the call");
      pragma Warnings (GNATprove, On, "unused assignment");
      pragma Warnings (GNATprove, On, "statement has no effect");
   end Sign_Mu;

   procedure Sign_Internal
     (SK      : in  Secret_Key;
      M_Prime : in  Byte_Seq;
      Rnd     : in  Bytes_32;
      Sig     : out Signature;
      OK      : out Boolean)
   is
      TR : constant Bytes_64 := SK (64 .. 127);
      Mu : Bytes_64;
   begin
      H_Mu_Internal (TR, M_Prime, Mu);
      Sign_Mu (SK, Mu, Rnd, Sig, OK);
      pragma Warnings (GNATprove, Off, "statement has no effect");
      pragma Warnings (GNATprove, Off, "*not used after the call");
      Sanitize (Mu);
      pragma Warnings (GNATprove, On, "*not used after the call");
      pragma Warnings (GNATprove, On, "statement has no effect");
   end Sign_Internal;

   procedure Sign
     (SK  : in  Secret_Key;
      Msg : in  Byte_Seq;
      Ctx : in  Byte_Seq;
      Rnd : in  Bytes_32;
      Sig : out Signature;
      OK  : out Boolean)
   is
      TR : constant Bytes_64 := SK (64 .. 127);
      Mu : Bytes_64;
   begin
      if Ctx'Length > Max_Context_Len then
         Sig := (others => 0);
         OK  := False;
         return;
      end if;
      H_Mu_External (TR, Msg, Ctx, Mu);
      Sign_Mu (SK, Mu, Rnd, Sig, OK);
      pragma Warnings (GNATprove, Off, "statement has no effect");
      pragma Warnings (GNATprove, Off, "*not used after the call");
      Sanitize (Mu);
      pragma Warnings (GNATprove, On, "*not used after the call");
      pragma Warnings (GNATprove, On, "statement has no effect");
   end Sign;

   ----------------------------------------------------------------------------
   --  Verification (FIPS 204 Algorithms 3 & 8)
   ----------------------------------------------------------------------------

   function Verify_Mu
     (PK  : in Public_Key;
      Mu  : in Bytes_64;
      Sig : in Signature) return Boolean
   is
      Rho           : Bytes_32;
      T1            : T1_Vec_K;
      C_Tilde       : constant C_Tilde_Bytes_T := Sig (0 .. C_Tilde_Len - 1);
      C_Tilde_Check : C_Tilde_Bytes_T;
      Z             : Poly_Vec_L;
      Z_Hat         : NTT_Poly_Vec_L;
      Hints         : Hint_Vec_K;
      H_Enc         : Hint_Encoded_T;
      Z_Chunk       : Byte_Seq (0 .. Z_Poly_Bytes - 1);
      C_Poly        : Poly_Zq;
      C_Hat         : NTT_Poly_Zq;
      AZ_Hat        : NTT_Poly_Vec_K;
      T1_Scaled     : Poly_Zq;
      T1_Hat        : NTT_Poly_Zq;
      CT1_Hat       : NTT_Poly_Zq;
      W_Diff_Hat    : NTT_Poly_Zq;
      W_Approx      : Poly_Zq;
      W1_Prime      : W1_Vec_K;
      W1_Enc        : W1_Encoded_T;
      Z_Norm        : Zq.Centered_Mag;
      Hints_OK      : Boolean;
      Off           : I32;
   begin
      PK_Decode (PK, Rho, T1);

      --  Decode z and verify ||z||_inf < gamma1 - beta
      Off := C_Tilde_Len;
      for I in L_Index loop
         pragma Loop_Invariant (Off = C_Tilde_Len + I * Z_Poly_Bytes);
         Z_Chunk := Sig (Off .. Off + Z_Poly_Bytes - 1);
         Unpack_Z (Z_Chunk, Z (I));
         Infinity_Norm (Z (I), Z_Norm);
         if Z_Norm >= Gamma1 - Beta then
            return False;
         end if;
         Off := Off + Z_Poly_Bytes;
      end loop;

      --  Decode hints strictly (FIPS 204 Algorithm 21)
      H_Enc := Sig (Off .. Off + I32 (Omega) + K - 1);
      HintBitUnpack (H_Enc, Hints, Hints_OK);
      if not Hints_OK then
         return False;
      end if;

      --  Sample c from c_tilde
      SampleInBall (C_Tilde, Tau, C_Poly);
      NTT (C_Poly, C_Hat);

      --  w'_approx = NTT_Inv (A_Hat * NTT(z) - c_hat * NTT(t1 * 2**13))
      for I in L_Index loop
         NTT (Z (I), Z_Hat (I));
      end loop;
      Mat_Vec_Mul_NTT (Rho, Z_Hat, AZ_Hat);

      for I in K_Index loop
         Scale_T1_2D (T1 (I), T1_Scaled);
         NTT (T1_Scaled, T1_Hat);
         Multiply_NTT (C_Hat, T1_Hat, CT1_Hat);
         Sub_NTT (AZ_Hat (I), CT1_Hat, W_Diff_Hat);
         NTT_Inv (W_Diff_Hat, W_Approx);
         Decomp.UseHint_Poly (Hints (I), W_Approx, W1_Prime (I));
      end loop;

      Encode_W1 (W1_Prime, W1_Enc);
      H_Challenge (Mu, W1_Enc, C_Tilde_Check);
      return Byte_Seq_Equal (C_Tilde, C_Tilde_Check);
   end Verify_Mu;

   function Verify_Internal
     (PK      : in Public_Key;
      M_Prime : in Byte_Seq;
      Sig     : in Signature) return Boolean
   is
      TR : Bytes_64;
      Mu : Bytes_64;
   begin
      H_TR (PK, TR);
      H_Mu_Internal (TR, M_Prime, Mu);
      return Verify_Mu (PK, Mu, Sig);
   end Verify_Internal;

   function Verify
     (PK  : in Public_Key;
      Msg : in Byte_Seq;
      Ctx : in Byte_Seq;
      Sig : in Signature) return Boolean
   is
      TR : Bytes_64;
      Mu : Bytes_64;
   begin
      if Ctx'Length > Max_Context_Len then
         return False;
      end if;
      H_TR (PK, TR);
      H_Mu_External (TR, Msg, Ctx, Mu);
      return Verify_Mu (PK, Mu, Sig);
   end Verify;

end MLDSA.Generic_DSA;
