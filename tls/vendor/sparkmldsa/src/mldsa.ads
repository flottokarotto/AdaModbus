-------------------------------------------------------------------------------
--  Copyright (c) 2026 Jon Andrew
--  SPDX-License-Identifier: BSD-3-Clause
--
--  SPARK ML-DSA (FIPS 204) parameter-independent core:
--    * Zq field arithmetic (q = 8380417 = 2^23 - 2^13 + 1), division-free
--      and constant-time, proved with no pragma Assume;
--    * NTT, inverse NTT, and pointwise multiplication (Algorithms 41, 42, 45);
--    * Power2Round, Decompose, HighBits, LowBits, MakeHint, UseHint
--      (Algorithms 35-40);
--    * Byte-wise bit packing/unpacking (Algorithms 16-19);
--    * SHAKE128/256 rejection sampling (RejNTTPoly, RejBoundedPoly,
--      SampleInBall, Algorithms 29-31).
--
--  Style rule (matching SPARKMLKEM / FIPS 204 secret hygiene):
--    Functions return only public values. Every operation whose inputs or
--    outputs carry secret material is a procedure with out parameters;
--    secret intermediates are sanitised before return and SHAKE contexts
--    are re-initialised after use.
-------------------------------------------------------------------------------

with Interfaces; use Interfaces;

package MLDSA
  with SPARK_Mode => On
is
   ----------------------------------------------------------------------------
   --  Constants common to all ML-DSA parameter sets (FIPS 204 Table 1)
   ----------------------------------------------------------------------------
   Q               : constant := 8_380_417;  --  2**23 - 2**13 + 1
   N               : constant := 256;
   D               : constant := 13;         --  dropped bits from t
   Max_Context_Len : constant := 255;        --  FIPS 204 Algorithms 2 & 3

   subtype Byte is Unsigned_8;
   subtype I32  is Integer_32;
   subtype N32  is I32 range 0 .. I32'Last;

   --  Unconstrained byte sequence (matches SPARKMLKEM / SPARKNaCl convention)
   type Byte_Seq is array (N32 range <>) of Byte;

   subtype Index_32  is I32 range 0 .. 31;
   subtype Bytes_32  is Byte_Seq (Index_32);

   subtype Index_48  is I32 range 0 .. 47;
   subtype Bytes_48  is Byte_Seq (Index_48);

   subtype Index_64  is I32 range 0 .. 63;
   subtype Bytes_64  is Byte_Seq (Index_64);

   subtype Index_128 is I32 range 0 .. 127;
   subtype Bytes_128 is Byte_Seq (Index_128);

   --  Overwrite R with zeros in a way the optimiser cannot remove.
   procedure Sanitize (R : out Byte_Seq)
     with No_Inline,
          Global => null,
          Post   => (for all I in R'Range => R (I) = 0);

private
   subtype U8  is Unsigned_8;
   subtype U16 is Unsigned_16;
   subtype U32 is Unsigned_32;
   subtype U64 is Unsigned_64;
   subtype I64 is Integer_64;

   subtype U8_Bit is U8 range 0 .. 1;

   subtype Index_256 is I32 range 0 .. 255;

   ----------------------------------------------------------------------------
   --  Constant-time field arithmetic mod Q = 8380417
   ----------------------------------------------------------------------------
   package Zq
     with SPARK_Mode => On
   is
      type T is mod Q
        with Object_Size => 32;

      subtype Centered_Mag is I32 range 0 .. (Q - 1) / 2;

      function "+" (Left, Right : in T) return T
        with Inline,
             Global => null,
             Post   => "+"'Result = T ((I32 (Left) + I32 (Right)) mod Q);

      function "-" (Left, Right : in T) return T
        with Inline,
             Global => null,
             Post   => "-"'Result = T ((I32 (Left) - I32 (Right)) mod Q);

      function "*" (Left, Right : in T) return T
        with Inline,
             Global => null,
             Post   => "*"'Result = T ((I64 (Left) * I64 (Right)) mod Q);

      --  Constant-time centered absolute value |X mod+- Q| in 0 .. (Q-1)/2.
      function Centered_Abs (X : in T) return Centered_Mag
        with Inline,
             Global => null;

      --  Forbid predefined operators that could introduce variable-time div.
      function "+"   (Right : in T) return T is abstract;
      function "-"   (Right : in T) return T is abstract;
      function "abs" (Right : in T) return T is abstract;
      function "/"   (Left, Right : in T) return T is abstract;
      function "mod" (Left, Right : in T) return T is abstract;
      function "rem" (Left, Right : in T) return T is abstract;
      function "**"  (Left : in T; Right : in Natural) return T is abstract;

      pragma Unreferenced ("+");
      pragma Unreferenced ("-");
      pragma Unreferenced ("abs");
      pragma Unreferenced ("/");
      pragma Unreferenced ("mod");
      pragma Unreferenced ("rem");
   end Zq;

   --  Polynomials in standard and NTT domains (distinct types prevent mixups)
   type Poly_Zq     is array (Index_256) of Zq.T;
   type NTT_Poly_Zq is new Poly_Zq;

   subtype T1_Coeff is U16 range 0 .. 1023;
   type Poly_T1     is array (Index_256) of T1_Coeff;

   subtype W1_Coeff is Byte range 0 .. 43;
   type Poly_W1     is array (Index_256) of W1_Coeff;

   type Poly_Hints  is array (Index_256) of U8_Bit;

   subtype Index_96  is I32 range 0 .. 95;
   subtype Bytes_96  is Byte_Seq (Index_96);

   subtype Index_192 is I32 range 0 .. 191;
   subtype Bytes_192 is Byte_Seq (Index_192);

   subtype Index_320 is I32 range 0 .. 319;
   subtype Bytes_320 is Byte_Seq (Index_320);

   subtype Index_416 is I32 range 0 .. 415;
   subtype Bytes_416 is Byte_Seq (Index_416);

   subtype Index_576 is I32 range 0 .. 575;
   subtype Bytes_576 is Byte_Seq (Index_576);

   subtype Index_640 is I32 range 0 .. 639;
   subtype Bytes_640 is Byte_Seq (Index_640);

   ----------------------------------------------------------------------------
   --  Sanitisation helpers for secret polynomial types
   ----------------------------------------------------------------------------
   procedure Sanitize (R : out Poly_Zq)
     with No_Inline,
          Global => null,
          Post   => (for all I in R'Range => Zq."=" (R (I), 0));

   procedure Sanitize (R : out NTT_Poly_Zq)
     with No_Inline,
          Global => null,
          Post   => (for all I in R'Range => Zq."=" (R (I), 0));

   procedure Sanitize (R : out Poly_Hints)
     with No_Inline,
          Global => null,
          Post   => (for all I in R'Range => R (I) = 0);

   ----------------------------------------------------------------------------
   --  Polynomial arithmetic
   ----------------------------------------------------------------------------
   procedure Add (Left, Right : in Poly_Zq; R : out Poly_Zq)
     with No_Inline, Global => null;

   procedure Sub (Left, Right : in Poly_Zq; R : out Poly_Zq)
     with No_Inline, Global => null;

   procedure Neg (X : in Poly_Zq; R : out Poly_Zq)
     with No_Inline, Global => null;

   procedure Add_To (R : in out NTT_Poly_Zq; X : in NTT_Poly_Zq)
     with No_Inline, Global => null;

   procedure Sub_NTT (Left, Right : in NTT_Poly_Zq; R : out NTT_Poly_Zq)
     with No_Inline, Global => null;

   --  R (I) := (T1 (I) * 2**13) mod Q, used during Verify.
   procedure Scale_T1_2D (T1 : in Poly_T1; R : out Poly_Zq)
     with No_Inline, Global => null;

   --  Infinity norm max_i |P(i) mod+- Q|, constant-time.
   procedure Infinity_Norm (P : in Poly_Zq; Norm : out Zq.Centered_Mag)
     with No_Inline, Global => null;

   ----------------------------------------------------------------------------
   --  NTT & Inverse NTT (FIPS 204 Algorithms 41, 42, 45)
   ----------------------------------------------------------------------------
   procedure NTT (F : in Poly_Zq; F_Hat : out NTT_Poly_Zq)
     with No_Inline, Global => null;

   procedure NTT_Inv (F_Hat : in NTT_Poly_Zq; F : out Poly_Zq)
     with No_Inline, Global => null;

   procedure Multiply_NTT (F_Hat, G_Hat : in NTT_Poly_Zq; H_Hat : out NTT_Poly_Zq)
     with No_Inline, Global => null;

   ----------------------------------------------------------------------------
   --  Power2Round (FIPS 204 Algorithm 35)
   ----------------------------------------------------------------------------
   --  Decomposes each coefficient r = r1 * 2^13 + r0 (mod q) with
   --  r1 in 0 .. 1023 and r0 in -4095 .. 4096 (represented in Zq.T).
   procedure Power2Round_Poly
     (T_Poly : in  Poly_Zq;
      T1     : out Poly_T1;
      T0     : out Poly_Zq)
     with No_Inline, Global => null;

   ----------------------------------------------------------------------------
   --  Decompose, HighBits, LowBits, MakeHint, UseHint (Algorithms 36-40)
   --  Generic over Gamma2 in {95232, 261888}.
   ----------------------------------------------------------------------------
   generic
      Gamma2 : in I32;  --  95232 (ML-DSA-44) or 261888 (ML-DSA-65/87)
      Magic  : in U64;  --  floor (2**32 / (2 * Gamma2))
      M_Max  : in I32;  --  (Q - 1) / (2 * Gamma2) = 44 or 16
   package Generic_Decompose is
      pragma Assert
        ((Gamma2 = 95_232  and Magic = 22_549 and M_Max = 44) or
         (Gamma2 = 261_888 and Magic = 8_199  and M_Max = 16));

      subtype R0_Range is I32 range -Gamma2 .. Gamma2;
      subtype R1_Range is Byte range 0 .. Byte (M_Max - 1);

      procedure Decompose_Coeff
        (R  : in  Zq.T;
         R1 : out R1_Range;
         R0 : out R0_Range)
        with Inline, Global => null;

      procedure HighBits_Poly (P : in Poly_Zq; W1 : out Poly_W1)
        with No_Inline,
             Global => null,
             Post   => (for all I in W1'Range => W1 (I) <= Byte (M_Max - 1));

      --  Computes max_i |LowBits(P(i))| in constant time.
      procedure LowBits_Norm (P : in Poly_Zq; Norm : out Zq.Centered_Mag)
        with No_Inline, Global => null;

      --  FIPS 204 Algorithm 39 applied coefficient-wise; returns hint count.
      procedure MakeHint_Poly
        (Z_Poly : in  Poly_Zq;
         R_Poly : in  Poly_Zq;
         H      : out Poly_Hints;
         Weight : out Natural)
        with No_Inline,
             Global => null,
             Post   => Weight <= 256;

      --  FIPS 204 Algorithm 40 applied coefficient-wise (Verify, public data).
      procedure UseHint_Poly
        (H      : in  Poly_Hints;
         R_Poly : in  Poly_Zq;
         W1     : out Poly_W1)
        with No_Inline,
             Global => null,
             Post   => (for all I in W1'Range => W1 (I) <= Byte (M_Max - 1));
   end Generic_Decompose;

   ----------------------------------------------------------------------------
   --  Byte-wise Bit Packing & Unpacking (FIPS 204 Algorithms 16-19)
   ----------------------------------------------------------------------------

   --  t1: 10 bits per coefficient (320 bytes), unsigned 0 .. 1023.
   procedure Pack_T1   (T1 : in Poly_T1;   R  : out Bytes_320)
     with No_Inline, Global => null;
   procedure Unpack_T1 (B  : in Bytes_320; T1 : out Poly_T1)
     with No_Inline, Global => null;

   --  t0: 13 bits per coefficient (416 bytes), encodes 4096 - t0 in 0..8191.
   procedure Pack_T0   (T0 : in Poly_Zq;   R  : out Bytes_416)
     with No_Inline, Global => null;
   procedure Unpack_T0 (B  : in Bytes_416; T0 : out Poly_Zq)
     with No_Inline, Global => null;

   --  s1/s2 for eta = 2: 3 bits/coeff (96 bytes), encodes 2 - s in 0..4.
   procedure Pack_Eta2   (S : in Poly_Zq;  R : out Bytes_96)
     with No_Inline, Global => null;
   procedure Unpack_Eta2 (B : in Bytes_96; S : out Poly_Zq; Valid : out Boolean)
     with No_Inline, Global => null;

   --  s1/s2 for eta = 4: 4 bits/coeff (128 bytes), encodes 4 - s in 0..8.
   procedure Pack_Eta4   (S : in Poly_Zq;   R : out Bytes_128)
     with No_Inline, Global => null;
   procedure Unpack_Eta4 (B : in Bytes_128; S : out Poly_Zq; Valid : out Boolean)
     with No_Inline, Global => null;

   --  z / y for gamma1 = 2^17: 18 bits/coeff (576 bytes), encodes 2^17 - z.
   procedure Pack_Z18   (Z : in Poly_Zq;   R : out Bytes_576)
     with No_Inline, Global => null;
   procedure Unpack_Z18 (B : in Bytes_576; Z : out Poly_Zq)
     with No_Inline, Global => null;

   --  z / y for gamma1 = 2^19: 20 bits/coeff (640 bytes), encodes 2^19 - z.
   procedure Pack_Z20   (Z : in Poly_Zq;   R : out Bytes_640)
     with No_Inline, Global => null;
   procedure Unpack_Z20 (B : in Bytes_640; Z : out Poly_Zq)
     with No_Inline, Global => null;

   --  w1 for gamma2 = 95232 (6 bits/coeff, 192 bytes, values 0..43).
   procedure Pack_W1_6 (W1 : in Poly_W1; R : out Bytes_192)
     with No_Inline, Global => null;

   --  w1 for gamma2 = 261888 (4 bits/coeff, 128 bytes, values 0..15).
   procedure Pack_W1_4 (W1 : in Poly_W1; R : out Bytes_128)
     with No_Inline, Global => null;

   ----------------------------------------------------------------------------
   --  Sampling (FIPS 204 Algorithms 29, 30, 31)
   ----------------------------------------------------------------------------

   --  Algorithm 30: RejNTTPoly(rho || s || r) via SHAKE128 (public inputs).
   procedure RejNTTPoly
     (Rho : in  Bytes_32;
      Col : in  Byte;
      Row : in  Byte;
      A   : out NTT_Poly_Zq)
     with No_Inline, Global => null;

   --  Algorithm 31: RejBoundedPoly(rho' || LE16(Nonce)) via SHAKE256.
   procedure RejBoundedPoly_Eta2
     (Rho_Prime : in  Bytes_64;
      Nonce     : in  U16;
      S         : out Poly_Zq)
     with No_Inline, Global => null;

   procedure RejBoundedPoly_Eta4
     (Rho_Prime : in  Bytes_64;
      Nonce     : in  U16;
      S         : out Poly_Zq)
     with No_Inline, Global => null;

   --  Algorithm 29: SampleInBall(c_tilde) via SHAKE256 (public c_tilde).
   procedure SampleInBall
     (C_Tilde : in  Byte_Seq;
      Tau     : in  Positive;
      C       : out Poly_Zq)
     with No_Inline,
          Global => null,
          Pre    => C_Tilde'First = 0
                    and C_Tilde'Length in 32 | 48 | 64
                    and Tau in 39 | 49 | 60;

   ----------------------------------------------------------------------------
   --  SHAKE256 helpers (all scrub their sponge contexts on exit)
   ----------------------------------------------------------------------------

   --  H_KeyGen: SHAKE256 (Xi || K || L, 128) -> (Rho, Rho_Prime, Key_K).
   procedure H_KeyGen
     (Xi        : in  Bytes_32;
      Param_K   : in  Byte;
      Param_L   : in  Byte;
      Rho       : out Bytes_32;
      Rho_Prime : out Bytes_64;
      Key_K     : out Bytes_32)
     with No_Inline, Global => null;

   --  H_TR: SHAKE256 (PK, 64) -> tr.
   procedure H_TR (PK : in Byte_Seq; TR : out Bytes_64)
     with No_Inline,
          Global => null,
          Pre    => PK'First = 0 and PK'Last <= I32 (Natural'Last - 1);

   --  H_Mu_External: SHAKE256 (tr || 0x00 || len(ctx) || ctx || M, 64) -> mu.
   procedure H_Mu_External
     (TR  : in  Bytes_64;
      Msg : in  Byte_Seq;
      Ctx : in  Byte_Seq;
      Mu  : out Bytes_64)
     with No_Inline,
          Global => null,
          Pre    => Ctx'Length <= Max_Context_Len
                    and (Msg'Length = 0 or else Msg'Last <= I32 (Natural'Last - 1))
                    and (Ctx'Length = 0 or else Ctx'Last <= I32 (Natural'Last - 1));

   --  H_Mu_Internal: SHAKE256 (tr || M_Prime, 64) -> mu (for ACVP internal).
   procedure H_Mu_Internal
     (TR      : in  Bytes_64;
      M_Prime : in  Byte_Seq;
      Mu      : out Bytes_64)
     with No_Inline,
          Global => null,
          Pre    => M_Prime'Length = 0
                    or else M_Prime'Last <= I32 (Natural'Last - 1);

   --  H_Rho_Prime_Prime: SHAKE256 (K || Rnd || Mu, 64) -> rho''.
   procedure H_Rho_Prime_Prime
     (Key_K : in  Bytes_32;
      Rnd   : in  Bytes_32;
      Mu    : in  Bytes_64;
      RPP   : out Bytes_64)
     with No_Inline, Global => null;

   --  H_Mask_18 / H_Mask_20: SHAKE256 (rho'' || LE16(Nonce), 576 or 640).
   procedure H_Mask_18
     (RPP   : in  Bytes_64;
      Nonce : in  U16;
      Out_B : out Bytes_576)
     with No_Inline, Global => null;

   procedure H_Mask_20
     (RPP   : in  Bytes_64;
      Nonce : in  U16;
      Out_B : out Bytes_640)
     with No_Inline, Global => null;

   --  H_Challenge: SHAKE256 (Mu || W1_Encoded, C_Tilde'Length) -> C_Tilde.
   procedure H_Challenge
     (Mu         : in  Bytes_64;
      W1_Encoded : in  Byte_Seq;
      C_Tilde    : out Byte_Seq)
     with No_Inline,
          Global => null,
          Pre    => W1_Encoded'First = 0
                    and W1_Encoded'Last <= I32 (Natural'Last - 1)
                    and C_Tilde'First = 0
                    and C_Tilde'Length in 32 | 48 | 64;

   ----------------------------------------------------------------------------
   --  Constant-time byte sequence equality
   ----------------------------------------------------------------------------
   function Byte_Seq_Equal (X, Y : in Byte_Seq) return Boolean
     with No_Inline,
          Global => null,
          Pre    => X'First = Y'First
                    and X'Last = Y'Last
                    and X'Length >= 1,
          Post   => Byte_Seq_Equal'Result =
                      (for all I in X'Range => X (I) = Y (I));

end MLDSA;
