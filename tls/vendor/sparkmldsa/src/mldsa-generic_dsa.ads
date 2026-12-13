-------------------------------------------------------------------------------
--  Copyright (c) 2026 Jon Andrew
--  SPDX-License-Identifier: BSD-3-Clause
--
--  Generic FIPS 204 ML-DSA implementation parameterized over the three
--  NIST parameter sets (ML-DSA-44, ML-DSA-65, ML-DSA-87).
--
--  All secret-bearing operations are procedural (out parameters) and scrub
--  secret intermediates before returning. No heap allocation, no secondary
--  stack, no pragma Assume.
-------------------------------------------------------------------------------

generic
   K             : in I32;       --  4, 6, or 8
   L             : in I32;       --  4, 5, or 7
   Eta           : in I32;       --  2 or 4
   Tau           : in Positive;  --  39, 49, or 60
   Gamma1_Bits   : in Positive;  --  17 (gamma1 = 2**17) or 19 (gamma1 = 2**19)
   Gamma2        : in I32;       --  95232 or 261888
   Omega         : in Natural;   --  80, 55, or 75
   C_Tilde_Len   : in I32;       --  32, 48, or 64 (lambda / 4)
package MLDSA.Generic_DSA
  with SPARK_Mode => On
is
   --  FIPS 204 Table 1: permit only the three standardized parameter sets.
   pragma Assert
     ((K = 4 and L = 4 and Eta = 2 and Tau = 39 and Gamma1_Bits = 17
       and Gamma2 = 95_232  and Omega = 80 and C_Tilde_Len = 32) or
      (K = 6 and L = 5 and Eta = 4 and Tau = 49 and Gamma1_Bits = 19
       and Gamma2 = 261_888 and Omega = 55 and C_Tilde_Len = 48) or
      (K = 8 and L = 7 and Eta = 2 and Tau = 60 and Gamma1_Bits = 19
       and Gamma2 = 261_888 and Omega = 75 and C_Tilde_Len = 64));

   Parameter_K     : constant I32     := K;
   Parameter_L     : constant I32     := L;
   Parameter_Eta   : constant I32     := Eta;
   Parameter_Tau   : constant Positive := Tau;
   Parameter_Omega : constant Natural := Omega;

   Eta_Poly_Bytes  : constant I32 := (if Eta = 2 then 96 else 128);
   Z_Poly_Bytes    : constant I32 := (if Gamma1_Bits = 17 then 576 else 640);
   W1_Poly_Bytes   : constant I32 := (if Gamma2 = 95_232 then 192 else 128);

   --  Exact FIPS 204 Table 2 byte lengths:
   --    ML-DSA-44: PK = 1312, SK = 2560, Sig = 2420
   --    ML-DSA-65: PK = 1952, SK = 4032, Sig = 3309
   --    ML-DSA-87: PK = 2592, SK = 4896, Sig = 4627
   Public_Key_Bytes : constant I32 := 32 + 320 * K;
   Secret_Key_Bytes : constant I32 := 128 + (L + K) * Eta_Poly_Bytes + 416 * K;
   Signature_Bytes  : constant I32 := C_Tilde_Len + L * Z_Poly_Bytes + I32 (Omega) + K;
   C_Tilde_Bytes    : constant I32 := C_Tilde_Len;

   subtype Public_Key_Index is I32 range 0 .. Public_Key_Bytes - 1;
   subtype Public_Key is Byte_Seq (Public_Key_Index);

   subtype Secret_Key_Index is I32 range 0 .. Secret_Key_Bytes - 1;
   subtype Secret_Key is Byte_Seq (Secret_Key_Index);

   subtype Signature_Index is I32 range 0 .. Signature_Bytes - 1;
   subtype Signature is Byte_Seq (Signature_Index);

   type MLDSA_Key is record
      PK : Public_Key;
      SK : Secret_Key;
   end record;

   Empty_Context : constant Byte_Seq (1 .. 0) := (others => 0);

   ----------------------------------------------------------------------------
   --  Key Generation & Validation (FIPS 204 Algorithms 1 & 6)
   ----------------------------------------------------------------------------

   --  Deterministic key generation from 32-byte seed Xi (Algorithm 6).
   --  Also used to expand RFC 9881 seed-format PKCS#8 private keys.
   procedure KeyGen_Internal
     (Xi : in  Bytes_32;
      PK : out Public_Key;
      SK : out Secret_Key)
     with Global => null;

   --  Check that an expanded secret key's s1 and s2 encodings contain only
   --  coefficients in [-eta, eta].
   function SK_Valid (SK : in Secret_Key) return Boolean
     with Global => null;

   --  Derive the exact public key corresponding to an expanded secret key.
   --  Sets OK = True iff SK_Valid holds, tr = SHAKE256(PK, 64), and t0 matches.
   procedure Derive_Public_Key
     (SK : in  Secret_Key;
      PK : out Public_Key;
      OK : out Boolean)
     with Global => null,
          Post   => (if not OK then (for all I in PK'Range => PK (I) = 0));

   --  Check that PK is the exact public key corresponding to SK:
   --  verifies SK_Valid, rho equality, tr = SHAKE256(PK, 64), and recomputes
   --  t1 = HighBits(Power2Round(A*s1 + s2)) against PK's t1.
   function Public_Key_Matches_SK
     (PK : in Public_Key;
      SK : in Secret_Key) return Boolean
     with Global => null;

   ----------------------------------------------------------------------------
   --  Signing (FIPS 204 Algorithms 2 & 7)
   ----------------------------------------------------------------------------

   --  External FIPS 204 Algorithm 2: domain-separated ML-DSA.Sign.
   --  Pass 32 fresh DRBG bytes in Rnd for hedged signing (recommended), or
   --  (others => 0) for deterministic signing. TLS 1.3 and X.509 use
   --  Ctx => Empty_Context.
   procedure Sign
     (SK  : in  Secret_Key;
      Msg : in  Byte_Seq;
      Ctx : in  Byte_Seq;
      Rnd : in  Bytes_32;
      Sig : out Signature;
      OK  : out Boolean)
     with Global => null,
          Pre    => (Msg'Length = 0 or else Msg'Last <= I32 (Natural'Last - 1))
                    and (Ctx'Length = 0 or else Ctx'Last <= I32 (Natural'Last - 1)),
          Post   => (if Ctx'Length > Max_Context_Len then
                       not OK and (for all I in Sig'Range => Sig (I) = 0));

   --  Internal FIPS 204 Algorithm 7: ML-DSA.Sign_internal (for ACVP).
   procedure Sign_Internal
     (SK      : in  Secret_Key;
      M_Prime : in  Byte_Seq;
      Rnd     : in  Bytes_32;
      Sig     : out Signature;
      OK      : out Boolean)
     with Global => null,
          Pre    => M_Prime'Length = 0
                    or else M_Prime'Last <= I32 (Natural'Last - 1);

   --  External-mu signing (takes precomputed 64-byte mu = SHAKE256(tr || M')).
   procedure Sign_Mu
     (SK  : in  Secret_Key;
      Mu  : in  Bytes_64;
      Rnd : in  Bytes_32;
      Sig : out Signature;
      OK  : out Boolean)
     with Global => null;

   ----------------------------------------------------------------------------
   --  Verification (FIPS 204 Algorithms 3 & 8)
   ----------------------------------------------------------------------------

   --  External FIPS 204 Algorithm 3: domain-separated ML-DSA.Verify.
   function Verify
     (PK  : in Public_Key;
      Msg : in Byte_Seq;
      Ctx : in Byte_Seq;
      Sig : in Signature) return Boolean
     with Global => null,
          Pre    => (Msg'Length = 0 or else Msg'Last <= I32 (Natural'Last - 1))
                    and (Ctx'Length = 0 or else Ctx'Last <= I32 (Natural'Last - 1));

   --  Internal FIPS 204 Algorithm 8: ML-DSA.Verify_internal (for ACVP).
   function Verify_Internal
     (PK      : in Public_Key;
      M_Prime : in Byte_Seq;
      Sig     : in Signature) return Boolean
     with Global => null,
          Pre    => M_Prime'Length = 0
                    or else M_Prime'Last <= I32 (Natural'Last - 1);

   --  External-mu verification.
   function Verify_Mu
     (PK  : in Public_Key;
      Mu  : in Bytes_64;
      Sig : in Signature) return Boolean
     with Global => null;

end MLDSA.Generic_DSA;
