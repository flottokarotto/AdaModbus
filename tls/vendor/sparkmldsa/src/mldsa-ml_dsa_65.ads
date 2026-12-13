-------------------------------------------------------------------------------
--  Copyright (c) 2026 Jon Andrew
--  SPDX-License-Identifier: BSD-3-Clause
--
--  FIPS 204 ML-DSA-65 parameter set (Security Category 3).
--  PK = 1952 B, SK = 4032 B, Sig = 3309 B.
-------------------------------------------------------------------------------

with MLDSA.Generic_DSA;

package MLDSA.ML_DSA_65 is new MLDSA.Generic_DSA
  (K           => 6,
   L           => 5,
   Eta         => 4,
   Tau         => 49,
   Gamma1_Bits => 19,
   Gamma2      => 261_888,
   Omega       => 55,
   C_Tilde_Len => 48);
