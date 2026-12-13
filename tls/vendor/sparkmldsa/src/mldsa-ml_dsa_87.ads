-------------------------------------------------------------------------------
--  Copyright (c) 2026 Jon Andrew
--  SPDX-License-Identifier: BSD-3-Clause
--
--  FIPS 204 ML-DSA-87 parameter set (Security Category 5).
--  PK = 2592 B, SK = 4896 B, Sig = 4627 B.
-------------------------------------------------------------------------------

with MLDSA.Generic_DSA;

package MLDSA.ML_DSA_87 is new MLDSA.Generic_DSA
  (K           => 8,
   L           => 7,
   Eta         => 2,
   Tau         => 60,
   Gamma1_Bits => 19,
   Gamma2      => 261_888,
   Omega       => 75,
   C_Tilde_Len => 64);
