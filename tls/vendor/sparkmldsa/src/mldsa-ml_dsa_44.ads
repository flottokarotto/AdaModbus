-------------------------------------------------------------------------------
--  Copyright (c) 2026 Jon Andrew
--  SPDX-License-Identifier: BSD-3-Clause
--
--  FIPS 204 ML-DSA-44 parameter set (Security Category 2).
--  PK = 1312 B, SK = 2560 B, Sig = 2420 B.
-------------------------------------------------------------------------------

with MLDSA.Generic_DSA;

package MLDSA.ML_DSA_44 is new MLDSA.Generic_DSA
  (K           => 4,
   L           => 4,
   Eta         => 2,
   Tau         => 39,
   Gamma1_Bits => 17,
   Gamma2      => 95_232,
   Omega       => 80,
   C_Tilde_Len => 32);
