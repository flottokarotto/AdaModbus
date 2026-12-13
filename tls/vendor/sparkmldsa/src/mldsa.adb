-------------------------------------------------------------------------------
--  Copyright (c) 2026 Jon Andrew
--  SPDX-License-Identifier: BSD-3-Clause
--
--  SPARK ML-DSA (FIPS 204) parameter-independent core implementation.
-------------------------------------------------------------------------------

with SHAKE; use SHAKE;

package body MLDSA
  with SPARK_Mode => On
is
   pragma Warnings (GNATprove, Off, "postcondition does not mention function result");
   pragma Warnings (GNATprove, Off, "conjunct in postcondition does not check the outcome");

   ----------------------------------------------------------------------------
   --  Constant-time field arithmetic mod Q = 8380417 = 2**23 - 2**13 + 1
   ----------------------------------------------------------------------------
   package body Zq
     with SPARK_Mode => On
   is
      Two_23      : constant := 8_388_608;
      Mask_23     : constant U64 := 8_388_607;
      Delta_Q     : constant U64 := 8_191;  --  2**23 - Q = 2**13 - 1
      Half_Q      : constant I32 := (Q - 1) / 2;

      function "+" (Left, Right : in T) return T is
         R      : I32;
         Reduce : I32;
      begin
         R := I32 (Left) + I32 (Right);
         pragma Assert (R >= 0 and R <= 2 * (Q - 1));
         Reduce := Boolean'Pos (R >= Q);
         R := R - Reduce * Q;
         pragma Assert (R >= 0 and R < Q);
         pragma Assert (R = (I32 (Left) + I32 (Right)) mod Q);
         return T (R);
      end "+";

      function "-" (Left, Right : in T) return T is
         R      : I32;
         Reduce : I32;
      begin
         R := I32 (Left) - I32 (Right);
         pragma Assert (R > -Q and R < Q);
         Reduce := Boolean'Pos (R < 0);
         R := R + Reduce * Q;
         pragma Assert (R >= 0 and R < Q);
         pragma Assert (R = (I32 (Left) - I32 (Right)) mod Q);
         return T (R);
      end "-";

      function "*" (Left, Right : in T) return T is
         R1 : constant U64 := U64 (Left) * U64 (Right);
         A1, B1, S1 : U64;
         A2, B2, S2 : U64;
         A3, B3, S3 : U64;
         R          : I32;
         Reduce     : I32;
      begin
         --  2**23 = Q + 8191, so X = A * 2**23 + B => A * 8191 + B = X - A * Q.
         --  Three shifts reduce (Q - 1)**2 < 2**46 into 0 .. 8_454_135 < 2 * Q.
         pragma Assert (R1 < 2**46);
         A1 := Shift_Right (R1, 23);
         B1 := R1 and Mask_23;
         pragma Assert (A1 = R1 / Two_23 and B1 = R1 mod Two_23);
         pragma Assert (A1 <= 8_388_607);
         S1 := A1 * Delta_Q + B1;
         pragma Assert (S1 < 2**36);
         pragma Assert (R1 = S1 + A1 * U64 (Q));

         A2 := Shift_Right (S1, 23);
         B2 := S1 and Mask_23;
         pragma Assert (A2 = S1 / Two_23 and B2 = S1 mod Two_23);
         pragma Assert (A2 <= 8_191);
         S2 := A2 * Delta_Q + B2;
         pragma Assert (S2 <= 75_481_088);
         pragma Assert (S1 = S2 + A2 * U64 (Q));

         A3 := Shift_Right (S2, 23);
         B3 := S2 and Mask_23;
         pragma Assert (A3 = S2 / Two_23 and B3 = S2 mod Two_23);
         pragma Assert (A3 <= 8);
         S3 := A3 * Delta_Q + B3;
         pragma Assert (S3 <= 8_454_135);
         pragma Assert (S2 = S3 + A3 * U64 (Q));
         pragma Assert (R1 = S3 + (A1 + A2 + A3) * U64 (Q));

         R := I32 (S3);
         pragma Assert (R >= 0 and R < 2 * Q);
         Reduce := Boolean'Pos (R >= Q);
         R := R - Reduce * Q;
         pragma Assert (R >= 0 and R < Q);
         declare
            K_Q : constant I64 := I64 (A1 + A2 + A3) + I64 (Reduce);
         begin
            pragma Assert (I64 (Left) * I64 (Right) = K_Q * I64 (Q) + I64 (R));
            pragma Assert ((K_Q * I64 (Q) + I64 (R)) mod Q = I64 (R));
            pragma Assert (I64 (R) = (I64 (Left) * I64 (Right)) mod Q);
         end;
         return T (R);
      end "*";

      function Centered_Abs (X : in T) return Centered_Mag is
         V    : constant I32 := I32 (X);
         High : constant I32 := Boolean'Pos (V > Half_Q);
         --  If V > Half_Q, |V - Q| = Q - V; else V.
         --  Branchless: V + High * (Q - 2 * V).
         Res  : constant I32 := V + High * (Q - 2 * V);
      begin
         pragma Assert (Res in Centered_Mag);
         return Res;
      end Centered_Abs;
   end Zq;

   use Zq;

   ----------------------------------------------------------------------------
   --  FIPS 204 NTT twiddle table: Zetas (k) = 1753 ** BitRev8 (k) mod Q
   ----------------------------------------------------------------------------
   type Zeta_Table is array (Index_256) of Zq.T;

   Zetas : constant Zeta_Table :=
     (      1, 4808194, 3765607, 3761513, 5178923, 5496691, 5234739, 5178987,
      7778734, 3542485, 2682288, 2129892, 3764867, 7375178,  557458, 7159240,
      5010068, 4317364, 2663378, 6705802, 4855975, 7946292,  676590, 7044481,
      5152541, 1714295, 2453983, 1460718, 7737789, 4795319, 2815639, 2283733,
      3602218, 3182878, 2740543, 4793971, 5269599, 2101410, 3704823, 1159875,
       394148,  928749, 1095468, 4874037, 2071829, 4361428, 3241972, 2156050,
      3415069, 1759347, 7562881, 4805951, 3756790, 6444618, 6663429, 4430364,
      5483103, 3192354,  556856, 3870317, 2917338, 1853806, 3345963, 1858416,
      3073009, 1277625, 5744944, 3852015, 4183372, 5157610, 5258977, 8106357,
      2508980, 2028118, 1937570, 4564692, 2811291, 5396636, 7270901, 4158088,
      1528066,  482649, 1148858, 5418153, 7814814,  169688, 2462444, 5046034,
      4213992, 4892034, 1987814, 5183169, 1736313,  235407, 5130263, 3258457,
      5801164, 1787943, 5989328, 6125690, 3482206, 4197502, 7080401, 6018354,
      7062739, 2461387, 3035980,  621164, 3901472, 7153756, 2925816, 3374250,
      1356448, 5604662, 2683270, 5601629, 4912752, 2312838, 7727142, 7921254,
       348812, 8052569, 1011223, 6026202, 4561790, 6458164, 6143691, 1744507,
         1753, 6444997, 5720892, 6924527, 2660408, 6600190, 8321269, 2772600,
      1182243,   87208,  636927, 4415111, 4423672, 6084020, 5095502, 4663471,
      8352605,  822541, 1009365, 5926272, 6400920, 1596822, 4423473, 4620952,
      6695264, 4969849, 2678278, 4611469, 4829411,  635956, 8129971, 5925040,
      4234153, 6607829, 2192938, 6653329, 2387513, 4768667, 8111961, 5199961,
      3747250, 2296099, 1239911, 4541938, 3195676, 2642980, 1254190, 8368000,
      2998219,  141835, 8291116, 2513018, 7025525,  613238, 7070156, 6161950,
      7921677, 6458423, 4040196, 4908348, 2039144, 6500539, 7561656, 6201452,
      6757063, 2105286, 6006015, 6346610,  586241, 7200804,  527981, 5637006,
      6903432, 1994046, 2491325, 6987258,  507927, 7192532, 7655613, 6545891,
      5346675, 8041997, 2647994, 3009748, 5767564, 4148469,  749577, 4357667,
      3980599, 2569011, 6764887, 1723229, 1665318, 2028038, 1163598, 5011144,
      3994671, 8368538, 7009900, 3020393, 3363542,  214880,  545376, 7609976,
      3105558, 7277073,  508145, 7826699,  860144, 3430436,  140244, 6866265,
      6195333, 3123762, 2358373, 6187330, 5365997, 6663603, 2926054, 7987710,
      8077412, 3531229, 4405932, 4606686, 1900052, 7598542, 1054478, 7648983);

   Inv_256 : constant Zq.T := 8_347_681;  --  256**(-1) mod Q

   subtype NTT_Stage is Natural range 0 .. 7;
   subtype Len_T is I32 range 1 .. 128;
   subtype Count_T is I32 range 1 .. 128;

   Stage_Len   : constant array (NTT_Stage) of Len_T   :=
     (128, 64, 32, 16, 8, 4, 2, 1);
   Stage_Count : constant array (NTT_Stage) of Count_T :=
     (1, 2, 4, 8, 16, 32, 64, 128);

   ----------------------------------------------------------------------------
   --  Sanitisation
   ----------------------------------------------------------------------------

   procedure Sanitize (R : out Byte_Seq) is
   begin
      R := (others => 0);
      pragma Inspection_Point (R);
   end Sanitize;

   procedure Sanitize (R : out Poly_Zq) is
   begin
      R := (others => 0);
      pragma Inspection_Point (R);
   end Sanitize;

   procedure Sanitize (R : out NTT_Poly_Zq) is
   begin
      R := (others => 0);
      pragma Inspection_Point (R);
   end Sanitize;

   procedure Sanitize (R : out Poly_Hints) is
   begin
      R := (others => 0);
      pragma Inspection_Point (R);
   end Sanitize;

   ----------------------------------------------------------------------------
   --  Polynomial arithmetic
   ----------------------------------------------------------------------------

   procedure Add (Left, Right : in Poly_Zq; R : out Poly_Zq) is
   begin
      for I in Index_256 loop
         R (I) := Left (I) + Right (I);
      end loop;
   end Add;

   procedure Sub (Left, Right : in Poly_Zq; R : out Poly_Zq) is
   begin
      for I in Index_256 loop
         R (I) := Left (I) - Right (I);
      end loop;
   end Sub;

   procedure Neg (X : in Poly_Zq; R : out Poly_Zq) is
   begin
      for I in Index_256 loop
         R (I) := Zq.T (0) - X (I);
      end loop;
   end Neg;

   procedure Add_To (R : in out NTT_Poly_Zq; X : in NTT_Poly_Zq) is
   begin
      for I in Index_256 loop
         R (I) := R (I) + X (I);
      end loop;
   end Add_To;

   procedure Sub_NTT (Left, Right : in NTT_Poly_Zq; R : out NTT_Poly_Zq) is
   begin
      for I in Index_256 loop
         R (I) := Left (I) - Right (I);
      end loop;
   end Sub_NTT;

   procedure Scale_T1_2D (T1 : in Poly_T1; R : out Poly_Zq) is
      --  T1 (I) in 0 .. 1023; T1 * 8192 in 0 .. 8_380_416 = Q - 1!
   begin
      for I in Index_256 loop
         R (I) := Zq.T (U32 (T1 (I)) * 8_192);
      end loop;
   end Scale_T1_2D;

   procedure Infinity_Norm (P : in Poly_Zq; Norm : out Zq.Centered_Mag) is
      Max_Val : Zq.Centered_Mag := 0;
   begin
      for I in Index_256 loop
         declare
            Mag : constant Zq.Centered_Mag := Centered_Abs (P (I));
            Gt  : constant I32 := Boolean'Pos (Mag > Max_Val);
         begin
            --  Branchless max: Max_Val + Gt * (Mag - Max_Val)
            Max_Val := Max_Val + Gt * (Mag - Max_Val);
         end;
      end loop;
      Norm := Max_Val;
   end Infinity_Norm;

   ----------------------------------------------------------------------------
   --  NTT & Inverse NTT (FIPS 204 Algorithms 41, 42, 45)
   ----------------------------------------------------------------------------

   procedure NTT (F : in Poly_Zq; F_Hat : out NTT_Poly_Zq) is
      M     : I32 := 1;
      Len   : Len_T;
      Count : Count_T;

      procedure NTT_Inner (Zeta : in Zq.T; Start : in Index_256)
        with No_Inline,
             Global => (In_Out => F_Hat, Input => Len),
             Pre    => Start <= 254 and Start + 2 * Len <= 256
      is
         T : Zq.T;
      begin
         for J in Index_256 range Start .. Start + (Len - 1) loop
            T               := Zeta * F_Hat (J + Len);
            F_Hat (J + Len) := F_Hat (J) - T;
            F_Hat (J)       := F_Hat (J) + T;
         end loop;
      end NTT_Inner;
   begin
      F_Hat := NTT_Poly_Zq (F);

      for I in NTT_Stage loop
         Len   := Stage_Len (I);
         Count := Stage_Count (I);
         for J in I32 range 0 .. Count - 1 loop
            pragma Loop_Invariant (Len = Stage_Len (I) and Count = Stage_Count (I));
            pragma Loop_Invariant (Count * Len = 128);
            pragma Loop_Invariant (J * 2 * Len <= 256 - 2 * Len);
            pragma Loop_Invariant (M = Count + J);
            pragma Loop_Invariant (M in 1 .. 255);

            NTT_Inner (Zeta  => Zetas (Index_256 (M)),
                       Start => Index_256 (J * 2 * Len));
            M := M + 1;
         end loop;

         pragma Loop_Invariant (M = 2 * Stage_Count (I));
      end loop;
      pragma Assert (M = 256);
   end NTT;

   procedure NTT_Inv (F_Hat : in NTT_Poly_Zq; F : out Poly_Zq) is
      M     : I32 := 255;
      Len   : Len_T;
      Count : Count_T;

      procedure NTT_Inv_Inner (Zeta : in Zq.T; Start : in Index_256)
        with No_Inline,
             Global => (In_Out => F, Input => Len),
             Pre    => Start <= 254 and Start + 2 * Len <= 256
      is
         T : Zq.T;
      begin
         for J in Index_256 range Start .. Start + (Len - 1) loop
            T           := F (J);
            F (J)       := T + F (J + Len);
            --  (T - F (J + Len)) * (-Zeta) = (F (J + Len) - T) * Zeta (mod Q)
            F (J + Len) := Zeta * (F (J + Len) - T);
         end loop;
      end NTT_Inv_Inner;
   begin
      F := Poly_Zq (F_Hat);

      for I in reverse NTT_Stage loop
         Len   := Stage_Len (I);
         Count := Stage_Count (I);
         for J in I32 range 0 .. Count - 1 loop
            pragma Loop_Invariant (Len = Stage_Len (I) and Count = Stage_Count (I));
            pragma Loop_Invariant (Count * Len = 128);
            pragma Loop_Invariant (J * 2 * Len <= 256 - 2 * Len);
            pragma Loop_Invariant (M = 2 * Count - 1 - J);
            pragma Loop_Invariant (M in 1 .. 255);

            NTT_Inv_Inner (Zeta  => Zetas (Index_256 (M)),
                           Start => Index_256 (J * 2 * Len));
            M := M - 1;
         end loop;
         pragma Loop_Invariant (M = Stage_Count (I) - 1);
      end loop;
      pragma Assert (M = 0);

      for I in Index_256 loop
         F (I) := F (I) * Inv_256;
      end loop;
   end NTT_Inv;

   procedure Multiply_NTT (F_Hat, G_Hat : in NTT_Poly_Zq; H_Hat : out NTT_Poly_Zq) is
   begin
      for I in Index_256 loop
         H_Hat (I) := F_Hat (I) * G_Hat (I);
      end loop;
   end Multiply_NTT;

   ----------------------------------------------------------------------------
   --  Power2Round (FIPS 204 Algorithm 35)
   ----------------------------------------------------------------------------

   procedure Power2Round_Poly
     (T_Poly : in  Poly_Zq;
      T1     : out Poly_T1;
      T0     : out Poly_Zq)
   is
      Two_D      : constant := 8_192;
      Half_Two_D : constant := 4_096;
   begin
      for I in Index_256 loop
         declare
            R   : constant I32 := I32 (T_Poly (I));
            Low : constant I32 := I32 (U32 (R) and 8_191);
            Gt  : constant I32 := Boolean'Pos (Low > Half_Two_D);
            R0  : constant I32 := Low - Gt * Two_D;
            R1  : constant I32 := I32 (Shift_Right (U32 (R - R0), 13));
            --  Convert signed R0 in -4095 .. 4096 to canonical Zq.T
            Neg_R0 : constant I32 := Boolean'Pos (R0 < 0);
         begin
            pragma Assert (Low in 0 .. 8_191);
            pragma Assert (R0 in -4_095 .. 4_096);
            pragma Assert (R - R0 >= 0 and R - R0 <= 8_380_416);
            pragma Assert (R1 in 0 .. 1_023);
            T1 (I) := T1_Coeff (R1);
            T0 (I) := Zq.T (R0 + Neg_R0 * Q);
         end;
      end loop;
   end Power2Round_Poly;

   ----------------------------------------------------------------------------
   --  Generic Decompose / HighBits / LowBits / MakeHint / UseHint
   ----------------------------------------------------------------------------

   package body Generic_Decompose is
      Two_Gamma2 : constant I32 := 2 * Gamma2;

      procedure Decompose_Coeff
        (R  : in  Zq.T;
         R1 : out R1_Range;
         R0 : out R0_Range)
      is
         R_I   : constant I32 := I32 (R);
         Quo   : I32 := I32 (Shift_Right (U64 (R_I) * Magic, 32));
         Rem_V : I32;
         Fix   : I32;
         Wrap  : I32;
         R0_V  : I32;
         R1_V  : I32;
         Spec  : I32;
      begin
         pragma Assert (Quo >= 0 and Quo <= M_Max);
         Rem_V := R_I - Quo * Two_Gamma2;
         pragma Assert (Rem_V >= 0 and Rem_V < 2 * Two_Gamma2);
         Fix   := Boolean'Pos (Rem_V >= Two_Gamma2);
         Quo   := Quo + Fix;
         Rem_V := Rem_V - Fix * Two_Gamma2;
         pragma Assert (Rem_V >= 0 and Rem_V < Two_Gamma2);
         pragma Assert (Quo >= 0 and Quo <= M_Max);

         Wrap := Boolean'Pos (Rem_V > Gamma2);
         R0_V := Rem_V - Wrap * Two_Gamma2;
         R1_V := Quo + Wrap;
         pragma Assert (R0_V in -(Gamma2 - 1) .. Gamma2);
         pragma Assert (R1_V in 0 .. M_Max);

         --  FIPS 204 Algorithm 36 line 3: if r+ - r0 = q - 1 (i.e. R1_V = M_Max)
         Spec := Boolean'Pos (R1_V = M_Max);
         R1_V := R1_V - Spec * M_Max;
         R0_V := R0_V - Spec;

         pragma Assert (R1_V in 0 .. M_Max - 1);
         pragma Assert (R0_V in -Gamma2 .. Gamma2);
         R1 := R1_Range (R1_V);
         R0 := R0_V;
      end Decompose_Coeff;

      procedure HighBits_Poly (P : in Poly_Zq; W1 : out Poly_W1) is
         R1 : R1_Range;
         R0 : R0_Range;
      begin
         for I in Index_256 loop
            Decompose_Coeff (P (I), R1, R0);
            W1 (I) := R1;
            pragma Loop_Invariant
              (for all J in 0 .. I => W1 (J) <= Byte (M_Max - 1));
         end loop;
         pragma Warnings (GNATprove, Off, "statement has no effect");
         pragma Warnings (GNATprove, Off, "unused assignment");
         R0 := 0;
         pragma Inspection_Point (R0);
         pragma Warnings (GNATprove, On, "unused assignment");
         pragma Warnings (GNATprove, On, "statement has no effect");
      end HighBits_Poly;

      procedure LowBits_Norm (P : in Poly_Zq; Norm : out Zq.Centered_Mag) is
         Max_Val : Zq.Centered_Mag := 0;
         R1      : R1_Range;
         R0      : R0_Range;
      begin
         for I in Index_256 loop
            Decompose_Coeff (P (I), R1, R0);
            declare
               Neg_B : constant I32 := Boolean'Pos (R0 < 0);
               --  Branchless abs(R0): R0 * (1 - 2 * Neg_B)
               Mag   : constant Zq.Centered_Mag := R0 - 2 * Neg_B * R0;
               Gt    : constant I32 := Boolean'Pos (Mag > Max_Val);
            begin
               Max_Val := Max_Val + Gt * (Mag - Max_Val);
            end;
         end loop;
         Norm := Max_Val;
         pragma Warnings (GNATprove, Off, "statement has no effect");
         pragma Warnings (GNATprove, Off, "unused assignment");
         R0 := 0;
         R1 := 0;
         pragma Inspection_Point (R0);
         pragma Inspection_Point (R1);
         pragma Warnings (GNATprove, On, "unused assignment");
         pragma Warnings (GNATprove, On, "statement has no effect");
      end LowBits_Norm;

      procedure MakeHint_Poly
        (Z_Poly : in  Poly_Zq;
         R_Poly : in  Poly_Zq;
         H      : out Poly_Hints;
         Weight : out Natural)
      is
         Count : Natural := 0;
         R1, V1 : R1_Range;
         R0, V0 : R0_Range;
      begin
         for I in Index_256 loop
            pragma Loop_Invariant (Count <= Natural (I));
            Decompose_Coeff (R_Poly (I), R1, R0);
            Decompose_Coeff (R_Poly (I) + Z_Poly (I), V1, V0);
            declare
               Bit : constant U8_Bit := Boolean'Pos (R1 /= V1);
            begin
               H (I) := Bit;
               Count := Count + Natural (Bit);
            end;
         end loop;
         Weight := Count;
         pragma Warnings (GNATprove, Off, "statement has no effect");
         pragma Warnings (GNATprove, Off, "unused assignment");
         R0 := 0;
         V0 := 0;
         R1 := 0;
         V1 := 0;
         pragma Inspection_Point (R0);
         pragma Inspection_Point (V0);
         pragma Inspection_Point (R1);
         pragma Inspection_Point (V1);
         pragma Warnings (GNATprove, On, "unused assignment");
         pragma Warnings (GNATprove, On, "statement has no effect");
      end MakeHint_Poly;

      procedure UseHint_Poly
        (H      : in  Poly_Hints;
         R_Poly : in  Poly_Zq;
         W1     : out Poly_W1)
      is
         R1 : R1_Range;
         R0 : R0_Range;
      begin
         for I in Index_256 loop
            Decompose_Coeff (R_Poly (I), R1, R0);
            if H (I) = 1 then
               if R0 > 0 then
                  if I32 (R1) = M_Max - 1 then
                     W1 (I) := 0;
                  else
                     W1 (I) := R1 + 1;
                  end if;
               else
                  if R1 = 0 then
                     W1 (I) := Byte (M_Max - 1);
                  else
                     W1 (I) := R1 - 1;
                  end if;
               end if;
            else
               W1 (I) := R1;
            end if;
            pragma Loop_Invariant
              (for all J in 0 .. I => W1 (J) <= Byte (M_Max - 1));
         end loop;
      end UseHint_Poly;
   end Generic_Decompose;

   ----------------------------------------------------------------------------
   --  Byte-wise Bit Packing & Unpacking (FIPS 204 Algorithms 16-19)
   ----------------------------------------------------------------------------

   procedure Pack_T1 (T1 : in Poly_T1; R : out Bytes_320) is
   begin
      R := (others => 0);
      for I in I32 range 0 .. 63 loop
         declare
            U0 : constant U32 := U32 (T1 (4 * I));
            U1 : constant U32 := U32 (T1 (4 * I + 1));
            U2 : constant U32 := U32 (T1 (4 * I + 2));
            U3 : constant U32 := U32 (T1 (4 * I + 3));
         begin
            R (5 * I)     := Byte (U0 and 16#FF#);
            R (5 * I + 1) := Byte (Shift_Right (U0, 8) or Shift_Left (U1 and 16#3F#, 2));
            R (5 * I + 2) := Byte (Shift_Right (U1, 6) or Shift_Left (U2 and 16#0F#, 4));
            R (5 * I + 3) := Byte (Shift_Right (U2, 4) or Shift_Left (U3 and 16#03#, 6));
            R (5 * I + 4) := Byte (Shift_Right (U3, 2) and 16#FF#);
         end;
      end loop;
   end Pack_T1;

   procedure Unpack_T1 (B : in Bytes_320; T1 : out Poly_T1) is
   begin
      T1 := (others => 0);
      for I in I32 range 0 .. 63 loop
         declare
            B0 : constant U32 := U32 (B (5 * I));
            B1 : constant U32 := U32 (B (5 * I + 1));
            B2 : constant U32 := U32 (B (5 * I + 2));
            B3 : constant U32 := U32 (B (5 * I + 3));
            B4 : constant U32 := U32 (B (5 * I + 4));
         begin
            T1 (4 * I)     := T1_Coeff ((B0 or Shift_Left (B1, 8)) and 16#3FF#);
            T1 (4 * I + 1) := T1_Coeff ((Shift_Right (B1, 2) or Shift_Left (B2, 6)) and 16#3FF#);
            T1 (4 * I + 2) := T1_Coeff ((Shift_Right (B2, 4) or Shift_Left (B3, 4)) and 16#3FF#);
            T1 (4 * I + 3) := T1_Coeff ((Shift_Right (B3, 6) or Shift_Left (B4, 2)) and 16#3FF#);
         end;
      end loop;
   end Unpack_T1;

   procedure Pack_T0 (T0 : in Poly_Zq; R : out Bytes_416) is
   begin
      R := (others => 0);
      for I in I32 range 0 .. 31 loop
         declare
            U0 : constant U32 := U32 (Zq.T (4_096) - T0 (8 * I)) and 16#1FFF#;
            U1 : constant U32 := U32 (Zq.T (4_096) - T0 (8 * I + 1)) and 16#1FFF#;
            U2 : constant U32 := U32 (Zq.T (4_096) - T0 (8 * I + 2)) and 16#1FFF#;
            U3 : constant U32 := U32 (Zq.T (4_096) - T0 (8 * I + 3)) and 16#1FFF#;
            U4 : constant U32 := U32 (Zq.T (4_096) - T0 (8 * I + 4)) and 16#1FFF#;
            U5 : constant U32 := U32 (Zq.T (4_096) - T0 (8 * I + 5)) and 16#1FFF#;
            U6 : constant U32 := U32 (Zq.T (4_096) - T0 (8 * I + 6)) and 16#1FFF#;
            U7 : constant U32 := U32 (Zq.T (4_096) - T0 (8 * I + 7)) and 16#1FFF#;
         begin
            R (13 * I)      := Byte (U0 and 16#FF#);
            R (13 * I + 1)  := Byte (Shift_Right (U0, 8) or Shift_Left (U1 and 16#07#, 5));
            R (13 * I + 2)  := Byte (Shift_Right (U1, 3) and 16#FF#);
            R (13 * I + 3)  := Byte (Shift_Right (U1, 11) or Shift_Left (U2 and 16#3F#, 2));
            R (13 * I + 4)  := Byte (Shift_Right (U2, 6) or Shift_Left (U3 and 16#01#, 7));
            R (13 * I + 5)  := Byte (Shift_Right (U3, 1) and 16#FF#);
            R (13 * I + 6)  := Byte (Shift_Right (U3, 9) or Shift_Left (U4 and 16#0F#, 4));
            R (13 * I + 7)  := Byte (Shift_Right (U4, 4) and 16#FF#);
            R (13 * I + 8)  := Byte (Shift_Right (U4, 12) or Shift_Left (U5 and 16#7F#, 1));
            R (13 * I + 9)  := Byte (Shift_Right (U5, 7) or Shift_Left (U6 and 16#03#, 6));
            R (13 * I + 10) := Byte (Shift_Right (U6, 2) and 16#FF#);
            R (13 * I + 11) := Byte (Shift_Right (U6, 10) or Shift_Left (U7 and 16#1F#, 3));
            R (13 * I + 12) := Byte (Shift_Right (U7, 5) and 16#FF#);
         end;
      end loop;
   end Pack_T0;

   procedure Unpack_T0 (B : in Bytes_416; T0 : out Poly_Zq) is
   begin
      T0 := (others => 0);
      for I in I32 range 0 .. 31 loop
         declare
            B0  : constant U32 := U32 (B (13 * I));
            B1  : constant U32 := U32 (B (13 * I + 1));
            B2  : constant U32 := U32 (B (13 * I + 2));
            B3  : constant U32 := U32 (B (13 * I + 3));
            B4  : constant U32 := U32 (B (13 * I + 4));
            B5  : constant U32 := U32 (B (13 * I + 5));
            B6  : constant U32 := U32 (B (13 * I + 6));
            B7  : constant U32 := U32 (B (13 * I + 7));
            B8  : constant U32 := U32 (B (13 * I + 8));
            B9  : constant U32 := U32 (B (13 * I + 9));
            B10 : constant U32 := U32 (B (13 * I + 10));
            B11 : constant U32 := U32 (B (13 * I + 11));
            B12 : constant U32 := U32 (B (13 * I + 12));

            U0 : constant U32 := (B0 or Shift_Left (B1, 8)) and 16#1FFF#;
            U1 : constant U32 :=
              (Shift_Right (B1, 5) or Shift_Left (B2, 3) or Shift_Left (B3, 11)) and 16#1FFF#;
            U2 : constant U32 := (Shift_Right (B3, 2) or Shift_Left (B4, 6)) and 16#1FFF#;
            U3 : constant U32 :=
              (Shift_Right (B4, 7) or Shift_Left (B5, 1) or Shift_Left (B6, 9)) and 16#1FFF#;
            U4 : constant U32 :=
              (Shift_Right (B6, 4) or Shift_Left (B7, 4) or Shift_Left (B8, 12)) and 16#1FFF#;
            U5 : constant U32 := (Shift_Right (B8, 1) or Shift_Left (B9, 7)) and 16#1FFF#;
            U6 : constant U32 :=
              (Shift_Right (B9, 6) or Shift_Left (B10, 2) or Shift_Left (B11, 10)) and 16#1FFF#;
            U7 : constant U32 := (Shift_Right (B11, 3) or Shift_Left (B12, 5)) and 16#1FFF#;
         begin
            T0 (8 * I)     := Zq.T (4_096) - Zq.T (U0);
            T0 (8 * I + 1) := Zq.T (4_096) - Zq.T (U1);
            T0 (8 * I + 2) := Zq.T (4_096) - Zq.T (U2);
            T0 (8 * I + 3) := Zq.T (4_096) - Zq.T (U3);
            T0 (8 * I + 4) := Zq.T (4_096) - Zq.T (U4);
            T0 (8 * I + 5) := Zq.T (4_096) - Zq.T (U5);
            T0 (8 * I + 6) := Zq.T (4_096) - Zq.T (U6);
            T0 (8 * I + 7) := Zq.T (4_096) - Zq.T (U7);
         end;
      end loop;
   end Unpack_T0;

   procedure Pack_Eta2 (S : in Poly_Zq; R : out Bytes_96) is
   begin
      R := (others => 0);
      for I in I32 range 0 .. 31 loop
         declare
            U0 : constant U32 := U32 (Zq.T (2) - S (8 * I)) and 7;
            U1 : constant U32 := U32 (Zq.T (2) - S (8 * I + 1)) and 7;
            U2 : constant U32 := U32 (Zq.T (2) - S (8 * I + 2)) and 7;
            U3 : constant U32 := U32 (Zq.T (2) - S (8 * I + 3)) and 7;
            U4 : constant U32 := U32 (Zq.T (2) - S (8 * I + 4)) and 7;
            U5 : constant U32 := U32 (Zq.T (2) - S (8 * I + 5)) and 7;
            U6 : constant U32 := U32 (Zq.T (2) - S (8 * I + 6)) and 7;
            U7 : constant U32 := U32 (Zq.T (2) - S (8 * I + 7)) and 7;
         begin
            R (3 * I)     := Byte (U0 or Shift_Left (U1, 3) or Shift_Left (U2 and 3, 6));
            R (3 * I + 1) :=
              Byte (Shift_Right (U2, 2) or Shift_Left (U3, 1)
                    or Shift_Left (U4, 4) or Shift_Left (U5 and 1, 7));
            R (3 * I + 2) := Byte (Shift_Right (U5, 1) or Shift_Left (U6, 2) or Shift_Left (U7, 5));
         end;
      end loop;
   end Pack_Eta2;

   procedure Unpack_Eta2 (B : in Bytes_96; S : out Poly_Zq; Valid : out Boolean) is
      Bad : U32 := 0;
   begin
      S := (others => 0);
      for I in I32 range 0 .. 31 loop
         declare
            B0 : constant U32 := U32 (B (3 * I));
            B1 : constant U32 := U32 (B (3 * I + 1));
            B2 : constant U32 := U32 (B (3 * I + 2));

            U0 : constant U32 := B0 and 7;
            U1 : constant U32 := Shift_Right (B0, 3) and 7;
            U2 : constant U32 := (Shift_Right (B0, 6) or Shift_Left (B1, 2)) and 7;
            U3 : constant U32 := Shift_Right (B1, 1) and 7;
            U4 : constant U32 := Shift_Right (B1, 4) and 7;
            U5 : constant U32 := (Shift_Right (B1, 7) or Shift_Left (B2, 1)) and 7;
            U6 : constant U32 := Shift_Right (B2, 2) and 7;
            U7 : constant U32 := Shift_Right (B2, 5) and 7;
         begin
            Bad := Bad or U32 (Boolean'Pos (U0 > 4))
                       or U32 (Boolean'Pos (U1 > 4))
                       or U32 (Boolean'Pos (U2 > 4))
                       or U32 (Boolean'Pos (U3 > 4))
                       or U32 (Boolean'Pos (U4 > 4))
                       or U32 (Boolean'Pos (U5 > 4))
                       or U32 (Boolean'Pos (U6 > 4))
                       or U32 (Boolean'Pos (U7 > 4));
            S (8 * I)     := Zq.T (2) - Zq.T (U0);
            S (8 * I + 1) := Zq.T (2) - Zq.T (U1);
            S (8 * I + 2) := Zq.T (2) - Zq.T (U2);
            S (8 * I + 3) := Zq.T (2) - Zq.T (U3);
            S (8 * I + 4) := Zq.T (2) - Zq.T (U4);
            S (8 * I + 5) := Zq.T (2) - Zq.T (U5);
            S (8 * I + 6) := Zq.T (2) - Zq.T (U6);
            S (8 * I + 7) := Zq.T (2) - Zq.T (U7);
         end;
      end loop;
      Valid := (Bad = 0);
   end Unpack_Eta2;

   procedure Pack_Eta4 (S : in Poly_Zq; R : out Bytes_128) is
   begin
      for I in I32 range 0 .. 127 loop
         declare
            U0 : constant U32 := U32 (Zq.T (4) - S (2 * I)) and 15;
            U1 : constant U32 := U32 (Zq.T (4) - S (2 * I + 1)) and 15;
         begin
            R (I) := Byte (U0 or Shift_Left (U1, 4));
         end;
      end loop;
   end Pack_Eta4;

   procedure Unpack_Eta4 (B : in Bytes_128; S : out Poly_Zq; Valid : out Boolean) is
      Bad : U32 := 0;
   begin
      S := (others => 0);
      for I in I32 range 0 .. 127 loop
         declare
            U0 : constant U32 := U32 (B (I)) and 15;
            U1 : constant U32 := Shift_Right (U32 (B (I)), 4) and 15;
         begin
            Bad := Bad or U32 (Boolean'Pos (U0 > 8))
                       or U32 (Boolean'Pos (U1 > 8));
            S (2 * I)     := Zq.T (4) - Zq.T (U0);
            S (2 * I + 1) := Zq.T (4) - Zq.T (U1);
         end;
      end loop;
      Valid := (Bad = 0);
   end Unpack_Eta4;

   procedure Pack_Z18 (Z : in Poly_Zq; R : out Bytes_576) is
      Gamma1 : constant Zq.T := 131_072;
   begin
      R := (others => 0);
      for I in I32 range 0 .. 63 loop
         declare
            U0 : constant U32 := U32 (Gamma1 - Z (4 * I)) and 16#3_FFFF#;
            U1 : constant U32 := U32 (Gamma1 - Z (4 * I + 1)) and 16#3_FFFF#;
            U2 : constant U32 := U32 (Gamma1 - Z (4 * I + 2)) and 16#3_FFFF#;
            U3 : constant U32 := U32 (Gamma1 - Z (4 * I + 3)) and 16#3_FFFF#;
         begin
            R (9 * I)     := Byte (U0 and 16#FF#);
            R (9 * I + 1) := Byte (Shift_Right (U0, 8) and 16#FF#);
            R (9 * I + 2) := Byte (Shift_Right (U0, 16) or Shift_Left (U1 and 16#3F#, 2));
            R (9 * I + 3) := Byte (Shift_Right (U1, 6) and 16#FF#);
            R (9 * I + 4) := Byte (Shift_Right (U1, 14) or Shift_Left (U2 and 16#0F#, 4));
            R (9 * I + 5) := Byte (Shift_Right (U2, 4) and 16#FF#);
            R (9 * I + 6) := Byte (Shift_Right (U2, 12) or Shift_Left (U3 and 16#03#, 6));
            R (9 * I + 7) := Byte (Shift_Right (U3, 2) and 16#FF#);
            R (9 * I + 8) := Byte (Shift_Right (U3, 10) and 16#FF#);
         end;
      end loop;
   end Pack_Z18;

   procedure Unpack_Z18 (B : in Bytes_576; Z : out Poly_Zq) is
      Gamma1 : constant Zq.T := 131_072;
   begin
      Z := (others => 0);
      for I in I32 range 0 .. 63 loop
         declare
            B0 : constant U32 := U32 (B (9 * I));
            B1 : constant U32 := U32 (B (9 * I + 1));
            B2 : constant U32 := U32 (B (9 * I + 2));
            B3 : constant U32 := U32 (B (9 * I + 3));
            B4 : constant U32 := U32 (B (9 * I + 4));
            B5 : constant U32 := U32 (B (9 * I + 5));
            B6 : constant U32 := U32 (B (9 * I + 6));
            B7 : constant U32 := U32 (B (9 * I + 7));
            B8 : constant U32 := U32 (B (9 * I + 8));

            U0 : constant U32 :=
              (B0 or Shift_Left (B1, 8) or Shift_Left (B2, 16)) and 16#3_FFFF#;
            U1 : constant U32 :=
              (Shift_Right (B2, 2) or Shift_Left (B3, 6) or Shift_Left (B4, 14)) and 16#3_FFFF#;
            U2 : constant U32 :=
              (Shift_Right (B4, 4) or Shift_Left (B5, 4) or Shift_Left (B6, 12)) and 16#3_FFFF#;
            U3 : constant U32 :=
              (Shift_Right (B6, 6) or Shift_Left (B7, 2) or Shift_Left (B8, 10)) and 16#3_FFFF#;
         begin
            Z (4 * I)     := Gamma1 - Zq.T (U0);
            Z (4 * I + 1) := Gamma1 - Zq.T (U1);
            Z (4 * I + 2) := Gamma1 - Zq.T (U2);
            Z (4 * I + 3) := Gamma1 - Zq.T (U3);
         end;
      end loop;
   end Unpack_Z18;

   procedure Pack_Z20 (Z : in Poly_Zq; R : out Bytes_640) is
      Gamma1 : constant Zq.T := 524_288;
   begin
      R := (others => 0);
      for I in I32 range 0 .. 127 loop
         declare
            U0 : constant U32 := U32 (Gamma1 - Z (2 * I)) and 16#F_FFFF#;
            U1 : constant U32 := U32 (Gamma1 - Z (2 * I + 1)) and 16#F_FFFF#;
         begin
            R (5 * I)     := Byte (U0 and 16#FF#);
            R (5 * I + 1) := Byte (Shift_Right (U0, 8) and 16#FF#);
            R (5 * I + 2) := Byte (Shift_Right (U0, 16) or Shift_Left (U1 and 16#0F#, 4));
            R (5 * I + 3) := Byte (Shift_Right (U1, 4) and 16#FF#);
            R (5 * I + 4) := Byte (Shift_Right (U1, 12) and 16#FF#);
         end;
      end loop;
   end Pack_Z20;

   procedure Unpack_Z20 (B : in Bytes_640; Z : out Poly_Zq) is
      Gamma1 : constant Zq.T := 524_288;
   begin
      Z := (others => 0);
      for I in I32 range 0 .. 127 loop
         declare
            B0 : constant U32 := U32 (B (5 * I));
            B1 : constant U32 := U32 (B (5 * I + 1));
            B2 : constant U32 := U32 (B (5 * I + 2));
            B3 : constant U32 := U32 (B (5 * I + 3));
            B4 : constant U32 := U32 (B (5 * I + 4));

            U0 : constant U32 :=
              (B0 or Shift_Left (B1, 8) or Shift_Left (B2, 16)) and 16#F_FFFF#;
            U1 : constant U32 :=
              (Shift_Right (B2, 4) or Shift_Left (B3, 4) or Shift_Left (B4, 12)) and 16#F_FFFF#;
         begin
            Z (2 * I)     := Gamma1 - Zq.T (U0);
            Z (2 * I + 1) := Gamma1 - Zq.T (U1);
         end;
      end loop;
   end Unpack_Z20;

   procedure Pack_W1_6 (W1 : in Poly_W1; R : out Bytes_192) is
   begin
      R := (others => 0);
      for I in I32 range 0 .. 63 loop
         declare
            U0 : constant U32 := U32 (W1 (4 * I)) and 16#3F#;
            U1 : constant U32 := U32 (W1 (4 * I + 1)) and 16#3F#;
            U2 : constant U32 := U32 (W1 (4 * I + 2)) and 16#3F#;
            U3 : constant U32 := U32 (W1 (4 * I + 3)) and 16#3F#;
         begin
            R (3 * I)     := Byte (U0 or Shift_Left (U1 and 16#03#, 6));
            R (3 * I + 1) := Byte (Shift_Right (U1, 2) or Shift_Left (U2 and 16#0F#, 4));
            R (3 * I + 2) := Byte (Shift_Right (U2, 4) or Shift_Left (U3, 2));
         end;
      end loop;
   end Pack_W1_6;

   procedure Pack_W1_4 (W1 : in Poly_W1; R : out Bytes_128) is
   begin
      for I in I32 range 0 .. 127 loop
         declare
            U0 : constant U32 := U32 (W1 (2 * I)) and 16#0F#;
            U1 : constant U32 := U32 (W1 (2 * I + 1)) and 16#0F#;
         begin
            R (I) := Byte (U0 or Shift_Left (U1, 4));
         end;
      end loop;
   end Pack_W1_4;

   ----------------------------------------------------------------------------
   --  Sampling (FIPS 204 Algorithms 29, 30, 31)
   ----------------------------------------------------------------------------

   procedure RejNTTPoly
     (Rho : in  Bytes_32;
      Col : in  Byte;
      Row : in  Byte;
      A   : out NTT_Poly_Zq)
   is
      subtype Index_168 is I32 range 0 .. 167;
      subtype Bytes_168 is Byte_Seq (Index_168);

      Ctx : SHAKE128.Context;
      Blk : Bytes_168;
      J   : Natural := 0;
   begin
      A := (others => 0);
      SHAKE128.Init (Ctx);
      SHAKE128.Update (Ctx, SHAKE128.Byte_Array (Rho));
      SHAKE128.Update (Ctx, SHAKE128.Byte_Array'(0 => Col, 1 => Row));

      while J < 256 loop
         SHAKE128.Extract (Ctx, SHAKE128.Byte_Array (Blk));
         for T in I32 range 0 .. 55 loop
            pragma Loop_Invariant (J <= 256);
            declare
               B0 : constant U32 := U32 (Blk (3 * T));
               B1 : constant U32 := U32 (Blk (3 * T + 1));
               B2 : constant U32 := U32 (Blk (3 * T + 2) and 16#7F#);
               Z  : constant U32 := B0 + 256 * B1 + 65_536 * B2;
            begin
               if Z < Q and J < 256 then
                  A (Index_256 (J)) := Zq.T (Z);
                  J := J + 1;
               end if;
            end;
         end loop;
      end loop;
      pragma Annotate
        (GNATprove,
         False_Positive,
         "loop might be nonterminating",
         "FIPS 204 Algorithm 30 RejNTTPoly terminates with overwhelming probability");
   end RejNTTPoly;

   --  Constant-time (Z mod 5) for Z in 0 .. 14 (used by CoeffFromHalfByte, eta=2).
   --  Branchless Barrett multiply-shift avoids GCC -O3 turning comparisons into jbe.
   function Mod5_CT (Z : in U32) return U32
     with Inline,
          Global => null,
          Pre    => Z <= 14,
          Post   => Mod5_CT'Result = Z mod 5 and Mod5_CT'Result <= 4
   is
      Q_5 : constant U32 := Shift_Right (Z * 205, 10);
   begin
      return Z - 5 * Q_5;
   end Mod5_CT;

   procedure RejBoundedPoly_Eta2
     (Rho_Prime : in  Bytes_64;
      Nonce     : in  U16;
      S         : out Poly_Zq)
   is
      subtype Index_136 is I32 range 0 .. 135;
      subtype Bytes_136 is Byte_Seq (Index_136);

      Ctx  : SHAKE256.Context;
      Blk  : Bytes_136;
      J    : Natural := 0;
      Lo_B : constant Byte := Byte (Nonce and 16#FF#);
      Hi_B : constant Byte := Byte (Shift_Right (Nonce, 8) and 16#FF#);
   begin
      S := (others => 0);
      SHAKE256.Init (Ctx);
      SHAKE256.Update (Ctx, SHAKE256.Byte_Array (Rho_Prime));
      SHAKE256.Update (Ctx, SHAKE256.Byte_Array'(0 => Lo_B, 1 => Hi_B));

      while J < 256 loop
         SHAKE256.Extract (Ctx, SHAKE256.Byte_Array (Blk));
         for T in Index_136 loop
            pragma Loop_Invariant (J <= 256);
            declare
               Z0 : constant U32 := U32 (Blk (T) and 16#0F#);
               Z1 : constant U32 := U32 (Shift_Right (Blk (T), 4));
            begin
               if Z0 < 15 and J < 256 then
                  S (Index_256 (J)) := Zq.T (2) - Zq.T (Mod5_CT (Z0));
                  J := J + 1;
               end if;
               if Z1 < 15 and J < 256 then
                  S (Index_256 (J)) := Zq.T (2) - Zq.T (Mod5_CT (Z1));
                  J := J + 1;
               end if;
            end;
         end loop;
      end loop;
      pragma Annotate
        (GNATprove,
         False_Positive,
         "loop might be nonterminating",
         "FIPS 204 Algorithm 31 RejBoundedPoly (eta=2) terminates with overwhelming probability");

      pragma Warnings (GNATprove, Off, "statement has no effect");
      pragma Warnings (GNATprove, Off, "unused assignment");
      pragma Warnings (GNATprove, Off, "*not used after the call");
      SHAKE256.Init (Ctx);
      pragma Inspection_Point (Ctx);
      Sanitize (Blk);
      pragma Warnings (GNATprove, On, "*not used after the call");
      pragma Warnings (GNATprove, On, "unused assignment");
      pragma Warnings (GNATprove, On, "statement has no effect");
   end RejBoundedPoly_Eta2;

   procedure RejBoundedPoly_Eta4
     (Rho_Prime : in  Bytes_64;
      Nonce     : in  U16;
      S         : out Poly_Zq)
   is
      subtype Index_136 is I32 range 0 .. 135;
      subtype Bytes_136 is Byte_Seq (Index_136);

      Ctx  : SHAKE256.Context;
      Blk  : Bytes_136;
      J    : Natural := 0;
      Lo_B : constant Byte := Byte (Nonce and 16#FF#);
      Hi_B : constant Byte := Byte (Shift_Right (Nonce, 8) and 16#FF#);
   begin
      S := (others => 0);
      SHAKE256.Init (Ctx);
      SHAKE256.Update (Ctx, SHAKE256.Byte_Array (Rho_Prime));
      SHAKE256.Update (Ctx, SHAKE256.Byte_Array'(0 => Lo_B, 1 => Hi_B));

      while J < 256 loop
         SHAKE256.Extract (Ctx, SHAKE256.Byte_Array (Blk));
         for T in Index_136 loop
            pragma Loop_Invariant (J <= 256);
            declare
               Z0 : constant U32 := U32 (Blk (T) and 16#0F#);
               Z1 : constant U32 := U32 (Shift_Right (Blk (T), 4));
            begin
               if Z0 < 9 and J < 256 then
                  S (Index_256 (J)) := Zq.T (4) - Zq.T (Z0);
                  J := J + 1;
               end if;
               if Z1 < 9 and J < 256 then
                  S (Index_256 (J)) := Zq.T (4) - Zq.T (Z1);
                  J := J + 1;
               end if;
            end;
         end loop;
      end loop;
      pragma Annotate
        (GNATprove,
         False_Positive,
         "loop might be nonterminating",
         "FIPS 204 Algorithm 31 RejBoundedPoly (eta=4) terminates with overwhelming probability");

      pragma Warnings (GNATprove, Off, "statement has no effect");
      pragma Warnings (GNATprove, Off, "unused assignment");
      pragma Warnings (GNATprove, Off, "*not used after the call");
      SHAKE256.Init (Ctx);
      pragma Inspection_Point (Ctx);
      Sanitize (Blk);
      pragma Warnings (GNATprove, On, "*not used after the call");
      pragma Warnings (GNATprove, On, "unused assignment");
      pragma Warnings (GNATprove, On, "statement has no effect");
   end RejBoundedPoly_Eta4;

   procedure SampleInBall
     (C_Tilde : in  Byte_Seq;
      Tau     : in  Positive;
      C       : out Poly_Zq)
   is
      subtype Index_136 is I32 range 0 .. 135;
      subtype Bytes_136 is Byte_Seq (Index_136);

      Ctx      : SHAKE256.Context;
      Blk      : Bytes_136;
      Pos      : I32 := 8;
      Signs    : U64 := 0;
      Start_I  : constant I32 := 256 - I32 (Tau);
   begin
      C := (others => 0);
      SHAKE256.Init (Ctx);
      SHAKE256.Update (Ctx, SHAKE256.Byte_Array (C_Tilde));
      SHAKE256.Extract (Ctx, SHAKE256.Byte_Array (Blk));

      --  First 8 bytes form the 64-bit sign vector (little-endian bit order).
      for B_Idx in I32 range 0 .. 7 loop
         Signs := Signs or Shift_Left (U64 (Blk (B_Idx)), Natural (8 * B_Idx));
      end loop;

      for I in I32 range Start_I .. 255 loop
         pragma Loop_Invariant (Pos in 0 .. 136);
         declare
            J : Byte;
         begin
            loop
               pragma Loop_Invariant (Pos in 0 .. 136);
               if Pos = 136 then
                  SHAKE256.Extract (Ctx, SHAKE256.Byte_Array (Blk));
                  Pos := 0;
               end if;
               J := Blk (Pos);
               Pos := Pos + 1;
               exit when I32 (J) <= I;
            end loop;
            pragma Annotate
              (GNATprove,
               False_Positive,
               "loop might be nonterminating",
               "FIPS 204 Algorithm 29 SampleInBall terminates with overwhelming probability");

            C (I) := C (Index_256 (J));
            if (Signs and 1) = 1 then
               C (Index_256 (J)) := Zq.T (Q - 1);
            else
               C (Index_256 (J)) := Zq.T (1);
            end if;
            Signs := Shift_Right (Signs, 1);
         end;
      end loop;

      pragma Warnings (GNATprove, Off, "statement has no effect");
      pragma Warnings (GNATprove, Off, "unused assignment");
      pragma Warnings (GNATprove, Off, "*not used after the call");
      SHAKE256.Init (Ctx);
      pragma Inspection_Point (Ctx);
      Sanitize (Blk);
      pragma Warnings (GNATprove, On, "*not used after the call");
      pragma Warnings (GNATprove, On, "unused assignment");
      pragma Warnings (GNATprove, On, "statement has no effect");
   end SampleInBall;

   ----------------------------------------------------------------------------
   --  SHAKE256 Helpers (with context scrubbing)
   ----------------------------------------------------------------------------

   procedure H_KeyGen
     (Xi        : in  Bytes_32;
      Param_K   : in  Byte;
      Param_L   : in  Byte;
      Rho       : out Bytes_32;
      Rho_Prime : out Bytes_64;
      Key_K     : out Bytes_32)
   is
      Ctx : SHAKE256.Context;
      Out_Buf : Bytes_128;
   begin
      pragma Warnings (GNATprove, Off, "statement has no effect");
      pragma Warnings (GNATprove, Off, "unused assignment");
      pragma Warnings (GNATprove, Off, "*not used after the call");
      SHAKE256.Init (Ctx);
      SHAKE256.Update (Ctx, SHAKE256.Byte_Array (Xi));
      SHAKE256.Update (Ctx, SHAKE256.Byte_Array'(0 => Param_K, 1 => Param_L));
      SHAKE256.Extract (Ctx, SHAKE256.Byte_Array (Out_Buf));
      Rho       := Out_Buf (0 .. 31);
      Rho_Prime := Out_Buf (32 .. 95);
      Key_K     := Out_Buf (96 .. 127);
      SHAKE256.Init (Ctx);
      pragma Inspection_Point (Ctx);
      Sanitize (Out_Buf);
      pragma Warnings (GNATprove, On, "*not used after the call");
      pragma Warnings (GNATprove, On, "unused assignment");
      pragma Warnings (GNATprove, On, "statement has no effect");
   end H_KeyGen;

   procedure H_TR (PK : in Byte_Seq; TR : out Bytes_64) is
      Ctx : SHAKE256.Context;
   begin
      pragma Warnings (GNATprove, Off, "statement has no effect");
      pragma Warnings (GNATprove, Off, "unused assignment");
      pragma Warnings (GNATprove, Off, "*not used after the call");
      SHAKE256.Init (Ctx);
      if PK'Length > 0 then
         SHAKE256.Update (Ctx, SHAKE256.Byte_Array (PK));
      end if;
      SHAKE256.Extract (Ctx, SHAKE256.Byte_Array (TR));
      SHAKE256.Init (Ctx);
      pragma Inspection_Point (Ctx);
      pragma Warnings (GNATprove, On, "*not used after the call");
      pragma Warnings (GNATprove, On, "unused assignment");
      pragma Warnings (GNATprove, On, "statement has no effect");
   end H_TR;

   procedure H_Mu_External
     (TR  : in  Bytes_64;
      Msg : in  Byte_Seq;
      Ctx : in  Byte_Seq;
      Mu  : out Bytes_64)
   is
      S_Ctx  : SHAKE256.Context;
      Prefix : constant Byte_Seq (0 .. 1) := (0 => 0, 1 => Byte (Ctx'Length));
   begin
      pragma Warnings (GNATprove, Off, "statement has no effect");
      pragma Warnings (GNATprove, Off, "unused assignment");
      pragma Warnings (GNATprove, Off, "*not used after the call");
      SHAKE256.Init (S_Ctx);
      SHAKE256.Update (S_Ctx, SHAKE256.Byte_Array (TR));
      SHAKE256.Update (S_Ctx, SHAKE256.Byte_Array (Prefix));
      if Ctx'Length > 0 then
         SHAKE256.Update (S_Ctx, SHAKE256.Byte_Array (Ctx));
      end if;
      if Msg'Length > 0 then
         SHAKE256.Update (S_Ctx, SHAKE256.Byte_Array (Msg));
      end if;
      SHAKE256.Extract (S_Ctx, SHAKE256.Byte_Array (Mu));
      SHAKE256.Init (S_Ctx);
      pragma Inspection_Point (S_Ctx);
      pragma Warnings (GNATprove, On, "*not used after the call");
      pragma Warnings (GNATprove, On, "unused assignment");
      pragma Warnings (GNATprove, On, "statement has no effect");
   end H_Mu_External;

   procedure H_Mu_Internal
     (TR      : in  Bytes_64;
      M_Prime : in  Byte_Seq;
      Mu      : out Bytes_64)
   is
      S_Ctx : SHAKE256.Context;
   begin
      pragma Warnings (GNATprove, Off, "statement has no effect");
      pragma Warnings (GNATprove, Off, "unused assignment");
      pragma Warnings (GNATprove, Off, "*not used after the call");
      SHAKE256.Init (S_Ctx);
      SHAKE256.Update (S_Ctx, SHAKE256.Byte_Array (TR));
      if M_Prime'Length > 0 then
         SHAKE256.Update (S_Ctx, SHAKE256.Byte_Array (M_Prime));
      end if;
      SHAKE256.Extract (S_Ctx, SHAKE256.Byte_Array (Mu));
      SHAKE256.Init (S_Ctx);
      pragma Inspection_Point (S_Ctx);
      pragma Warnings (GNATprove, On, "*not used after the call");
      pragma Warnings (GNATprove, On, "unused assignment");
      pragma Warnings (GNATprove, On, "statement has no effect");
   end H_Mu_Internal;

   procedure H_Rho_Prime_Prime
     (Key_K : in  Bytes_32;
      Rnd   : in  Bytes_32;
      Mu    : in  Bytes_64;
      RPP   : out Bytes_64)
   is
      Ctx : SHAKE256.Context;
   begin
      pragma Warnings (GNATprove, Off, "statement has no effect");
      pragma Warnings (GNATprove, Off, "unused assignment");
      pragma Warnings (GNATprove, Off, "*not used after the call");
      SHAKE256.Init (Ctx);
      SHAKE256.Update (Ctx, SHAKE256.Byte_Array (Key_K));
      SHAKE256.Update (Ctx, SHAKE256.Byte_Array (Rnd));
      SHAKE256.Update (Ctx, SHAKE256.Byte_Array (Mu));
      SHAKE256.Extract (Ctx, SHAKE256.Byte_Array (RPP));
      SHAKE256.Init (Ctx);
      pragma Inspection_Point (Ctx);
      pragma Warnings (GNATprove, On, "*not used after the call");
      pragma Warnings (GNATprove, On, "unused assignment");
      pragma Warnings (GNATprove, On, "statement has no effect");
   end H_Rho_Prime_Prime;

   procedure H_Mask_18
     (RPP   : in  Bytes_64;
      Nonce : in  U16;
      Out_B : out Bytes_576)
   is
      Ctx  : SHAKE256.Context;
      Lo_B : constant Byte := Byte (Nonce and 16#FF#);
      Hi_B : constant Byte := Byte (Shift_Right (Nonce, 8) and 16#FF#);
   begin
      pragma Warnings (GNATprove, Off, "statement has no effect");
      pragma Warnings (GNATprove, Off, "unused assignment");
      pragma Warnings (GNATprove, Off, "*not used after the call");
      SHAKE256.Init (Ctx);
      SHAKE256.Update (Ctx, SHAKE256.Byte_Array (RPP));
      SHAKE256.Update (Ctx, SHAKE256.Byte_Array'(0 => Lo_B, 1 => Hi_B));
      SHAKE256.Extract (Ctx, SHAKE256.Byte_Array (Out_B));
      SHAKE256.Init (Ctx);
      pragma Inspection_Point (Ctx);
      pragma Warnings (GNATprove, On, "*not used after the call");
      pragma Warnings (GNATprove, On, "unused assignment");
      pragma Warnings (GNATprove, On, "statement has no effect");
   end H_Mask_18;

   procedure H_Mask_20
     (RPP   : in  Bytes_64;
      Nonce : in  U16;
      Out_B : out Bytes_640)
   is
      Ctx  : SHAKE256.Context;
      Lo_B : constant Byte := Byte (Nonce and 16#FF#);
      Hi_B : constant Byte := Byte (Shift_Right (Nonce, 8) and 16#FF#);
   begin
      pragma Warnings (GNATprove, Off, "statement has no effect");
      pragma Warnings (GNATprove, Off, "unused assignment");
      pragma Warnings (GNATprove, Off, "*not used after the call");
      SHAKE256.Init (Ctx);
      SHAKE256.Update (Ctx, SHAKE256.Byte_Array (RPP));
      SHAKE256.Update (Ctx, SHAKE256.Byte_Array'(0 => Lo_B, 1 => Hi_B));
      SHAKE256.Extract (Ctx, SHAKE256.Byte_Array (Out_B));
      SHAKE256.Init (Ctx);
      pragma Inspection_Point (Ctx);
      pragma Warnings (GNATprove, On, "*not used after the call");
      pragma Warnings (GNATprove, On, "unused assignment");
      pragma Warnings (GNATprove, On, "statement has no effect");
   end H_Mask_20;

   procedure H_Challenge
     (Mu         : in  Bytes_64;
      W1_Encoded : in  Byte_Seq;
      C_Tilde    : out Byte_Seq)
   is
      Ctx : SHAKE256.Context;
   begin
      pragma Warnings (GNATprove, Off, "statement has no effect");
      pragma Warnings (GNATprove, Off, "unused assignment");
      pragma Warnings (GNATprove, Off, "*not used after the call");
      SHAKE256.Init (Ctx);
      SHAKE256.Update (Ctx, SHAKE256.Byte_Array (Mu));
      SHAKE256.Update (Ctx, SHAKE256.Byte_Array (W1_Encoded));
      SHAKE256.Extract (Ctx, SHAKE256.Byte_Array (C_Tilde));
      SHAKE256.Init (Ctx);
      pragma Inspection_Point (Ctx);
      pragma Warnings (GNATprove, On, "*not used after the call");
      pragma Warnings (GNATprove, On, "unused assignment");
      pragma Warnings (GNATprove, On, "statement has no effect");
   end H_Challenge;

   ----------------------------------------------------------------------------
   --  Constant-time byte sequence equality
   ----------------------------------------------------------------------------

   function Byte_Seq_Equal (X, Y : in Byte_Seq) return Boolean is
      Diff : Byte := 0;
      I    : N32 := X'First;
   begin
      loop
         Diff := Diff or (X (I) xor Y (I));
         pragma Loop_Invariant
           (I >= X'First and I <= X'Last
            and ((Diff = 0) = (for all J in N32 range X'First .. I => X (J) = Y (J))));
         pragma Loop_Variant (Increases => I);
         exit when I = X'Last;
         I := I + 1;
      end loop;
      return Diff = 0;
   end Byte_Seq_Equal;

end MLDSA;
