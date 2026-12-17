--  Compile-time profile: Hybrid X25519MLKEM768 + Classic X25519 (TLS_PQ_KEX=enabled)

package SPARKTLS.Profile with
   SPARK_Mode => On
is
   PQ_KEX_Enabled : constant Boolean := True;

   --  Maximum TLS plaintext per record.
   --  2048 bytes accommodates X25519MLKEM768 ClientHello (~1450 B) and
   --  ServerHello (~1250 B) in a single record.
   Max_Record_Plaintext : constant N32 := 2048;

   --  Reusable handshake reassembly / builder buffer size.
   Max_Handshake_Msg : constant N32 := 3072;

   --  Maximum DER size of a single X.509 certificate.
   Max_Cert_DER : constant N32 := 2048;

   --  Maximum number of certificates in a peer chain (leaf + intermediates).
   Max_Chain_Depth : constant := 3;

   --  Maximum number of root CA anchors in a Trust_Store.
   Max_Trust_Roots : constant := 4;

end SPARKTLS.Profile;
