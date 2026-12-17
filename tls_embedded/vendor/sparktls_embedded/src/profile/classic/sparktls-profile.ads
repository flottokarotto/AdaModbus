--  Compile-time profile: Classic X25519 only (TLS_PQ_KEX=disabled)

package SPARKTLS.Profile with
   SPARK_Mode => On
is
   PQ_KEX_Enabled : constant Boolean := False;

   --  Maximum TLS plaintext per record.
   --  RFC 8449 record_size_limit advertised on the wire is Max_Record_Plaintext + 1
   --  (includes the 1-byte TLS 1.3 inner ContentType).
   Max_Record_Plaintext : constant N32 := 2048;

   --  Reusable handshake reassembly / builder buffer size.
   Max_Handshake_Msg : constant N32 := 2560;

   --  Maximum DER size of a single X.509 certificate.
   Max_Cert_DER : constant N32 := 2048;

   --  Maximum number of certificates in a peer chain (leaf + intermediates).
   Max_Chain_Depth : constant := 3;

   --  Maximum number of root CA anchors in a Trust_Store.
   Max_Trust_Roots : constant := 4;

end SPARKTLS.Profile;
