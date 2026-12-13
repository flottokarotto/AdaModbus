# AdaModbus TLS (Pure-Ada SPARKTLS)

Pure-Ada TLS 1.3 and TLS 1.2 transport layer for AdaModbus (Modbus/TCP Security, Port 802), powered by vendored [`SPARKTLS`](https://github.com/flottokarotto/SPARKTLS) and [`SPARKTLSCrypto`](https://github.com/flottokarotto/SPARKTLSCrypto/tree/simple) (`simple` branch).

Zero OpenSSL, zero AWS, and zero C dependencies — all cryptographic primitives, X.509 certificate chain validation, and TLS state machines compile directly from pure-Ada/SPARK sources under `tls/vendor/`.

## Building

```bash
cd tls
alr pin adamodbus --use=..
alr build
```

## Requirements

- GNAT 16+ (Ada 2022) and GPRbuild (via Alire or standalone)
- No external OpenSSL or C libraries required

## Vendored Dependencies

All pure-Ada/SPARK TLS and crypto crates are vendored under `tls/vendor/` (see `tls/vendor/VERSIONS.txt`, `tls/NOTICE`, and `tls/THIRD_PARTY_LICENSES.txt`):

- `sparktls` (`https://github.com/flottokarotto/SPARKTLS`)
- `sparktlscrypto` (`https://github.com/flottokarotto/SPARKTLSCrypto`, branch `simple`)
- `sparkx509`, `sparknacl`, `sparkmlkem`, `sparkmldsa`, `sparkentropy`, `libkeccak`

## Running TLS Tests

```bash
# Generate test certificates
./tests/integration/certs/generate_test_certs.sh

# Build and run self-contained Ada client/server/mTLS tests
cd tls && alr exec -- gprbuild -P tests/tls_tests.gpr
cd .. && ./tls/bin/test_tls
```

## Usage

```ada
with Ada.Strings.Unbounded;     use Ada.Strings.Unbounded;
with Ada_Modbus;                use Ada_Modbus;
with Ada_Modbus.Transport.TLS;  use Ada_Modbus.Transport.TLS;

--  Configure TLS with PEM certificates
Config :=
  (Certificate_File => To_Unbounded_String ("certs/client.crt"),
   Private_Key_File => To_Unbounded_String ("certs/client.key"),
   CA_File          => To_Unbounded_String ("certs/ca.crt"),
   Verify_Peer      => True);

--  Connect to a Modbus/TCP Security server
Connect (Connection, "192.168.1.100", 802, Config, 5000, Result);
if Result = Success then
   --  Send Modbus request
   Send_Frame (Connection, Request, Result);

   --  Receive response
   Receive_Frame (Connection, Response, Length, 5000, Result);

   Disconnect (Connection);
end if;
```

## Certificate Files

The TLS transport expects PEM-formatted certificate and PKCS#8 private key files (`-----BEGIN PRIVATE KEY-----`):

- `CA_File`: Certificate authority bundle for peer verification (empty uses system root CAs)
- `Certificate_File`: Local certificate chain (optional for client mTLS, required for server)
- `Private_Key_File`: Local PKCS#8 private key (Ed25519, ECDSA P-256/P-384, RSA, or ML-DSA)
