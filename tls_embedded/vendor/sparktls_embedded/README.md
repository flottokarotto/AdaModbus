# SPARKTLS Embedded
> Derived from [SPARKTLS](https://github.com/docandrew/SPARKTLS) by Jon Andrew, re-engineered for bare-metal ZFP / `light` targets without C code, RecordFlux, heap allocation, or OS dependencies.

Minimalist, ZFP / `light`-runtime-compatible **TLS 1.3 (RFC 8446)** library in **100% Pure Ada 2022 / SPARK**, with optional hybrid post-quantum key exchange (**`X25519MLKEM768`**, `0x11EC`) against "Harvest Now, Decrypt Later" attacks.

Designed for bare-metal microcontrollers (ARM Cortex-M3 / M4 / M7, e.g. as a TLS transport for [AdaModbus](https://github.com/flottokarotto/AdaModbus) / Modbus/TCP Security on port 802) as well as native Linux targets for testing.

## Highlights

- **100% Pure Ada 2022 / SPARK:** Zero C code, zero OpenSSL/mbedTLS bindings, zero RecordFlux-generated files.
- **Bare-Metal `light` / ZFP Compatible:**
  - Zero heap allocation (`new` / `Unchecked_Deallocation` forbidden by `sparktls_embedded.adc`)
  - Zero tasking / zero `protected` objects (`Sequential` partition)
  - Zero filesystem I/O, zero `Ada.Real_Time`, zero `GNAT.Sockets`
  - **Transport-agnostic byte-buffer API** (`Feed_Input`, `Advance`, `Drain_Output`, `Write_Plaintext`, `Read_Plaintext`, `Close_Notify`, `Drop`)
  - **Hardware TRNG hook** (`Random_Fn`) and optional UTC clock hook (`Time_Fn`)
- **TLS 1.3 Protocol Scope:**
  - Cipher suites: `TLS_CHACHA20_POLY1305_SHA256` (`0x1303`) and optional `TLS_AES_128_GCM_SHA256` (`0x1301`)
  - Key exchange: `X25519` (`0x001D`) and optional hybrid `X25519MLKEM768` (`0x11EC`) with HelloRetryRequest (HRR) and classic `X25519` fallback
  - Authentication: Ed25519 (`0x0807`) X.509 certificate chains (static `Trust_Store` up to 4 Root CAs, SAN DNS/wildcard/IPv4 + optional timestamp checks), mutual TLS (mTLS), or pinned public key (`Verify_Pinned_PK`)
  - Embedded memory optimizations: streaming SHA-256 transcript (~112 B RAM), RFC 8449 `record_size_limit` (2049 B wire inner limit / 2048 B plaintext), reusable single handshake scratch buffer, modular Client/Server separation, and explicit secret scrubbing (`Sanitize`)

---

## Build Profiles & GPR Scenarios

Project file: `sparktls_embedded.gpr`

| Scenario Variable | Values | Default | Effect |
| --- | --- | --- | --- |
| `TLS_PQ_KEX` | `disabled`, `enabled` | `disabled` | Selects classic `X25519` or adds hybrid `X25519MLKEM768` (`sparkmlkem` + `libkeccak`) |
| `TLS_CIPHER_AES_GCM` | `enabled`, `disabled` | `enabled` | Includes `TLS_AES_128_GCM_SHA256` alongside `TLS_CHACHA20_POLY1305_SHA256` |
| `TLS_BUILD_MODE` | `size`, `optimize`, `debug` | `size` | `-Os`, `-O2`, or `-g -Og -gnato13` (`-fno-tree-vrp` on size/optimize) |
| `TLS_CONTRACTS` | `disabled`, `enabled` | `disabled` | Enables runtime Ada/SPARK Pre/Post assertions (`-gnata`) |
| `TLS_ARCH` | any string | `host` | Separates `obj/` and `lib/` directories per target |

### Vendored Pure-Ada Crypto (`vendor/`)

No Alire network resolution is required to build; minimal `light`-compatible subsets are vendored under `vendor/` (see `vendor/VERSIONS.txt`):
- `vendor/sparknacl` (`X25519` without base table, `Ed25519`, `ChaCha20`, `AES`, `SHA-512`)
- `vendor/sparktlscrypto` (streaming `SHA-256`, `HMAC-SHA256`, `HKDF-SHA256`, scalar `Poly1305`, optional `AES-128-GCM`)
- `vendor/sparkmlkem` & `vendor/libkeccak` (linked only when `TLS_PQ_KEX=enabled`: `ML_KEM_768` + minimal `SHA-3`/`SHAKE`)

---

## Measured ARM Cortex-M Footprint & Stack Usage

Measured with `gnat_arm_elf` (`15.3.1`, `-Os -fno-tree-vrp -ffunction-sections -fdata-sections -Wl,--gc-sections`) via `examples/qemu_lm3s/qemu_lm3s.gpr`:

| Profile & Configuration | Target / Runtime | Flash (`text + data`) | Static RAM excl. stack | Linker Stack in `.bss` | Peak Stack Frame (`-fstack-usage`) |
| --- | --- | ---: | ---: | ---: | --- |
| **Classic Client-only** (`TLS_PQ_KEX=disabled`, `ChaCha20`-only) | `lm3s6965evb` / `light-lm3s` | **45,092 B** (45,040 B `.text`, 52 B `.data`) | **9,700 B** (21,988 B `.data+.bss` − 12,288 B stack) | 12,288 B | `ED25519_VERIFY` 4,328 B |
| **Classic Client-only** (`TLS_PQ_KEX=disabled`, `ChaCha20 + AES-128-GCM`) | `lm3s6965evb` / `light-lm3s` | **50,960 B** (50,908 B `.text`, 52 B `.data`) | **9,796 B** (22,084 B `.data+.bss` − 12,288 B stack) | 12,288 B | `ED25519_VERIFY` 4,328 B |
| **Classic Client + Server mTLS** (`TLS_PQ_KEX=disabled`, `ChaCha20 + AES-128-GCM`) | `lm3s6965evb` / `light-lm3s` | **58,976 B** (58,916 B `.text`, 60 B `.data`) | **24,988 B** (2 sessions + loopback buffers) | 12,288 B | `ED25519_VERIFY` 4,328 B |
| **PQ Hybrid Client-only** (`TLS_PQ_KEX=enabled`, `ChaCha20`-only) | `stm32f4` / `light-stm32f4` | **61,004 B** (60,932 B `.text`, 72 B `.data`) | **12,664 B** (61,816 B `.data+.bss` − 49,152 B stack) | 49,152 B | `K_PKE_ENCRYPT` 32,584 B |
| **PQ Hybrid Client-only** (`TLS_PQ_KEX=enabled`, `ChaCha20 + AES-128-GCM`) | `stm32f4` / `light-stm32f4` | **66,844 B** (66,772 B `.text`, 72 B `.data`) | **12,760 B** (61,912 B `.data+.bss` − 49,152 B stack) | 49,152 B | `K_PKE_ENCRYPT` 32,584 B |
| **PQ Hybrid Client + Server** (`TLS_PQ_KEX=enabled`, `ChaCha20 + AES-128-GCM`) | `stm32f4` / `light-stm32f4` | **75,684 B** (75,604 B `.text`, 80 B `.data`) | **30,896 B** (2 sessions + loopback buffers) | 49,152 B | `K_PKE_ENCRYPT` 32,584 B |

> Note: Classic X25519 fits comfortably on a **64-KB-RAM / 256-KB-Flash** Cortex-M3 (`lm3s6965evb`: 58.9 KB Flash / 37.3 KB total SRAM incl. 12 KB stack for *both* Client and Server together). Hybrid `X25519MLKEM768` requires ≥ 128 KB RAM primarily for transient ML-KEM-768 stack buffers (`K_PKE_ENCRYPT`: 32,584 B; `K_PKE_KEYGEN`: 16,856 B).

---

## Quick Start (Client & Server)

Every handshake and application exchange is non-blocking and state-machine driven without socket dependencies:

```ada
with SPARKTLS;
with SPARKTLS.Client;
with SPARKTLS.Session;
with SPARKTLS.X509;

--  1. Provide a hardware TRNG callback:
procedure My_TRNG (Buf : out SPARKTLS.Byte_Seq; OK : out Boolean);

--  2. Load Root CA(s) into a static X509.Trust_Store:
Store : aliased SPARKTLS.X509.Trust_Store;
X509.Init_Trust_Store (Store);
X509.Add_Root_Cert (Store, Root_CA_DER, OK);

--  3. Configure & initialize a static TLS_Session (no heap):
Cfg : SPARKTLS.Client.Client_Config :=
  (Rng           => My_TRNG'Access,
   Get_Time      => null,  --  or UTC RTC callback
   Verify        => SPARKTLS.Verify_Chain,
   Trust         => Store'Access,
   Pinned_PK     => (others => 0),
   Hostname      => <>,
   ALPN          => <>,
   Offer_AES_GCM => True,
   Identity      => <>);
SPARKTLS.Set_Hostname (Cfg.Hostname, "plc.local");

Sess : SPARKTLS.Session.TLS_Session;
SPARKTLS.Client.Init (Sess, Cfg, OK);

--  4. Pump bytes between transport (UART/lwIP/Ethernet) and Sess:
loop
   SPARKTLS.Client.Advance (Sess, Act);
   case Act is
      when SPARKTLS.Act_Has_Output =>
         --  Drain ciphertext via Client.Drain_Output and send over transport
      when SPARKTLS.Act_Need_Input =>
         --  Read bytes from transport and pass via Client.Feed_Input
      when SPARKTLS.Act_Handshake_Done =>
         exit;  --  Switch to Client.Write_Plaintext / Read_Plaintext / Advance
      when SPARKTLS.Act_Closed | SPARKTLS.Act_Error =>
         exit;
   end case;
end loop;

SPARKTLS.Client.Close_Notify (Sess);
--  Flush close_notify output if Has_Output (Sess)
SPARKTLS.Client.Drop (Sess);  --  Scrubs all keys, secrets, and buffers
```

`SPARKTLS.Server` exposes the matching symmetric API (`Server_Config`, `Init`, `Advance`, `Feed_Input`, `Drain_Output`, `Write_Plaintext`, `Read_Plaintext`, `Close_Notify`, `Drop`).

---

## Verification Status

### 1. Native Unit, Crypto, X.509 & Loopback Tests
Built with `-XTLS_CONTRACTS=enabled` (runtime Ada/SPARK contracts active):

```bash
gprbuild -P tests/native/native_tests.gpr -XTLS_PQ_KEX=disabled -XTLS_CONTRACTS=enabled
./tests/native/bin/test_runner

gprbuild -P tests/native/native_tests.gpr -XTLS_PQ_KEX=enabled -XTLS_CONTRACTS=enabled
./tests/native/bin/test_runner
```

Both profiles pass all crypto KATs (`SHA-256`, `X25519`, `Ed25519`, `ChaCha20-Poly1305`, `AES-128-GCM`, `X25519MLKEM768`), X.509 DER & chain/SAN/expiry validation, fragmented bidirectional data exchange, mTLS, pinned keys, and negative protocol/tamper tests (`ALL NATIVE TESTS PASSED`).

### 2. OpenSSL 3.5.5 Interoperability Suite

```bash
./tests/interop/run_interop.sh
```

Result: **14 / 14 passing (`PASS=14 FAIL=0`)**, covering:
- Classic `X25519` Client -> OpenSSL (`ChaCha20-Poly1305`, `AES-128-GCM`, `mTLS`) and OpenSSL -> Server (`ChaCha20` + ALPN, `AES-128-GCM`, `mTLS`)
- PQ hybrid `X25519MLKEM768` Client -> OpenSSL (`ChaCha20`, classic `X25519` server fallback, `AES-128-GCM` + mTLS) and OpenSSL -> PQ Server (`X25519MLKEM768`, classic `X25519` client fallback, `HRR` upgrade `X25519 -> X25519MLKEM768`)
- Negative cases (`Alert_Unknown_CA` on untrusted server, `Alert_Certificate_Required` on missing client cert)

### 3. Bare-Metal ARM Cortex-M & QEMU `lm3s6965evb` Loopback

```bash
./examples/qemu_lm3s/run_qemu_test.sh
```

Builds bare-metal ELF images with `light-lm3s` and `light-stm32f4` and executes a full mutual-TLS (mTLS) Client ↔ Server handshake, bidirectional fragmented data transfer (2,560 B), and orderly `close_notify` on QEMU `lm3s6965evb` (`=== ALL TESTS PASSED ===`, exit code `0`).

### 4. Formal Verification (`gnatprove`)

Analyzed across all 13 library units (`src/sparktls*.ad[sb]`, excluding third-party `vendor/` units; `--mode=prove --level=1 --timeout=5`):

| Category | `TLS_PQ_KEX=disabled` | `TLS_PQ_KEX=enabled` |
| --- | ---: | ---: |
| Data Dependencies | 115 / 115 (100%) | 115 / 115 (100%) |
| Initialization | 308 / 308 (100%) | 314 / 314 (100%) |
| Non-Aliasing | 84 / 84 (100%) | 84 / 84 (100%) |
| Run-time Checks (overflow, range, index) | **1,082 / 1,082 (100%)** | **1,102 / 1,104 (99.8%)** |
| Termination | 33 / 33 (100%) | 33 / 33 (100%) |
| Assertions | 81 / 92 | 81 / 92 |
| Functional Contracts | 574 / 579 | 576 / 581 |
| **Total Proved** | **2,277 / 2,293 (99.3%)** | **2,305 / 2,323 (99.2%)** |

Zero unproved Initialization, Non-Aliasing, Termination, or Data Dependency checks in either profile.

---

## Repository Layout

```
├── sparktls_embedded.gpr          # Main static library GPR with scenario switches
├── sparktls_embedded.adc          # Zero-heap / Sequential / SPARK pragmas
├── src/
│   ├── sparktls*.ad[sb]           # Core protocol, Wire, X509, Session, Client, Server
│   ├── profile/{classic,pq}/      # Compile-time buffer sizes per KEX profile
│   ├── kex/{classic,pq}/          # X25519 vs X25519MLKEM768 KEX implementations
│   └── aead/{chacha_only,chacha_aes}/ # ChaCha20-only vs ChaCha20 + AES-128-GCM
├── vendor/                        # Minimal ZFP-safe crypto dependencies
├── examples/qemu_lm3s/            # ARM Cortex-M3/M4 builds & QEMU loopback demo
└── tests/
    ├── fixtures/                  # Ed25519 test PKI
    ├── native/                    # Native unit + loopback test suite
    └── interop/                   # OpenSSL 3.5+ interoperability test harness
```

## License & Credits

BSD 3-Clause License — see [`LICENSE`](LICENSE) and [`NOTICE`](NOTICE).

- Derived from [SPARKTLS](https://github.com/docandrew/SPARKTLS) by Jon Andrew.
- Vendored pure-Ada/SPARK cryptographic subsets: `SPARKNaCl`, `SPARKTLSCrypto`, `sparkmlkem`, and `libkeccak` (see [`vendor/VERSIONS.txt`](vendor/VERSIONS.txt)).
