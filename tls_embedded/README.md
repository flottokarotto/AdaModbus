# AdaModbus TLS Embedded (Pure-Ada ZFP / `light` TLS 1.3)

Zero-heap, zero-tasking, zero-C TLS 1.3 transport layer for AdaModbus (`Modbus/TCP Security`, Port 802) targeting bare-metal microcontrollers (ARM Cortex-M3/M4/M7) as well as native hosts, powered by vendored [`sparktls-embedded`](https://github.com/flottokarotto/sparktls-embedded).

## Features

- **100% Pure Ada 2022 / SPARK:** Zero C code, zero OpenSSL/mbedTLS, zero heap allocation, zero `protected` objects/tasking
- **ZFP / `light` Runtime Compatible:** Works on `light-lm3s`, `light-stm32f4`, `light-cortex-m4`, and full native runtimes
- **TLS 1.3 (RFC 8446):**
  - Cipher suites: `TLS_CHACHA20_POLY1305_SHA256` (`0x1303`) and optional `TLS_AES_128_GCM_SHA256` (`0x1301`)
  - Key exchange: classic `X25519` (`0x001D`) or optional hybrid post-quantum **`X25519MLKEM768` (`0x11EC`)** via `-XTLS_PQ_KEX=enabled`
  - Authentication: Ed25519 (`0x0807`) X.509 DER chains (static `Trust_Store`, SAN DNS/wildcard/IPv4 + optional RTC check), mutual TLS (`mTLS`), or pinned server public key (`Verify_Pinned_PK`)
- **Transport-Agnostic Byte API:** `Feed_Wire`, `Has_Wire_Output`, `Drain_Wire`, `Send_Frame`, `Has_Frame`, `Take_Frame` — pluggable over lwIP, UART/PPP, or any MCU TCP stack
- **Modular Client / Server Separation:** `Init_Client`/`Advance_Client` and `Init_Server`/`Advance_Server` allow `--gc-sections` to strip unused role code on client-only MCUs

## GPR Scenario Variables

| Variable | Values | Default | Description |
|----------|--------|---------|-------------|
| `TLS_PQ_KEX` | `disabled`, `enabled` | `disabled` | Classic `X25519` vs hybrid `X25519MLKEM768` |
| `TLS_CIPHER_AES_GCM` | `enabled`, `disabled` | `enabled` | Include `TLS_AES_128_GCM_SHA256` alongside ChaCha20-Poly1305 |
| `TLS_BUILD_MODE` | `size`, `optimize`, `debug` | `size` | `-Os`, `-O2`, or `-g -Og -gnato13` |
| `TLS_CONTRACTS` | `disabled`, `enabled` | `disabled` | Enable runtime Ada/SPARK Pre/Post assertions (`-gnata`) |
| `TLS_ARCH` | any string | `host` | Isolate `obj/` and `lib/` per target |
| `ADAMODBUS_ARCH` | `default`, `host`, `lm3s`, `stm32f4`, `cortex-m4` | `default` | Isolate `adamodbus_embedded` artifacts per target |

## Running Native Tests

```bash
# Classic X25519 (with runtime SPARK contracts enabled)
gprbuild -p -P tls_embedded/tests/tls_embedded_tests.gpr \
  -XTLS_ARCH=host -XADAMODBUS_ARCH=host -XTLS_PQ_KEX=disabled -XTLS_CONTRACTS=enabled
./tls_embedded/bin/test_tls_embedded

# Post-Quantum Hybrid X25519MLKEM768
gprbuild -p -P tls_embedded/tests/tls_embedded_tests.gpr \
  -XTLS_ARCH=host -XADAMODBUS_ARCH=host -XTLS_PQ_KEX=enabled
./tls_embedded/bin/test_tls_embedded
```

## Cortex-M QEMU Example

See [`../examples/embedded/cortex_m4_tls/README.md`](../examples/embedded/cortex_m4_tls/README.md) for bare-metal `lm3s6965evb` / `stm32f4` builds and QEMU loopback testing.

## License

- `Ada_Modbus.Transport.TLS_Embedded` (`tls_embedded/src/`, `tls_embedded/tests/`): [MIT](../LICENSE)
- Vendored `sparktls-embedded` (`tls_embedded/vendor/sparktls_embedded/`): BSD-3-Clause (see [`../NOTICE`](../NOTICE) and [`../THIRD_PARTY_LICENSES.txt`](../THIRD_PARTY_LICENSES.txt))
