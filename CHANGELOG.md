# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [3.1.0] - 2026-12-30

### Added
- IPv6 support in `Ada_Modbus.Transport.TCP`: new `Listen (Conn, Bind_Address, Port, Result)` overload for IPv4/IPv6 addresses and bracket stripping (`[::1]`) in `Connect` and `Listen`.
- OS-level serial draining (`tcdrain` on POSIX, `FlushFileBuffers` on Windows) and Linux RS-485 hardware direction control (`RS485_Config`, `Configure_RS485` via `TIOCSRS485`) via private `Ada_Modbus.Transport.Serial.Platform` backends.
- Fragmented RTU and ASCII frame accumulation in `Ada_Modbus.Master` (`Receive_RTU_Frame`, `Receive_ASCII_Frame`).
- `SPARK_Mode => On` on `Ada_Modbus.Master` (with `Side_Effects` on non-formal functions) and `Ada_Modbus.Transport.TLS_Embedded` (`190/190` checks proved, `0` unproved).
- Stronger functional `Post` contracts on `Protocol.RTU`, `Protocol.TCP`, `Protocol.ASCII`, and `Gateway` (framing headers, lengths, and unit ID invariants).
- Deterministic property-based fuzzing: `tests/fuzz/fuzz_runner` (`10,000` iterations × 6 targets), C API fuzzing (`2,000` iterations), and `tls_embedded` wire fuzzing (`500` client + `500` server sessions).
- Comprehensive C API test suite (`82` tests, including Windows `CreateThread` portability), expanded unit tests (`279` AUnit tests), and new `Test_Serial`.
- CI: `build-windows` job (`windows-latest`), LwIP strict compile check, `fuzz_runner`, `adamodbus_embedded` debug/release builds, and `tls_embedded` SPARK proof in `spark-verify`.

### Changed
- Runtime checks remain enabled in `release` mode across `adamodbus.gpr`; `-gnatp` is restricted to precondition-free leaf units (`CRC16`, `LRC`).
- Strict GNAT style switches (`-gnatyaAbCdefhiIklnOprtx`) enabled across `adamodbus_embedded.gpr`, `tls/adamodbus_tls.gpr`, and `tls_embedded/adamodbus_tls_embedded.gpr`.
- `SunSpec.Storage` (Model 124) aligned with official SunSpec JSON (`Encode_Read_Storage_Request`, `Decode_Storage_Registers`, `Decode_Storage_Response`) and `SunSpec.Meter` phase-to-phase voltage constants renamed (`Reg_PhVphAB/BC/CA`).

### Fixed
- Full code-review hardening across core protocol (overflow/bounds checks, partial TCP reads, TCP Unit ID `0`/`255` handling, `Gateway` unit/broadcast filtering), C API (thread-safe errors, bounds/NULL guards, multi-slave isolation, ASCII frames `> 260` B), transports (FD leaks, selector cleanup, LwIP fixes), and TLS/`TLS_Embedded` (alert preservation, stack scrubbing, `Buffer_Too_Small` retry).
- Energy/SunSpec decoder hardening (NaN-safe clamping, signed power, NUL handling, 7 SunSpec models validated with `--strict-names`), explicit `Scale_Multipliers` proof bounds in `Scaling` and `SunSpec.Inverter`, and `SunSpec.Storage`/`SunSpec.DER` SPARK proofs (`1343/1343` checks proved, `0` unproved).
- `spark-verify` CI summary check now parses `obj/gnatprove/gnatprove.out` (no silent fallback on missing summary) and uploads both `gnatprove.out` reports.
- `examples/embedded/stm32_rtu`: SysTick configured to `50_000_000` Hz for `lm3s6965evb` QEMU (fixes 3.125× fast timeouts), redundant `More_Data` timeout reduced from `50` to `5` ms, and `< /dev/null` added to QEMU calls.

## [3.0.0] - 2026-12-29

### Breaking Changes
- Replaced OpenSSL and mbedTLS (`tls_mbed/`) backends with pure-Ada, zero-C-dependency vendored **SPARKTLS** (`tls/`, TLS 1.3/1.2) and **sparktls-embedded** (`tls_embedded/`, bare-metal ZFP/light TLS 1.3).
- `adamodbus_tls` now requires GNAT >= 16 and `adamodbus` `^3.0.0`.
- `Ada_Modbus.Transport.Serial.Flush_Output` parameter mode changed from `in out` to `in` (backwards-compatible for callers, stricter signature).

### Added
- Pure-Ada TLS 1.3/1.2 transport (`adamodbus_tls`) using vendored `SPARKTLS`, `SPARKTLSCrypto`, and `SPARKX509` (no OpenSSL or C dependencies).
- Bare-metal embedded TLS 1.3 transport (`adamodbus_tls_embedded`) using vendored `sparktls-embedded` (zero heap, zero tasking, classic X25519 and post-quantum hybrid X25519MLKEM768 key exchange), with Cortex-M4 QEMU loopback example (`examples/embedded/cortex_m4_tls`).
- Consolidated third-party license notices (`NOTICE`, `THIRD_PARTY_LICENSES.txt`) at repository root.
- `AdaLang_Analyzer` static analysis gate in CI with SARIF upload to GitHub Code Scanning and artifact reports.

### Fixed
- Thread-safety issue in C API `Modbus_TCP_Last_Error` (removed shared global `Error_Buffer`).
- Uninitialized `out` parameters on error paths in C API (`Master_Receive`, `Read_Regs`, `Wrap_Read_*`) and `Ada_Modbus.Transport.Serial.Receive`.
- Static analysis cleanups across core, transport, SunSpec, and TLS packages (removed unused `with System;`, redundant case alternative, redundant exception handler; deduplicated `SunSpec.Meter` scaling helpers).
- CI compatibility fixes for `lcov` 2.4, QEMU installation, and `pymodbus` 3.13+ datastore API.

## [2.0.0] - 2026-03-01

### Breaking Changes
- `Ada_Modbus.Scaled_IO` API redesigned: package is no longer generic itself.
  Types (`Scale_Kind`, `Field_Descriptor`, `Field_Descriptor_Array`) are now
  in the outer non-generic package. Use nested generic `Ada_Modbus.Scaled_IO.Map`
  with both `Scaled_Record` and `Fields` as generic parameters. `From_Registers`
  no longer takes a `Fields` argument — descriptors are bound at instantiation.

### Migration
```ada
--  Before (v1.x):
package Sensor_IO is new Ada_Modbus.Scaled_IO (Sensor_Data);
Fields : constant Sensor_IO.Field_Descriptors := [...];
Data := Sensor_IO.From_Registers (Regs, Fields);

--  After (v2.0):
use Ada_Modbus.Scaled_IO;
Sensor_Fields : constant Field_Descriptor_Array := [...];
package Sensor_IO is new Ada_Modbus.Scaled_IO.Map
  (Sensor_Data, Sensor_Fields);
Data := Sensor_IO.From_Registers (Regs);
```

## [1.1.0] - 2026-03-01

### Added

#### Register Mapping (Three-Level Architecture)
- `Ada_Modbus.Scaling` — SPARK-verified scaling toolkit (SF, Factor, Affine)
- `Ada_Modbus.Scaled_IO` — Declarative register-to-Float record mapping (generic)
- `Ada_Modbus.Record_IO` — Binary record↔register mapping with SPARK_Mode
  - 32-bit word order support for Float32/U32 fields
  - Field_Sizes API for querying field sizes at runtime

#### Energy Devices
- `Ada_Modbus.Energy.Delta_Charger` — Delta AC Max Basic wallbox support
- `Ada_Modbus.Gateway` — TCP↔RTU protocol translation
- `Ada_Modbus.Energy.Kostal` / `Ada_Modbus.Energy.KSEM` as library packages

#### Transport
- `Ada_Modbus.Transport.TLS_Mbed` — mbedTLS transport for embedded (Cortex-M)
- IEEE Float32 support in Utilities (endian-portable record overlays)

#### Embedded (NUCLEO-H753ZI)
- ST HAL Ethernet replacing bare-metal (svd2ada instead of a0b SVD)
- Shared components: semihosting, last chance handler, LwIP bindings, TCP client
- NUCLEO-H743ZI2 support with improved crash diagnostics
- STM32CubeH7 submodule pinned to v1.12.1

#### Examples
- `ksem_record_io` — KSEM reading via Record_IO (binary mapping)
- `ksem_scaled_io` — KSEM reading via Scaled_IO (declarative mapping)

### Fixed
- ETH RX HardFault and KSEM scale factor handling
- Off-by-one in KSEM SunSpec base address (40069→40070)
- LwIP TCP stability: PCB leak, keepalive, critical sections
- TCP reconnect: tear down connection on send/receive failure
- gnatprove overflow warnings in Gateway, Delta_Charger, Protocol

### Changed
- SunSpec now delegates scaling to `Ada_Modbus.Scaling` (5 justified checks eliminated)
- Scaling functions proven via preconditions instead of Annotate pragmas
- SPARK verification: 1180 checks, 0 unproved, 2 justified (was 1177/7)
- 257 unit tests (was 214), test coverage 96%+
- CI optimized with parallel jobs
- Documentation rewritten

## [1.0.1] - 2026-01-27

### Fixed
- Security issues identified in code review
- Alire index review feedback

### Changed
- Improved test coverage for protocol framing to 100%
- Improved test coverage for ada_modbus-protocol.adb to 99%
- sunspec_codegen: Use specific exception types instead of generic catch-all

### Added
- Unit tests for all word order conversions (ABCD, CDAB, BADC, DCBA)

## [1.0.0] - 2026-01-25

### Added

#### Core Protocol
- Modbus RTU, ASCII, and TCP protocol support
- Master (Client) with synchronous and asynchronous APIs
- Slave (Server) with callback-based request handling
- All standard function codes (FC 01-06, 07, 08, 15, 16, 17, 22, 23)
- 100% SPARK-verified protocol core

#### Transport Backends
- TCP socket transport (Windows/Linux)
- Serial port transport (COM/TTY) for RTU/ASCII
- TLS transport (separate `adamodbus_tls` crate)

#### Energy Management
- **SunSpec Alliance profiles**:
  - Model 1: Common (device information)
  - Models 101-103: Inverters (single/split/three-phase)
  - Model 120: Nameplate ratings
  - Model 121: Basic settings
  - Model 122: Measurements
  - Model 123: Immediate controls
  - Model 124: Basic storage
  - Model 160: Multiple MPPT
  - Models 201-204: Meters (1P/SP/3P Wye/Delta)
  - Models 701/704: DER AC measurements and controls
  - Model 802: Battery (extended)
- **go-e Charger**: `Ada_Modbus.Energy.Go_E` package for go-e wallbox
- SG-Ready heat pump control
- §14a EnWG grid power limitation

#### C API
- Base TCP master/slave API (`ada_modbus.h`)
- SunSpec high-level API (`ada_modbus_sunspec.h`)
- Serial/RTU API (`ada_modbus_serial.h`)

#### Examples
- TCP master/slave demos
- RTU master/slave demos
- ASCII master/slave demos
- Async master demo
- Kostal inverter reader + dashboard
- KSEM energy meter reader + dashboard
- go-e charger dashboard + simulator
- C language examples
- Embedded examples (Cortex-M4 with LwIP, STM32 RTU)

#### Build & Test
- Alire package manager support
- GitHub Actions CI (build, test, SPARK, embedded)
- Automated release workflow with binary artifacts
- 214 unit tests with AUnit
- Integration tests with Python Modbus simulator
- Code coverage with Codecov

### Technical Details

- Ada 2022 standard
- ZFP-compatible core (no tasking, exceptions, or dynamic allocation)
- Generic transport abstraction for custom backends
- 32-bit word order support (ABCD, CDAB, BADC, DCBA)
- Signed scale factor support for SunSpec

[2.0.0]: https://github.com/flottokarotto/AdaModbus/releases/tag/v2.0.0
[1.1.0]: https://github.com/flottokarotto/AdaModbus/releases/tag/v1.1.0
[1.0.1]: https://github.com/flottokarotto/AdaModbus/releases/tag/v1.0.1
[1.0.0]: https://github.com/flottokarotto/AdaModbus/releases/tag/v1.0.0
