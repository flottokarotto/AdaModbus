# Cortex-M4 with Pure-Ada TLS 1.3

Modbus/TCP Security (TLS 1.3 + mTLS) loopback example for ARM Cortex-M using `Ada_Modbus.Transport.TLS_Embedded` and `sparktls-embedded` — **100% pure Ada/SPARK, zero C code, zero heap allocation**.

## Quick Start (QEMU `lm3s6965evb`)

```bash
cd examples/embedded/cortex_m4_tls

# Classic X25519 profile (fits in 256 KB Flash / 64 KB RAM)
alr exec -- gprbuild -p -P cortex_m4_tls.gpr \
  -XTARGET=lm3s6965evb -XTLS_ARCH=lm3s -XADAMODBUS_ARCH=lm3s -XTLS_PQ_KEX=disabled

./run_ci_test.sh
```

Expected output:
```text
=== AdaModbus Cortex-M TLS 1.3 Loopback ===
Profile: X25519 (Classic)
  [PASS] Trust_Store CA loaded
  [PASS] Init_Client
  [PASS] Init_Server
  [PASS] TLS 1.3 mTLS handshake complete
  [PASS] Send Modbus FC06 over TLS
  [PASS] Client Frame_Ready FC06
  [PASS] Modbus FC06 verified
  [PASS] Modbus FC03 read-back verified
  [PASS] Orderly close_notify
LOOPBACK TEST PASSED
```

## Measured Footprint

Measured with `gnat_arm_elf` (`15.3.1`, `-Os -fno-tree-vrp -ffunction-sections -fdata-sections -Wl,--gc-sections`) for the complete loopback binary (TLS 1.3 Client + Server mTLS + `Ada_Modbus.Slave_Generic` + Semihosting):

| Target / Profile | Flash | SRAM (incl. linker stack) |
|------------------|-------|---------------------------|
| `lm3s6965evb` (`TLS_PQ_KEX=disabled`, `X25519`, 20 KB stack) | **65,232 B** (24.9% of 256 KB) | **44,256 B** (67.5% of 64 KB) |
| `stm32f4` (`TLS_PQ_KEX=enabled`, `X25519MLKEM768`, 48 KB stack) | **81,896 B** (7.8% of 1 MB) | **78,832 B** (60.1% of 128 KB) |

## Post-Quantum Hybrid Profile (`X25519MLKEM768`)

For MCUs with `>= 128 KB` RAM (e.g., STM32F4/H7):

```bash
alr exec -- gprbuild -p -P cortex_m4_tls.gpr \
  -XTARGET=stm32f4 -XTLS_ARCH=stm32f4 -XADAMODBUS_ARCH=stm32f4 -XTLS_PQ_KEX=enabled
```
