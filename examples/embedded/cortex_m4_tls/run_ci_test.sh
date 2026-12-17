#!/bin/bash
# Run Cortex-M TLS 1.3 loopback test in QEMU (lm3s6965evb)
# Copyright (c) 2026 Florian Fischer
# SPDX-License-Identifier: MIT

set -e

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
ELF="$SCRIPT_DIR/bin/main_loopback_tls.elf"

if [ ! -f "$ELF" ]; then
    echo "ERROR: ELF binary not found: $ELF"
    exit 1
fi

OUT=$(timeout 30 qemu-system-arm -M lm3s6965evb -nographic -monitor none -serial none \
    -semihosting-config enable=on,target=native \
    -kernel "$ELF" </dev/null 2>&1)
echo "$OUT"
echo "$OUT" | grep -q "LOOPBACK TEST PASSED"
