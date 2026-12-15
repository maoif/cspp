"""Test watchdog budgets on native Linux and under user-mode QEMU."""
from platform import machine

TIMEOUT_SCALE = 2 if machine() in ("riscv64", "loongarch64") else 1
