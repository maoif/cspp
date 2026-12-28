#!/usr/bin/env -S python3 -I
"""Isolate engine suspension regressions so native crashes fail the test suite."""
import runpy
from pathlib import Path
import resource
import subprocess
import sys

ROOT = Path(__file__).resolve().parent.parent

TIMEOUT_SCALE = runpy.run_path(str(Path(__file__).resolve().parent / "test-timeout.py"))["TIMEOUT_SCALE"]
resource.setrlimit(resource.RLIMIT_CORE, (0, 0))
for mode in sys.argv[1:] or ['digests', 'mac-cipher', 'certificates', 'callbacks',
                           'error-continuations', 'constructors']:
    result = subprocess.run(
        [str(ROOT / 'cspp'), '--script=' + str(ROOT / 'tests/crypto/fixtures/crypto-continuation-process.ss'), mode],
        cwd=ROOT, capture_output=True, text=True, timeout=30 * TIMEOUT_SCALE)
    assert result.returncode == 0 and not result.stdout and not result.stderr, (
        mode, result.returncode, result.stdout, result.stderr)
