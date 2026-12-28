#!/usr/bin/env -S python3 -I
"""Check native envelope ownership with OpenSSL's real memory allocation hooks."""
import runpy
import os
from pathlib import Path
import shlex
import subprocess
import sys

ROOT = Path(__file__).resolve().parent.parent

TIMEOUT_SCALE = runpy.run_path(str(Path(__file__).resolve().parent / "test-timeout.py"))["TIMEOUT_SCALE"]

if '#define CSPP_WITH_OPENSSL 1' in (ROOT / 'src/cspp/c/build-config.h').read_text():
    interpreter = shlex.split((ROOT / 'cspp').read_text().splitlines()[0][2:])
    env = os.environ.copy()
    env['LIBCSPP'] = str(ROOT / 'libcspp.so')
    result = subprocess.run(
        [*interpreter, str(ROOT / 'tests/crypto/fixtures/crypto-envelope-memory.ss'),
         sys.argv[1]],
        cwd=ROOT, env=env, capture_output=True, text=True, timeout=30 * TIMEOUT_SCALE)
    assert result.returncode == 0 and not result.stdout and not result.stderr, (
        result.returncode, result.stdout, result.stderr)
