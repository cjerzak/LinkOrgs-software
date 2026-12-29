#!/usr/bin/env bash
# Exercise the upstream tools on their own fixtures in a temporary directory.
set -euo pipefail
cd "$(dirname "$0")/.."
archive="${C2L_SKILL:-.local/computation2lean.skill}"
digest=bf2ca7d465749e25bf1c56f364c39b115788df81be356745d2ea7a3f97a1f6d5
if [[ ! -f "$archive" ]]; then
  echo "Set C2L_SKILL to the path of the original computation2lean.skill archive." >&2
  exit 1
fi
if [[ "$(shasum -a 256 "$archive" | cut -d' ' -f1)" != "$digest" ]]; then
  echo "Unexpected checksum for $archive" >&2
  exit 1
fi
mkdir -p .local
work=$(mktemp -d "$PWD/.local/selftest.XXXXXXXX")
trap 'rm -rf "$work"' EXIT
unzip -q "$archive" -d "$work"
export ELAN_TOOLCHAIN
ELAN_TOOLCHAIN=$(cat lean-toolchain)
export PATH="$(lean --print-prefix)/bin:$PATH" LEAN_NUM_THREADS=4
export JAX_PLATFORMS=cpu JAX_ENABLE_COMPILATION_CACHE=false PYTHONDONTWRITEBYTECODE=1
export TMPDIR="$work"
"${PYTHON:-.venv/bin/python}" -u "$work/computation2lean/scripts/selftest.py" | tee "$work/output"
if grep -Eq '^(SKIP|FAIL)' "$work/output" || ! grep -qxF 'all checks passed' "$work/output"; then
  echo "Incomplete computation2lean self-test" >&2
  exit 1
fi
