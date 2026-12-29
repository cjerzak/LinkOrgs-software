#!/usr/bin/env bash
# Reconstruct historical sources from Git. All generated files are compared,
# never silently updated. Run from any directory in a full clone.
set -euo pipefail
cd "$(dirname "$0")"
base=7e33acddbc1ed84f1bcfd7bb54f1592f5a2dca17
export LEAN_NUM_THREADS="${LEAN_NUM_THREADS:-4}" ELAN_TOOLCHAIN
ELAN_TOOLCHAIN=$(cat lean-toolchain)
export JAX_PLATFORMS=cpu JAX_ENABLE_COMPILATION_CACHE=false JAX_ENABLE_X64=false
export PYTHONDONTWRITEBYTECODE=1 NOT_CRAN=true
export PYTHON="${PYTHON:-.venv/bin/python}"
export RETICULATE_PYTHON
RETICULATE_PYTHON=$("$PYTHON" -c 'import sys; print(sys.executable)')
export LANGUAGE=en
mkdir -p .local
work=$(mktemp -d "$PWD/.local/verify.XXXXXXXX")
trap 'rm -rf "$work"' EXIT
export LINKORGS_CACHE_DIR="$work/cache"
mkdir -p "$LINKORGS_CACHE_DIR"
case "${1:-}" in
  "") ;;
  --skill) bridge/selftest.sh ;;
  *) echo 'Usage: ./verify.sh [--skill]' >&2; exit 2 ;;
esac

echo "Checking the Lean toolchain and dependencies"
lean --version | grep -F 'version 4.37.1,'
lake build LinkOrgsV
test "$(git -C .lake/packages/mathlib rev-parse HEAD)" = 58f6e1abecd1dd1ec62c854c5c1d0aa266502bcf
for f in LinkOrgsV.lean LinkOrgsV/*.lean; do
  mod="${f%.lean}"
  grep -Fxq "import all ${mod//\//.}" Audit.lean || {
    echo "Missing audit import for $f" >&2; exit 1
  }
done
lake env lean -DautoImplicit=false -DwarningAsError=true Audit.lean
LEAN_NUM_THREADS=2 lake env leanchecker -v LinkOrgsV

run_package() {
  local rev="$1" label="$2" root="$work/$2"
  echo "Checking $label package $rev"
  export R_LIBS="$root/library"
  mkdir -p "$R_LIBS"
  git -C .. archive "$rev" LinkOrgs README.md | tar -xf - -C "$root"
  (cd "$root" && shasum -a 256 -c "$OLDPWD/evidence/$label.sha256" > "$root/source.log")
  R CMD INSTALL -l "$R_LIBS" "$root/LinkOrgs" >"$root/install.log" 2>&1 ||
    { cat "$root/install.log" >&2; exit 1; }
  Rscript --vanilla bridge/package.R "$root/LinkOrgs" "$label" >"$root/tests.log" 2>&1 ||
    { cat "$root/tests.log" >&2; exit 1; }
  tail -3 "$root/tests.log"
}
run_package "$base" baseline
Rscript --vanilla bridge/baseline.R "$work/findings.tsv"
diff -u evidence/findings.tsv "$work/findings.tsv"
Rscript --vanilla bridge/export.R "$work/baseline/LinkOrgs" "$base" "$work"
diff -u LinkOrgsV/Generated.lean "$work/Generated.lean"
cmp evidence/jax.json "$work/jax.json"
Rscript --vanilla bridge/observe.R "$work"
diff -u LinkOrgsV/Samples.lean "$work/Samples.lean"
"$PYTHON" bridge/decoder.py "$work/binary16.json"
"$PYTHON" bridge/arithmetic.py "$work/Generated.lean"
Rscript --vanilla bridge/quantiles.R "$work"
Rscript --vanilla bridge/differential.R "$work"
"$PYTHON" bridge/mutations.py "$work"
echo "All baseline checks, the axiom audit and kernel replay passed."
