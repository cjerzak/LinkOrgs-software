#!/usr/bin/env bash
# Reconstruct historical sources from Git. All generated files are compared,
# never silently updated. Run from any directory in a full clone.
set -euo pipefail
cd "$(dirname "$0")"
base=7e33acddbc1ed84f1bcfd7bb54f1592f5a2dca17
candidate=ef232a639cc1755827dbf9b1daf633a618b0637b
run_skill=false
run_check=false
usage() {
  echo 'Usage: ./verify.sh [--skill] [--check]'
  echo '  --skill   Also run the original computation2lean self-test'
  echo '  --check   Also build and run R CMD check on the reviewed 0.02 tarball'
}
for opt in "$@"; do
  case "$opt" in
    --skill) run_skill=true ;;
    --check) run_check=true ;;
    -h|--help) usage; exit 0 ;;
    *) usage >&2; exit 2 ;;
  esac
done
export LEAN_NUM_THREADS="${LEAN_NUM_THREADS:-4}" ELAN_TOOLCHAIN
ELAN_TOOLCHAIN=$(cat lean-toolchain)
export JAX_PLATFORMS=cpu JAX_ENABLE_COMPILATION_CACHE=false JAX_ENABLE_X64=false
export PYTHONDONTWRITEBYTECODE=1 NOT_CRAN=true
export PYTHON="${PYTHON:-.venv/bin/python}"
export RETICULATE_PYTHON
RETICULATE_PYTHON=$("$PYTHON" -c 'import sys; print(sys.executable)') || {
  echo 'Set PYTHON or prepare .venv as described in REPORT.md.' >&2
  exit 1
}
export LANGUAGE=en
mkdir -p .local
work=$(mktemp -d "$PWD/.local/verify.XXXXXXXX")
trap 'rm -rf "$work"' EXIT
export LINKORGS_CACHE_DIR="$work/cache"
mkdir -p "$LINKORGS_CACHE_DIR"
# Reject local drift. The proof replay uses the two pinned archives below.
git -C .. diff --exit-code --stat HEAD -- LinkOrgs README.md LinkOrgs.pdf
git -C .. ls-files --others --exclude-standard -- LinkOrgs README.md LinkOrgs.pdf > "$work/extra"
if [[ -s "$work/extra" ]]; then
  echo 'Untracked package inputs:' >&2
  cat "$work/extra" >&2
  exit 1
fi
if "$run_skill"; then bridge/selftest.sh; fi

echo "Checking the Lean toolchain and dependencies"
lean --version | grep -F 'version 4.37.1,'
lake build LinkOrgsV
test "$(git -C .lake/packages/mathlib rev-parse HEAD)" = 58f6e1abecd1dd1ec62c854c5c1d0aa266502bcf
lake env lean -DautoImplicit=false -DwarningAsError=true Audit.lean
LEAN_NUM_THREADS=2 lake env leanchecker -v LinkOrgsV 2>&1 | tee "$work/replay.log"
for f in LinkOrgsV.lean LinkOrgsV/*.lean; do
  mod="${f%.lean}"
  grep -Fxq "import all ${mod//\//.}" Audit.lean || {
    echo "Missing audit import for $f" >&2; exit 1
  }
  grep -Fxq "replaying ${mod//\//.}" "$work/replay.log" || {
    echo "Missing kernel replay for $f" >&2; exit 1
  }
done

run_package() {
  local rev="$1" label="$2" root="$work/$2"
  echo "Checking $label package $rev"
  export R_LIBS="$root/library"
  mkdir -p "$R_LIBS"
  git -C .. archive "$rev" LinkOrgs README.md | tar -xf - -C "$root"
  if [[ "$label" != current ]]; then
    git -C .. ls-tree --name-only -r "$rev" LinkOrgs README.md > "$root/files"
    cut -c67- "evidence/$label.sha256" > "$root/manifest"
    diff -u "$root/manifest" "$root/files"
    (cd "$root" && shasum -a 256 -c "$OLDPWD/evidence/$label.sha256" > "$root/source.log")
  fi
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

# Test the reviewed package in its own private library, independently of
# the historical proof and observation capture.
run_package "$candidate" fixes
Rscript --vanilla bridge/export.R "$work/fixes/LinkOrgs" "$candidate" "$work/fixes"
diff -u LinkOrgsV/Corrected.lean "$work/fixes/Corrected.lean"
cmp evidence/jax-fixed.json "$work/fixes/jax.json"
"$PYTHON" bridge/arithmetic.py "$work/fixes/Corrected.lean"
Rscript --vanilla bridge/corrected.R "$work/calibration.tsv"
diff -u evidence/calibration.tsv "$work/calibration.tsv"
diff -u evidence/exact-calibration.tsv "$work/exact-calibration.tsv"
Rscript --vanilla bridge/observe64.R "$work/fixes"
diff -u evidence/binary64.tsv "$work/fixes/binary64.tsv"
diff -u LinkOrgsV/Samples64.lean "$work/fixes/Samples64.lean"
Rscript --vanilla bridge/quantiles.R "$work"
Rscript --vanilla bridge/exhaustive.R
Rscript --vanilla bridge/network.R "$work/fixes"
Rscript --vanilla bridge/table.R "$work/fixes"
diff -u evidence/table-cases.tsv "$work/fixes/table-cases.tsv"
Rscript --vanilla bridge/differential.R "$work/fixes" fixed
"$PYTHON" bridge/patched_mutations.py "$work/fixes"
Rscript --vanilla bridge/directory.R "$work/directory.tsv"
diff -u evidence/directory.tsv "$work/directory.tsv"
echo "All candidate package checks passed."

# Build from a temporary copy after all source comparisons. Keep output,
# R libraries and the generated PDF manual outside the checked-out package.
if "$run_check"; then
  echo "Building and checking the candidate source tarball"
  mkdir -p "$work/package-check"
  (
    cd "$work/package-check"
    R CMD build "$work/fixes/LinkOrgs" >build.log 2>&1 ||
      { cat build.log >&2; exit 1; }
    R CMD check LinkOrgs_0.02.tar.gz >check.log 2>&1 ||
      { cat check.log >&2; exit 1; }
    log=LinkOrgs.Rcheck/00check.log
    status=$(grep '^Status:' "$log")
    if [[ "$status" = 'Status: OK' ]]; then
      echo "$status"
    elif [[ "$status" = 'Status: 1 NOTE' ]] &&
         grep -Fxq '* checking for portable file names ... NOTE' "$log"; then
      # Accept only the two long, unchanged data paths present at baseline.
      awk '/^Found the following non-portable file paths:/{p=1;next}
           /^$/{p=0} p{sub(/^ +/,"");print}' "$log" | LC_ALL=C sort >observed
      prefix=LinkOrgs/inst/extdata/Directory_bipartite/directory_data_bipartite_thresh40
      printf '%s\n' "$prefix/LinkIt_directory_bipartite.Rdata" \
                    "$prefix/LinkIt_directory_bipartite_trigrams.Rdata" >expected
      diff -u expected observed
      git -C "$OLDPWD/.." diff --exit-code "$base" "$candidate" -- "$prefix"
      echo "$status for two pre-existing data paths"
      cat observed
    else
      cat "$log" >&2
      exit 1
    fi
  )
fi
echo "Verification complete for the pinned revisions."
if ! git -C .. diff --quiet "$candidate" HEAD -- LinkOrgs; then
  echo "Testing newer package sources separately (R tests only, outside the Lean replay)."
  run_package HEAD current
fi
