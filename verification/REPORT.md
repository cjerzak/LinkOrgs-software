# LinkOrgs computation verification

**Claim.** The Lean models of the pinned LinkOrgs functions agree with the
specified mathematical operations under the assumptions below. The proofs
cover exact computations in the models. Tests connect those models to the
R package. The software, numerical runtime and published empirical results
have separate trust boundaries.

**Review status.** D1–D5 were approved before proof work. The [candidate
review](REVIEW.md) covers the local R changes. The author approved the candidate separately at step 6.
Only `verification/lean` received the local merge (`48d03f6`). The original checkout and the
published manuscript are unchanged. No release or remote operation is part
of this work.

| Source | Commit in cjerzak/LinkOrgs-software | Evidence |
| --- | --- | --- |
| Historical baseline | `7e33acddbc1ed84f1bcfd7bb54f1592f5a2dca17` | [Source hashes](evidence/baseline.sha256), [counterexamples](evidence/findings.tsv) |
| Local 0.02 candidate | `ef232a639cc1755827dbf9b1daf633a618b0637b` | [Source hashes](evidence/fixes.sha256), [test history](evidence/regressions.tsv) |

## Which computations changed results?

With 400 rows on each side and a target of two matches per row, the original
filter left 66,369 of 160,000 distances for calibration. The quantile
probability still used 160,000. Applying that probability to the smaller
sample selected rank 332. At that distance 329 pairs were closer and 15
were tied. This explains all 344 hits. The complete distribution selects
rank 800. Including its 67 ties gives 840 hits.

| Calibration run | Rows in distribution | One-based rank | Strictly closer | Tied | Returned |
| --- | ---: | ---: | ---: | ---: | ---: |
| 400 × 400, historical | 66,369 | 332 | 329 | 15 | 344 |
| 400 × 400, complete | 160,000 | 800 | 773 | 67 | 840 |
| 100 × 900, historical | 36,531 | 244 | 238 | 7 | 245 |
| 100 × 900, complete | 90,000 | 600 | 590 | 16 | 606 |

The [complete runs](evidence/calibration.tsv) checked every returned index
and score against an exhaustive calculation. For the unequal case the
target remains 600, an average of 6 matches per left row and 2/3 per
right row. The observed 606 give 6.06 and 0.6733, respectively. The
geometric target and discrete ties are separate effects.

Three other examples illustrate the consequences of the [approved
rules](CLAIM.md).

* A firm-year panel has three matching row pairs. Deduplicating by name
  lost a year in the original package. The candidate retains row identity.
* At threshold 1.4, R originally accepted zero of 54 embedding pairs and
  the JAX path accepted 29. Both candidate paths accept the same 29 pairs.
  Converting an ordinary Euclidean threshold requires division by √dimension.
* Two network links each at distance 1/8 yielded an original perfect score
  of zero. The candidate takes 1.5 times the larger distance and returns
  3/16. The minimum combines only admitted direct and network evidence.
  This rule comes from D5, a software decision in the absence of a published
  multiplier specification.

## Proved for the historical models

Theorem names below are in the `LinkOrgsV` namespace. The [specifications](LinkOrgsV/Spec.lean)
use the approved contract and the published line references supplied with
the plan. The [generated code](LinkOrgsV/Generated.lean) includes original
file names, line numbers and SHA-256 hashes. The [hand translations](LinkOrgsV/Model.lean)
are marked **TRUSTED**. Agreement lemmas are in [Equiv](LinkOrgsV/Equiv.lean).
The [mathematical lemmas](LinkOrgsV/Theorems.lean) and [transfer results](LinkOrgsV/Transfer.lean)
separate properties of the specification from those of the modeled program.

| Target and theorem | Statement and limits | Capture |
| --- | --- | --- |
| T1 · `colDists_eq_spec`, `fallback_eq_euclidean` | At every candidate column, the JAX kernel computes √(10⁻⁴ + ΣΔ²/d) and the R fallback computes √ΣΔ². Interpret d as positive. The kernel starts after any input rounding. | JAX trace and parsed R expression |
| T1 · `exported_smoothing_bound`, `exported_same_order`, `exported_rounding_bound` | Smoothing changes the normalized distance by at most 0.01. Fixed positive dimension preserves the Euclidean ordering on the same real vectors. Moving each coordinate on one side by at most 10⁻ᵏ/2 changes ordinary distance by at most √d·10⁻ᵏ/2. | Transferred from the real specification |
| T2 · `implied_quantile`, `filtered_target` | For positive A, nx, ny the uncapped probability is A/√(nx ny). Using M candidates scales the uncapped target by M/(nx ny). | Parsed R assignments |
| T2 · [`accepted_count`, `accepted_with_ties`, `accepted_lower_bound`, `accepted_at_one`](LinkOrgsV/Calibration.lean) | For M ≥ 1 sorted distances and p in [0,1], the inclusive type-7 cutoff takes every value at or below rank ⌊(M−1)p⌋+1. With distinct values this is the count. Ties and a raised threshold can add hits. The capped endpoint takes all. `type7_rat_agrees` certifies the rational test evaluator. | Mathematical specification of R's quantile convention |
| T3 · `counts_correct`, `counts_total`, `Spec.fbeta_eq` | The four counts are the cardinalities of the intersection, two differences and complement. They sum to the product of distinct input-key counts. Predictions and truth must be inside that universe. F-beta agrees with its precision-recall form for positive beta and TP, and nonnegative FP and FN. | R subtraction and **TRUSTED** set model |
| T3 · `count_no_overflow` | A modeled nonnegative signed 32-bit product is defined exactly through 2,147,483,647. The 50,000 × 50,000 product exceeds the limit. Historical counting also needs a lossless key encoding and successful data-frame handling. Empty predictions additionally require duplicate-free truth. | **TRUSTED** integer limit |
| T4 · [`baseline_chunks`, `parallel_eq_sequential`, `excess_workers`](LinkOrgsV/Chunks.lean) | Given nearest-integer breaks with endpoints 0 and n, 1 ≤ k < n and all k workers executed, the split covers exactly the ordered input. Pure workers then preserve output order and multiplicity. For k > n, k nonempty chunks are impossible. The original large-input branch starts at n = 51. | **TRUSTED** break and interval model |
| T5 · `matcher_sound` | Given any actual optional score supplied to the acceptance test, a returned value equals that score and meets the inclusive limit. The original candidate generator is incomplete and asymmetric. | **TRUSTED** acceptance and index model |
| T6 · `path_eq_spec` | For a nonnegative multiplier and two available legs, the extracted maximum of the scaled scores equals the scaled maximum. Missing columns and grouping invalidate a global baseline claim. | Parsed R expression only |

[Counterexamples](LinkOrgsV/Counterexamples.lean) include the two equal
bigram sets in “aba” and “bab”, asymmetric selection, the 100-window cap,
a lost half of the worker output, integer overflow, panel projection and
the exact historical calibration ranks given the observed sample sizes.
Further runtime failures and the direction of each comparison are in
[findings.tsv](evidence/findings.tsv). F23 was found while integrating
the new output schema and is recorded only in the candidate test history.

## Numerical evidence and its limits

[Binary16.lean](LinkOrgsV/Binary16.lean) decodes finite half-precision words
as rationals. It treats infinities and NaNs as absent. The replay compares
all 65,536 words with an independent IEEE reader. The [recorded inputs
and outputs](evidence/binary16.json) are actual CPU JIT calls intercepted
in the historical public function. Eight [finite observations](LinkOrgsV/Samples.lean)
satisfy absolute error ≤ 1/500 relative to the historical smoothed model
on the decoded inputs. `Binary16.certificate_vs_export` connects that
certificate to the traced real-valued kernel. Two outputs were positive
infinity (0x7c00), although the input words and mathematical references
were finite. A coordinate difference of 300 suffices for this overflow.

The nominal decimal 0.0001 is modeled as 1/10,000. The [trace records](evidence/jax.json)
retain the actual stored literals. Rounding, reductions, casts, and
near-threshold comparisons for arbitrary production inputs remain open.
The observed historical ranking differed between R and JAX. The real
ordering theorem assumes identical input coordinates and exact arithmetic.

## Tests and deliberate errors

The historical package passed all 86 tests and 182 assertions with
`NOT_CRAN=true`, despite the recorded counterexamples. The candidate passed
124 tests and 386 assertions. Neither suite skipped a test. The earlier
Euclidean reference tests now divide by √dimension, following D4. Package
documentation and the vignette were rebuilt in isolation. The candidate's
`R CMD check` had zero errors or warnings and one portability note for the
two existing long archive paths of the bundled directory files.

* The [exporter](bridge/c2l.py) uses `jax.make_jaxpr` on the R-defined
  function passed through reticulate. It exposes the captured candidate
  matrix as a second argument. It checks operands and reduction axes, indexes
  the singleton broadcast at zero, and generalizes the mean divisor only
  when it equals the length of the reduced axis. Forty historical traces
  cover eight shapes, x64 enabled and disabled, and supported float16,
  float32 and float64 combinations. They produced one symbolic definition.
  A [double-precision shim](bridge/difftest.py) gave maximum relative error
  1.11 × 10⁻¹⁶ on the historical comparisons. Lean rejected five planted
  variants and numerical comparisons caught five more.
* The [R extractor](bridge/extract.R) checks the parsed function body
  against the installed namespace and accepts a restricted arithmetic
  grammar. Tests reject unknown operators, duplicate assignments and
  missing assignments. Perturbing the log probability and replacing the
  network maximum with a minimum both changed the test results.
* [Historical differential testing](bridge/differential.R) covers 2,975
  comparisons, including missing and repeated names, non-Latin text,
  lengths 0–3, 100–103 and 126, repeated windows, both table orders, exact
  cutoff ties, performance counts and split boundaries. A strict inequality
  changed 20 answers, a missing swap changed 1,386 and moving a window
  start changed 10. The [quantile tests](bridge/quantiles.R) compare 578
  sorted samples to Lean and check 30 package calls per revision.
* The candidate [exhaustive test](bridge/exhaustive.R) compares 712,250
  decisions and 313,614 returned scores with independent character-set
  calculations for Jaccard and exhaustive string distances for four other
  metrics. The [network test](bridge/network.R) enumerates 1,440 row pairs
  over 48 offline cases, including repeated names, several aliases per
  community and missing paths. A separate [directory census](evidence/directory.tsv)
  counted 563,306 distinct links for 561,865 keys after normalization.
  A spelling with seven communities retained all seven paths and yielded
  one combined row, using precomputed direct embeddings.
* The [timings and migration notes](REVIEW.md) give the performance cost
  of complete search. A sparse 100 × 5,000 Jaccard search at 0.44 took
  0.011 seconds locally. The same input at infinity takes the whole
  product. Users should plan for potentially quadratic time and output size.

## Audit, trust and open questions

[Audit.lean](Audit.lean) inspects project declarations, including private
ones, rejects unsafe declarations and permits only `propext`,
`Classical.choice` and `Quot.sound`. It requires the named results and all
ten recorded observations. The separate `leanchecker` invocation replays
the kernel. The [upstream self-test](evidence/skill-selftest.txt) checks
the distinction with planted invalid declarations, including a fabricated
proof that passed the axiom check alone.

**Trusted.** Lean's kernel, the traced JAX graph, the R parser, the
[extraction code](bridge/export.R), hand translations, file fingerprints
and the connection between actual runs and saved bit patterns. A successful
comparison on many inputs provides evidence for these bridges. It does
not establish a universal theorem about executing the R code.

**Open or deliberately excluded.** Runtime libraries, Unicode case and
punctuation classification, compilers and hardware. The probability of
meeting a population count target after subsampling tables above 1,000
rows is outside the claim. Nonfinite distances, ties, threshold flooring
and network unions can affect actual counts. The optional paper-only T8,
training and model weights, accuracy, clustering, empirical results, transfer,
deployment and the zoomerjoin branch were excluded. ML tests used supplied
embeddings or offline fixtures. No model weights were downloaded. The paper
line references and source prefixes in [CLAIM.md](CLAIM.md) come from the
supplied plan. No conclusion about published estimates follows from these
software findings.

## Reproduce

Run the following in `verification/` with both pinned commits available
in Git. The command builds the proofs, checks the audits, installs both R
packages into temporary libraries, replays the evidence and fails on
changed generated files. It leaves the tracked sources alone.

```sh
./verify.sh
```

For a fresh setup, use Lean and Lake through elan, the pinned Mathlib
manifest, R with the package dependencies and testthat, Python 3.13 and
the versions in [evidence/versions.txt](evidence/versions.txt). The R
bridge also uses stringi, jsonlite and digest. R.utils enables reading
compressed directory embeddings in the offline tests. Provide `zip`,
`tar`, `shasum`, a UTF-8 locale and enough memory for the bundled directory.
The Python environment can be prepared locally with

```sh
uv venv --python 3.13 .venv
uv pip install --python .venv/bin/python -r bridge/requirements.txt
```

A cached Mathlib checkout at the exact revision can be reused. Otherwise
Lake needs access to the dependency repositories. To fetch built Mathlib
objects before the first run, use `lake exe cache get`. To use another
Python environment set `PYTHON` to the path of its interpreter. The
verification script passes the same executable to reticulate.

The optional `./verify.sh --skill` also reruns the original
`computation2lean` self-test. Set `C2L_SKILL` to the original archive
or put it at `.local/computation2lean.skill`. The archive is privately
supplied and checked by SHA-256. It is excluded from Git. The self-test
fails on skips. The main project checks do not depend on the archive.

To repeat a timing experiment, run `Rscript --vanilla bridge/benchmark.R
.local/timing.tsv` from this directory with `R_LIBS` pointing to a private
installation of the chosen revision. Timing is separate from correctness
checks because elapsed time is machine-dependent.
