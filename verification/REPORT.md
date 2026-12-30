# LinkOrgs computation verification

**Result.** The models of the reviewed LinkOrgs 0.02 candidate satisfy the
[approved claims](CLAIM.md) for T1–T7 under the conditions below. For the
Jaccard string workflow, [`table_complete` and `table_exact`](LinkOrgsV/StringLinkage.lean)
prove that each qualifying **pair of input rows** appears once, with both original names and the least score supported by a
direct match or a shared community. The proof starts with raw names and
directory entries, given the character operations and search thresholds.

**Evidence.** Both Lean audits passed from a clean checkout. The historical
R suite passed 86 tests and the candidate passed 124, with no skips.
The two complete calibration examples returned exactly the rows and scores
from exhaustive search. The proofs concern mathematical models. Executing
the R package, interpreting its source, and relating floating-point outputs
to those models require the [trust assumptions](#trust-and-scope) below.

| Source in `cjerzak/LinkOrgs-software` | Pinned Git commit | Record |
| --- | --- | --- |
| Historical package | `7e33acddbc1ed84f1bcfd7bb54f1592f5a2dca17` | [45 file hashes](evidence/baseline.sha256) and [observations](evidence/findings.tsv) |
| Reviewed 0.02 package | `ef232a639cc1755827dbf9b1daf633a618b0637b` | [59 file hashes](evidence/fixes.sha256), [test history](evidence/regressions.tsv) and [findings index](FINDINGS.md) |

The author approved D1–D5 before proof work and the [reviewed fixes](REVIEW.md)
before their local merge into `verification/lean` at `48d03f6`. On December 30,
2026 the author approved integration of the full verification project
at `9dab49e` into `master`, the repository's default branch. The package
sources at integration match `ef232a6`. Both manifests include the README from their
respective revisions. The current [README](../README.md) and
[package manual](../LinkOrgs.pdf) are maintained separately.
The published manuscript is unchanged.

## What changed in the examples

The original filter kept 66,369 of the 160,000 distances in the balanced
calibration run. The probability remained 2/400. Applying it to the
smaller distribution selected rank 332, with 329 closer pairs and 15 ties.
That accounts for all 344 hits. Using the complete distribution selects
rank 800. All 67 pairs tied at that distance qualify, giving 840 hits.

| Calibration, A = 2 | Distances used | One-based rank | Closer | Tied | Returned |
| --- | ---: | ---: | ---: | ---: | ---: |
| 400 × 400, historical | 66,369 | 332 | 329 | 15 | 344 |
| 400 × 400, complete | 160,000 | 800 | 773 | 67 | 840 |
| 100 × 900, historical | 36,531 | 244 | 238 | 7 | 245 |
| 100 × 900, complete | 90,000 | 600 | 590 | 16 | 606 |

The [complete runs](evidence/calibration.tsv) check every returned index
and distance. An [independent Lean evaluator](bridge/CalibrationCases.lean)
uses only the original names and computes bigram sets, distances, ranks and
cutoffs as exact fractions. All 250,000 decisions matched R. The largest
absolute score difference after conversion to doubles was 1.11 × 10⁻¹⁶.
The cutoffs were **11/25** and **13/29**, respectively.
[`Patched.balanced_count` and `Patched.unequal_count`](LinkOrgsV/CaseCounts.lean)
prove the thresholds and counts from sortedness and the four
[observed distances bordering each tie](evidence/exact-calibration.tsv).
The data generation and observation of those four values remain runtime
checks.

For unequal sizes, D2 targets 600 in total, or 6 matches per
left row and 2/3 per right row on average. The observed 606 give 6.06 and
0.6733, respectively. The geometric target and discrete ties are separate
effects. A minimum cutoff of 10⁻⁶ can also add hits. In [two examples](LinkOrgsV/Ties.lean)
with four possible pairs and target two, Lean and R agree on three
matches with a tie and four matches with distinct distances below the floor.

* **Repeated names.** The historical firm-year example lost a year. The
  candidate returns all three row pairs. A group with two qualifying rows
  on one side and three on the other yields six, even if every name agrees.
* **String search.** “aba” and “bab” share both bigrams and no trigram.
  They now qualify at distance zero for q = 2. “ibm” and “ibn” qualify
  at edit distance one. Two empty q-gram sets have distance zero. Missing
  names do not qualify.
* **Embedding units.** At 1.4 the historical R path admitted 0 of 54
  pairs and JAX admitted 29. Both revised paths select the same 29. Divide
  old ordinary Euclidean cutoffs by √dimension on the same coordinates.
  R is the default. Use `options(LinkOrgs.use_jax = TRUE)` for 64-bit JAX.
* **Network score.** Two positive links at distance 1/8 previously gave
  zero. With the default multiplier the candidate returns 3/16. Only
  admitted scores enter the minimum. D5 is an approved software rule.
  The publication does not specify the multiplier.

See [NEWS](../LinkOrgs/NEWS.md) for the migration details. A supplied
`MaxDist` or `MaxDist_network` takes precedence over the corresponding
implicit calibration default. If both controls are explicit, a non-NULL
calibration target takes priority.

## Proved for the approved candidate

The entry points are [`LinkOrgs`](../LinkOrgs/R/LinkOrgs_LinkOrgs.R),
[`pDistMatch_discrete`](../LinkOrgs/R/LinkOrgs_PFuzzyDiscreteInternal.R),
[`pDistMatch_euclidean`](../LinkOrgs/R/LinkOrgs_PFuzzyEuclideanInternal.R),
[`GetCalibratedDistThres`](../LinkOrgs/R/LinkOrgs_CalibrateDistThres.R)
and [`AssessMatchPerformance`](../LinkOrgs/R/LinkOrgs_AssessMatches.R).
Theorem names use the `LinkOrgsV` namespace. The [contracts](LinkOrgsV/Spec.lean)
come from the approved decisions, package documentation and publication
references in the supplied plan. [Corrected.lean](LinkOrgsV/Corrected.lean)
is regenerated from the reviewed source. Control flow and collections in
[PatchedModel](LinkOrgsV/PatchedModel.lean) and [StringModel](LinkOrgsV/StringModel.lean)
are **TRUSTED** hand translations. Each identifies its revision, source
lines and manifest.

| Target and key results | What Lean establishes | Capture |
| --- | --- | --- |
| [T1 · Embedding](LinkOrgsV/Embedding.lean) · `Corrected.colDists_eq_spec`, `Corrected.rDist_eq_spec`, `backends_agree`, `threshold_conversion` | On real vectors of common positive dimension d, both default formulas give √(ΣΔ²/d) at every candidate column. They agree on inclusive cutoffs, give zero for identical inputs and preserve ordinary Euclidean ordering at fixed d. Conversion of an old R cutoff is exact on the same vectors. | JAX trace and parsed R fallback |
| [T2 · Sample and target](LinkOrgsV/Threshold.lean) · `Patched.full_sample`, `Corrected.implied_quantile`, `Corrected.target`, `Patched.sample_target` | Every finite score of the sampled product enters with multiplicity. For positive sizes and A, p = min(1, A/√(nx ny)). With a full sample of distinct finite nonnegative scores and no extra floor hits, the direct count differs from min(nx ny, A√(nx ny)) by at most one. | Parsed R probability, cap and floor. **TRUSTED** enumeration, sampling and sort |
| [T2 · Ties](LinkOrgsV/Ties.lean) · `Patched.calibrated_hits`, `Patched.sample_hit`, `Patched.sample_tie_count` | For a nonempty sorted sample of M finite nonnegative distances, the inclusive type-7 decision on sample values equals comparison with the larger of 10⁻⁶ and the value at one-based rank ⌊(M−1)p⌋+1. All ties qualify. Under full sampling this describes the original row pairs, including repeats and absent scores. | [Quantile specification](LinkOrgsV/Calibration.lean) and transfer through a permutation of sample values |
| [T3 · Counts](LinkOrgsV/Counts.lean) · `Patched.validKeys_iff`, `Patched.counts_correct`, `Patched.counts_total`, `Patched.no_underflow`, `Patched.fbeta_eq` | Validated predictions and truth partition the unique-key product into TP, FP, FN and TN. The fifth count is the number of distinct predictions. Empty sets, singletons and duplicate records are allowed. Subtraction is nonnegative. The F-beta formulas agree for positive beta and TP. | Parsed R product and subtraction. **TRUSTED** key comparison and set operations |
| [T4 · Workers](LinkOrgsV/Workers.lean) · `Patched.workers_bounds`, `Patched.block_size`, `Patched.chunks_partition`, `Patched.parallel_eq_sequential` | For a positive request and nonempty input, limiting workers before the split yields nonempty blocks differing in size by at most one. Flattening gives every row in order. Pure workers give the sequential list, even when one row emits several matches. | **TRUSTED** block construction and ordered worker execution |
| [T5 · Matcher](LinkOrgsV/Matcher.lean) · `Patched.tabulate_postings`, `Patched.candidate_complete`, `Patched.matcher_exact`, `Patched.matcher_swap`, `Patched.indexed_exact` | At positive q and fixed rational cutoff, the screen retains every qualifying Jaccard pair. The result has exactly the specified distance and original indices, including boundary ties. Swapping the tables transposes the relation. Exhaustive acceptance is exact for any supplied ordered score. Swapping requires symmetry. | **TRUSTED** index, orientation and acceptance. [Independent Jaccard definition and properties](LinkOrgsV/Jaccard.lean) |
| [T6 · Network](LinkOrgsV/Network.lean) · `Patched.minDist_eq_spec`, `Patched.minDist_formula`, `Patched.emitted_iff`, `Patched.minDist_le_direct` | Take the minimum of any admitted direct distance and r times the least shared-community maximum of the two closest admitted legs, for r ≥ 0. Missing routes cannot create matches. Adding paths cannot worsen an available direct score. | Parsed R maximum, multiplier and minimum. **TRUSTED** grouping, ordering and joins |
| [T6 · Directory](LinkOrgsV/Directory.lean) · `Patched.directory_preserves`, `Patched.directory_order`, [`Patched.score_witness`](LinkOrgsV/Paths.lean) | Every distinct membership survives. The score is attained by an actual direct hit or two aliases in a shared community, and is at most the score of any such route. Reordering and repeating identical links preserve it. In embedding mode the key includes row identity. | **TRUSTED** valid directory rows and admitted per-key scores |
| [T7 · Normalization](LinkOrgsV/Normalize.lean) · `Patched.preprocess_idempotent`, `Patched.preprocess_no_repeated_spaces` | Default cleaning is idempotent and leaves no adjacent spaces. Case mapping is idempotent per character. ASCII space stays unchanged, counts as whitespace and is punctuation-free. Single leading and trailing spaces can remain. | **TRUSTED** transformation order and supplied character operations |
| [T7 · Join](LinkOrgsV/Join.lean) · `Patched.join_eq_filter`, `Patched.bind_eq_source`, `Patched.repeated_rows` | Exactly one output per qualifying pair of positions, retaining both source values and all repetitions on distinct positions. The corrected join uses row indices and needs no collision-free name hash. | **TRUSTED** row identities, lookup and full join |

**Combined T5–T7 result.** [`Patched.StringSearch.table_complete` and
`table_exact`](LinkOrgsV/StringLinkage.lean) start with both raw tables,
unprocessed directory links and the three fixed search thresholds. For
Jaccard, default preprocessing and a nonnegative rational weight, a row
pair is emitted exactly when at least one route qualifies. Its score is
the least value attained over the direct match and **all** eligible pairs
of original aliases with a shared identifier. The two original names are
restored, and no index pair occurs twice. These statements concern the
result relation. They leave display order, diagnostic tie-breaking,
column suffixes and R data types to runtime checks.

The [Jaccard lemmas](LinkOrgsV/Jaccard.lean) prove symmetry, range [0,1]
and zero distance exactly for equal sets of windows. At cutoffs ≤ 0.5 a hit
must share at least half the distinct query windows. Counting repeated
candidate windows can only overestimate that overlap. At cutoffs between
0.5 and 1, one shared window is necessary for two nonempty sets. Short
names bypass the screen, as do other metrics and cutoffs ≥ 1.

The sampling results assume draws without replacement modeled as prefixes
of permutations. At most 1,000 rows on each side gives a complete sample.
The sorted scores must be a permutation of the finite sampled scores.
The count bound concerns the direct search before union with network
matches. Neither subsampling larger tables nor removing nonfinite values
gives a population count guarantee.

## Proved for the historical models

The [historical generated code](LinkOrgsV/Generated.lean) includes original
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
| T3 · `count_no_overflow`, [`Historical.assess_agrees`](LinkOrgsV/Historical.lean) | A modeled nonnegative signed 32-bit product is defined exactly through 2,147,483,647. The 50,000 × 50,000 product exceeds the limit. Historical counting also needs a lossless key encoding and successful data-frame handling. Empty predictions additionally require duplicate-free truth. | **TRUSTED** integer limit |
| T4 · [`baseline_chunks`, `parallel_eq_sequential`, `excess_workers`](LinkOrgsV/Chunks.lean) | Given nearest-integer breaks with endpoints 0 and n, 1 ≤ k < n and all k workers executed, the split covers exactly the ordered input. Pure workers then preserve output order and multiplicity. For k > n, k nonempty chunks are impossible. The original large-input branch starts at n = 51. | **TRUSTED** break and interval model |
| T5 · `matcher_sound`, `Historical.discrete_sound` | Given any actual optional score supplied to the acceptance test, a returned value equals that score and meets the inclusive limit. For symmetric scores the indices and value correspond to the original table order. The original candidate generator is incomplete and asymmetric. | **TRUSTED** acceptance and index model |
| T6 · `path_eq_spec`, `Historical.absent_columns` | For a nonnegative multiplier and two available legs, the extracted maximum of the scaled scores equals the scaled maximum. Missing columns and grouping invalidate a global baseline claim. | Parsed R expression and **TRUSTED** missing-column model |

[Counterexamples](LinkOrgsV/Counterexamples.lean) include the two equal
bigram sets in “aba” and “bab”, asymmetric selection, the 100-window cap,
a lost half of the worker output, integer overflow, panel projection and
the exact historical calibration ranks given the observed sample sizes.
Further runtime failures and the direction of each comparison are in
[findings.tsv](evidence/findings.tsv). F23 was found while integrating
the new output schema and is recorded in the candidate test history.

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

The [candidate observations](evidence/binary64.tsv) record the public R
and JAX return values for 15 two-dimensional vector pairs, including the
former overflow inputs and fractional coordinates. All 15 pairs were
bit-identical across backends in this CPU run. Lean checks [30 individual
certificates](LinkOrgsV/Samples64.lean). By
[`Binary64.certificate_vs_exports`](LinkOrgsV/Binary64.lean), the absolute
error of each decoded output relative to either corrected real-valued
formula on the decoded coordinates is at most 10⁻¹².

The nominal historical decimal 0.0001 is modeled as 1/10,000. The
[historical traces](evidence/jax.json) and [corrected traces](evidence/jax-fixed.json)
retain the stored literals and operations. The observed historical ranking
differed between R and JAX. The ordering proofs use identical coordinates
and exact arithmetic. The certificates cover only the recorded words.
Floating-point reductions, overflow, casts and comparisons near thresholds
remain open for arbitrary inputs.

## Tests and deliberate errors

The [package runner](bridge/package.R) checks each installed namespace
and rejects skips, errors, failed assertions and warnings. The historical
suite passed 86 tests and 182 assertions with
`NOT_CRAN=true` despite the counterexamples. The reviewed package passed
124 tests and 386 assertions. Two existing Euclidean references now divide
by √dimension per D4. `R CMD build` and `R CMD check` rebuilt the vignette
and PDF manual in isolation, with no errors or warnings. The only check
note concerns two unchanged bundled data paths above the 100-byte portable
tar limit.

| Check | Result |
| --- | --- |
| [R-to-JAX export](bridge/c2l.py) | 40 traces per revision, eight shapes and five dtype and x64 combinations. One symbolic formula per revision. The [double-precision comparison](bridge/difftest.py) had worst relative error 1.11 × 10⁻¹⁶ historically and zero on the candidate cases. Lean rejected five mutations per revision. Numerical comparisons caught five more historically and three more on the candidate. |
| [Parsed R arithmetic](bridge/extract.R) | Unknown operators and missing or duplicate assignments are rejected. Changing a subtraction to addition in the log probability and a maximum to a minimum in the network score was detected on both revisions. |
| [Type-7 quantiles](bridge/quantiles.R) | 578 sorted samples and inclusive counts matched the rational Lean evaluator. Additionally 30 installed-package calibration thresholds matched the reference per revision. |
| [Historical comparisons](bridge/differential.R) | 2,975 checks. A strict cutoff changed 20 answers, a missing orientation correction changed 1,386 and a window shift changed 10. |
| [Candidate comparisons](bridge/extended.R) | 9,505 checks comprising 5,796 matcher cases, 1,440 ungrouped and 1,440 grouped directory cases, 306 cleaning cases, 210 count cases, 140 worker splits, 123 joins and 50 sample enumerations. All [12 deliberate errors](bridge/patched_mutations.py) changed at least one result. Keeping one community per alias changed 266. |
| [End-to-end string tables](bridge/table.R) | [96 pairs of raw tables](evidence/table-cases.tsv) in both orders. Lean received names, directory rows, character mappings and parameters. All 4,032 decisions and both names on 1,920 returned rows matched R. Maximum absolute score difference was 2.22 × 10⁻¹⁶. |
| [Independent exhaustive matcher](bridge/exhaustive.R) | 712,250 decisions and 313,614 reported distances agreed with independent window-set calculations for Jaccard and exhaustive `stringdist` calls for OSA, Levenshtein, Jaro-Winkler and Hamming. |
| [Network enumeration](bridge/network.R) | 48 offline directories and settings, 1,440 row pairs. There were 248 pairs with both kinds of evidence, 135 direct only, 564 network only and 493 with neither. |
| [Bundled directory](bridge/directory.R) | [563,306 distinct links](evidence/directory.tsv) across 561,865 normalized aliases. Of these aliases, 1,388 had multiple memberships. A spelling with seven communities retained all seven paths and yielded a single combined row. The historical census used the old cleaning order. |

Tests include lengths 0–3, 100–103 and 126, repeated windows, missing
names, non-Latin text, both orientations, threshold ties, and 50, 51 and
52 rows. For very short names, `stringdist` 0.9.17 can give NaN for
two empty sets when batched. The revised implementation handles this
case explicitly. Finite rational proofs of string scores do not describe
IEEE infinities. Loose cutoffs, including `Inf`, are exercised separately.

**Cost.** On the [sparse benchmark](REVIEW.md) with 100 × 5,000 names,
Jaccard at 0.44 took 0.011 seconds in the candidate and 0.170 historically.
Edit distance at two took 0.565 and 0.157 seconds, respectively. At infinity,
Jaccard produced 500,000 rows in 1.657 seconds compared with 5,535 in
0.169 seconds. Timings are local medians of three single-worker runs.
Complete searches can require quadratic time, memory and output size.

## Trust and scope

[Audit.lean](Audit.lean) inspected all declarations in 33 project modules,
including private declarations. The count of 314 theorems includes
supporting lemmas and 40 recorded outputs. Unsafe declarations are
rejected. The only allowed axioms are `propext`, `Classical.choice` and
`Quot.sound`. The script requires named results, all observations and a
kernel replay line for every project module. The separate `leanchecker`
pass validates proofs. The [upstream self-test](evidence/skill-selftest.txt)
detected all 22 planted exporter errors and showed why replay matters by
rejecting an unchecked proof that passed the axiom check alone.

Three bridges remain trusted, in order of increasing manual translation.

1. [JAX capture](bridge/export.R) traces the actual R-defined JIT function
   via reticulate. It exposes the candidate matrix as an argument, reads
   a broadcast singleton at index zero and recovers the symbolic mean
   divisor only after checking the reduced axis length. The exporter,
   graph interpretation and removal of numerical casts are trusted.
2. [R extraction](bridge/extract.R) compares the parsed body with the
   installed function. It recursively translates restricted arithmetic
   and recognizes specific vector primitives by exact syntax. Their
   scalar interpretations and the type-7 convention are trusted.
3. The manually translated branches, data structures and calls to external
   libraries are **TRUSTED**. Hashes establish the source revision. The
   tests exercise the correspondence between the model and R on many
   inputs. No theorem establishes that correspondence for every execution.

The Lean kernel, recorded bit patterns, libraries, compilers and hardware
remain trusted. The model assumes valid row positions and aligned vectors,
lossless comparison of key fields, appropriate Unicode case mapping and
character classes, and correct collection operations. Assessment uses
distinct keys even when linkage preserves rows. The counting proofs use
natural numbers. The connection to R assumes correct binary64 arithmetic with
nonnegative integer counts and products at most 2⁵³. Larger counts can lose
precision. Distances and the nonnegative network multiplier are assumed
finite for the real-valued claims. Combining different score scales calls
for appropriate thresholds and weight selection.

Model training, weights, accuracy, clustering, published empirical results,
transfer, deployment, the zoomerjoin branch and the optional paper-only T8
are outside scope. ML checks use precomputed embeddings and offline
fixtures. No weights were downloaded. Publication line references and
source prefixes in [CLAIM.md](CLAIM.md) come from the supplied plan.
These software results do not establish any change in published estimates.

**Checks outside this run.** The full trained ML pipeline needs external
weights. GPU and other hardware configurations were outside the CPU
replay. The historical package received its full test suite and the
counterexample runs. The source tarball check targeted the reviewed
candidate. All planned checks for the stated T1–T7 scope ran.

## Reproduce

From `verification/` in the proof worktree, run

```sh
./verify.sh
```

The command requires both pinned Git objects. It compares the working
package, root README and manual with `HEAD`.
It then builds the Lean library, runs both audits,
reconstructs both source archives, verifies the hashes, installs each
package into a temporary R library, runs the tests and regenerates the
model and observation files for comparison. A mismatch stops the run.
Temporary files stay under ignored directories or the system temporary
directory. The runner leaves tracked sources unchanged. If the package
at `HEAD` differs from `ef232a6`, the runner separately installs and tests
the current package in R. The proofs and archived hashes still refer to
the two pinned revisions. They do not cover the later outer joins.

For the complete replay used here, including the separately supplied
skill and the package source check, run

```sh
./verify.sh --skill --check
```

The [clean replay record](evidence/replay.txt) includes both audits,
the package suites and the optional checks. The switches work independently. `--skill` needs the original
`computation2lean.skill` at `.local/computation2lean.skill` or the path
in `C2L_SKILL`. Its SHA-256 is checked and skips fail. The privately
supplied archive is excluded from Git. `--check` runs `R CMD build` and
`R CMD check` on the candidate copy. It accepts a clean check or the one
known portability note with exactly the two unchanged paths.

### Fresh environment

Use a full clone with the two source commits, a UTF-8 locale, elan,
R, Python 3.13, Git, bash, tar, unzip and shasum. The recorded
[versions](evidence/versions.txt) include Lean and Mathlib 4.37.1,
R 4.6.0, JAX 0.11.2 and CPU execution. Install the package's
[dependencies](../LinkOrgs/DESCRIPTION) and testthat, stringi, jsonlite,
digest and R.utils. Allow memory for the bundled directory. The source
package check also needs the suggested R packages, vignette tools and
a working LaTeX installation.

```sh
uv venv --python 3.13 .venv
uv pip install --python .venv/bin/python -r bridge/requirements.txt
lake exe cache get
./verify.sh
```

A local Mathlib cache at the pinned revision can be reused. Otherwise
Lake needs the dependency repositories. For an existing Python environment
set `PYTHON` to its interpreter. The script uses the same executable
for reticulate. The clean replay used a detached checkout, a fresh Python
environment and cached pinned dependencies, with no prebuilt project
objects.

To repeat a timing experiment with `R_LIBS` pointing to a private installation
of the selected package, run `Rscript --vanilla bridge/benchmark.R .local/timing.tsv`.
Timing is separate from the correctness checks.
