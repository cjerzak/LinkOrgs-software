# Review of the LinkOrgs 0.02 candidate

The fixes live on `fix/verification-findings` at
`ef232a639cc1755827dbf9b1daf633a618b0637b`. The comparison point is
`7e33acddbc1ed84f1bcfd7bb54f1592f5a2dca17`. The author approved this
candidate on December 29, 2026 for a local merge into `verification/lean`
for proofs and replay. Merge `48d03f6` contains exactly the reviewed
package sources. The author separately approved merging the complete
verification work into `master` and pushing it to GitHub on December 30,
2026.

The [claim](CLAIM.md) records the five decisions. The [findings index](FINDINGS.md)
links each change to its regression and the [final report](REPORT.md)
sets out the proofs and remaining assumptions. The fixes branch has a
[release history](../LinkOrgs/NEWS.md) and updated examples in the
[README](../README.md). The [test record](evidence/regressions.tsv) identifies each
change, its initial failing probe and the complete suite after the change.
For F4 the failing probe concerns the missing explanation in the help page.
The F2 optimization followed a separate timing experiment.

## Changes that affect results

| Area | Behavior and migration |
| --- | --- |
| D1, F2–F3, F8, F11, F12, F15, F18 | Explicit cutoffs are inclusive and override implicit calibration. An explicitly supplied non-NULL calibration target takes priority. Every qualifying pair is eligible in both table orders. Short names are compared directly. Two empty sets of windows have distance zero. Exclude missing names. Limit workers before partitioning. |
| D2, F4 | The target is still A√(nx ny). Calibration uses all finite distances from the sampled cross product. Ties can put the result above the target. |
| D3, F1, F6–F7, F19 | Retain original rows and types by position. Preserve both matching names, using `org` and `org.y` with a shared key. Suffix other overlapping fields. Standardize empty and one-column output. |
| D4, F5, F9 | Use unsmoothed root mean squared coordinate differences. Divide ordinary Euclidean cutoffs by √dimension. Default to R regardless of session history. Opt in to 64-bit JAX via `options(LinkOrgs.use_jax = TRUE)`. Two existing test references changed to the approved units. |
| D5, F10, F13, F20 | Normalize whitespace last. Keep every community and take the lowest admitted score. Supplied embeddings feed direct matching. Directory links use the requested string metric unless `DistanceMeasure = "ml"`, which requires compatible cached or downloadable directory vectors. Tests use offline fixtures. |
| F14, F16–F17 | Promote products to double and count unique key pairs without concatenating labels. Out-of-universe truth or predictions now raise an error. Integer counts are exact through 2⁵³. |

## Findings during verification

* **F21.** Two positive directory distances of 1/8 previously scored zero.
  The candidate returns 0.1875 as D5 specifies. It retains direct and weighted
  network scores separately and takes the minimum over genuine paths.
* **F22.** The custom distance wrapper reversed its arguments in calibration.
  A directional metric now admits six of nine pairs instead of all nine.
* **F23.** Integration tests of the new join uncovered an assessment error
  for suffixed fields. Assessment can now read the standard join suffixes.
  Explicitly rename keys in ambiguous schemas with literal competing suffixes.
* **F24.** A call left the session timeout at 1,200 seconds and could create
  a quiet setting. Both options are restored, including on errors.
* Batched `stringdist` 0.9.17 can report NaN for two empty window sets.
  The explicit short-name case handles this. Delimiters in names no longer
  cause different key pairs to collapse during assessment.

## Evidence available before review

| Check | Pinned source | Local candidate |
| --- | ---: | ---: |
| Full suite with `NOT_CRAN=true` | 86 tests, 182 assertions | 124 tests, 386 assertions |
| 400 × 400, A = 2, target 800 | 344 | 840 = 773 below + 67 tied |
| 100 × 900, A = 2, target 600 | 245 | 606 = 590 below + 16 tied |
| 54 embedding pairs at cutoff 1.4, R / JAX | 0 / 29 | 29 / 29 |
| 100 × 5,000 sparse Jaccard at 0.44 | 0.170 s | 0.011 s |
| Same inputs, edit distance at 2 | 0.157 s | 0.565 s |
| Same inputs, Jaccard at infinity | 5,535 pairs, 0.169 s | 500,000 pairs, 1.657 s |

Both suites had zero failures, warnings, errors or skips. In both calibration
examples the candidate returned exactly the [exhaustive rows and scores](evidence/calibration.tsv).
See the [historical observations](evidence/findings.tsv), [baseline](evidence/baseline-bench.tsv),
[first complete matcher](evidence/first-complete-bench.tsv) and
[optimized timings](evidence/fixes-bench.tsv). Timings are medians of three
single-worker runs on this machine. A loose cutoff or a non-Jaccard metric
can require the whole product. Large outputs can exhaust memory.
At thresholds up to 0.5 a Jaccard match requires at least half the query's
distinct windows in common. Repeated candidate windows only increase the
screening count. The final metric decides which rows are retained.

These tests concern the package computations. The transformer weights,
clustering and published empirical analyses were outside this review.

`R CMD build` and `R CMD check` completed with no errors or warnings. One
portability note identifies two pre-existing bundled directory paths longer
than the 100-byte portable tar limit. Both paths and data files are unchanged.
The check rebuilt the vignette and PDF manual in a temporary directory.
