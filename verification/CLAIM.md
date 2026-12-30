# Approved verification claims for LinkOrgs

**Approved on December 29, 2026.** The author approved D1–D5 as drafted
before proof work began. The author separately approved the package
changes on December 29, 2026 at `ef232a639cc1755827dbf9b1daf633a618b0637b`
for a local merge only into `verification/lean`
(merge `48d03f696fa9f945ee74c5c83ec23a576f36fb9d`). The baseline is
`cjerzak/LinkOrgs-software@7e33acddbc1ed84f1bcfd7bb54f1592f5a2dca17`.
Every result must identify its revision, source fingerprint, specification,
capture route, valid inputs and assumptions. A failing baseline example stays
in the record even when a later revision passes.

## Approved decisions

| ID | Approved behavior | Consequence |
| --- | --- | --- |
| D1 | Return every pair with a defined distance at or below the threshold. | For Jaccard with positive q and threshold below 1, index all windows of length q, using the same q as the distance. Compare short names directly. Use exhaustive candidates for other metrics and thresholds ≥ 1. Measure the cost before changing the filter. |
| D2 | Retain the geometric target for `AveMatchNumberPerAlias = A`. | The approximate total is A√(nx ny), capped at nx ny. With 100 × 900 and A = 2 this targets 600 in total, or 6 per x row and 2/3 per y row on average. Calibration must include the whole sample cross product before excluding nonfinite distances. |
| D3 | Preserve every qualifying pair of input rows, as in an inner join. | Two rows on one side and three on the other with the same matching name give six rows. Keep both original keys and disambiguate overlapping columns. Several matching paths for the same row pair give one result. |
| D4 | Use √(Σᵢ(xᵢ − yᵢ)² / d) for the default embedding distance on both paths, with d > 0. | Remove smoothing and input rounding. Identical vectors have distance zero. Existing thresholds in unscaled Euclidean units require division by √d. Custom metrics keep their own units. |
| D5 | Retain every distinct processed alias–community link. | For each side and community take the minimum admitted link distance. For a shared community score the larger of these two minima times `RelThresNetwork` (default 1.5). Take the minimum among those scores and any admitted direct score. Omit pairs with no evidence. |

The network rule is an approved software contract. The published paper does
not specify the multiplier. Thresholds apply to the direct and directory
searches separately, before combination. The default factor is nonnegative.

## What would be established

An agreement result concerns a particular mathematical model of a function
at a particular revision. It states that on its specified domain the model
agrees with an independently stated specification, so the named properties
of the specification transfer to that model. Tests check the translation
against the running package. They cannot establish a universal claim about R.

| Target | Scope and conditions | Source at baseline, relative to LinkOrgs/R/LinkOrgs_ | Capture |
| --- | --- | --- | --- |
| T1 | For finite real vectors of common positive dimension, identify the original JAX kernel √(0.0001 + ΣΔ²/d), bound its difference from D4 by 0.01 and compare ordering at fixed dimension. If one vector moves by at most 10⁻ᵏ/2 per coordinate, bound the change in ordinary Euclidean distance by √d·10⁻ᵏ/2. Check both corrected default paths against D4. | PFuzzyEuclideanInternal.R 106–149, appendix_final.tex 437 | Trace the R-defined JAX function via reticulate. Identify the R fallback separately. |
| T2 | For positive A, nx and ny, derive p = A/√(nx ny). For M > 0 distinct finite nonnegative distances and 0 ≤ p < 1, the inclusive type-7 quantile admits ⌊(M−1)p⌋+1 observations in exact arithmetic. At p ≥ 1 the capped quantile admits all. State separately the effect of filtering. | CalibrateDistThres.R 54–99, D2 | Extract arithmetic from the parsed R source. |
| T3 | For predictions and truth contained in the Cartesian product of the two sets of unique keys, deduplicate key pairs, identify all four confusion counts with set cardinalities and show they partition that product. Relate the two F-beta formulas with positive precision, recall and beta. Show the baseline signed integer limit and 50,000² overflow witness. | AssessMatches.R 51–90, final.tex 527 and 533 | Extract arithmetic. Translate set operations by hand. |
| T4 | Chunks cover each row exactly once, in order. For the original split require n > 50, 1 ≤ k ≤ n−1, and that all k chunks actually run. Test excess workers and a check-time cap. For the correction, split after limiting workers. | PFuzzyDiscreteInternal.R 115–158 and 182 | Hand translation. |
| T5 | Return exactly the qualifying indexed pairs with correct distances. Swapping sides transposes the relation for a symmetric metric with a fixed threshold. Jaccard on sets of all length-q windows is symmetric, lies in [0,1], and is zero exactly for equal sets, including two empty sets. | PFuzzyDiscreteInternal.R 70–196, BuildHelpers.R 190–205, appendix_final.tex 541, D1 | Hand translation and comparison with stringdist. |
| T6 | The combination equals D5, emits only pairs with evidence, and cannot increase an admitted direct distance. Missing evidence is absent from the minimum. | LinkOrgs.R 625–632, 661–674 and 720–741, D5 | Extract arithmetic and translate grouping and joins by hand. |
| T7 | With default preprocessing, lowercasing, punctuation removal and then whitespace normalization are idempotent and leave no repeated spaces. Output indexed row pairs are precisely the matched subset of the input product, including multiplicity. | LinkOrgs.R 524–572 and 680–779, README, D3 | Hand translation. |

For T2 the count applies to the raw quantile. The baseline floors the
threshold at 10⁻⁶. The count for the final threshold needs the floor to
admit no extra distances. Ties can increase the count. Both inputs of at
most 1,000 rows give a full sample. Larger inputs use a random subsample,
with no population count guarantee. The target is for direct matching,
before union with network candidates. T3 counts unique names even though
T7 preserves rows. Baseline agreement additionally requires lossless key
encoding and valid data-frame shapes. T5 treats missing distances as
ineligible. T7 assumes stable character classes, idempotent case folding
that preserves those classes and collision-free identifiers where used.

## Trust and exclusions

The R-to-JAX trace, the exporter, and the R parser and extractor are
trusted bridges. Every hand translation is **TRUSTED** and must be bound
to a source hash and exercised on matching inputs. Lean checks exact
arithmetic. A certificate for an observed binary16 output covers only that
observation. It cannot exclude overflow, changes of ranking, or threshold
crossings in production. Runtime libraries, the Lean kernel, compilers and
hardware remain trusted.

This work excludes model accuracy and training, clustering, empirical
results, transfer, deployment, the zoomerjoin branch and Unicode library
correctness. T8 and edits to the published manuscript are outside this
repository task. Paper line references above come from the supplied plan.
The paper identifiers supplied there are SHA-256 prefixes
`41323e4a399674c1` and `18bf12838f1b443f` for the main text and appendix.

The original counterexamples and the standalone fixes commit are retained.
On December 30, 2026 the author separately approved merging the completed
verification work into the default branch (`master`) and pushing it to GitHub.
