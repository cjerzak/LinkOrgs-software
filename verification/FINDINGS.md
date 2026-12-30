# From each finding to its test and proof

These tests exercise the [reviewed 0.02 package](REVIEW.md) at `ef232a6`.
The [test history](evidence/regressions.tsv) records the initial failing
probe and subsequent full suite for each change. The [historical
observations](evidence/findings.tsv) give the original inputs or outcomes.
F23 arose during integration of the revised joins.

The last column identifies the part checked in Lean. **Runtime** marks
behavior tested in R. The [report](REPORT.md) gives the assumptions needed
to interpret each result and explains the distinction between models and
the running package.

| Finding | Regression test | Scope of evidence |
| --- | --- | --- |
| F1 · Lost observations with repeated names | [Panel](../LinkOrgs/tests/testthat/test-row-identity.R#L1) | [Repeated rows](LinkOrgsV/Join.lean) and [complete output by position](LinkOrgsV/StringLinkage.lean), including two by three copies of one name. |
| F2 · Incomplete candidate filter | [Cutoffs, short names and repeated windows](../LinkOrgs/tests/testthat/test-matcher-complete.R#L1) | [Candidate completeness, inclusive match and exact score](LinkOrgsV/Matcher.lean). The [half-overlap bound](LinkOrgsV/Jaccard.lean) justifies the optimization. **Runtime** checks external metrics and infinite cutoffs. |
| F3 · Filtered calibration sample | [Full sample and missing names](../LinkOrgs/tests/testthat/test-calibration-sample.R#L1) | [Sample product and target](LinkOrgsV/Threshold.lean), [row-level inclusion and ties](LinkOrgsV/Ties.lean). **Runtime** checks both [full examples](evidence/calibration.tsv) against exhaustive enumeration. |
| F4 · Unequal input sizes | [Geometric target and help text](../LinkOrgs/tests/testthat/test-calibration-sample.R#L23) | [Capped geometric target](LinkOrgsV/Threshold.lean) and [unequal-size example](LinkOrgsV/Counterexamples.lean). The correction explains the existing formula. |
| F5 · Session-dependent embedding units | [Default distance and ambient JAX variables](../LinkOrgs/tests/testthat/test-embedding-units.R#L10) | [Both default formulas and cutoff conversion](LinkOrgsV/Embedding.lean). **Runtime** checks backend selection and restoration. [Recorded outputs](LinkOrgsV/Samples64.lean) have separate pointwise error bounds. |
| F6 · Dotted and conflicting columns | [Types, suffixes and diagnostic collisions](../LinkOrgs/tests/testthat/test-row-identity.R#L22) | [Source values by position](LinkOrgsV/Join.lean). **Runtime** checks column rendering and types. |
| F7 · Missing right key | [Same-name keys](../LinkOrgs/tests/testthat/test-row-identity.R#L10) | [Both original names](LinkOrgsV/StringLinkage.lean). **Runtime** checks the right key's `.y` suffix. |
| F8 · Asymmetric filter | [Input order](../LinkOrgs/tests/testthat/test-candidate-order.R#L1) | [Symmetry and restored indices](LinkOrgsV/Matcher.lean) at a fixed threshold. [Full-table comparisons](bridge/table.R) reverse the two inputs. |
| F9 · Loss of coordinate precision | [Mixed precision](../LinkOrgs/tests/testthat/test-embedding-units.R#L1) | [Perturbation bound](LinkOrgsV/Transfer.lean) under a per-coordinate hypothesis. **Runtime** checks that input precision is retained. |
| F10 · Punctuation and whitespace | [Repeated spaces and optional steps](../LinkOrgs/tests/testthat/test-clean-names.R#L1) | [Default cleaning](LinkOrgsV/Normalize.lean) is idempotent and leaves no repeated spaces under the stated character assumptions. |
| F11 · Truncated windows | [Final window](../LinkOrgs/tests/testthat/test-gram-index.R#L1) | [Every window and posting](LinkOrgsV/Matcher.lean) in the model. [Historical 100-position limit](LinkOrgsV/Counterexamples.lean). |
| F12 · Core cap lost rows | [Check-time cap](../LinkOrgs/tests/testthat/test-work-split.R#L1) | [Ordered partition and equal worker output](LinkOrgsV/Workers.lean) for pure deterministic workers. |
| F13 · Lost communities | [Directory order](../LinkOrgs/tests/testthat/test-community-links.R#L22) | [Membership preservation](LinkOrgsV/Directory.lean) and [attainment by actual aliases](LinkOrgsV/Paths.lean). **Runtime** also checks the [bundled directory](evidence/directory.tsv). |
| F14 · Integer overflow | [50,000 × 50,000](../LinkOrgs/tests/testthat/test-count-boundaries.R#L1) | [Historical limit](LinkOrgsV/Transfer.lean) and [corrected natural-number product](LinkOrgsV/Counts.lean). **Runtime** checks double arithmetic and automatic worker selection. |
| F15 · Excess workers | [Small tables](../LinkOrgs/tests/testthat/test-work-split.R#L10) | [Positive balanced blocks](LinkOrgsV/Workers.lean) even if the requested worker count exceeds the row count. |
| F16 · Empty and singleton assessment | [Deduplication, delimiters and missing keys](../LinkOrgs/tests/testthat/test-count-boundaries.R#L16) | [Unique-key set counts](LinkOrgsV/Counts.lean). **Runtime** checks representation of missing values and collision-prone labels. |
| F17 · Negative true negatives | [Out-of-universe inputs](../LinkOrgs/tests/testthat/test-count-boundaries.R#L41) | [Membership guard and nonnegative subtraction](LinkOrgsV/Counts.lean). **Runtime** checks the validation errors. |
| F18 · Implicit calibration overrode a cutoff | [Direct](../LinkOrgs/tests/testthat/test-threshold-priority.R#L1) and [network](../LinkOrgs/tests/testthat/test-community-links.R#L33) | **Runtime** checks argument precedence. Theorems take the resulting cutoffs as parameters. |
| F19 · One-column input names | [Both wrappers](../LinkOrgs/tests/testthat/test-wrapper-columns.R#L1) | **Runtime** checks names and empty data-frame shapes. [Source binding](LinkOrgsV/Join.lean) concerns the values. |
| F20 · Supplied embeddings and network search | [Both algorithms and alignment](../LinkOrgs/tests/testthat/test-community-links.R#L75) | **Runtime** checks cache handling, vector dimensions and alignment. The [directory model](LinkOrgsV/Directory.lean) assumes correct row identities and distances. |
| F21 · Spurious zero on equal positive legs | [Positive distances and competing paths](../LinkOrgs/tests/testthat/test-community-links.R#L46) | [Real score, absent evidence and minimum](LinkOrgsV/Network.lean). The two legs of 1/8 give 3/16 under the default weight. |
| F22 · Reversed custom metric | [Directional metric](../LinkOrgs/tests/testthat/test-embedding-units.R#L30) | **Runtime** checks call order and six expected matches. User-supplied metric semantics remain external. |
| F23 · Suffixed names in assessment | [Overlapping schemas](../LinkOrgs/tests/testthat/test-row-identity.R#L47) | **Runtime** checks recognition of standard join suffixes. Explicit key names remain necessary for ambiguous suffix collisions. |
| F24 · Session options leaked | [Success and error exits](../LinkOrgs/tests/testthat/test-session-options.R#L1) | **Runtime** checks restoration of timeout and progress settings. |

The initial F2 performance run and the later safe overlap optimization
have separate [timing records](REVIEW.md). The [release notes](../LinkOrgs/NEWS.md)
describe the user-facing changes and migration steps.
