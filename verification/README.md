# LinkOrgs verification

[Read the report](REPORT.md) for the results, assumptions and examples.
[Find a regression test](FINDINGS.md) for any of F1–F24. The
[approved claims](CLAIM.md) and [package review](REVIEW.md) record the
two decisions that governed this work.

The proofs cover the reviewed LinkOrgs 0.02 models. Commit `ef232a6`
identifies the reviewed package and `9dab49e` the complete `verification/lean`
work before integration. When the package at `HEAD` differs, the runner
also runs its R tests separately. These cover the later outer joins.

## Reproduce the checks

Run the following from `verification/` with the
[recorded environment](REPORT.md#fresh-environment) and both source
commits available in Git.

```sh
./verify.sh
```

The full replay includes the private `computation2lean` self-test and
an isolated build and check of the reviewed 0.02 package.

```sh
./verify.sh --skill --check
```

See the [clean run](evidence/replay.txt) for the output. The checked
models concern deterministic computations. The correspondence to R and
the numerical runtime is tested. The results make no claim about match
quality or published empirical estimates.

## Inspect the proofs

* [String matching through the final join](LinkOrgsV/StringLinkage.lean)
  gives the row-level statement for Jaccard and network matches.
* [Calibration](LinkOrgsV/Threshold.lean), [ties](LinkOrgsV/Ties.lean)
  and [the two examples](LinkOrgsV/CaseCounts.lean) explain the attained
  counts and the limits of the geometric target.
* [Embedding](LinkOrgsV/Embedding.lean), [assessment](LinkOrgsV/Counts.lean)
  and [worker splits](LinkOrgsV/Workers.lean) connect the other revised
  calculations to the [specification](LinkOrgsV/Spec.lean).
* [Historical counterexamples](LinkOrgsV/Counterexamples.lean) and
  [runtime observations](evidence/findings.tsv) remain reproducible
  from the pinned baseline.
