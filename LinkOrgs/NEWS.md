# LinkOrgs (development version)

* `LinkOrgs()` now accepts `join = "left"`, `"right"` or `"full"` to retain
  unmatched rows. They follow the matches in input order, with `NA` for
  the absent side, scores and match diagnostics. The default is `"inner"`.

# LinkOrgs 0.02

* F1. Each matching pair of input rows now appears once. Repeated names on
  either side keep their associated observations as in an inner join.
* F13. Ambiguous processed aliases now retain every distinct community.
  The closest available route determines the score.
* F12. Apply the check-time worker limit before partitioning the input so
  that every row is processed exactly once.
* F15. Treat worker counts as upper bounds and divide rows into balanced
  nonempty blocks. Small tables can be matched on large machines.
* F11. Index every full character window, including those after position 100.
* F8. Removing the one-sided 5% cutoff makes candidate selection symmetric.
* F3. Calibrate on every finite pair in the sampled cross product. The
  old candidate filter systematically lowered the estimated threshold.
* F2. The discrete matcher now returns all pairs within the inclusive
  threshold. Jaccard uses the requested q-grams. Short names, edit
  distances, and thresholds at or above one are compared directly.
  Two empty q-gram sets have distance zero. Missing names do not match.
  A loose threshold can produce a large cross product.
* F4. Document the geometric calibration target for unequal table sizes.
  The formula is unchanged.
* F18. An explicit `MaxDist` or `MaxDist_network` disables the matching
  calibration default. If both controls are explicitly supplied, a non-NULL
  calibration target still wins.
* F9. Embeddings retain their original coordinates when the two inputs
  have different decimal precision.
* F5. Both embedding paths now use root mean squared coordinate distance,
  without smoothing. Divide existing ordinary Euclidean cutoffs by
  `sqrt(dimension)`. R is the default even after loading an ML model.
  Use `options(LinkOrgs.use_jax = TRUE)` for JAX with 64-bit support.
  Custom metrics retain their units and argument order.
* F14. Promote table counts before multiplication. Large cross products
  no longer overflow 32-bit integers in core selection or assessment.
* F16. Deduplicate truth and predictions independently, including empty
  tables and singletons. Count the two keys as separate fields so names
  containing delimiters remain distinct.
* F17. Assessment rejects keys outside the input universe, with an error
  identifying the predictions or the reference table.
* F10. Collapse whitespace after removing punctuation, using the same
  normalization for both inputs and the directory.
* F19. Both fuzzy matching wrappers retain original column names for
  one-column inputs, including zero-row results.
* F7. When both inputs use the same matching column, the right-hand name
  appears with a `.y` suffix. The original left-hand column keeps its name.
* F6. Preserve source columns and types, including dotted names. Disambiguate
  overlapping non-key columns and collisions with score names using suffixes.
* F21. Score each real network path before combining the results. Equal,
  positive directory distances no longer become a perfect match. Retain
  both the direct and best weighted network scores for the row pair.
* F20. Precomputed embeddings now work with either network algorithm.
  With a string metric the supplied embeddings are used for direct matching
  and directory names for network links. With `DistanceMeasure = "ml"`
  ensure the supplied coordinates use the directory model's embedding space.
* F22. Pass the query and candidate matrices to user-supplied distances in
  the same order for threshold calibration and matching.
* F23. Assessment recognizes matching columns with join suffixes when
  either original name is absent, including output from both fuzzy wrappers.
* F24. Restore the caller's download timeout and progress settings on exit,
  including when matching fails.
