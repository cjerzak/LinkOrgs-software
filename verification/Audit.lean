module

import Lean
import all LinkOrgsV
import all LinkOrgsV.Binary16
import all LinkOrgsV.Binary64
import all LinkOrgsV.Calibration
import all LinkOrgsV.CaseCounts
import all LinkOrgsV.Chunks
import all LinkOrgsV.Corrected
import all LinkOrgsV.Counterexamples
import all LinkOrgsV.Counts
import all LinkOrgsV.Directory
import all LinkOrgsV.Embedding
import all LinkOrgsV.Equiv
import all LinkOrgsV.Generated
import all LinkOrgsV.Historical
import all LinkOrgsV.Jaccard
import all LinkOrgsV.Join
import all LinkOrgsV.Matcher
import all LinkOrgsV.Model
import all LinkOrgsV.Network
import all LinkOrgsV.NetworkSpec
import all LinkOrgsV.Normalize
import all LinkOrgsV.PatchedModel
import all LinkOrgsV.Paths
import all LinkOrgsV.Samples
import all LinkOrgsV.Samples64
import all LinkOrgsV.Spec
import all LinkOrgsV.StringLinkage
import all LinkOrgsV.StringModel
import all LinkOrgsV.Theorems
import all LinkOrgsV.Threshold
import all LinkOrgsV.Ties
import all LinkOrgsV.Transfer
import all LinkOrgsV.Workers

/- Every declaration in the imported project, including private declarations,
must use only the standard axioms. Require the headline results separately. -/
open Lean LinkOrgsV

set_option maxHeartbeats 4000000 in
run_cmd do
  let env ← getEnv
  let allowed := [``propext, ``Classical.choice, ``Quot.sound]
  let mut seen : NameSet := {}
  let mut modules : Nat := 0
  let mut statements : Nat := 0
  let mut samples : Nat := 0
  let mut doubles : Nat := 0
  for name in env.header.moduleNames, data in env.header.moduleData do
    unless (`LinkOrgsV).isPrefixOf name do continue
    modules := modules + 1
    for c in data.constants do
      if c.isUnsafe then throwError "Unsafe declaration {c.name}"
      for ax in ← collectAxioms c.name do
        unless allowed.contains ax do throwError "Disallowed axiom {ax} in {c.name}"
      if c.isTheorem && !c.name.isInternal then
        seen := seen.insert c.name
        statements := statements + 1
        if name == `LinkOrgsV.Samples && c.name.toString.startsWith "LinkOrgsV.Binary16.observed_" then
          samples := samples + 1
        if name == `LinkOrgsV.Samples64 && c.name.toString.startsWith "LinkOrgsV.Binary64.observed_" then
          doubles := doubles + 1
  for t in [``colDists_eq_spec, ``exported_smoothing_bound, ``exported_same_order,
      ``exported_rounding_bound, ``implied_quantile, ``accepted_count, ``accepted_with_ties,
      ``accepted_lower_bound, ``accepted_at_one, ``filtered_target, ``type7_rat_agrees,
      ``Counterexamples.filtered_rank_balanced, ``Counterexamples.filtered_rank_unequal,
      ``counts_correct, ``counts_total, ``Spec.fbeta_eq, ``count_no_overflow,
      ``chunks_partition, ``baseline_chunks, ``parallel_eq_sequential, ``excess_workers,
      ``matcher_sound, ``path_eq_spec, ``Counterexamples.filter_incomplete_q2,
      ``Counterexamples.product_overflows, ``Binary16.certificate_sound,
      ``Binary16.certificate_vs_export, ``Historical.assess_agrees,
      ``Historical.discrete_sound, ``Historical.absent_columns,
      ``Corrected.colDists_eq_spec, ``Corrected.rDist_eq_spec, ``Corrected.same_order,
      ``threshold_conversion, ``backends_agree,
      ``Patched.full_sample, ``Patched.number_sampled, ``Patched.calibrated_hits,
      ``Patched.accepted_count, ``Patched.full_target, ``Patched.sample_target,
      ``Patched.validKeys_iff, ``Patched.counts_correct, ``Patched.counts_total,
      ``Patched.no_underflow, ``Patched.fbeta_eq, ``Patched.workers_bounds,
      ``Patched.nonempty_blocks, ``Patched.chunks_partition, ``Patched.parallel_eq_sequential,
      ``Spec.jaccard_symmetric, ``Spec.jaccard_range, ``Spec.jaccard_eq_zero_iff,
      ``Spec.half_overlap, ``Patched.tabulate_postings, ``Patched.candidate_complete,
      ``Patched.matcher_sound, ``Patched.matcher_complete, ``Patched.matcher_swap,
      ``Patched.indexed_exact, ``Patched.exhaustive_exact, ``Patched.minDist_eq_spec,
      ``Patched.minDist_formula, ``Patched.minDist_le_direct, ``Patched.minDist_le_path,
      ``Patched.emitted_iff, ``Patched.order_independent, ``Patched.preprocess_idempotent,
      ``Patched.preprocess_no_repeated_spaces, ``Patched.join_eq_filter, ``Patched.bind_eq_source,
      ``Patched.repeated_rows, ``Patched.linkage_eq_filter,
      ``Binary64.decoder_boundaries, ``Binary64.certificate_vs_exports,
      ``Patched.directory_preserves, ``Patched.all_aliases, ``Patched.directory_eq_spec,
      ``Patched.directory_order, ``Patched.second_link_example,
      ``Patched.sample_hit, ``Patched.sample_tie_count, ``Patched.tie_example,
      ``Patched.floor_example,
      ``Spec.best_witnessed, ``Spec.witness_minimum, ``Patched.directory_minimum,
      ``Patched.score_witness, ``Patched.StringSearch.mem_links, ``Patched.StringSearch.score_iff,
      ``Patched.StringSearch.table_exact, ``Patched.StringSearch.table_complete, ``Patched.StringSearch.second_path,
      ``Patched.matcher_exact, ``Patched.distance_eq_spec, ``Patched.oriented_eq,
      ``Patched.block_size, ``Patched.sample_product, ``Corrected.implied_quantile,
      ``Corrected.target, ``Corrected.symmetric, ``Corrected.identical,
      ``Patched.product_example, ``Patched.positive_example, ``Patched.six_rows,
      ``Patched.aba_bab, ``Patched.check_time_example, ``Patched.singleton_example,
      ``Patched.target_example, ``Patched.punctuation_example, ``Patched.first_of_sorted,
      ``Patched.closest_is_min, ``Patched.joined_size, ``Patched.indices_preserved,
      ``fallback_eq_euclidean, ``Counterexamples.asymmetric_filter, ``Counterexamples.cap_after_partition,
      ``Counterexamples.window_cap, ``Counterexamples.panel_projection, ``Counterexamples.too_many_workers,
      ``Historical.empty_predictions, ``Historical.singleton_error, ``Historical.negative_count,
      ``Patched.count_tie, ``Patched.balanced_count, ``Patched.unequal_count] do
    unless seen.contains t do throwError "Missing theorem {t}"
  unless samples == 10 do throwError "Expected 10 binary16 observations, found {samples}"
  unless doubles == 30 do throwError "Expected 30 binary64 observations, found {doubles}"
  logInfo m!"Axiom audit passed for {statements} theorems in {modules} modules including {samples} half and {doubles} double precision observations."
