# opt_random.R
# Random search reference (plan Section 3.6, manifest Section 3): LHS of size n_evals over
# the problem bounds, rounded at evaluation; points that duplicate an earlier point after
# rounding are replaced by uniform draws ("LHS-then-uniform"). Exactly n_evals evaluations,
# unless the discrete space holds fewer distinct points (then stop_reason "space_exhausted").
# RNG: set.seed(search_seed) before the design is drawn.

run_random <- function(problem, n_evals, search_seed, eval_fn, config = list()) {
  defaults <- list(lhs_method = "random", eval_chunk = 1L)
  cfg <- opt_merge_config(defaults, config, "random")
  tr <- make_budget_tracker(problem, eval_fn, n_evals, dedup = TRUE)
  set.seed(search_seed)
  m <- distinct_rounded_design(n_evals, problem, method = cfg$lhs_method)
  # Evaluate in chunks (eval_chunk = 1 keeps one row per eval_fn call; the evaluator may
  # batch internally). Order = design order.
  idx <- seq_len(nrow(m))
  chunks <- split(idx, ceiling(idx / max(1L, as.integer(cfg$eval_chunk))))
  for (ch in chunks) tr$simulate_rows(m[ch, , drop = FALSE])
  stop_reason <- if (tr$used == tr$n_evals) "n_evals_reached" else "space_exhausted"
  if (stop_reason != "n_evals_reached") {
    warning("run_random: only ", tr$used, " distinct points available of ", n_evals)
  }
  opt_result(tr, stop_reason, cfg)
}
