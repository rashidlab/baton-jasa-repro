# opt_common.R
# Shared helpers for the pilot comparator optimizers (plan Sections 3.5-3.6,
# harness-build-spec Section 2). Written independently of BATON (PI Decision 4).
#
# Contents
#   round_theta()          integer params rounded to nearest, every param clamped to bounds
#   violation()            total normalized constraint violation against constraints_search
#   deb_better()           Deb (2000) feasibility rules, pairwise
#   deb_best_index()       index of the Deb-best row of a history
#   lhs_design()           Latin hypercube design in the original parameter scale
#   to_unit() / from_unit() scaling to and from [0, 1]^d
#   make_budget_tracker()  the single point through which every optimizer evaluates;
#                          enforces exactly n_evals simulator evaluations
#   run_with_restarts()    drives a package optimizer until the budget is spent
#   opt_merge_config()     defaults + user config, unknown keys are an error
#
# Budget semantics (all methods)
#   * A simulator evaluation is one row passed to eval_fn. The tracker never passes more
#     than n_evals rows in total.
#   * Dedup (default on): a proposal whose ROUNDED theta was already evaluated in this run
#     returns the stored outputs, is not passed to eval_fn and is not counted. Rationale:
#     with integer rounding, package optimizers re-propose the same design often (Simon is
#     all-integer); re-simulating would spend budget on replicates the Deb rules ignore.
#     Set config$dedup = FALSE to count every proposal as an evaluation.
#   * After the n_evals-th evaluation is recorded the tracker signals a condition of class
#     "opt_budget_exhausted" (an error condition), which aborts the package optimizer. The
#     run's result is the tracker history, never the package's return object. Package
#     optimizers that call fn through compiled code (GenSA) may re-wrap the condition as a
#     plain error; the driver therefore decides from tracker state, not from the class.
#   * Stall guard: max_consec_hits consecutive cache hits before the budget is spent signal
#     "opt_stalled"; the driver restarts the package optimizer from a new seed. If
#     max_idle_restarts consecutive restarts add no new evaluation, the run stops with
#     stop_reason "stalled" and n_evals_used < n_evals (reported, never hidden).

if (!exists("%||%", mode = "function")) {
  `%||%` <- function(x, y) if (is.null(x)) y else x
}

# ---------------------------------------------------------------------------
# Problem accessors (fail loudly on a malformed problem object)
# ---------------------------------------------------------------------------

opt_check_problem <- function(problem) {
  need <- c("param_names", "bounds", "integer_params", "constraints_search")
  miss <- setdiff(need, names(problem))
  if (length(miss)) stop("problem object missing field(s): ", paste(miss, collapse = ", "))
  b <- problem$bounds
  if (!all(c("name", "lower", "upper") %in% names(b))) {
    stop("problem$bounds must have columns name, lower, upper")
  }
  if (!identical(as.character(b$name), as.character(problem$param_names))) {
    stop("problem$bounds$name must equal problem$param_names in order")
  }
  if (any(!is.finite(b$lower)) || any(!is.finite(b$upper)) || any(b$upper < b$lower)) {
    stop("problem$bounds must be finite with upper >= lower")
  }
  bad_int <- setdiff(problem$integer_params, problem$param_names)
  if (length(bad_int)) stop("integer_params not in param_names: ", paste(bad_int, collapse = ", "))
  cs <- problem$constraints_search
  if (!all(c("metric", "dir", "bound") %in% names(cs))) {
    stop("constraints_search must have columns metric, dir, bound")
  }
  if (!all(cs$dir %in% c(">=", "<="))) stop("constraints_search$dir must be '>=' or '<='")
  invisible(TRUE)
}

opt_lower <- function(problem) setNames(as.numeric(problem$bounds$lower), problem$param_names)
opt_upper <- function(problem) setNames(as.numeric(problem$bounds$upper), problem$param_names)
opt_is_int <- function(problem) setNames(problem$param_names %in% problem$integer_params,
                                         problem$param_names)

as_theta_matrix <- function(theta, problem) {
  pn <- problem$param_names
  if (is.data.frame(theta)) {
    miss <- setdiff(pn, names(theta))
    if (length(miss)) stop("theta missing parameter(s): ", paste(miss, collapse = ", "))
    m <- as.matrix(theta[, pn, drop = FALSE])
  } else if (is.matrix(theta)) {
    if (ncol(theta) != length(pn)) stop("theta matrix has ", ncol(theta), " columns, expected ", length(pn))
    m <- theta
  } else {
    if (length(theta) != length(pn)) stop("theta vector has length ", length(theta), ", expected ", length(pn))
    m <- matrix(theta, nrow = 1)
  }
  storage.mode(m) <- "double"
  colnames(m) <- pn
  m
}

# ---------------------------------------------------------------------------
# round_theta: integer params rounded to nearest and clamped; continuous params clamped
# ---------------------------------------------------------------------------

round_theta <- function(theta, problem) {
  m <- as_theta_matrix(theta, problem)
  lo <- opt_lower(problem); hi <- opt_upper(problem); is_int <- opt_is_int(problem)
  for (j in seq_len(ncol(m))) {
    x <- m[, j]
    if (is_int[j]) {
      x <- round(x)  # IEC 60559 round-half-even at exact .5; documented, deterministic
      x <- pmin(pmax(x, ceiling(lo[j] - 1e-9)), floor(hi[j] + 1e-9))
    } else {
      x <- pmin(pmax(x, lo[j]), hi[j])
    }
    m[, j] <- x
  }
  if (is.data.frame(theta)) {
    out <- theta
    out[, problem$param_names] <- as.data.frame(m)
    return(out)
  }
  if (is.matrix(theta)) return(m)
  setNames(as.numeric(m[1, ]), problem$param_names)
}

theta_key <- function(m) {
  # m: matrix of ROUNDED thetas. Continuous values keyed at full double precision.
  apply(m, 1, function(r) paste(formatC(r, digits = 15, format = "g"), collapse = "|"))
}

to_unit <- function(m, problem) {
  lo <- opt_lower(problem); hi <- opt_upper(problem)
  rng <- hi - lo; rng[rng == 0] <- 1
  sweep(sweep(m, 2, lo, "-"), 2, rng, "/")
}

from_unit <- function(u, problem) {
  u <- as.matrix(u)
  lo <- opt_lower(problem); hi <- opt_upper(problem)
  m <- sweep(sweep(u, 2, hi - lo, "*"), 2, lo, "+")
  colnames(m) <- problem$param_names
  m
}

# ---------------------------------------------------------------------------
# violation: total normalized violation against problem$constraints_search
#   v = sum_k max(0, gap_k) / s_k, gap = bound - value for ">=", value - bound for "<=",
#   s_k = |bound_k| (1 if the bound is 0). A missing (NA) metric gives Inf.
# ---------------------------------------------------------------------------

violation <- function(outputs, problem, constraints = problem$constraints_search) {
  outputs <- as.data.frame(outputs)
  v <- numeric(nrow(outputs))
  for (k in seq_len(nrow(constraints))) {
    met <- as.character(constraints$metric[k])
    if (!met %in% names(outputs)) stop("violation(): outputs lack metric '", met, "'")
    val <- as.numeric(outputs[[met]])
    b <- as.numeric(constraints$bound[k])
    s <- if (b == 0) 1 else abs(b)
    gap <- if (constraints$dir[k] == ">=") b - val else val - b
    vk <- pmax(0, gap) / s
    vk[is.na(vk)] <- Inf
    v <- v + vk
  }
  v
}

# ---------------------------------------------------------------------------
# Deb (2000) rules: feasible beats infeasible; among infeasible smaller violation wins;
# among feasible smaller objective wins (minimization). NA objective ranks last among
# feasible. Returns TRUE iff a is strictly better than b.
# a, b: lists or one-row data.frames with $objective and $violation.
# ---------------------------------------------------------------------------

deb_better <- function(a, b) {
  va <- as.numeric(a$violation); vb <- as.numeric(b$violation)
  fa <- as.numeric(a$objective); fb <- as.numeric(b$objective)
  fea <- is.finite(va) && va == 0; feb <- is.finite(vb) && vb == 0
  if (fea && !feb) return(TRUE)
  if (!fea && feb) return(FALSE)
  if (!fea && !feb) return(isTRUE(va < vb))
  if (is.na(fa)) return(FALSE)
  if (is.na(fb)) return(TRUE)
  fa < fb
}

# Deb sort key: order(deb_rank_key(...)) puts the best first. Ties by first occurrence.
deb_order <- function(objective, viol) {
  feas <- is.finite(viol) & viol == 0
  obj <- ifelse(is.na(objective), Inf, objective)
  vv <- ifelse(is.na(viol), Inf, viol)
  order(!feas, ifelse(feas, obj, vv), seq_along(obj))
}

deb_best_index <- function(history, problem) {
  if (!nrow(history)) return(NA_integer_)
  v <- violation(history, problem)
  deb_order(history$objective, v)[1]
}

# ---------------------------------------------------------------------------
# lhs_design: n points, original scale, NOT rounded (caller rounds at evaluation).
# Uses lhs::randomLHS (or maximinLHS) under the caller's RNG stream.
# ---------------------------------------------------------------------------

lhs_design <- function(n, problem, method = c("random", "maximin")) {
  method <- match.arg(method)
  d <- length(problem$param_names)
  if (n <= 0) return(matrix(numeric(0), 0, d, dimnames = list(NULL, problem$param_names)))
  u <- if (method == "maximin") lhs::maximinLHS(n, d) else lhs::randomLHS(n, d)
  from_unit(u, problem)
}

# Rounded design of n DISTINCT points: LHS first, then duplicates after rounding replaced
# by uniform draws (manifest Section 3, "LHS-then-uniform"). `exclude_keys` are keys
# already evaluated. If the discrete space cannot supply n distinct points within
# max_tries draws, returns fewer rows (caller logs it).
distinct_rounded_design <- function(n, problem, exclude_keys = character(0),
                                    method = "random", max_tries = 1000L * max(n, 1L)) {
  m <- round_theta(lhs_design(n, problem, method), problem)
  keys <- theta_key(m)
  keep <- !duplicated(keys) & !(keys %in% exclude_keys)
  m <- m[keep, , drop = FALSE]; keys <- keys[keep]
  tries <- 0L
  lo <- opt_lower(problem); hi <- opt_upper(problem)
  while (nrow(m) < n && tries < max_tries) {
    tries <- tries + 1L
    x <- round_theta(stats::runif(length(lo), lo, hi), problem)
    k <- theta_key(matrix(x, nrow = 1))
    if (!(k %in% keys) && !(k %in% exclude_keys)) {
      m <- rbind(m, x); keys <- c(keys, k)
    }
  }
  rownames(m) <- NULL
  colnames(m) <- problem$param_names
  m
}

# ---------------------------------------------------------------------------
# Config merging
# ---------------------------------------------------------------------------

opt_merge_config <- function(defaults, config, method) {
  config <- config %||% list()
  unknown <- setdiff(names(config), names(defaults))
  if (length(unknown)) {
    stop("run_", method, "(): unknown config key(s): ", paste(unknown, collapse = ", "))
  }
  defaults[names(config)] <- config
  defaults
}

# ---------------------------------------------------------------------------
# Budget tracker
# ---------------------------------------------------------------------------

# Fixed penalty anchor: the upper bound of the maximum-sample-size parameter (total_n on
# P-SA / P-TUNE-SA, n_max on Simon), read from problem$bounds. Both objectives (weighted
# expected N; expected N) are <= that bound for any design. A problem with neither parameter
# (the unit-test toy) must supply problem$objective_upper explicitly; otherwise stop().
opt_objective_anchor <- function(problem) {
  b <- problem$bounds
  hit <- b$name[b$name %in% c("total_n", "n_max")]
  if (length(hit) == 1L) return(as.numeric(b$upper[b$name == hit]))
  if (length(hit) > 1L) stop("problem has both total_n and n_max in bounds; anchor ambiguous")
  ou <- problem$objective_upper
  if (is.numeric(ou) && length(ou) == 1L && is.finite(ou)) return(as.numeric(ou))
  stop("no maximum-sample-size parameter (total_n / n_max) in problem$bounds and no objective_upper")
}

opt_condition <- function(class, msg) {
  structure(class = c(class, "error", "condition"), list(message = msg, call = NULL))
}

make_budget_tracker <- function(problem, eval_fn, n_evals, dedup = TRUE,
                                max_consec_hits = 5000L) {
  opt_check_problem(problem)
  n_evals <- as.integer(n_evals)
  if (is.na(n_evals) || n_evals < 1L) stop("n_evals must be a positive integer")
  pn <- problem$param_names
  tr <- new.env(parent = emptyenv())
  tr$problem <- problem
  tr$n_evals <- n_evals
  tr$used <- 0L
  tr$dedup <- isTRUE(dedup)
  tr$X <- matrix(numeric(0), 0, length(pn), dimnames = list(NULL, pn))
  tr$out <- data.frame(objective = numeric(0), power = numeric(0), type1 = numeric(0))
  tr$keys <- character(0)
  tr$key_index <- new.env(hash = TRUE, parent = emptyenv())
  tr$f_worst <- -Inf          # running max of observed objective (diagnostic only; NOT the penalty anchor)
  tr$anchor <- opt_objective_anchor(problem)   # FIXED penalty anchor (upper bound of any feasible objective)
  tr$proposals <- 0L          # calls through evaluate_one / proposals in evaluate_batch
  tr$cache_hits <- 0L
  tr$consec_hits <- 0L
  tr$max_consec_hits <- as.integer(max_consec_hits)
  tr$exhausted <- FALSE
  tr$stalled <- FALSE

  # Evaluate rounded, distinct, not-yet-evaluated rows through eval_fn (no cache logic).
  tr$simulate_rows <- function(m) {
    m <- round_theta(m, problem)
    k <- nrow(m)
    if (k == 0) return(invisible(0L))
    if (tr$used + k > tr$n_evals) stop("internal: simulate_rows would exceed n_evals")
    df <- as.data.frame(m)
    names(df) <- pn
    # RNG isolation (PI instruction 2026-10-18; breakage item 14): the optimizer's own
    # stream is the global R stream seeded from search_seed. The simulator calls
    # set.seed(); save and restore .Random.seed around every eval_fn call here, so the
    # optimizer's proposals never depend on simulator side effects, whether or not the
    # evaluator also isolates.
    had_seed <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
    if (had_seed) saved_seed <- get(".Random.seed", envir = globalenv(), inherits = FALSE)
    res <- tryCatch(eval_fn(df), finally = {
      if (had_seed) {
        assign(".Random.seed", saved_seed, envir = globalenv())
      } else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
        rm(".Random.seed", envir = globalenv())
      }
    })
    res <- as.data.frame(res)
    if (nrow(res) != k) stop("eval_fn returned ", nrow(res), " rows for ", k, " inputs")
    for (nm in c("objective", "power", "type1")) {
      if (!nm %in% names(res)) stop("eval_fn output lacks column '", nm, "'")
    }
    res <- res[, c("objective", "power", "type1"), drop = FALSE]
    keys <- theta_key(m)
    base <- nrow(tr$X)
    tr$X <- rbind(tr$X, m)
    tr$out <- rbind(tr$out, res)
    for (i in seq_len(k)) assign(keys[i], base + i, envir = tr$key_index)
    tr$keys <- c(tr$keys, keys)
    tr$used <- tr$used + k
    fo <- suppressWarnings(max(res$objective, na.rm = TRUE))
    if (is.finite(fo)) tr$f_worst <- max(tr$f_worst, fo)
    # Anchor assertion at every feasible evaluation (never clamp silently).
    vnew <- violation(res, problem)
    for (i in seq_len(k)) {
      if (is.finite(vnew[i]) && vnew[i] == 0) tr$check_anchor(res$objective[i])
    }
    invisible(k)
  }

  tr$lookup <- function(key) {
    if (exists(key, envir = tr$key_index, inherits = FALSE)) get(key, envir = tr$key_index) else NA_integer_
  }

  tr$row_result <- function(idx) {
    o <- tr$out[idx, , drop = FALSE]
    v <- violation(o, problem)
    list(objective = o$objective, power = o$power, type1 = o$type1, violation = v,
         feasible = is.finite(v) && v == 0, index = idx)
  }

  # One proposal (unrounded, original scale). Returns the row result; signals
  # opt_budget_exhausted right after the n_evals-th evaluation is recorded.
  tr$evaluate_one <- function(x) {
    if (tr$exhausted) stop(opt_condition("opt_budget_exhausted", "budget already exhausted"))
    tr$proposals <- tr$proposals + 1L
    m <- round_theta(as_theta_matrix(x, problem), problem)
    key <- theta_key(m)
    idx <- if (tr$dedup) tr$lookup(key) else NA_integer_
    if (!is.na(idx)) {
      tr$cache_hits <- tr$cache_hits + 1L
      tr$consec_hits <- tr$consec_hits + 1L
      if (tr$consec_hits >= tr$max_consec_hits) {
        tr$stalled <- TRUE
        tr$consec_hits <- 0L
        stop(opt_condition("opt_stalled", "consecutive cache hits reached the stall guard"))
      }
      return(tr$row_result(idx))
    }
    tr$consec_hits <- 0L
    tr$simulate_rows(m)
    res <- tr$row_result(nrow(tr$X))
    if (tr$used >= tr$n_evals) {
      tr$exhausted <- TRUE
      stop(opt_condition("opt_budget_exhausted", "n_evals reached"))
    }
    res
  }

  # Feasible objective must not exceed the fixed anchor; otherwise the Deb ordering of the
  # penalized score is no longer guaranteed. Stop, never clamp.
  tr$check_anchor <- function(obj) {
    if (is.finite(obj) && obj > tr$anchor) {
      stop("feasible objective ", obj, " exceeds the fixed penalty anchor ", tr$anchor,
           " (upper bound of the maximum-sample-size parameter); Deb ordering of the penalized ",
           "score would break. Report; do not choose another anchor.")
    }
    invisible(TRUE)
  }

  # Penalized scalar for minimizers (GA fitness, PSO, SA): Deb-consistent. Feasible -> objective
  # (asserted <= anchor). Infeasible -> anchor + 1 + violation (1e6 if the violation is not
  # finite), with a FIXED per-problem anchor (opt_objective_anchor), so every infeasible score
  # exceeds every feasible score for the whole run, and infeasible scores order by violation.
  tr$penalized <- function(r) {
    if (r$feasible && is.finite(r$objective)) {
      tr$check_anchor(r$objective)
      return(r$objective)
    }
    vv <- if (is.finite(r$violation)) r$violation else 1e6
    tr$anchor + 1 + vv
  }

  tr$history <- function() {
    v <- violation(tr$out, problem)
    h <- data.frame(eval_index = seq_len(nrow(tr$X)), tr$X, tr$out, check.names = FALSE)
    h$search_feasible <- is.finite(v) & v == 0
    rownames(h) <- NULL
    h
  }
  tr
}

# Is this caught condition the tracker's own stop signal (budget or stall)?
opt_is_tracker_stop <- function(e, tr) {
  inherits(e, "opt_budget_exhausted") || inherits(e, "opt_stalled") ||
    isTRUE(tr$exhausted) || isTRUE(tr$stalled)
}

# ---------------------------------------------------------------------------
# run_with_restarts: run `launch(seed, restart)` (which calls the package optimizer with
# fn = a closure over tr$evaluate_one) until the budget is spent.
#   seed for restart k = search_seed + 100003 * k (k = 0 is the first launch).
# Returns list(stop_reason, restarts, log).
# ---------------------------------------------------------------------------

run_with_restarts <- function(tr, search_seed, launch, max_idle_restarts = 5L,
                              max_restarts = 10000L) {
  k <- 0L; idle <- 0L
  events <- list()
  repeat {
    used_before <- tr$used
    seed_k <- as.integer(search_seed + 100003L * k)
    tr$stalled <- FALSE
    why <- tryCatch({
      launch(seed_k, k)
      "package_finished"
    }, error = function(e) {
      if (opt_is_tracker_stop(e, tr)) {
        if (isTRUE(tr$exhausted)) "budget" else "stall_guard"
      } else {
        stop(e)
      }
    })
    events[[length(events) + 1L]] <- data.frame(restart = k, seed = seed_k, ended_by = why,
                                                new_evals = tr$used - used_before,
                                                used = tr$used)
    if (tr$used >= tr$n_evals) {
      return(list(stop_reason = "n_evals_reached", restarts = k,
                  log = do.call(rbind, events)))
    }
    idle <- if (tr$used == used_before) idle + 1L else 0L
    if (idle >= max_idle_restarts || k >= max_restarts) {
      warning("optimizer stopped before n_evals: ", tr$used, " of ", tr$n_evals,
              " evaluations (", idle, " idle restarts)")
      return(list(stop_reason = "stalled", restarts = k, log = do.call(rbind, events)))
    }
    k <- k + 1L
  }
}

opt_result <- function(tr, stop_reason, config, log = list()) {
  h <- tr$history()
  list(history = h,
       n_evals_used = tr$used,
       stop_reason = stop_reason,
       config = config,
       log = c(list(proposals = tr$proposals, cache_hits = tr$cache_hits), log))
}
