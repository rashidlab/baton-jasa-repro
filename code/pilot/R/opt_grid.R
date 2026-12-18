# opt_grid.R
# Grid search comparator (docs/reviews/jasa_round1/multistart-eval/PLAN_GRID_ARM_2026-11-09.md
# Sections 3 and 9; PI directive 2026-11-10). No tuning and no search randomness: the design rows
# are a fixed lattice, evaluated through the same budget tracker as random search.
#
# Lattice rule (plan Section 3.2), fixed before any result:
#   1. Every parameter starts with one level, the midpoint of its bounds.
#   2. Parameters are visited in a fixed priority order, repeatedly. A parameter gains one level
#      whenever the product of the levels stays at or below n_match. The rule stops when no
#      parameter can gain a level.
#   3. Levels are equally spaced over the bounds including both endpoints. Integer parameters are
#      rounded. The lattice must hold exactly as many distinct designs as the product of its
#      levels (asserted).
#   4. Unspent evaluations (n_match minus the lattice size) are reported, not reallocated.
#   Parameters in `fixed` stay at one level (Scenario B margin, which the between-arm simulator
#   ignores). An explicit `levels` vector (the Scenario A ladder rungs) replaces the rule.
#
# Design rows are ordered by expand.grid in problem parameter order, first parameter fastest.
# RNG: none. The search seed only enters through the evaluator's simulation seeds.

# Priority order of plan Section 3.2 item 2, mapped to the parameter names of problems.R.
#   maximum sample size = total_n (n_max on Simon); efficacy threshold = eff; futility threshold =
#   fut; minimum events = ev; interim spacing = beat (calendar spacing of interims);
#   margin = margin; hazard ratio margin = hr_margin; prior strength = prior_strength;
#   number of intervals = n_intervals.
#   Simon has no plan name for n1 (stage 1 size). It is placed last (conservative reading, reported).
GRID_PRIORITY <- list(
  survival_A = c("total_n", "eff", "fut", "ev", "beat", "margin", "prior_strength", "n_intervals"),
  survival_B = c("total_n", "eff", "fut", "ev", "beat", "margin", "hr_margin", "prior_strength",
                 "n_intervals"),
  simon      = c("n_max", "eff", "fut", "n1")
)
GRID_FIXED <- list(survival_A = character(0), survival_B = "margin", simon = character(0))

grid_family <- function(problem_id) {
  if (problem_id %in% c("P-SA", "P-TUNE-SA")) return("survival_A")
  if (problem_id %in% c("P-B", "P-TUNE-B")) return("survival_B")
  if (grepl("^P-SIM-(X|MC)-[0-9]+$", problem_id) || problem_id == "P-TUNE-SIM") return("simon")
  NA_character_
}

# Level values of one parameter: L equally spaced values including both endpoints (L = 1 gives
# the midpoint). Integer parameters are rounded (round half even, as round_theta) and clamped.
grid_level_values <- function(lo, hi, L, is_int) {
  v <- if (L == 1L) (lo + hi) / 2 else seq(lo, hi, length.out = L)
  if (is_int) v <- pmin(pmax(round(v), ceiling(lo - 1e-9)), floor(hi + 1e-9))
  v
}

grid_lattice <- function(bounds, integer_flags, n_match = NA_real_, priority, fixed = NULL,
                         levels = NULL) {
  nm <- as.character(bounds$name)
  lo <- setNames(as.numeric(bounds$lower), nm); hi <- setNames(as.numeric(bounds$upper), nm)
  is_int <- if (is.character(integer_flags)) nm %in% integer_flags else
    if (!is.null(names(integer_flags))) unname(integer_flags[nm]) else as.logical(integer_flags)
  if (length(is_int) != length(nm) || anyNA(is_int)) stop("integer_flags do not cover every parameter")
  names(is_int) <- nm
  if (!setequal(priority, nm) || anyDuplicated(priority)) {
    stop("priority must list every parameter exactly once: ", paste(setdiff(nm, priority), collapse = ","),
         " missing; ", paste(setdiff(priority, nm), collapse = ","), " unknown")
  }
  if (length(setdiff(fixed, nm))) stop("fixed names unknown parameter(s): ", paste(setdiff(fixed, nm), collapse = ","))
  lev <- setNames(rep(1L, length(nm)), nm)
  if (is.null(levels)) {
    if (is.na(n_match) || n_match < 1) stop("n_match must be a positive number when levels is not given")
    free <- setdiff(priority, fixed)
    repeat {
      gained <- FALSE
      for (p in free) {
        if (prod(as.numeric(lev)) / lev[[p]] * (lev[[p]] + 1) <= n_match) {
          lev[[p]] <- lev[[p]] + 1L; gained <- TRUE
        }
      }
      if (!gained) break
    }
  } else {
    if (!setequal(names(levels), nm)) stop("levels must be named for every parameter")
    lev[] <- as.integer(levels[nm])
    if (any(lev < 1L)) stop("levels must be positive")
    if (length(fixed) && any(lev[fixed] != 1L)) stop("explicit levels conflict with fixed parameters")
    if (!is.na(n_match) && prod(as.numeric(lev)) > n_match) stop("explicit levels exceed n_match")
  }
  vals <- lapply(nm, function(p) grid_level_values(lo[[p]], hi[[p]], lev[[p]], is_int[[p]]))
  names(vals) <- nm
  for (p in nm) {
    if (length(unique(vals[[p]])) != lev[[p]]) {
      stop("levels of ", p, " collide after rounding (", lev[[p]], " levels, ",
           length(unique(vals[[p]])), " distinct values)")
    }
  }
  design <- as.matrix(expand.grid(vals, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE))
  colnames(design) <- nm
  points <- prod(as.numeric(lev))
  # Assertions of plan Section 3.2 item 3 and Section 5 item 1.
  if (nrow(design) != points) stop("lattice has ", nrow(design), " rows, product of levels is ", points)
  keys <- apply(design, 1, function(r) paste(formatC(r, digits = 15, format = "g"), collapse = "|"))
  if (length(unique(keys)) != points) stop("lattice holds ", length(unique(keys)), " distinct designs, product of levels is ", points)
  for (p in nm) {
    if (any(design[, p] < lo[[p]] - 1e-12 | design[, p] > hi[[p]] + 1e-12)) stop("lattice value outside the bounds of ", p)
    if (is_int[[p]] && any(design[, p] != round(design[, p]))) stop("integer parameter ", p, " is not integral")
  }
  list(design = design, levels = lev, values = vals, points = as.integer(points),
       n_match = n_match, unspent = if (is.na(n_match)) NA_integer_ else as.integer(n_match - points),
       priority = priority, fixed = as.character(fixed))
}

run_grid <- function(problem, n_evals, search_seed, eval_fn, config = list()) {
  defaults <- list(priority = NULL, fixed = NULL, levels = NULL, eval_chunk = 1L)
  cfg <- opt_merge_config(defaults, config, "grid")
  fam <- grid_family(problem$id %||% "")
  priority <- cfg$priority %||% (if (!is.na(fam)) GRID_PRIORITY[[fam]] else
    stop("run_grid: no priority order for problem '", problem$id, "'; supply config$priority"))
  fixed <- cfg$fixed %||% (if (!is.na(fam)) GRID_FIXED[[fam]] else character(0))
  lat <- grid_lattice(problem$bounds, problem$integer_params, n_match = n_evals, priority = priority,
                      fixed = fixed, levels = cfg$levels)
  if (lat$points > n_evals) stop("run_grid: lattice of ", lat$points, " points exceeds n_evals ", n_evals)
  tr <- make_budget_tracker(problem, eval_fn, n_evals, dedup = TRUE)
  m <- lat$design
  idx <- seq_len(nrow(m))
  chunks <- split(idx, ceiling(idx / max(1L, as.integer(cfg$eval_chunk))))
  for (ch in chunks) tr$simulate_rows(m[ch, , drop = FALSE])
  # Evaluations logged must equal the lattice size (plan Section 5 item 3).
  if (tr$used != lat$points) stop("run_grid: ", tr$used, " evaluations logged, lattice has ", lat$points)
  stop_reason <- if (lat$points == n_evals) "n_evals_reached" else "lattice_complete"
  cfg$levels_used <- lat$levels
  opt_result(tr, stop_reason, cfg,
             list(lattice_size = lat$points, n_match = as.integer(n_evals), unspent = lat$unspent,
                  levels = lat$levels))
}
