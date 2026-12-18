# grid_simon_desktop.R
# Desktop run of the grid comparator on the three Simon scenarios in exact and Monte Carlo mode
# (PLAN_GRID_ARM_2026-11-09.md Sections 3.2, 3.4 and 5; PI directive requirement 6).
# Code and local validation only. No the shared university cluster, no commit.
#
# Two separate results are written and never merged:
#   1. the exact optimum from enumeration (clinfun::ph2simon over all two-stage designs within the
#      problem's n1 and n_max bounds), and
#   2. the budget-matched grid result (exact mode: one deterministic run on the 500-point lattice;
#      Monte Carlo mode: the 256-point lattice, five simulation seeds, top-10 re-screen at 10,000
#      replicates, then the exact operating characteristics of the selected design).
#
#   R_LIBS=$HOME/R/library-baton095:$HOME/R/library PILOT_ROOT=<pilot> Rscript R/grid_simon_desktop.R [outdir]

HOME_ <- Sys.getenv("HOME")
LIB095 <- normalizePath(file.path(HOME_, "R", "library-baton095"), mustWork = TRUE)
if (normalizePath(.libPaths()[1], mustWork = FALSE) != LIB095) {
  stop("first library path is ", .libPaths()[1], ", not ", LIB095)
}
PILOT_ROOT <- Sys.getenv("PILOT_ROOT"); if (!nzchar(PILOT_ROOT)) stop("set PILOT_ROOT")
if (identical(Sys.getenv("PILOT_PRODUCTION"), "1")) stop("desktop run refuses PILOT_PRODUCTION")
# Ledgers of the evaluator go to a scratch directory, never the live results tree.
scratch <- file.path(tempdir(), "grid_simon_results"); dir.create(scratch)
Sys.setenv(PILOT_RESULTS = scratch)
source(file.path(PILOT_ROOT, "R", "job_header.R"))
for (f in c("problems.R", "evaluator.R", "opt_common.R", "opt_grid.R", "select.R")) source(file.path(PILOT_ROOT, "R", f))
stopifnot(requireNamespace("clinfun", quietly = TRUE))

args <- commandArgs(TRUE)
OUT <- if (length(args) >= 1) args[1] else file.path(dirname(PILOT_ROOT),
  "docs/reviews/jasa_round1/multistart-eval/grid")
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
SEEDS <- 6001:6005     # desktop test range; production seeds 1001-1005 are the shared university cluster only
N_MATCH <- c(exact = 500L, mc = 300L)   # PROVISIONAL, as in grid_lattices_manifest.R

# ---- 1. exact optimum by enumeration ---------------------------------------------------------------
enum_optimum <- function(p) {
  pw <- p$constraints_nominal$bound[p$constraints_nominal$metric == "power"]
  t1 <- p$constraints_nominal$bound[p$constraints_nominal$metric == "type1"]
  b <- p$bounds
  s <- clinfun::ph2simon(p$p0, p$p1, ep1 = t1, ep2 = 1 - pw, nmax = max(b$upper[b$name == "n_max"]))
  o <- as.data.frame(s$out)       # columns r1, n1, r, n, EN(p0), PET(p0)
  names(o)[1:5] <- c("r1", "n1", "r", "n_max", "EN_null")
  o <- o[o$n1 >= b$lower[b$name == "n1"] & o$n1 <= b$upper[b$name == "n1"] &
         o$n_max >= b$lower[b$name == "n_max"] & o$n_max <= b$upper[b$name == "n_max"], ]
  o[which.min(o$EN_null), ]
}

p_eval <- function(p, purpose, run_id, seed) make_eval_fn(p, "grid", run_id, seed, purpose)

res_exact <- list(); res_mc <- list(); res_enum <- list()
for (sid in c(3, 6, 11)) {
  # --- enumeration (separate from the grid) ---
  px <- pilot_problem(paste0("P-SIM-X-", sid), 1L)
  eo <- enum_optimum(px)
  res_enum[[length(res_enum) + 1]] <- data.frame(scenario = sid, p0 = px$p0, p1 = px$p1, r1 = eo$r1, n1 = eo$n1,
    r = eo$r, n_max = eo$n_max, EN_null_optimum = eo$EN_null, method = "clinfun::ph2simon (enumeration)")
  # --- exact-mode grid: deterministic, reported once ---
  rid <- sprintf("GX-%d", sid)
  r <- run_grid(px, N_MATCH[["exact"]], 6001L, p_eval(px, "search", rid, 6001L))
  sel <- select_p0(r$history)
  h <- r$history[r$history$eval_index == sel$selected_eval_index, ]
  res_exact[[length(res_exact) + 1]] <- data.frame(scenario = sid, mode = "exact", seed = NA,
    lattice_points = r$log$lattice_size, n_match = r$log$n_match, unspent = r$log$unspent,
    n_search_feasible = sel$n_search_feasible, eff = h$eff, fut = h$fut, n1 = h$n1, n_max = h$n_max,
    EN_null_grid = h$objective, power = h$power, type1 = h$type1,
    ratio_to_optimum = h$objective / eo$EN_null)
  # --- Monte Carlo grid: five seeds, same lattice ---
  pm <- pilot_problem(paste0("P-SIM-MC-", sid), 1L)
  for (sd in SEEDS) {
    rid <- sprintf("GM-%d-%d", sid, sd)
    r <- run_grid(pm, N_MATCH[["mc"]], sd, p_eval(pm, "search", rid, sd))
    rc <- rank_candidates(r$history, 10)
    cand <- rc$candidates
    rs <- if (nrow(cand)) {
      ef <- p_eval(pm, "rescreen", rid, sd)
      x <- ef(cand[, pm$param_names, drop = FALSE]); x$eval_index <- cand$eval_index; x$error_flag <- FALSE; x
    }
    sp <- if (!is.null(rs)) select_p1(r$history, rs, 10, pm$constraints_nominal) else list(selected_eval_index = NA)
    if (is.na(sp$selected_eval_index)) {
      res_mc[[length(res_mc) + 1]] <- data.frame(scenario = sid, mode = "mc", seed = sd,
        lattice_points = r$log$lattice_size, n_match = r$log$n_match, unspent = r$log$unspent,
        n_search_feasible = rc$n_search_feasible, eff = NA, fut = NA, n1 = NA, n_max = NA, EN_null_grid = NA,
        power = NA, type1 = NA, ratio_to_optimum = NA, exact_EN_null = NA, exact_power = NA, exact_type1 = NA,
        exact_feasible = NA, exact_ratio_to_optimum = NA)
      next
    }
    h <- r$history[r$history$eval_index == sp$selected_eval_index, ]
    th <- as.list(h[pm$param_names]); ex <- pm$exact_oc(th)
    pw <- pm$constraints_nominal$bound[pm$constraints_nominal$metric == "power"]
    t1 <- pm$constraints_nominal$bound[pm$constraints_nominal$metric == "type1"]
    res_mc[[length(res_mc) + 1]] <- data.frame(scenario = sid, mode = "mc", seed = sd,
      lattice_points = r$log$lattice_size, n_match = r$log$n_match, unspent = r$log$unspent,
      n_search_feasible = rc$n_search_feasible, eff = h$eff, fut = h$fut, n1 = h$n1, n_max = h$n_max,
      EN_null_grid = h$objective, power = h$power, type1 = h$type1, ratio_to_optimum = h$objective / eo$EN_null,
      exact_EN_null = ex$objective, exact_power = ex$power, exact_type1 = ex$type1,
      exact_feasible = isTRUE(ex$power >= pw && ex$type1 <= t1),
      exact_ratio_to_optimum = ex$objective / eo$EN_null)
  }
}
E <- do.call(rbind, res_enum); X <- do.call(rbind, res_exact); M <- do.call(rbind, res_mc)
utils::write.table(E, file.path(OUT, "simon_exact_optimum_enumeration.tsv"), sep = "\t", quote = FALSE, row.names = FALSE)
utils::write.table(X, file.path(OUT, "simon_grid_exact_mode_result.tsv"), sep = "\t", quote = FALSE, row.names = FALSE)
utils::write.table(M, file.path(OUT, "simon_grid_mc_mode_result.tsv"), sep = "\t", quote = FALSE, row.names = FALSE)
options(width = 220)
cat("== exact optimum from enumeration (separate) ==\n"); print(E, row.names = FALSE)
cat("== grid, exact mode (500 points, deterministic) ==\n"); print(X, row.names = FALSE, digits = 5)
cat("== grid, Monte Carlo mode (256 points, seeds ", paste(range(SEEDS), collapse = "-"), ") ==\n", sep = ""); print(M, row.names = FALSE, digits = 5)
