# Pilot problem objects (harness-build-spec Section 2; plan Section 3.2; manifest Section 2).
#
# pilot_problem(id, workers) returns a fully specified problem. Every value that
# defines the problem is read from the F0 worktree (tag jasa-submitted-ref-1863cecb)
# or from the stored F0 run, never retyped:
#   P-SA / P-TUNE-SA: bounds, objective name, nominal constraints, fidelity map and
#     wrapper from F0 parse_warmstart_scenarios(); integer params from the F0
#     auto-detect vector in run_three_stage_warmstart(); search constraints from the
#     stored run's fit_stage1$constraints; objective = the simulator's own
#     weighted_EN_N (F0 code), cross-checked by f0_objective() (F0 code block).
#   Simon: scenarios, bounds, constraints and objective from the parse tree of F0
#     scripts/run_multiscenario_simon_validation.R; exact OCs from F0
#     sim_fun_binary_bo() (unmodified); MC from F0 simulate_binary_mc() (wrapped).

if (!exists("PILOT_ROOT")) {
  source(file.path(if (nzchar(Sys.getenv("PILOT_ROOT"))) Sys.getenv("PILOT_ROOT") else
    "/home/USER/Downloads/adaptive-trial-bo-paper/pilot", "R", "job_header.R"))
}

PILOT_MAIN_REPO <- dirname(PILOT_ROOT)
PILOT_PSA_STORED <- file.path(PILOT_MAIN_REPO, "results/pipeline_v04_nosnap/cohortB_singlearm",
                              "cohortA_admissible_fut/cohortA_admissible_fut_warmstart_result.rds")
# E2 (docs/reviews/jasa_round1/e2-scenB-manifest.md Section 2): between-arm Doublet vs Triplet.
PILOT_PB_STORED <- file.path(PILOT_MAIN_REPO, "results/pipeline_v04_nosnap/cohortB_multiarm",
                             "doublet_triplet_admissible_fut/doublet_triplet_admissible_fut_warmstart_result.rds")
# Manifest Section 2 table (asserted against F0, never used in place of it): bounds, integers, weights.
PILOT_PB_MANIFEST_BOUNDS <- data.frame(
  name = c("total_n", "ev", "n_intervals", "eff", "fut", "beat", "margin", "hr_margin", "prior_strength"),
  lower = c(80, 5, 6, 0.95, 0.20, 1, 0, 0, 0.05), upper = c(170, 25, 16, 0.99, 0.80, 16, 0.50, 0.25, 0.50),
  stringsAsFactors = FALSE)
PILOT_PB_MANIFEST_INTEGERS <- c("total_n", "ev", "n_intervals")
PILOT_PROBLEM_FIELDS <- c("id", "param_names", "bounds", "integer_params", "objective_name",
                          "minimize", "constraints_nominal", "constraints_search", "R_search",
                          "R_rescreen", "R_cert", "cert_seeds", "simulate", "exact_oc", "workers")
PILOT_OUTPUT_COLS <- c("objective", "power", "type1", "power_se", "type1_se", "objective_se", "n_rep")

.pilot_f0 <- new.env(parent = emptyenv())

# ---------------------------------------------------------------------------
# F0 provenance and loading
# ---------------------------------------------------------------------------

f0_check_worktree <- function() {
  sha <- system2("git", c("-C", PILOT_F0_DIR, "rev-parse", "HEAD"), stdout = TRUE)
  if (!identical(sha, PILOT_F0_SHA)) stop("atbo-f0 HEAD is ", sha, ", expected ", PILOT_F0_SHA)
  dirty <- system2("git", c("-C", PILOT_F0_DIR, "status", "--porcelain", "--untracked-files=no"),
                   stdout = TRUE)
  if (length(dirty) > 0) stop("atbo-f0 has modified tracked files: ", paste(dirty, collapse = "; "))
  invisible(sha)
}

# Assert a file's content equals its blob at the F0 tag (Decision 1: exact evaluator
# unmodified). `file` defaults to the worktree copy; tests pass a modified copy.
f0_assert_unmodified <- function(rel, file = file.path(PILOT_F0_DIR, rel)) {
  tag_blob <- system2("git", c("-C", PILOT_F0_DIR, "rev-parse", paste0(PILOT_F0_SHA, ":", rel)), stdout = TRUE)
  got <- system2("git", c("hash-object", file), stdout = TRUE)
  if (!identical(got, tag_blob)) stop(rel, " differs from F0 tag blob ", tag_blob, " (got ", got, ")")
  invisible(tag_blob)
}

# Run expr with the working directory at the F0 worktree (F0 code sources relative paths).
with_f0_wd <- function(expr) {
  old <- setwd(PILOT_F0_DIR)
  on.exit(setwd(old), add = TRUE)
  force(expr)
}

f0_load_singlearm <- function() {
  if (isTRUE(.pilot_f0$singlearm_loaded)) return(invisible(TRUE))
  f0_check_worktree()
  with_f0_wd(suppressMessages(suppressWarnings(source("R/scenario_parser.R", local = globalenv()))))
  .pilot_f0$singlearm_loaded <- TRUE
  invisible(TRUE)
}

f0_load_simon <- function() {
  if (isTRUE(.pilot_f0$simon_loaded)) return(invisible(TRUE))
  f0_check_worktree()
  # Source into a dedicated environment so harness names cannot shadow F0 names.
  f0_assert_unmodified("scripts/sim_fun_binary.R")
  env <- new.env(parent = globalenv())
  with_f0_wd(sys.source("scripts/sim_fun_binary.R", envir = env))
  .pilot_f0$simon <- env
  .pilot_f0$simon_loaded <- TRUE
  invisible(TRUE)
}

# ---------------------------------------------------------------------------
# F0 objective computation (breakage 18)
# ---------------------------------------------------------------------------
# The P-SA objective is computed inside F0 sim_fun_evolveTrial_unified() from
# EN_null, EN_alt and theta (with the wrapper's injected weights and normalization
# bounds). f0_objective() evaluates that exact block of F0 source (located by
# markers, not retyped) so stored history rows can be recomputed without simulating.

f0_objective_block <- function() {
  if (!is.null(.pilot_f0$obj_block)) return(.pilot_f0$obj_block)
  f <- file.path(PILOT_F0_DIR, "scripts/sim_fun_evolveTrial_unified.R")
  L <- readLines(f, warn = FALSE)
  s <- grep("^\\s*w_null <- as.numeric\\(theta\\$w_null %\\|\\|% 0\\.5\\)\\s*$", L)
  e <- grep("^\\s*# Expected trial duration", L)
  if (length(s) != 1 || length(e) != 1 || e <= s) {
    stop("F0 objective block markers not found exactly once in ", f)
  }
  txt <- L[s:(e - 1)]
  blk <- list(expr = parse(text = txt), lines = c(s, e - 1),
              md5 = unname(tools::md5sum(f)), text_md5 = digest_text(txt))
  .pilot_f0$obj_block <- blk
  blk
}

digest_text <- function(txt) {
  tf <- tempfile(); on.exit(unlink(tf))
  writeLines(txt, tf)
  unname(tools::md5sum(tf))
}

# theta_full: named list with the design parameters plus the wrapper-injected
# weights/normalization bounds (see f0_theta_with_weights()).
f0_objective <- function(theta_full, EN_null, EN_alt) {
  blk <- f0_objective_block()
  env <- new.env(parent = globalenv())
  env$theta <- theta_full
  env$EN_null <- EN_null
  env$EN_alt <- EN_alt
  env$EE_null <- NA_real_
  env$EE_alt <- NA_real_
  for (x in blk$expr) eval(x, env)
  c(weighted_EN_N = env$weighted_EN_N, EN = env$EN)
}

# Reproduce the wrapper's theta injection using the wrapper's own closure values.
f0_theta_with_weights <- function(wrapper, theta) {
  we <- environment(wrapper)
  needed <- c("w_null", "w_alt", "w_N", "w_EN", "w_total_n", "stopping_structure",
              "normalization_bounds")
  miss <- needed[!vapply(needed, exists, logical(1), envir = we, inherits = FALSE)]
  if (length(miss)) stop("wrapper closure lacks: ", paste(miss, collapse = ", "))
  out <- c(as.list(theta), list(w_null = we$w_null, w_alt = we$w_alt, w_N = we$w_N,
                                w_EN = we$w_EN, w_total_n = we$w_total_n,
                                stopping_structure = we$stopping_structure))
  if (!is.null(we$normalization_bounds)) out <- c(out, we$normalization_bounds)
  out
}

# ---------------------------------------------------------------------------
# Helpers
# ---------------------------------------------------------------------------

constraints_df <- function(cl) {
  # F0 constraint list: name -> c("ge"|"le", value)
  dir_map <- c(ge = ">=", le = "<=")
  nm <- names(cl)
  df <- data.frame(metric = nm,
                   dir = unname(dir_map[vapply(cl, `[`, "", 1)]),
                   bound = vapply(cl, function(z) as.numeric(z[2]), numeric(1)),
                   stringsAsFactors = FALSE, row.names = NULL)
  if (anyNA(df$dir)) stop("unknown constraint direction in F0 constraint list")
  df
}

bounds_df <- function(bl) {
  data.frame(name = names(bl),
             lower = vapply(bl, function(z) as.numeric(z[1]), numeric(1)),
             upper = vapply(bl, function(z) as.numeric(z[2]), numeric(1)),
             stringsAsFactors = FALSE, row.names = NULL)
}

# Visit the children of a call/expression/pairlist, skipping empty arguments (x[, 1]).
walk_children <- function(e, fn, skip_first = FALSE) {
  idx <- seq_along(e)
  if (skip_first) idx <- idx[-1]
  for (i in idx) if (!identical(e[[i]], quote(expr = ))) fn(e[[i]])
}

f0_integer_param_vector <- function() {
  # The auto-detect vector inside F0 run_three_stage_warmstart() (warmstart_core.R),
  # which production used because the scenario objects carry no integer_params.
  f <- file.path(PILOT_F0_DIR, "R/warmstart_core.R")
  ex <- parse(f, keep.source = FALSE)
  found <- NULL
  walk <- function(e) {
    if (is.call(e)) {
      if (identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name("common_integer_params"))) {
        found <<- c(found, list(e[[3]]))
      }
      walk_children(e, walk, skip_first = TRUE)
    } else if (is.expression(e) || is.pairlist(e) || is.list(e)) walk_children(e, walk)
  }
  walk(ex)
  if (length(found) != 1) stop("expected one common_integer_params assignment in F0, found ", length(found))
  eval(found[[1]], baseenv())
}

validate_problem <- function(p) {
  if (!is.list(p)) stop("problem must be a list")
  miss <- setdiff(PILOT_PROBLEM_FIELDS, names(p))
  if (length(miss)) stop("problem lacks required field(s): ", paste(miss, collapse = ", "))
  nulls <- PILOT_PROBLEM_FIELDS[vapply(PILOT_PROBLEM_FIELDS, function(k) is.null(p[[k]]), logical(1))]
  if (length(nulls)) stop("problem field(s) NULL: ", paste(nulls, collapse = ", "))
  if (!is.data.frame(p$bounds) || !identical(names(p$bounds), c("name", "lower", "upper"))) {
    stop("bounds must be a data.frame name/lower/upper")
  }
  if (!identical(p$bounds$name, p$param_names)) stop("bounds$name must equal param_names in order")
  if (!all(p$integer_params %in% p$param_names)) stop("integer_params not all in param_names")
  for (k in c("constraints_nominal", "constraints_search")) {
    d <- p[[k]]
    if (!is.data.frame(d) || !identical(names(d), c("metric", "dir", "bound")) ||
        !all(d$metric %in% c("power", "type1")) || !all(d$dir %in% c(">=", "<="))) {
      stop(k, " must be a data.frame metric/dir/bound over power/type1")
    }
  }
  if (!is.function(p$simulate) || !is.function(p$exact_oc)) stop("simulate/exact_oc must be functions")
  if (!isTRUE(p$minimize)) stop("minimize must be TRUE")
  invisible(TRUE)
}

pilot_problem_ids <- function() {
  c("P-SA", "P-TUNE-SA", paste0("P-SIM-X-", c(3, 6, 11)), paste0("P-SIM-MC-", c(3, 6, 11)),
    "P-TUNE-SIM", "P-B", "P-TUNE-B")
}

# Problems whose simulator is an F0 evolveTrial wrapper run through F0 run_three_stage_warmstart()
# for BATON (one end-of-search checkpoint, certification in its own 19-worker job): the pilot's
# single-arm pair and E2's between-arm pair. For "P-SA"/"P-TUNE-SA" this is exactly the former
# `id %in% c("P-SA", "P-TUNE-SA")` test.
pilot_is_f0_problem <- function(id) id %in% c("P-SA", "P-TUNE-SA", "P-B", "P-TUNE-B")

pilot_problem <- function(id, workers) {
  if (missing(id) || missing(workers)) stop("pilot_problem(id, workers): both arguments required")
  if (!id %in% pilot_problem_ids()) stop("unknown problem id: ", id)
  if (length(workers) != 1 || is.na(workers) || workers != as.integer(workers) || workers < 1) {
    stop("workers must be a positive integer")
  }
  workers <- as.integer(workers)
  p <- if (id %in% c("P-SA", "P-TUNE-SA")) make_sa_problem(id, workers) else
    if (id %in% c("P-B", "P-TUNE-B")) make_b_problem(id, workers) else make_simon_problem(id, workers)
  validate_problem(p)
  p
}

# ---------------------------------------------------------------------------
# P-SA and P-TUNE-SA
# ---------------------------------------------------------------------------

f0_parse_singlearm <- function(workers) {
  key <- paste0("sc_", workers)
  if (!is.null(.pilot_f0[[key]])) return(.pilot_f0[[key]])
  f0_load_singlearm()
  # The wrapper caches its worker count from SLURM_CPUS_PER_TASK when built (F0
  # detect_num_workers()); set it to `workers` for the build, then restore.
  old <- Sys.getenv("SLURM_CPUS_PER_TASK", unset = NA)
  Sys.setenv(SLURM_CPUS_PER_TASK = as.character(workers))
  on.exit(if (is.na(old)) Sys.unsetenv("SLURM_CPUS_PER_TASK") else Sys.setenv(SLURM_CPUS_PER_TASK = old),
          add = TRUE)
  sc <- with_f0_wd(suppressMessages(suppressWarnings(
    parse_warmstart_scenarios("scenarios/cohortB_singlearm_production.csv", verbose = FALSE))))
  .pilot_f0[[key]] <- sc
  sc
}

make_sa_problem <- function(id, workers) {
  scen_id <- c("P-SA" = "cohortA_admissible_fut", "P-TUNE-SA" = "cohortA_H0_fut")[[id]]
  sc <- f0_parse_singlearm(workers)
  ids <- vapply(sc, function(s) s$scenario_id %||% NA_character_, "")
  if (sum(ids == scen_id) != 1) stop("scenario ", scen_id, " not found exactly once in F0 CSV")
  spec <- sc[[which(ids == scen_id)]]
  wrapper <- spec$wrapper
  we <- environment(wrapper)
  if (!identical(as.integer(we$cached_num_workers), workers)) {
    stop("F0 wrapper cached ", we$cached_num_workers, " workers, requested ", workers)
  }
  if (!identical(attr(wrapper, "trial_type"), "single_arm")) stop("not a single-arm wrapper")
  bounds <- bounds_df(spec$bounds_stage1)
  int_params <- intersect(f0_integer_param_vector(), names(spec$bounds_stage1))
  fid <- spec$fidelity_levels
  if (!identical(unname(fid[c("low", "high")]), c(3000, 10000))) {
    stop("F0 fidelity map is not low=3000/high=10000: ", paste(names(fid), fid, collapse = " "))
  }
  if (!identical(unname(we$fidelity_levels[c("low", "high")]), c(3000, 10000))) {
    stop("wrapper fidelity_levels differ from the spec fidelity_levels")
  }
  objective_name <- spec$objective
  if (!identical(objective_name, "weighted_EN_N")) stop("F0 objective is ", objective_name)

  # Search constraints from the stored cold-start run (plan 3.2). The P-SA run is the
  # source; P-TUNE-SA uses its own stored run, asserted equal (manifest: "as P-SA").
  stored_path <- gsub("cohortA_admissible_fut", scen_id, PILOT_PSA_STORED, fixed = TRUE)
  stored <- readRDS(stored_path)
  cs <- constraints_df(stored$fit_stage1$constraints)
  if (!identical(cs$metric, c("power", "type1")) ||
      !identical(round(cs$bound, 4), c(0.8115, 0.0885))) {
    stop("stored search constraints are not power 0.8115 / type1 0.0885: ",
         paste(cs$metric, cs$bound, collapse = "; "))
  }
  if (!isTRUE(all.equal(stored$fit_stage1$bounds, spec$bounds_stage1))) {
    stop("stored fit_stage1$bounds differ from the F0 scenario config bounds")
  }
  cn <- constraints_df(spec$constraints)

  simulate <- function(theta, R, seed) {
    fl <- names(fid)[fid == R]
    if (length(fl) != 1) stop("R = ", R, " has no F0 fidelity label (", paste(names(fid), fid, collapse = ", "), ")")
    res <- with_f0_wd(wrapper(as.list(theta), fidelity = fl, seed = seed))
    convert(res, theta)
  }

  # F0 wrapper result -> harness output row. Shared by simulate() and the BATON
  # logging decorator (opt_baton.R), so both ledgers convert identically. No RNG use.
  convert <- function(res, theta) {
    m <- if (is.list(res) && !is.null(res$metrics)) res$metrics else res
    v <- attr(m, "variance")
    nrep <- attr(m, "n_rep")
    if (is.null(nrep)) nrep <- NA_integer_
    obj <- unname(m[[objective_name]])
    # objective SE by the delta method through the F0 objective block (linear in EN
    # except where F0 clamps): slope = d weighted_EN_N / d EN, times sqrt(Var(EN)).
    obj_se <- NA_real_
    if (!is.null(v) && is.finite(v[["EN"]]) && is.finite(m[["EN_null"]])) {
      tw <- f0_theta_with_weights(wrapper, theta)
      h <- 1e-3
      a <- f0_objective(tw, m[["EN_null"]] + h, m[["EN_alt"]] + h)
      b <- f0_objective(tw, m[["EN_null"]] - h, m[["EN_alt"]] - h)
      slope <- unname((a["weighted_EN_N"] - b["weighted_EN_N"]) / (a["EN"] - b["EN"]))
      obj_se <- abs(slope) * sqrt(v[["EN"]])
      # cross-check: F0 objective block reproduces the simulator's own objective
      chk <- f0_objective(tw, m[["EN_null"]], m[["EN_alt"]])[["weighted_EN_N"]]
      if (is.finite(obj) && abs(chk - obj) > 1e-9) {
        stop("F0 objective block (", chk, ") disagrees with simulator objective (", obj, ")")
      }
    }
    data.frame(objective = obj, power = unname(m[["power"]]), type1 = unname(m[["type1"]]),
               power_se = if (is.null(v)) NA_real_ else sqrt(unname(v[["power"]])),
               type1_se = if (is.null(v)) NA_real_ else sqrt(unname(v[["type1"]])),
               objective_se = obj_se, n_rep = as.integer(nrep),
               EN_null = unname(m[["EN_null"]]), EN_alt = unname(m[["EN_alt"]]))
  }

  list(id = id, scenario_id = scen_id, param_names = bounds$name, bounds = bounds,
       integer_params = int_params, objective_name = objective_name, minimize = TRUE,
       constraints_nominal = cn, constraints_search = cs,
       R_search = 3000L, R_rescreen = 10000L, R_cert = 10000L, cert_seeds = 9001:9005,
       simulate = simulate,
       exact_oc = function(theta) stop("exact_oc is not available for ", id),
       mode = "mc", workers = workers, wrapper = wrapper, spec = spec, convert = convert,
       fidelity_levels = fid, stored_run = stored_path, f0_sha = PILOT_F0_SHA)
}

# ---------------------------------------------------------------------------
# P-B and P-TUNE-B (E2 manifest Section 2): between-arm Doublet vs Triplet, HR 0.67
# ---------------------------------------------------------------------------
# Built exactly as make_sa_problem() builds P-SA, from the F0 multi-arm CSV
# (scenarios/cohortB_multiarm_production.csv at 1863cecb) and the stored cold-start run, with the
# manifest Section 2 values asserted (bounds, integer coordinates, weights, search buffer). The
# between-arm wrapper calls the same F0 sim_fun_evolveTrial_unified() objective block as the
# single-arm wrapper, so convert() is the P-SA conversion unchanged (same body, own closure).

f0_parse_multiarm <- function(workers) {
  key <- paste0("ma_", workers)
  if (!is.null(.pilot_f0[[key]])) return(.pilot_f0[[key]])
  f0_load_singlearm()            # sources F0 R/scenario_parser.R (handles every trial_type)
  old <- Sys.getenv("SLURM_CPUS_PER_TASK", unset = NA)
  Sys.setenv(SLURM_CPUS_PER_TASK = as.character(workers))
  on.exit(if (is.na(old)) Sys.unsetenv("SLURM_CPUS_PER_TASK") else Sys.setenv(SLURM_CPUS_PER_TASK = old),
          add = TRUE)
  sc <- with_f0_wd(suppressMessages(suppressWarnings(
    parse_warmstart_scenarios("scenarios/cohortB_multiarm_production.csv", verbose = FALSE))))
  .pilot_f0[[key]] <- sc
  sc
}

make_b_problem <- function(id, workers) {
  scen_id <- c("P-B" = "doublet_triplet_admissible_fut", "P-TUNE-B" = "doublet_triplet_H0_fut")[[id]]
  sc <- f0_parse_multiarm(workers)
  ids <- vapply(sc, function(s) s$scenario_id %||% NA_character_, "")
  if (sum(ids == scen_id) != 1) stop("scenario ", scen_id, " not found exactly once in the F0 multi-arm CSV")
  spec <- sc[[which(ids == scen_id)]]
  wrapper <- spec$wrapper
  we <- environment(wrapper)
  if (!identical(as.integer(we$cached_num_workers), workers)) {
    stop("F0 wrapper cached ", we$cached_num_workers, " workers, requested ", workers)
  }
  if (!identical(attr(wrapper, "trial_type"), "multi_arm")) stop("not a multi-arm (between-arm) wrapper")
  bounds <- bounds_df(spec$bounds_stage1)
  int_params <- intersect(f0_integer_param_vector(), names(spec$bounds_stage1))
  # Manifest Section 2: 9 searched coordinates (margin kept), 3 integers, bounds as the stored run.
  mb <- PILOT_PB_MANIFEST_BOUNDS[match(bounds$name, PILOT_PB_MANIFEST_BOUNDS$name), ]
  if (nrow(bounds) != 9L || anyNA(mb$name) || !setequal(bounds$name, PILOT_PB_MANIFEST_BOUNDS$name) ||
      !isTRUE(all.equal(unname(bounds$lower), unname(mb$lower))) ||
      !isTRUE(all.equal(unname(bounds$upper), unname(mb$upper)))) {
    stop("F0 ", scen_id, " stage-1 bounds differ from E2 manifest Section 2: ",
         paste(sprintf("%s [%g, %g]", bounds$name, bounds$lower, bounds$upper), collapse = "; "))
  }
  if (!setequal(int_params, PILOT_PB_MANIFEST_INTEGERS)) {
    stop("F0 integer coordinates ", paste(int_params, collapse = ","), " differ from the manifest (total_n, ev, n_intervals)")
  }
  fid <- spec$fidelity_levels
  if (!identical(unname(fid[c("low", "high")]), c(3000, 10000))) {
    stop("F0 fidelity map is not low=3000/high=10000: ", paste(names(fid), fid, collapse = " "))
  }
  if (!identical(unname(we$fidelity_levels[c("low", "high")]), c(3000, 10000))) {
    stop("wrapper fidelity_levels differ from the spec fidelity_levels")
  }
  objective_name <- spec$objective
  if (!identical(objective_name, "weighted_EN_N")) stop("F0 objective is ", objective_name)
  if (id == "P-B" && !(isTRUE(all.equal(we$w_N, 0.5)) && isTRUE(all.equal(we$w_null, 1)) &&
                       isTRUE(all.equal(we$w_alt, 0)))) {
    stop("P-B weights w_N/w_null/w_alt = ", we$w_N, "/", we$w_null, "/", we$w_alt, ", manifest 0.5/1/0")
  }

  stored_path <- gsub("doublet_triplet_admissible_fut", scen_id, PILOT_PB_STORED, fixed = TRUE)
  stored <- readRDS(stored_path)
  cs <- constraints_df(stored$fit_stage1$constraints)
  if (!identical(cs$metric, c("power", "type1")) ||
      !identical(round(cs$bound, 4), c(0.8115, 0.0885))) {
    stop("stored search constraints are not power 0.8115 / type1 0.0885: ",
         paste(cs$metric, cs$bound, collapse = "; "))
  }
  if (!isTRUE(all.equal(stored$fit_stage1$bounds, spec$bounds_stage1))) {
    stop("stored fit_stage1$bounds differ from the F0 scenario config bounds")
  }
  cn <- constraints_df(spec$constraints)
  if (!identical(cn$metric, c("power", "type1")) || !identical(cn$bound, c(0.8, 0.1))) {
    stop("F0 nominal constraints are not power >= 0.80 / type1 <= 0.10")
  }

  simulate <- function(theta, R, seed) {
    fl <- names(fid)[fid == R]
    if (length(fl) != 1) stop("R = ", R, " has no F0 fidelity label (", paste(names(fid), fid, collapse = ", "), ")")
    res <- with_f0_wd(wrapper(as.list(theta), fidelity = fl, seed = seed))
    convert(res, theta)
  }

  # F0 wrapper result -> harness output row (body identical to make_sa_problem()'s convert()).
  convert <- function(res, theta) {
    m <- if (is.list(res) && !is.null(res$metrics)) res$metrics else res
    v <- attr(m, "variance")
    nrep <- attr(m, "n_rep")
    if (is.null(nrep)) nrep <- NA_integer_
    obj <- unname(m[[objective_name]])
    obj_se <- NA_real_
    if (!is.null(v) && is.finite(v[["EN"]]) && is.finite(m[["EN_null"]])) {
      tw <- f0_theta_with_weights(wrapper, theta)
      h <- 1e-3
      a <- f0_objective(tw, m[["EN_null"]] + h, m[["EN_alt"]] + h)
      b <- f0_objective(tw, m[["EN_null"]] - h, m[["EN_alt"]] - h)
      slope <- unname((a["weighted_EN_N"] - b["weighted_EN_N"]) / (a["EN"] - b["EN"]))
      obj_se <- abs(slope) * sqrt(v[["EN"]])
      chk <- f0_objective(tw, m[["EN_null"]], m[["EN_alt"]])[["weighted_EN_N"]]
      if (is.finite(obj) && abs(chk - obj) > 1e-9) {
        stop("F0 objective block (", chk, ") disagrees with simulator objective (", obj, ")")
      }
    }
    data.frame(objective = obj, power = unname(m[["power"]]), type1 = unname(m[["type1"]]),
               power_se = if (is.null(v)) NA_real_ else sqrt(unname(v[["power"]])),
               type1_se = if (is.null(v)) NA_real_ else sqrt(unname(v[["type1"]])),
               objective_se = obj_se, n_rep = as.integer(nrep),
               EN_null = unname(m[["EN_null"]]), EN_alt = unname(m[["EN_alt"]]))
  }

  list(id = id, scenario_id = scen_id, param_names = bounds$name, bounds = bounds,
       integer_params = int_params, objective_name = objective_name, minimize = TRUE,
       constraints_nominal = cn, constraints_search = cs,
       R_search = 3000L, R_rescreen = 10000L, R_cert = 10000L, cert_seeds = 9001:9005,
       simulate = simulate,
       exact_oc = function(theta) stop("exact_oc is not available for ", id),
       mode = "mc", workers = workers, wrapper = wrapper, spec = spec, convert = convert,
       fidelity_levels = fid, stored_run = stored_path, f0_sha = PILOT_F0_SHA,
       # BATON on P-B: F0 run_three_stage_warmstart() on the multi-arm CSV, n_init 90 as the stored
       # P-B run (config/recal_nosnap.yml:22; manifest Sections 3 and 11); asserted by gate G2.
       f0_csv = "scenarios/cohortB_multiarm_production.csv", trial_type = "multi_arm", baton_n_init = 90L)
}

# ---------------------------------------------------------------------------
# Simon problems
# ---------------------------------------------------------------------------

# Extract the Simon scenario table, BO bounds, constraint template and objective
# from the parse tree of the F0 validation script without running it.
f0_simon_config <- function() {
  if (!is.null(.pilot_f0$simon_cfg)) return(.pilot_f0$simon_cfg)
  f <- file.path(PILOT_F0_DIR, "scripts/run_multiscenario_simon_validation.R")
  ex <- parse(f, keep.source = FALSE)
  hits <- list(simon_scenarios = list(), bounds = list(), constraints = list(), bo_call = list())
  walk <- function(e) {
    if (is.call(e)) {
      if (identical(e[[1]], as.name("<-")) && is.name(e[[2]])) {
        lhs <- as.character(e[[2]])
        if (lhs %in% c("simon_scenarios", "bounds", "constraints") && is.call(e[[3]]) &&
            as.character(e[[3]][[1]]) %in% c("data.frame", "list")) {
          hits[[lhs]] <<- c(hits[[lhs]], list(e[[3]]))
        }
      }
      if (identical(e[[1]], as.name("bo_calibrate"))) hits$bo_call <<- c(hits$bo_call, list(e))
      walk_children(e, walk, skip_first = TRUE)
    } else if (is.expression(e) || is.pairlist(e) || is.list(e)) walk_children(e, walk)
  }
  walk(ex)
  for (k in names(hits)) if (length(hits[[k]]) != 1) stop("F0 Simon script: expected one '", k, "', found ", length(hits[[k]]))
  scen <- eval(hits$simon_scenarios[[1]], baseenv())
  bounds <- eval(hits$bounds[[1]], baseenv())
  bo <- as.list(hits$bo_call[[1]])
  objective <- eval(bo$objective, baseenv())
  cfg <- list(scenarios = scen, bounds = bounds, constraints_expr = hits$constraints[[1]],
              objective = objective, md5 = unname(tools::md5sum(f)))
  .pilot_f0$simon_cfg <- cfg
  cfg
}

# Map BO theta (eff, fut, n1, n_max) to the Simon design (n1, r1, n_max, r) using the
# F0 sim_fun_binary_bo() body unchanged: its call to sim_fun_binary() is redirected
# to a capture stub in a private environment.
f0_simon_design <- function(theta, p0, p1) {
  f0_load_simon()
  if (is.null(.pilot_f0$simon_map)) {
    cap <- new.env(parent = .pilot_f0$simon)
    cap$sim_fun_binary <- function(theta, ...) {
      assign("captured", theta, envir = cap)
      c(power = NA_real_)
    }
    mapper <- .pilot_f0$simon$sim_fun_binary_bo
    environment(mapper) <- cap
    .pilot_f0$simon_map <- list(fn = mapper, env = cap)
  }
  mm <- .pilot_f0$simon_map
  mm$env$captured <- NULL
  suppressWarnings(mm$fn(as.list(theta), p0 = p0, p1 = p1, fidelity = "exact", seed = NULL))
  d <- mm$env$captured
  if (is.null(d)) stop("Simon design capture failed")
  d
}

make_simon_problem <- function(id, workers) {
  if (workers != 1L) stop("Simon problems are serial; workers must be 1 (got ", workers, ")")
  cfg <- f0_simon_config()
  f0_load_simon()
  mode <- if (grepl("^P-SIM-X-", id)) "exact" else "mc"
  sid <- if (id == "P-TUNE-SIM") 5L else as.integer(sub(".*-", "", id))
  scen <- cfg$scenarios[cfg$scenarios$scenario_id == sid, ]
  if (nrow(scen) != 1) stop("Simon scenario ", sid, " not found")
  p0 <- scen$p0; p1 <- scen$p1
  cl <- eval(cfg$constraints_expr, list(scen = scen), baseenv())
  cn <- constraints_df(cl)
  bounds <- bounds_df(cfg$bounds)
  if (!identical(cfg$objective, "EN")) stop("F0-SIMON objective is ", cfg$objective)
  benv <- .pilot_f0$simon

  exact_oc <- function(theta) {
    oc <- benv$sim_fun_binary_bo(as.list(theta), p0 = p0, p1 = p1, fidelity = "exact", seed = NULL)
    data.frame(objective = unname(oc[["EN"]]), power = unname(oc[["power"]]),
               type1 = unname(oc[["type1"]]), EN_null = unname(oc[["EN_null"]]))
  }
  simulate_exact <- function(theta, R, seed) {
    if (!identical(as.integer(R), 0L)) stop("exact mode has no replicates; R must be 0")
    e <- exact_oc(theta)
    # F0 returns all-NA exactly when the mapped design is invalid (n1 >= n_max, or n1 < 1).
    inv <- is.na(e$power) && is.na(e$type1) && is.na(e$objective)
    data.frame(objective = e$objective, power = e$power, type1 = e$type1,
               power_se = 0, type1_se = 0, objective_se = NA_real_, n_rep = 0L,
               invalid_design = inv)
  }
  simulate_mc <- function(theta, R, seed) {
    R <- as.integer(R)
    if (is.na(R) || R < 1) stop("R must be a positive integer")
    d <- f0_simon_design(theta, p0, p1)
    # Validity exactly as the F0 exact path decides it (NA outputs when n1 >= n_max).
    ex <- benv$sim_fun_binary(d, p0 = p0, p1 = p1, fidelity = "exact")
    if (is.na(ex[["power"]])) {
      return(data.frame(objective = NA_real_, power = NA_real_, type1 = NA_real_, power_se = NA_real_,
                        type1_se = NA_real_, objective_se = NA_real_, n_rep = R, invalid_design = TRUE))
    }
    n1 <- unname(d[["n1"]]); n_max <- unname(d[["n_max"]])
    set.seed(seed)
    mc <- benv$simulate_binary_mc(n1, n_max - n1, unname(d[["r1"]]), unname(d[["r"]]), p0, p1, R)
    data.frame(objective = mc$EN_null, power = mc$power, type1 = mc$type1,
               power_se = sqrt(mc$var_power), type1_se = sqrt(mc$var_type1),
               objective_se = sqrt(mc$var_EN_null), n_rep = R, invalid_design = FALSE)
  }
  # MC mode: R = 3,000 search, 10,000 re-screen and certification (manifest L3, Section 6).
  # Exact mode has no replicates (manifest 4.4 Simon exact-mode exception): R = 0.
  R <- if (mode == "exact") c(0L, 0L, 0L) else c(3000L, 10000L, 10000L)
  list(id = id, simon_scenario = sid, p0 = p0, p1 = p1, param_names = bounds$name, bounds = bounds,
       # F0 sim_fun_binary_bo() applies as.integer(round()) to n1 and n_max; the
       # harness requires comparators to submit them as integers.
       integer_params = c("n1", "n_max"),
       objective_name = "EN", minimize = TRUE,
       constraints_nominal = cn, constraints_search = cn,
       R_search = R[1], R_rescreen = R[2], R_cert = R[3], cert_seeds = 9001:9005,
       simulate = if (mode == "exact") simulate_exact else simulate_mc,
       exact_oc = exact_oc, mode = mode, workers = workers, f0_sha = PILOT_F0_SHA)
}

# ---------------------------------------------------------------------------
# Breakage 18: recompute the stored P-SA objective with the F0 objective block
# ---------------------------------------------------------------------------
# For every row of the stored history, rebuild theta (design params + the wrapper's
# injected weights and normalization bounds) and evaluate the F0 block on the
# stored EN_null/EN_alt. Returns counts of rows whose recomputed objective matches
# the stored `objective` (and `weighted_EN_N`) to `tol`.
psa_objective_recompute <- function(problem, history = c("fit_stage1", "history_combined"),
                                    tol = 1e-9, theta_override = NULL) {
  history <- match.arg(history)
  st <- readRDS(problem$stored_run)
  h <- if (history == "fit_stage1") st$fit_stage1$history else st$history_combined
  if (is.null(h) || nrow(h) == 0) stop("stored history empty")
  # theta and metrics are read from the list columns, which every row carries
  # (the flat columns are NA on the re-screen rows of history_combined).
  if (!all(c("theta", "metrics", "objective") %in% names(h))) stop("stored history lacks theta/metrics/objective")
  rec <- stored_w <- numeric(nrow(h))
  for (i in seq_len(nrow(h))) {
    th <- as.list(h$theta[[i]]); m <- as.list(h$metrics[[i]])
    if (!setequal(names(th), problem$param_names)) stop("stored theta names differ from param_names at row ", i)
    tw <- f0_theta_with_weights(problem$wrapper, th[problem$param_names])
    if (!is.null(theta_override)) tw[names(theta_override)] <- theta_override
    rec[i] <- f0_objective(tw, m$EN_null, m$EN_alt)[["weighted_EN_N"]]
    stored_w[i] <- m$weighted_EN_N
  }
  ok_obj <- abs(rec - h$objective) <= tol
  ok_w <- abs(rec - stored_w) <= tol
  list(history = history, n = nrow(h), match_objective = sum(ok_obj, na.rm = TRUE),
       match_weighted_EN_N = sum(ok_w, na.rm = TRUE), max_abs_diff = max(abs(rec - h$objective)),
       recomputed = rec)
}
