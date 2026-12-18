# Pilot evaluator: the single path from any method to a simulator (harness-build-spec
# Section 2; plan Section 3.3). Breakage items 1, 2, 3, 9, 14, 15, 16.
#
#   evaluate()       one simulator call, theta/seed/R guards, RNG isolation, one ledger row
#   make_eval_fn()   per-run closure with the frozen seed schedule
#   charge_append()  charge-ledger writer (one row per policy x charged item)
#   check_ledger()   invariants over both ledgers

if (!exists("PILOT_ROOT")) {
  source(file.path(if (nzchar(Sys.getenv("PILOT_ROOT"))) Sys.getenv("PILOT_ROOT") else
    "/home/USER/Downloads/adaptive-trial-bo-paper/pilot", "R", "job_header.R"))
}

PILOT_PURPOSES <- c("search", "rescreen", "tuning", "cert", "diag", "report")
# "report" (spec Section 6, PI ruling 2026-10-18): BATON's frozen capture_percentiles_direct()
# call on F0's non-early-exit path. It bypasses the decorator; report_append() writes one row
# per such run (R = verify R, outputs NA) after F0 returns. Never a simulator call by the harness.
PILOT_CHARGE_ITEMS <- c("search", "rescreen", "cert", "tuning_offset", "report")
PILOT_TEST_SEEDS <- 6001:6999
# Seeds reserved for production (spec Section 1 item 15); listed for messages and tests.
PILOT_RESERVED_SEEDS <- list(search = 1001:1005, rescreen_base = 51001:51005, tuning = 8001:8003,
                             cert = 9001:9005, baton_variant = 7001:7005,
                             verification = c(2025:2029, 3025:3029))

.pilot_ev <- new.env(parent = emptyenv())

pilot_results_dir <- function(run_id) {
  if (!is.character(run_id) || length(run_id) != 1 || !nzchar(run_id) || grepl("[/ ]", run_id)) {
    stop("run_id must be a single non-empty string without '/' or spaces")
  }
  d <- file.path(PILOT_RESULTS, run_id)
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  d
}

# ---------------------------------------------------------------------------
# Seed lock (breakage 15)
# ---------------------------------------------------------------------------
# Outside production every simulator seed must come from a test search seed in
# 6001-6999: directly (diag), as search_seed * 1e5 + i (search/tuning), or as
# (search_seed + 50000) * 1000 + j (re-screen). Every reserved production seed and
# its derived seeds fall outside this set and are refused.
pilot_production <- function() identical(Sys.getenv("PILOT_PRODUCTION"), "1")

seed_origin <- function(seed) {
  if (length(seed) != 1 || is.na(seed) || seed != round(seed)) return(NA_real_)
  if (seed %in% PILOT_TEST_SEEDS) return(seed)
  s1 <- seed %/% 1e5; i1 <- seed %% 1e5
  if (s1 %in% PILOT_TEST_SEEDS && i1 >= 1) return(s1)
  s2 <- seed %/% 1000 - 50000; j2 <- seed %% 1000
  if (s2 %in% PILOT_TEST_SEEDS && j2 >= 1) return(s2)
  NA_real_
}

assert_seed_allowed <- function(seed, what = "seed") {
  if (length(seed) != 1 || is.na(seed) || seed != round(seed) || seed < 1 || seed > .Machine$integer.max) {
    stop(what, " must be a single positive integer below 2^31; got ", paste(seed, collapse = ","))
  }
  if (pilot_production()) return(invisible(TRUE))
  if (is.na(seed_origin(seed))) {
    stop(what, " ", format(seed, scientific = FALSE), " is not derived from the test range 6001-6999; ",
         "production seeds need PILOT_PRODUCTION=1")
  }
  invisible(TRUE)
}

sim_seed <- function(purpose, search_seed, index) {
  switch(purpose,
         search = , tuning = , diag = search_seed * 1e5 + index,
         rescreen = (search_seed + 50000) * 1000 + index,
         stop("no derived seed rule for purpose '", purpose, "'"))
}

# ---------------------------------------------------------------------------
# Theta guards (breakage 1, 2)
# ---------------------------------------------------------------------------
assert_theta <- function(problem, theta, check_integer = TRUE) {
  if (is.data.frame(theta)) {
    if (nrow(theta) != 1) stop("theta data.frame must have one row")
    theta <- as.list(theta)
  }
  theta <- as.list(theta)
  nm <- names(theta)
  pn <- problem$param_names
  if (is.null(nm) || any(!nzchar(nm))) stop("theta must be fully named")
  if (anyDuplicated(nm)) stop("theta has duplicated names: ", paste(nm[duplicated(nm)], collapse = ", "))
  miss <- setdiff(pn, nm); extra <- setdiff(nm, pn)
  if (length(miss) || length(extra)) {
    stop("theta names differ from problem$param_names; missing: ", paste(miss, collapse = ", "),
         "; extra: ", paste(extra, collapse = ", "))
  }
  theta <- theta[pn]
  if (any(lengths(theta) != 1)) stop("every theta element must be a scalar")
  v <- vapply(theta, function(z) if (is.numeric(z)) as.numeric(z) else NA_real_, numeric(1))
  if (any(!is.finite(v))) stop("theta has non-numeric or non-finite values: ", paste(pn[!is.finite(v)], collapse = ", "))
  b <- problem$bounds
  out <- v < b$lower | v > b$upper
  if (any(out)) {
    stop("theta outside bounds: ", paste(sprintf("%s=%g [%g, %g]", pn[out], v[out], b$lower[out], b$upper[out]),
                                         collapse = "; "))
  }
  ip <- problem$integer_params
  # BATON pass-through rows record BATON's theta as handed to the F0 simulator (F0-SIMON
  # passes no integer_params, so n1/n_max arrive continuous and F0 rounds internally).
  if (!check_integer) return(as.list(v))
  nonint <- ip[abs(v[ip] - round(v[ip])) > 1e-9]
  if (length(nonint)) stop("integer parameter(s) not integer-valued: ", paste(sprintf("%s=%g", nonint, v[nonint]), collapse = "; "))
  v[ip] <- round(v[ip])
  as.list(v)
}

# ---------------------------------------------------------------------------
# Provenance
# ---------------------------------------------------------------------------
pilot_git_shas <- function() {
  if (!is.null(.pilot_ev$shas)) return(.pilot_ev$shas)
  h <- tryCatch(system2("git", c("-C", PILOT_ROOT, "rev-parse", "HEAD"), stdout = TRUE), error = function(e) NA)
  dirty <- tryCatch(system2("git", c("-C", PILOT_ROOT, "status", "--porcelain", "--", "."), stdout = TRUE),
                    error = function(e) character(0))
  f0 <- tryCatch(system2("git", c("-C", PILOT_F0_DIR, "rev-parse", "HEAD"), stdout = TRUE), error = function(e) NA)
  .pilot_ev$shas <- c(H = paste0(h, if (length(dirty)) "-dirty" else ""), F0 = f0)
  .pilot_ev$shas
}

job_cpus <- function(problem) {
  x <- Sys.getenv("PILOT_JOB_CPUS")
  if (grepl("^[0-9]+$", x)) return(c(cpus = as.integer(x), from_job = 1L))
  c(cpus = as.integer(problem$workers), from_job = 0L)
}

# ---------------------------------------------------------------------------
# Simulation ledger
# ---------------------------------------------------------------------------
ledger_path <- function(run_id) file.path(pilot_results_dir(run_id), "sim_ledger.csv")
charge_path <- function(run_id) file.path(pilot_results_dir(run_id), "charge_ledger.csv")

ledger_state <- function(run_id) {
  st <- .pilot_ev[[paste0("st_", run_id)]]
  if (!is.null(st)) return(st)
  f <- ledger_path(run_id)
  st <- list(n = 0L, cum = 0, keys = character(0))
  if (file.exists(f)) {
    d <- utils::read.csv(f, stringsAsFactors = FALSE)
    if (nrow(d)) st <- list(n = max(d$row_id), cum = max(d$cum_spend), keys = paste(d$purpose, d$eval_index))
  }
  .pilot_ev[[paste0("st_", run_id)]] <- st
  st
}

append_csv_row <- function(row, f) {
  new <- !file.exists(f)
  if (!new) {
    hdr <- strsplit(readLines(f, n = 1), ",")[[1]]
    hdr <- gsub('"', "", hdr)
    if (!identical(hdr, names(row))) stop("ledger columns differ from existing file ", f)
  }
  utils::write.table(row, f, sep = ",", row.names = FALSE, col.names = new, append = !new, qmethod = "double")
}

# passthrough (BATON logging decorator only, opt_baton.R): the simulator was already
# called by the decorator, which hands over list(out = one-row output data.frame or NULL,
# wall_s, error = condition or NULL, allowed_R). evaluate() then only validates and
# writes the row: no simulator call, no RNG save/restore (rng_isolate must be FALSE).
# The seed is BATON's internal seed (spec Section 4 item 4) and is recorded, not locked;
# the lock is applied to search_seed instead. theta is recorded as BATON passed it.
#
# Invalid designs (coordinator ruling on A1 mismatch 1): a simulator output row with
# invalid_design = TRUE and all-NA (objective, power, type1) is F0's own "design not
# defined" answer (Simon n1 >= n_max). It is flagged invalid_design = TRUE, NOT error_flag;
# it counts as an evaluation and is charged at R like any other row; its NA outputs make
# it search-infeasible (violation() gives Inf). All-NA WITHOUT the flag stays an error.
evaluate <- function(problem, theta, R, seed, method, run_id, purpose, eval_index, rng_isolate = TRUE,
                     search_seed = NA_integer_, passthrough = NULL) {
  validate_problem(problem)
  if (!purpose %in% PILOT_PURPOSES) stop("purpose must be one of ", paste(PILOT_PURPOSES, collapse = ", "))
  if (!is.character(method) || length(method) != 1 || !nzchar(method)) stop("method required")
  if (length(eval_index) != 1 || is.na(eval_index) || eval_index != round(eval_index) || eval_index < 1) {
    stop("eval_index must be a positive integer")
  }
  if (length(R) != 1 || is.na(R) || R != round(R) || R < 0) stop("R must be a non-negative integer")
  R <- as.integer(R)
  if (problem$mode == "exact" && R != 0L) stop("exact-mode problem: R must be 0")
  if (problem$mode != "exact" && R < 1L) stop("Monte Carlo problem: R must be positive")
  pt <- !is.null(passthrough)
  is_report <- identical(purpose, "report")
  if (is_report && !(pt && isTRUE(passthrough$report))) stop("purpose 'report' rows are written only by report_append()")
  if (pt && isTRUE(passthrough$report) && !is_report) stop("passthrough$report requires purpose 'report'")
  if (pt) {
    if (rng_isolate) stop("BATON pass-through rows must use rng_isolate = FALSE")
    if (!all(c("out", "wall_s", "error", "allowed_R") %in% names(passthrough))) {
      stop("passthrough must be list(out, wall_s, error, allowed_R)")
    }
    allowed_R <- unique(as.integer(passthrough$allowed_R))
  } else {
    allowed_R <- unique(as.integer(c(problem$R_search, problem$R_rescreen, problem$R_cert)))
  }
  if (!R %in% allowed_R) stop("R = ", R, " is not one of the problem's R values (", paste(allowed_R, collapse = ", "), ")")
  if (pt) {
    assert_seed_allowed(search_seed, "search_seed")
  } else if (problem$mode == "exact") {
    if (!is.null(seed) && !is.na(seed)) assert_seed_allowed(seed)
  } else {
    assert_seed_allowed(seed)
  }
  th <- assert_theta(problem, theta, check_integer = !pt)
  st <- ledger_state(run_id)
  key <- paste(purpose, eval_index)
  if (key %in% st$keys) stop("duplicate (purpose, eval_index) in run ", run_id, ": ", key)

  # RNG isolation (breakage 14): comparators get their stream back untouched.
  had_seed <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  saved <- if (had_seed) get(".Random.seed", envir = globalenv()) else NULL
  nwarn <- 0L
  if (pt) {
    res <- if (!is.null(passthrough$error)) passthrough$error else passthrough$out
    wall <- as.numeric(passthrough$wall_s)
  } else {
    t0 <- Sys.time()
    res <- tryCatch(
      withCallingHandlers(problem$simulate(th, R, seed),
                          warning = function(w) { nwarn <<- nwarn + 1L; invokeRestart("muffleWarning") }),
      error = function(e) e)
    wall <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  }
  if (rng_isolate) {
    if (had_seed) assign(".Random.seed", saved, envir = globalenv())
    else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) rm(".Random.seed", envir = globalenv())
  }

  err <- NA_character_
  invalid <- FALSE
  out <- as.list(stats::setNames(rep(NA_real_, length(PILOT_OUTPUT_COLS)), PILOT_OUTPUT_COLS))
  if (is_report) {
    # Frozen F0 reporting call: no outputs reach the harness; its replicates are charged at R.
    out$n_rep <- R
  } else if (inherits(res, "error")) {
    err <- paste("simulator error:", conditionMessage(res))
  } else if (!is.data.frame(res) || nrow(res) != 1 || !all(PILOT_OUTPUT_COLS %in% names(res))) {
    err <- "simulator output is not a one-row data.frame with the required columns"
  } else {
    out <- as.list(res[1, PILOT_OUTPUT_COLS])
    core <- unlist(out[c("objective", "power", "type1")])
    flagged_invalid <- "invalid_design" %in% names(res) && isTRUE(as.logical(res$invalid_design[1]))
    if (flagged_invalid && !all(is.na(core))) {
      err <- "invalid_design flagged but outputs are not all NA"
    } else if (flagged_invalid && (is.na(out$n_rep) || as.integer(out$n_rep) != R)) {
      err <- sprintf("invalid design: returned n_rep %s != R %d", format(out$n_rep), R)
    } else if (flagged_invalid) {
      invalid <- TRUE
    } else if (all(is.na(core))) {
      err <- "all-NA output (objective, power, type1)"
    } else if (anyNA(core)) {
      err <- paste("partial NA output:", paste(names(core)[is.na(core)], collapse = ", "))
    } else if (is.na(out$n_rep) || as.integer(out$n_rep) != R) {
      err <- sprintf("returned n_rep %s != R %d", format(out$n_rep), R)
    }
  }
  flag <- !is.na(err)
  if (flag) out[c("objective", "power", "type1", "power_se", "type1_se", "objective_se")] <- NA_real_

  # Errors are charged at R, never refunded.
  st$n <- st$n + 1L
  st$cum <- st$cum + R
  st$keys <- c(st$keys, key)
  .pilot_ev[[paste0("st_", run_id)]] <- st
  cp <- job_cpus(problem)
  sh <- pilot_git_shas()
  row <- data.frame(
    row_id = st$n, run_id = run_id, method = method, problem = problem$id,
    search_seed = search_seed, eval_index = as.integer(eval_index), purpose = purpose,
    R = R, seed = if (is.null(seed)) NA_real_ else seed,
    stats::setNames(as.data.frame(th), paste0("theta_", names(th))),
    objective = out$objective, power = out$power, type1 = out$type1,
    power_se = out$power_se, type1_se = out$type1_se, objective_se = out$objective_se,
    n_rep = if (is.null(out$n_rep)) NA_integer_ else as.integer(out$n_rep),
    error_flag = flag, invalid_design = invalid, error_msg = if (flag) err else "", n_warnings = nwarn,
    wall_s = wall, cpus = unname(cp["cpus"]), cpus_from_job = unname(cp["from_job"]),
    worker_count = problem$workers, alloc_core_s = wall * unname(cp["cpus"]),
    port = Sys.getenv("R_PARALLEL_PORT"), host = Sys.info()[["nodename"]],
    git_sha_H = sh[["H"]], git_sha_F0 = sh[["F0"]],
    timestamp = format(Sys.time(), "%Y-%m-%dT%H:%M:%OS3%z"),
    cum_spend = st$cum, rng_isolate = rng_isolate,
    stringsAsFactors = FALSE, check.names = FALSE)
  append_csv_row(row, ledger_path(run_id))
  data.frame(objective = out$objective, power = out$power, type1 = out$type1,
             power_se = out$power_se, type1_se = out$type1_se, objective_se = out$objective_se,
             n_rep = row$n_rep, error_flag = flag, invalid_design = invalid, error_msg = row$error_msg,
             row_id = st$n, cum_spend = st$cum, stringsAsFactors = FALSE)
}

# ---------------------------------------------------------------------------
# Per-run evaluation closure
# ---------------------------------------------------------------------------
make_eval_fn <- function(problem, method, run_id, search_seed, purpose = "search", rng_isolate = TRUE) {
  validate_problem(problem)
  if (!purpose %in% c("search", "rescreen", "tuning", "diag")) {
    stop("make_eval_fn: purpose '", purpose, "' not supported; certification calls evaluate() with ",
         "problem$cert_seeds directly")
  }
  if (length(search_seed) != 1 || is.na(search_seed) || search_seed != round(search_seed)) {
    stop("search_seed must be a single integer")
  }
  if (!pilot_production() && !search_seed %in% PILOT_TEST_SEEDS) {
    stop("search_seed ", search_seed, " outside the test range 6001-6999; production needs PILOT_PRODUCTION=1")
  }
  R <- if (purpose == "rescreen") problem$R_rescreen else problem$R_search
  # Continue the run's counter for this purpose if the ledger already has rows.
  idx <- 0L
  seed_idx <- 0L
  f <- ledger_path(run_id)
  if (file.exists(f)) {
    d <- utils::read.csv(f, stringsAsFactors = FALSE)
    d <- d[d$purpose == purpose, , drop = FALSE]
    if (nrow(d)) idx <- max(d$eval_index)
    if (purpose == "rescreen" && nrow(d)) {
      base <- (search_seed + 50000) * 1000
      own <- d$seed[!is.na(d$seed) & d$seed > base & d$seed < base + 1000]
      seed_idx <- max(c(0, own - base))
    }
  }
  force(method); force(rng_isolate)
  function(theta_df) {
    if (!is.data.frame(theta_df)) stop("eval_fn expects a data.frame of designs")
    rows <- vector("list", nrow(theta_df))
    for (k in seq_len(nrow(theta_df))) {
      idx <<- idx + 1L
      if (purpose == "rescreen") {
        # Native BATON screening uses its own seed block and global call IDs.
        # Those IDs must not shift harness candidate j into another run's block.
        seed_idx <<- seed_idx + 1L
        if (seed_idx >= 1000) stop("re-screen seed block exhausted")
      }
      seed <- if (problem$mode == "exact") NA else
        sim_seed(purpose, search_seed, if (purpose == "rescreen") seed_idx else idx)
      rows[[k]] <- evaluate(problem, theta_df[k, , drop = FALSE], R, seed, method, run_id, purpose, idx,
                            rng_isolate = rng_isolate, search_seed = search_seed)
      rows[[k]]$eval_index <- idx
    }
    do.call(rbind, rows)
  }
}

# ---------------------------------------------------------------------------
# Report rows (BATON's frozen R = verify-R reporting call; spec Section 6)
# ---------------------------------------------------------------------------
# Detected from F0's return by baton_report_detect() (opt_baton.R); appended once per run.
# theta = F0's best_theta (the design the call simulated), seed = the seed F0 passed
# (search seed + 10000), R = F0's verify R. No simulator call is made here.
report_append <- function(problem, run_id, theta, R, seed, method, search_seed) {
  evaluate(problem, theta, R, seed, method, run_id, purpose = "report", eval_index = 1L,
           rng_isolate = FALSE, search_seed = search_seed,
           passthrough = list(out = NULL, wall_s = NA_real_, error = NULL, allowed_R = R, report = TRUE))
}

# ---------------------------------------------------------------------------
# Charge ledger
# ---------------------------------------------------------------------------
charge_append <- function(run_id, policy, checkpoint, item, replicates, sim_rows = integer(0)) {
  if (!item %in% PILOT_CHARGE_ITEMS) stop("item must be one of ", paste(PILOT_CHARGE_ITEMS, collapse = ", "))
  if (!is.character(policy) || length(policy) != 1 || !nzchar(policy)) stop("policy required")
  if (length(replicates) != 1 || is.na(replicates) || replicates < 0) stop("replicates must be >= 0")
  if (item != "tuning_offset" && length(sim_rows) == 0) stop("item '", item, "' must reference simulation rows")
  f <- charge_path(run_id)
  prev <- 0
  if (file.exists(f)) {
    d <- utils::read.csv(f, stringsAsFactors = FALSE)
    d <- d[d$policy == policy, , drop = FALSE]
    if (nrow(d)) prev <- max(d$cum_cost)
  }
  row <- data.frame(run_id = run_id, policy = policy, checkpoint = checkpoint, item = item,
                    replicates = replicates, cum_cost = prev + replicates,
                    sim_rows = paste(as.integer(sim_rows), collapse = ";"),
                    timestamp = format(Sys.time(), "%Y-%m-%dT%H:%M:%OS3%z"), stringsAsFactors = FALSE)
  append_csv_row(row, f)
  invisible(row)
}

# ---------------------------------------------------------------------------
# Ledger invariants
# ---------------------------------------------------------------------------
check_ledger <- function(run_id, param_names = NULL, strict = TRUE) {
  v <- character(0)
  f <- ledger_path(run_id)
  if (!file.exists(f)) stop("no simulation ledger for run ", run_id)
  d <- utils::read.csv(f, stringsAsFactors = FALSE)
  need <- c("row_id", "run_id", "method", "problem", "search_seed", "eval_index", "purpose", "R", "seed",
            "objective", "power", "type1", "power_se", "type1_se", "objective_se", "n_rep", "error_flag",
            "error_msg", "wall_s", "cpus", "worker_count", "alloc_core_s", "port", "host", "git_sha_H",
            "git_sha_F0", "timestamp", "cum_spend")
  miss <- setdiff(need, names(d))
  if (length(miss)) v <- c(v, paste("missing columns:", paste(miss, collapse = ", ")))
  if (nrow(d) == 0) v <- c(v, "empty ledger")
  if (!length(miss) && nrow(d)) {
    if (any(d$run_id != run_id)) v <- c(v, "rows from another run_id")
    if (!identical(as.integer(d$row_id), seq_len(nrow(d)))) v <- c(v, "row_id not 1..n in order")
    if (any(is.na(d$purpose) | !d$purpose %in% PILOT_PURPOSES)) v <- c(v, "missing or invalid purpose")
    k <- paste(d$purpose, d$eval_index)
    if (anyDuplicated(k)) v <- c(v, paste("duplicate (purpose, eval_index):", paste(unique(k[duplicated(k)]), collapse = "; ")))
    if (!isTRUE(all.equal(d$cum_spend, cumsum(d$R)))) v <- c(v, "cum_spend != cumulative sum of R")
    if (any(diff(d$cum_spend) < 0)) v <- c(v, "cum_spend not monotone")
    if (sum(d$R) != d$cum_spend[nrow(d)]) v <- c(v, "replicate sum != final cum_spend")
    inv <- if ("invalid_design" %in% names(d)) d$invalid_design %in% TRUE else rep(FALSE, nrow(d))
    if (any(inv & d$error_flag)) v <- c(v, "row flagged both error and invalid_design")
    if (any(inv & (!is.na(d$objective) | !is.na(d$power) | !is.na(d$type1)))) {
      v <- c(v, "invalid_design row with non-NA outputs")
    }
    rep_row <- d$purpose == "report"
    if (any(rep_row & (d$error_flag | inv))) v <- c(v, "report row flagged error or invalid_design")
    if (any(rep_row & (!is.na(d$objective) | !is.na(d$power) | !is.na(d$type1)))) v <- c(v, "report row with outputs")
    if (any(rep_row & (is.na(d$n_rep) | d$n_rep != d$R))) v <- c(v, "report row n_rep != R")
    ok <- !d$error_flag & !inv & !rep_row
    if (any(ok & (is.na(d$n_rep) | d$n_rep != d$R))) v <- c(v, "n_rep != R on a non-error row")
    if (any(ok & (is.na(d$objective) | is.na(d$power) | is.na(d$type1)))) v <- c(v, "NA outputs on a non-error row")
    if (any(d$error_flag & !nzchar(d$error_msg))) v <- c(v, "error row without message")
    th <- grep("^theta_", names(d), value = TRUE)
    if (!is.null(param_names) && !identical(sub("^theta_", "", th), param_names)) {
      v <- c(v, paste("theta columns", paste(th, collapse = ","), "!= param_names"))
    }
    if (length(th) == 0 || anyNA(d[th])) v <- c(v, "theta columns missing or NA")
    if (length(unique(d$problem)) != 1) v <- c(v, "more than one problem in one run")
  }
  cf <- charge_path(run_id)
  nch <- 0L
  if (file.exists(cf)) {
    cd <- utils::read.csv(cf, stringsAsFactors = FALSE, colClasses = c(sim_rows = "character"))
    nch <- nrow(cd)
    if (any(!cd$item %in% PILOT_CHARGE_ITEMS)) v <- c(v, "invalid charge item")
    for (pol in unique(cd$policy)) {
      x <- cd[cd$policy == pol, ]
      if (!isTRUE(all.equal(x$cum_cost, cumsum(x$replicates)))) v <- c(v, paste("policy", pol, "cum_cost != cumsum"))
    }
    for (i in seq_len(nrow(cd))) {
      if (cd$item[i] == "tuning_offset") next
      ids <- as.integer(strsplit(cd$sim_rows[i], ";")[[1]])
      if (length(ids) == 0 || anyNA(ids) || !all(ids %in% d$row_id)) {
        v <- c(v, sprintf("charge row %d references missing simulation rows", i)); next
      }
      if (sum(d$R[match(ids, d$row_id)]) != cd$replicates[i]) {
        v <- c(v, sprintf("charge row %d replicates != sum of R over referenced rows", i))
      }
    }
  }
  res <- list(ok = length(v) == 0, violations = v, n_rows = nrow(d), n_charge_rows = nch,
              replicates = if (nrow(d)) sum(d$R) else 0, errors = if (nrow(d)) sum(d$error_flag) else 0,
              invalid = if (nrow(d) && "invalid_design" %in% names(d)) sum(d$invalid_design %in% TRUE) else 0)
  if (strict && !res$ok) stop("ledger invariants violated for ", run_id, ": ", paste(v, collapse = " | "))
  invisible(res)
}

# Forget cached ledger state (tests that delete run directories call this).
ledger_reset_cache <- function(run_id = NULL) {
  keys <- ls(.pilot_ev, pattern = "^st_")
  if (!is.null(run_id)) keys <- intersect(keys, paste0("st_", run_id))
  rm(list = keys, envir = .pilot_ev)
}
