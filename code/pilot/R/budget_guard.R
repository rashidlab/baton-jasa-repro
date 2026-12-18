# budget_guard.R -- the FROZEN budget guard (pilot-manifest.md Section 7, lines 354-414;
# eighth ruling, frozen 2026-10-18). Port of
# docs/reviews/jasa_round1/reconstruct/t1_timing/guard_frozen.py, with the eleventh-ruling cost
# correction (2026-10-18; manifest "Eleventh ruling: guard cost correction"): PSO (globpso) and
# random search evaluate candidates sequentially, each evaluation at 16 workers, so they cost at
# rate r (K = 1), not r_pop = 0.55 x 1.25 x r. Arithmetic = guard_corrected.py, output
# guard_corrected_output.txt (reproduced number by number in tests/test-budget_guard.R).
# Every other rule is the frozen one. No rule here may change without a new PI ruling recorded
# before any comparative result exists.
#
# Units: allocated core-hours (wall x allocated CPUs / 3600), the basis of the frozen guard's r
# (t1-timing-preflight.md "alloc = wall x workers / R"; spec breakage 19). cgroup busy core-hours
# are carried beside it in the run records but never enter a decision.
#
# Two layers:
#   1. Live decision functions (guard_admit, guard_state, guard_job_cap) read realized spend from
#      run records and decide one step at a time.
#   2. guard_replay(r) drives the SAME live functions with synthetic run records priced by the
#      frozen formulas (K = 1 correction), reproducing guard_corrected_output.txt.

GUARD <- list(
  line = 290,              # executable line inside the 300 ceiling
  reserve = 10,            # held back, never admitted against
  B = 0.47e6,              # planning B_match per seed (replicates)
  tune_frac = 0.25,        # tuning checks = 0.25 x B
  K_seq = 1.0,             # PSO/random rate = K_seq x r (eleventh ruling; was K_pop = 0.55 x 1.25)
  cert_set = 0.9,          # core-hours per 5 x R = 10,000 certification set (local, 19 workers)
  cert_sets_pair = 3.4,
  cert_sets_run = 1.7,
  proj = 1.1,              # projection factor on the largest realized run cost
  n_seeds = 5,             # five-seed rule (binding)
  upfront = c(L0 = 2, L1 = 6, L5 = 2),   # plus L8 (priced by r)
  simon = c(L2 = 12, L3 = 20, L4 = 11),  # single-shot line values
  r_top = 0.191            # band-top r: prices the FIRST run of an arm (probe rule)
)

#' Frozen cost formulas (core-hours) at local allocated rate r (core-s per replicate, 16 workers).
guard_costs <- function(r) {
  G <- GUARD
  tune <- G$tune_frac * G$B
  rp <- G$K_seq * r        # sequential 16-worker evaluation (eleventh ruling)
  list(
    pair = 2 * G$B * r / 3600 + G$cert_sets_pair * G$cert_set,
    L8 = tune * r / 3600,
    pso = (G$B + tune / G$n_seeds) * rp / 3600 + G$cert_sets_run * G$cert_set,
    rnd = G$B * rp / 3600 + G$cert_sets_run * G$cert_set
  )
}

#' Hard runtime cap for the next job: budget remaining under the line minus the reserve.
guard_job_cap <- function(spent) {
  GUARD$line - GUARD$reserve - spent
}

# ---------------------------------------------------------------------------------------------
# Run records (realized spend)
# ---------------------------------------------------------------------------------------------

RUN_RECORD_COLS <- c("record_id", "arm", "unit", "run_id", "workers", "wall_s",
                     "alloc_core_h", "cgroup_core_h", "status")
GUARD_ARMS <- c("upfront", "diag", "pair", "pso", "random", "L2", "L3", "L4")

#' Validate run records. Every column is required (no fallback). alloc_core_h must equal
#' wall_s x workers / 3600 (allocated basis) within 1e-6 core-hours wherever wall_s is known.
guard_check_records <- function(rec) {
  miss <- setdiff(RUN_RECORD_COLS, names(rec))
  if (length(miss)) stop("run records missing column(s): ", paste(miss, collapse = ", "))
  if (nrow(rec) == 0) return(invisible(rec))
  if (any(!rec$arm %in% GUARD_ARMS)) stop("unknown arm in run records: ",
                                          paste(unique(rec$arm[!rec$arm %in% GUARD_ARMS]), collapse = ", "))
  if (any(!rec$status %in% c("complete", "killed", "error")))
    stop("run record status must be complete, killed or error")
  if (any(!is.finite(rec$alloc_core_h) | rec$alloc_core_h < 0)) stop("run record with invalid alloc_core_h")
  if (anyDuplicated(rec$record_id)) stop("duplicate record_id in run records")
  k <- !is.na(rec$wall_s) & !is.na(rec$workers)
  bad <- k & abs(rec$alloc_core_h - rec$wall_s * rec$workers / 3600) > 1e-6
  if (any(bad)) stop("alloc_core_h != wall_s x workers / 3600 for record(s): ",
                     paste(rec$record_id[bad], collapse = ", "))
  invisible(rec)
}

#' Diag-ledger rows of jobs launched with --record carry the token `recorded=<file>:<run_id>` in
#' `note` (run_job.sh). Their spend is already in the run record, so both guard readers drop them
#' (otherwise a recorded job is counted twice).
# Reconcile only a verified job-specific record in the file being loaded. Missing
# records retain their diagnostic cost; larger diagnostic wall retains the excess.
guard_drop_recorded_diag <- function(d, run_records_csv, rec = NULL) {
  if (!"note" %in% names(d) || !nrow(d)) return(d)
  if (is.null(rec)) rec <- if (file.exists(run_records_csv))
    utils::read.csv(run_records_csv, stringsAsFactors = FALSE) else data.frame()
  if (!nrow(rec)) return(d)
  guard_check_records(rec)
  path <- normalizePath(run_records_csv, mustWork = FALSE)
  keep <- rep(TRUE, nrow(d))
  for (i in seq_len(nrow(d))) {
    note <- as.character(d$note[i])
    if (is.na(note)) next
    # New rows use the absolute records path and unique scope ID. Legacy rows
    # additionally require the job/scope identity, not just a shared basename.
    full <- paste0("recorded=", path, ":")
    old <- paste0("recorded=", basename(path), ":")
    tok <- if (grepl(full, note, fixed = TRUE)) full else
      if (grepl(old, note, fixed = TRUE)) old else NULL
    if (is.null(tok)) next
    rid <- strsplit(strsplit(note, tok, fixed = TRUE)[[1]][2], " ", fixed = TRUE)[[1]][1]
    id <- regmatches(note, regexpr("record_id=[^ ]+", note))
    if (length(id) && nzchar(id)) {
      hit <- which(rec$record_id == sub("^record_id=", "", id))
    } else {
      job <- regmatches(note, regexpr("job=[^ ]+", note))
      if (!length(job) || !nzchar(job)) next
      prefix <- paste0("pilot_", gsub(".", "_", sub("^job=", "", job), fixed = TRUE), "_")
      ids <- as.character(rec$record_id)
      hit <- which(startsWith(ids, prefix) &
                     grepl("^[0-9]+$", substring(ids, nchar(prefix) + 1L)))
    }
    run_match <- if (rid == "NA") is.na(rec$run_id[hit]) | rec$run_id[hit] == "NA" else
      !is.na(rec$run_id[hit]) & as.character(rec$run_id[hit]) == rid
    hit <- hit[run_match %in% TRUE]
    if (length(hit) != 1L) next  # absent/ambiguous record: retain spend, fail conservatively
    # The launcher's wall includes supervisor/accounting overhead beyond the
    # watchdog record. Keep the residual rather than silently losing that cost.
    cost <- as.numeric(d$alloc_core_h[i])
    if (!is.finite(cost) || cost < 0) stop("invalid diagnostic cost")
    residual <- max(0, cost - rec$alloc_core_h[hit])
    d$alloc_core_h[i] <- residual
    if ("cgroup_core_h" %in% names(d)) d$cgroup_core_h[i] <- NA_real_
    keep[i] <- residual > 1e-9
  }
  d[keep, , drop = FALSE]
}

#' Read run records (CSV) plus the diagnostic ledger. Diagnostics count in the 300 ceiling
#' (manifest 4.1), so they enter spent. Killed and errored runs are charged in full.
guard_read_records <- function(run_records_csv, diag_ledger_csv = NULL) {
  rec <- if (file.exists(run_records_csv)) {
    utils::read.csv(run_records_csv, stringsAsFactors = FALSE)
  } else {
    as.data.frame(setNames(replicate(length(RUN_RECORD_COLS), character(0), simplify = FALSE),
                           RUN_RECORD_COLS))
  }
  if (nrow(rec)) {
    rec$alloc_core_h <- as.numeric(rec$alloc_core_h)
    rec$wall_s <- as.numeric(rec$wall_s); rec$workers <- as.numeric(rec$workers)
  }
  guard_check_records(rec)
  if (!is.null(diag_ledger_csv) && file.exists(diag_ledger_csv)) {
    d <- utils::read.csv(diag_ledger_csv, stringsAsFactors = FALSE)
    need <- c("step", "workers", "alloc_core_h", "cgroup_core_h")
    if (length(setdiff(need, names(d)))) stop("diag ledger missing columns")
    d <- guard_drop_recorded_diag(d, run_records_csv, rec)
    if (nrow(d)) {
      rec <- rbind(rec[, RUN_RECORD_COLS, drop = FALSE], data.frame(
        record_id = paste0("diag:", d$step), arm = "diag", unit = NA, run_id = NA,
        workers = as.numeric(d$workers), wall_s = NA, alloc_core_h = as.numeric(d$alloc_core_h),
        cgroup_core_h = as.numeric(d$cgroup_core_h), status = "complete", stringsAsFactors = FALSE))
    }
  }
  rec
}

#' Summarise records into guard state: total spent and, per arm, realized cost of each unit
#' (pair k = BATON seed k + cBO seed k + their certifications; PSO/random run k incl. its
#' certification and tuning share) and whether every unit so far is complete.
guard_state <- function(rec) {
  guard_check_records(rec)
  st <- list(spent = sum(rec$alloc_core_h), arms = list())
  for (a in c("pair", "pso", "random", "L2", "L3", "L4")) {
    ra <- rec[rec$arm == a, , drop = FALSE]
    if (!nrow(ra)) { st$arms[[a]] <- list(costs = numeric(0), complete = logical(0)); next }
    u <- as.character(ra$unit)
    costs <- tapply(ra$alloc_core_h, u, sum)
    comp <- tapply(ra$status == "complete", u, all)
    o <- order(as.numeric(names(costs)))
    st$arms[[a]] <- list(costs = as.numeric(costs[o]), complete = as.logical(comp[o]))
  }
  st
}

.arm_done <- function(st, a) sum(st$arms[[a]]$complete)
.arm_n <- function(st, a) length(st$arms[[a]]$costs)

#' Decide whether the next step may start. step in pair, pso, random, L2, L3, L4.
#' Returns list(admit, check, rule, reason). Priority order (eighth ruling):
#' upfront -> 5 pairs -> 5-seed PSO -> L2, L3, L4 (L4 needs L3) -> random on P-SA last.
#' `closed` names arms the guard has already closed (a refused probe or a refused Simon line),
#' which the caller records; a refused continuation is a STOP (PI seed-cut decision).
guard_admit <- function(st, step, closed = character(0)) {
  G <- GUARD; N <- G$n_seeds
  # spent: spend at the check; mult x unit: the projection term (probe: 1 x band-top first run;
  # continue: remaining x 1.1 x largest realized; simon: 1 x 1.1 x line; random: 5 x 1.1 x PSO run)
  out <- function(admit, check, rule, reason, mult = NA, unit = NA)
    list(admit = admit, check = check, rule = rule, reason = reason, spent = st$spent,
         mult = mult, unit = unit)
  arm_step <- function(a, top_first) {
    n <- .arm_n(st, a); done <- .arm_done(st, a)
    if (n > done) return(out(FALSE, NA, "incomplete", sprintf(
      "%s: a %s run was killed or errored; arm incomplete, PI decision", a, a)))
    if (done >= N) return(out(FALSE, NA, "complete", sprintf("%s: %d runs complete", a, N)))
    if (done == 0) {
      chk <- st$spent + top_first + G$reserve
      return(out(chk <= G$line, chk, "probe", sprintf("%s probe: %.2f + %.2f + %g = %.2f", a,
                                                      st$spent, top_first, G$reserve, chk), 1, top_first))
    }
    mx <- max(st$arms[[a]]$costs)
    chk <- st$spent + (N - done) * G$proj * mx + G$reserve
    out(chk <= G$line, chk, "continue", sprintf("after %s %d: %.2f + %d x %g x %.2f + %g = %.2f%s",
        a, done, st$spent, N - done, G$proj, mx, G$reserve, chk,
        if (chk <= G$line) "" else " STOP: PI seed-cut decision"), N - done, G$proj * mx)
  }
  top <- guard_costs(G$r_top)
  pairs_done <- .arm_done(st, "pair") == N && .arm_n(st, "pair") == N
  pso_settled <- (.arm_done(st, "pso") == N && .arm_n(st, "pso") == N) ||
    ("pso" %in% closed && .arm_n(st, "pso") == 0)
  switch(step,
    pair = arm_step("pair", top$pair),
    pso = {
      if (!pairs_done) return(out(FALSE, NA, "priority", "PSO only after five complete pairs"))
      if ("pso" %in% closed) return(out(FALSE, NA, "closed", "PSO probe was refused"))
      arm_step("pso", top$pso)
    },
    L2 = , L3 = , L4 = {
      if (!pairs_done || !pso_settled)
        return(out(FALSE, NA, "priority", "Simon lines only after five pairs and the PSO arm"))
      if (step == "L3" && !("L2" %in% closed || .arm_n(st, "L2") > 0))
        return(out(FALSE, NA, "priority", "L3 after the L2 decision"))
      if (step == "L4") {
        if (!("L3" %in% closed || .arm_n(st, "L3") > 0))
          return(out(FALSE, NA, "priority", "L4 after the L3 decision"))
        if (!(.arm_done(st, "L3") >= 1))
          return(out(FALSE, NA, "needs_L3", "L4: not admissible (B_match(6) comes from L3)"))
      }
      if (.arm_n(st, step) > 0) return(out(FALSE, NA, "complete", paste(step, "already run (single-shot)")))
      v <- G$simon[[step]]
      chk <- st$spent + G$proj * v + G$reserve
      out(chk <= G$line, chk, "simon", sprintf("%s: %.2f + %.1f + %g = %.2f", step, st$spent,
                                                 G$proj * v, G$reserve, chk), 1, G$proj * v)
    },
    random = {
      pso_ok <- .arm_done(st, "pso") == N && .arm_n(st, "pso") == N
      if (!pairs_done || !pso_ok)
        return(out(FALSE, NA, "priority", "random on P-SA only after five-seed PSO"))
      if (!all(vapply(c("L2", "L3", "L4"), function(s) s %in% closed || .arm_n(st, s) > 0, logical(1))))
        return(out(FALSE, NA, "priority", "random on P-SA is last (after the Simon decisions)"))
      if ("random" %in% closed) return(out(FALSE, NA, "closed", "random was refused"))
      n <- .arm_n(st, "random"); done <- .arm_done(st, "random")
      if (n == 0) {
        # No probe: admitted only if spent + 5 x 1.1 x realized PSO run cost + 10 <= 290.
        # Realized PSO run cost = the largest of the five realized PSO runs (largest-run rule).
        pr <- max(st$arms$pso$costs)
        chk <- st$spent + N * G$proj * pr + G$reserve
        return(out(chk <= G$line, chk, "random_admission", sprintf(
          "random (no probe; realized PSO run %.2f): %.2f + %d x %g x %.2f + %g = %.2f", pr,
          st$spent, N, G$proj, pr, G$reserve, chk), N, pr))
      }
      arm_step("random", NA)
    },
    stop("unknown guard step: ", step))
}

# ---------------------------------------------------------------------------------------------
# Replay of the frozen script through the live functions
# ---------------------------------------------------------------------------------------------

#' Replay the frozen guard at rate r. Each executed run appends a synthetic run record priced
#' by guard_costs(r) and every decision goes through guard_admit(). Returns the decision log
#' (one row per check), final record set and outcome.
guard_replay <- function(r) {
  G <- GUARD; c <- guard_costs(r)
  rec <- data.frame(record_id = character(0), arm = character(0), unit = numeric(0),
                    run_id = character(0), workers = numeric(0), wall_s = numeric(0),
                    alloc_core_h = numeric(0), cgroup_core_h = numeric(0), status = character(0),
                    stringsAsFactors = FALSE)
  add <- function(arm, unit, cost) {
    rec[nrow(rec) + 1, ] <<- list(paste(arm, unit, sep = ":"), arm, unit, NA, NA, NA, cost, NA, "complete")
  }
  log <- list(); closed <- character(0)
  lg <- function(step, k, d, spent_after) log[[length(log) + 1]] <<- data.frame(
    step = step, k = k, rule = d$rule, spent_before = d$spent, mult = d$mult, unit = d$unit,
    check = d$check, admit = d$admit, spent_after = spent_after, text = d$reason,
    stringsAsFactors = FALSE)
  for (nm in c(names(G$upfront), "L8")) {
    v <- if (nm == "L8") c$L8 else G$upfront[[nm]]
    rec[nrow(rec) + 1, ] <- list(paste0("upfront:", nm), "upfront", NA, NA, NA, NA, v, NA, "complete")
  }
  st <- guard_state(rec)
  upfront <- c(G$upfront, L8 = c$L8)
  outcome <- list(upfront = upfront, upfront_total = st$spent)
  run_arm <- function(a, cost) {
    repeat {
      st <- guard_state(rec)
      d <- guard_admit(st, a, closed)
      k <- .arm_done(st, a)
      if (d$rule == "complete") return(k)
      if (!d$admit) {
        lg(a, k, d, st$spent)
        if (d$rule %in% c("probe", "random_admission")) closed <<- c(closed, a)
        return(k)
      }
      add(a, k + 1, cost)
      lg(a, k, d, sum(rec$alloc_core_h))
    }
  }
  outcome$pairs <- run_arm("pair", c$pair)
  if (outcome$pairs < G$n_seeds) { outcome$spent <- sum(rec$alloc_core_h); return(list(log = do.call(rbind, log), records = rec, outcome = outcome)) }
  outcome$pso <- run_arm("pso", c$pso)
  if (!outcome$pso %in% c(0, G$n_seeds)) { outcome$spent <- sum(rec$alloc_core_h); return(list(log = do.call(rbind, log), records = rec, outcome = outcome)) }
  sim <- c(L2 = FALSE, L3 = FALSE, L4 = FALSE)
  for (s in c("L2", "L3", "L4")) {
    st <- guard_state(rec); d <- guard_admit(st, s, closed)
    if (d$admit) { add(s, 1, G$simon[[s]]); sim[s] <- TRUE } else closed <- c(closed, s)
    lg(s, 0, d, sum(rec$alloc_core_h))
  }
  outcome$simon <- sim
  outcome$rnd <- if (outcome$pso == G$n_seeds) run_arm("random", c$rnd) else 0
  outcome$spent <- sum(rec$alloc_core_h)
  list(log = do.call(rbind, log), records = rec, outcome = outcome)
}

#' Thresholds: largest r on the frozen grid (0.040 to 0.2001 step 0.0005, as numpy.arange)
#' for which each outcome holds.
guard_thresholds <- function(grid = 0.040 + (0:320) * 0.0005) {
  res <- lapply(grid, function(r) guard_replay(r)$outcome)
  pick <- function(f) { ok <- vapply(res, f, logical(1)); if (any(ok)) round(max(grid[ok]), 4) else NA }
  pso5 <- function(o) isTRUE(o$pso == 5)
  c(`5 pairs` = pick(function(o) o$pairs == 5),
    `PSO 5` = pick(pso5),
    `PSO 5 + L2` = pick(function(o) pso5(o) && isTRUE(o$simon[["L2"]])),
    `PSO 5 + L2 + L3` = pick(function(o) pso5(o) && isTRUE(o$simon[["L3"]])),
    `PSO 5 + all Simon` = pick(function(o) pso5(o) && isTRUE(o$simon[["L4"]])),
    `random 5` = pick(function(o) isTRUE(o$rnd == 5)))
}
