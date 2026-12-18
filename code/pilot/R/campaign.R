# campaign.R -- accounting and admission for the unattended comparator campaign (coordinator build
# brief 2026-10-18, rulings 1-4; PI authorization of steps 2-6). Sourced by bin/campaign_guard.R
# and by the tests. Uses the FROZEN guard (budget_guard.R, eleventh-ruling K = 1) unchanged; this
# file only assembles realized spend and calls it. No constant here is new: 290 / 10 / 1.1 / 1.53 /
# 5.81 / L5 2.0 / L8 6.23 are the frozen guard, arm_first_guard.R and manifest Section 7 values.
#
# Run-id conventions (the campaign writes them; the accounting reads them back):
#   PSA-<method>-<seed>          P-SA search runs (BATON arm pair, cBO arm pair, PSO arm pso,
#                                random arm random), unit = seed - 1000
#   CERT-<run_id>                certification job of that run (record arm/unit = the run's), so the
#                                frozen guard_state sees run + certification per unit, as its cost
#                                formulas assume
#   TUNE-<method>-<config>-<seed> tuning run on P-TUNE-SIM (cBO/PSO: arm upfront, line L5;
#                                GA/SA: arm L2, charged to the L2 line, brief ruling 1(h))
#   HOLD-<method>-<seed>         held-out check on P-TUNE-SA (arm upfront, line L8)
#   L2-*, L3-*, L4-*             Simon line jobs (arm L2/L3/L4, unit 1: single-shot lines)

CAMP <- list(line = 290, reserve = 10, proj = 1.1, n_seeds = 5,
             T1 = 5.81,               # arm_first_guard.R: T1 timing, not in the diag ledger
             L5 = 2.0, L8 = 6.23,     # upfront lines reserved until their jobs have run
             cert_run = 1.53,         # 1.7 certification sets x 0.9, per P-SA search run
             psa_runs = c("baton", "cbo", "pso", "random"))

`%||%` <- function(x, y) if (is.null(x)) y else x

camp_psa_run_id <- function(method, seed) sprintf("PSA-%s-%d", method, as.integer(seed))
camp_is_psa_search <- function(run_id, methods = CAMP$psa_runs)
  grepl(paste0("^PSA-(", paste(methods, collapse = "|"), ")-100[1-5]$"), run_id)

# ---------------------------------------------------------------------------------------------
# Spend
# ---------------------------------------------------------------------------------------------

#' Read production run records and the diagnostic ledger (recorded jobs dropped, no double count).
camp_read <- function(records_csv, diag_csv) {
  rec <- guard_read_records(records_csv, NULL)
  d <- if (file.exists(diag_csv)) utils::read.csv(diag_csv, stringsAsFactors = FALSE) else
    data.frame(step = character(0), alloc_core_h = numeric(0), note = character(0))
  if (nrow(d)) {
    if (any(!is.finite(as.numeric(d$alloc_core_h)) | as.numeric(d$alloc_core_h) < 0))
      stop("diagnostic ledger has invalid allocated cost; reconcile before admission")
    d <- guard_drop_recorded_diag(d, records_csv, if (nrow(rec)) rec else NULL)
  }
  list(rec = rec, diag = d)
}

#' Spent (allocated core-hours) at an admission check, with its components:
#'   records (every production run record, killed/errored charged in full) + diag (unrecorded jobs)
#'   + T1 5.81 + reserved upfront lines not yet run (L5 = cBO/PSO Simon tuning until
#'   tuning_choice.json exists, L8 = held-out checks until both are complete; each reservation is
#'   reduced by what its jobs have already spent and never below 0) + 1.53 for every complete P-SA
#'   search run whose certification job is not yet complete. Once a certification completes its
#'   actual cost (in records) replaces the reserve.
camp_spent <- function(rd, tuning_done = FALSE, holdout_done = FALSE) {
  rec <- rd$rec
  a <- if (nrow(rec)) as.numeric(rec$alloc_core_h) else numeric(0)
  rid <- if (nrow(rec)) as.character(rec$run_id) else character(0)
  cost_of <- function(pat) sum(a[grepl(pat, rid)])
  tune_spent <- cost_of("^TUNE-(cbo|pso)-")
  hold_spent <- cost_of("^HOLD-")
  res_L5 <- if (tuning_done) 0 else max(0, CAMP$L5 - tune_spent)
  res_L8 <- if (holdout_done) 0 else max(0, CAMP$L8 - hold_spent)
  comp <- if (nrow(rec)) rec$status == "complete" else logical(0)
  psa_done <- unique(rid[comp & camp_is_psa_search(rid)])
  cert_done <- unique(sub("^CERT-", "", rid[comp & grepl("^CERT-", rid)]))
  n_res <- length(setdiff(psa_done, cert_done))
  parts <- c(records = sum(a), diag = sum(as.numeric(rd$diag$alloc_core_h)), T1 = CAMP$T1,
             reserve_L5 = res_L5, reserve_L8 = res_L8, reserve_cert = CAMP$cert_run * n_res)
  list(spent = sum(parts), parts = parts, n_cert_reserved = n_res)
}

camp_cap <- function(spent) CAMP$line - CAMP$reserve - spent

# Search cost (allocated core-h) of complete P-SA search runs of `methods`, one per run id.
camp_run_costs <- function(rec, methods) {
  if (!nrow(rec)) return(stats::setNames(numeric(0), character(0)))
  x <- rec[camp_is_psa_search(rec$run_id, methods), , drop = FALSE]
  stats::setNames(as.numeric(x$alloc_core_h), x$run_id)
}

.status_of <- function(rec, run_id) {
  if (!nrow(rec)) return(character(0))
  as.character(rec$status[rec$run_id == run_id])
}

# ---------------------------------------------------------------------------------------------
# Admission (one function; every path returns the same fields)
# ---------------------------------------------------------------------------------------------

.verdict <- function(step, k, sp, projection, rule, text, ok = NULL) {
  check <- sp$spent + projection + CAMP$reserve
  admit <- if (is.null(ok)) check <= CAMP$line else ok
  list(admit = admit, step = step, k = k, spent = sp$spent, parts = sp$parts, projection = projection,
       check = check, line = CAMP$line, cap = camp_cap(sp$spent), rule = rule, text = text)
}

#' Decide one step. step in tune, holdout, cbo, pso, random, L2, L3, L4, cert, simon (a job inside
#' an admitted Simon line). k = seed index 1..5 for cbo/pso/random.
#'   tune / holdout / cert / simon: spent + 10 <= 290 (their cost is reserved in spent or was
#'     admitted with the line; the watchdog cap bounds the job).
#'   cbo k (arm-first rule, brief ruling 2): spent + (5 - done) x 1.1 x (largest realized search run
#'     cost of BATON or cBO + 1.53) + 10 <= 290. BATON must have 5 complete runs.
#'   pso, random, L2, L3, L4: guard_admit() of budget_guard.R (frozen, K = 1) on guard_state() of the
#'     records with spent replaced by camp_spent() and, for PSO/random continuation, each completed
#'     uncertified run's unit cost raised by its 1.53 certification reserve (the frozen PSO and random
#'     run formulas include 1.7 certification sets).
camp_admit <- function(rd, step, k = NA_integer_, tuning_done = FALSE, holdout_done = FALSE,
                       closed = character(0)) {
  sp <- camp_spent(rd, tuning_done, holdout_done)
  rec <- rd$rec
  if (nrow(rec) && any(rec$status != "complete" & (camp_is_psa_search(rec$run_id) | grepl("^(CERT|TUNE|HOLD|L[234])-", rec$run_id))))
    return(.verdict(step, k, sp, NA, "incomplete", sprintf("a campaign job is %s; the arm is incomplete (no retry, PI decision)",
                                                     paste(unique(rec$status[rec$status != "complete"]), collapse = ",")), FALSE))
  switch(step,
    tune = , holdout = , cert = , simon = {
      .verdict(step, k, sp, 0, "charged", sprintf("%s: %.2f + 0 + %g", step, sp$spent, CAMP$reserve))
    },
    cbo = {
      bat <- camp_run_costs(rec, "baton")
      if (length(bat) != CAMP$n_seeds) return(.verdict(step, k, sp, NA, "priority",
                                                    sprintf("cBO needs 5 complete BATON runs (found %d)", length(bat)), FALSE))
      cb <- camp_run_costs(rec, "cbo")
      if (length(cb) != k - 1) stop(sprintf("expected %d complete cBO runs before cBO run %d, found %d", k - 1, k, length(cb)))
      c_run <- max(c(bat, cb)) + CAMP$cert_run
      rem <- CAMP$n_seeds - length(cb)
      pr <- rem * CAMP$proj * c_run
      .verdict(step, k, sp, pr, "arm_first", sprintf("cBO %d: %.2f + %d x %g x (%.2f + %.2f) + %g", k, sp$spent, rem,
                                                     CAMP$proj, c_run - CAMP$cert_run, CAMP$cert_run, CAMP$reserve))
    },
    pso = , random = , L2 = , L3 = , L4 = {
      st <- guard_state(rec)
      st$spent <- sp$spent
      for (a in c("pso", "random")) {
        if (!length(st$arms[[a]]$costs)) next
        units <- as.character(sort(unique(as.numeric(rec$unit[rec$arm == a]))))
        certed <- vapply(units, function(u) any(grepl("^CERT-", rec$run_id[rec$arm == a & as.character(rec$unit) == u])), TRUE)
        st$arms[[a]]$costs <- st$arms[[a]]$costs + ifelse(certed, 0, CAMP$cert_run)
      }
      # Pairs: BATON k + cBO k (+ their certifications). guard_admit requires five complete units;
      # the campaign additionally requires five complete cBO runs (arm-first order).
      if (step != "pso" || length(camp_run_costs(rec, "cbo")) == CAMP$n_seeds) {
        g <- guard_admit(st, step, closed)
      } else g <- list(admit = FALSE, check = NA, rule = "priority", reason = "PSO only after five complete cBO runs", mult = NA, unit = NA)
      # The frozen guard returns mult = N for its random-admission rule (check = spent + N x 1.1 x unit +
      # reserve) but mult = N x 1.1 elsewhere; the projection applies the 1.1 factor for random only.
      pr <- if (is.na(g$mult)) NA else if (identical(g$rule, "random_admission")) g$mult * CAMP$proj * g$unit else g$mult * g$unit
      v <- .verdict(step, k, sp, pr, g$rule, g$reason, isTRUE(g$admit))
      if (!is.na(g$check) && abs(g$check - v$check) > 1e-9) stop("guard check mismatch")
      v
    },
    stop("unknown campaign step: ", step))
}

camp_format <- function(v) {
  sprintf("%s step=%s k=%s spent=%.2f [records %.2f diag %.2f T1 %.2f resL5 %.2f resL8 %.2f rescert %.2f] projection=%s check=%s line=%d cap=%.2f rule=%s :: %s",
          if (isTRUE(v$admit)) "ADMIT" else "STOP", v$step, if (is.na(v$k)) "-" else v$k, v$spent,
          v$parts[["records"]], v$parts[["diag"]], v$parts[["T1"]], v$parts[["reserve_L5"]],
          v$parts[["reserve_L8"]], v$parts[["reserve_cert"]],
          if (is.na(v$projection)) "NA" else sprintf("%.2f", v$projection),
          if (is.na(v$check)) "NA" else sprintf("%.2f", v$check), CAMP$line, v$cap, v$rule, v$text)
}

# ---------------------------------------------------------------------------------------------
# B_match (manifest 4.4; brief ruling 1(b))
# ---------------------------------------------------------------------------------------------

#' One BATON run's B_match components from its ledger and run state. Rows counted: the rows BATON's
#' own run wrote (state$baton$own_rows: every simulator call inside F0, written before any harness
#' re-screen), purpose "search" (BATON's search evaluations incl. any outside the history) and
#' purpose "rescreen" inside own_rows (= state$baton$gate_rows: BATON's in-run R = 10,000 gate and
#' F0's verification call). Excluded: harness policy re-screens (rescreen rows after own_rows, seeds
#' (search_seed + 50000) x 1000 + j), "report" rows, certification rows.
bmatch_components <- function(results_dir, run_id) {
  d <- utils::read.csv(file.path(results_dir, run_id, "sim_ledger.csv"), stringsAsFactors = FALSE)
  st <- readRDS(file.path(results_dir, run_id, "run_state.rds"))
  own <- as.integer(st$baton$own_rows); gate <- as.integer(st$baton$gate_rows)
  if (is.null(st$baton$own_rows)) stop(run_id, ": run state has no baton$own_rows")
  o <- d[d$row_id %in% own, , drop = FALSE]
  if (!all(o$purpose %in% c("search", "rescreen"))) stop(run_id, ": BATON own rows include purpose ",
                                                        paste(setdiff(unique(o$purpose), c("search", "rescreen")), collapse = ","))
  if (!setequal(o$row_id[o$purpose == "rescreen"], gate)) stop(run_id, ": gate_rows != own rescreen rows")
  harness_rs <- d[d$purpose == "rescreen" & !d$row_id %in% own, , drop = FALSE]
  seed <- as.numeric(st$meta$seed)
  if (nrow(harness_rs) && !all(as.numeric(harness_rs$seed) %in% ((seed + 50000) * 1000 + 1:1000)))
    stop(run_id, ": a re-screen row outside BATON's own rows does not carry a harness re-screen seed")
  if (any(as.numeric(o$seed[o$purpose == "rescreen"]) %in% ((seed + 50000) * 1000 + 1:1000)))
    stop(run_id, ": a BATON gate row carries a harness re-screen seed")
  list(run_id = run_id, seed = seed,
       search = sum(as.numeric(o$R[o$purpose == "search"])), n_search = sum(o$purpose == "search"),
       baton_gate = sum(as.numeric(o$R[o$purpose == "rescreen"])), n_gate = sum(o$purpose == "rescreen"),
       gate_rows = if (length(gate)) range(gate) else c(NA_integer_, NA_integer_),
       excluded_harness_rescreen = sum(as.numeric(harness_rs$R)), n_harness_rescreen = nrow(harness_rs),
       excluded_report = sum(as.numeric(d$R[d$purpose == "report"])),
       excluded_cert = sum(as.numeric(d$R[d$purpose == "cert"])),
       b = sum(as.numeric(o$R)),
       ledger_sha256 = digest::digest(file = file.path(results_dir, run_id, "sim_ledger.csv"), algo = "sha256"))
}

#' B_match over runs and n_match = floor((B_match - 100,000) / 3,000).
bmatch_compute <- function(results_dir, run_ids, problem = "P-SA") {
  comp <- lapply(run_ids, function(r) bmatch_components(results_dir, r))
  b <- vapply(comp, `[[`, 0, "b")
  B <- max(b)
  n <- floor((B - 1e5) / 3000)
  list(problem = problem, B_match = B, n_match = n, S_match = 3000 * n, unspent_remainder = B - 1e5 - 3000 * n,
       argmax_run = run_ids[which.max(b)], runs = comp,
       rule = "B_match = max over BATON runs of search + BATON in-run re-screen replicates (BATON's own ledger rows); n_match = floor((B_match - 100000) / 3000)",
       timestamp = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"))
}

#' Simon exact mode: E_match(s) = max realized BATON search evaluations (BATON's own search rows).
ematch_compute <- function(results_dir, run_ids) {
  n <- vapply(run_ids, function(r) {
    d <- utils::read.csv(file.path(results_dir, r, "sim_ledger.csv"), stringsAsFactors = FALSE)
    st <- readRDS(file.path(results_dir, r, "run_state.rds"))
    sum(d$purpose == "search" & d$row_id %in% st$baton$own_rows)
  }, 0)
  list(E_match = max(n), per_run = as.list(n), argmax_run = run_ids[which.max(n)],
       timestamp = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"))
}

#' Tuning offset (manifest 4.1): the method's total tuning replicates (every ledger row of its
#' tuning and held-out runs, all purposes) divided by its 5 evaluation runs.
tuning_offset_compute <- function(results_dir, run_ids) {
  tot <- sum(vapply(run_ids, function(r) {
    d <- utils::read.csv(file.path(results_dir, r, "sim_ledger.csv"), stringsAsFactors = FALSE)
    sum(as.numeric(d$R))
  }, 0))
  list(total = tot, offset = tot / CAMP$n_seeds, runs = run_ids)
}

# ---------------------------------------------------------------------------------------------
# E2 tuning offsets on P-B (docs/reviews/jasa_round1/e2-scenB-manifest.md Section 12 item 1; job kind
# offsetsB, campaign_guard.R offsets-b). Added for H_B2; nothing above is changed. Per comparator:
#   tuning runs   cBO, PSO: the pilot's P-TUNE-SIM grids (frozen tuning_grids.yml, 6 and 8 configurations x
#                 seeds 8001-8003 = 18 and 24 runs; pilot tuning_choice.json lists the same 18 and 24 run ids),
#                 read from the frozen import of their ledgers (import_pilot_tuning.sh) under the E2 results
#                 dir; GA, SA: the E2 grids (`ga` of tuning_grids.yml, `sa_sann` of tuning_grids_ext.yml,
#                 8 x 3 = 24 each), read from the E2 results dir. The pilot's own GA/SA (E1 line) and its
#                 HOLD-<m>-8001 (P-TUNE-SA) are never read.
#   held-out run  HOLDB-<m>-8001 on P-TUNE-B in the E2 results dir. Its certification job (CERT-HOLDB-<m>-8001,
#                 phase=certify run_id=HOLDB-<m>-8001) appends purpose "cert" rows to that same
#                 HOLDB-<m>-8001/sim_ledger.csv (certify_design -> ledger_path(run_id)), so "held-out check
#                 and certification" = every row of that one ledger.
# Every row of every listed ledger (all purposes) is summed by tuning_offset_compute() (manifest 4.1, as in
# the pilot); offset = total / CAMP$n_seeds (5 evaluation runs); the undivided total is kept beside it.
# ---------------------------------------------------------------------------------------------

OFFSETS_B_RULE <- paste(
  "Tuning offsets on P-B: each comparator is charged, as an offset at spend 0 divided by its five evaluation",
  "runs (undivided shown as a sensitivity curve), its Simon tuning replicates (cBO, PSO: the pilot's",
  "P-TUNE-SIM grids; GA, SA: the E2 grids) plus its P-TUNE-B held-out check and certification. The same rule for",
  "all four.")
OFFSETS_B_RULE_SOURCE <- "docs/reviews/jasa_round1/e2-scenB-manifest.md Section 12 item 1 (verbatim)"
OFFSETS_B_SOURCE <- c(cbo = "import", pso = "import", ga = "results", sa = "results")
OFFSETS_B_N_TUNE <- c(cbo = 18L, pso = 24L, ga = 24L, sa = 24L)
OFFSETS_B_IMPORT_SUMS <- "SHA256SUMS"

#' Expected tuning run ids per comparator from the frozen grids (needs tuning.R: tuning_grid,
#' TUNING_EXT_GRIDS, tuning_run_id). Order: configuration, then seed (as run_campaign.sh / submit_tuning.sh).
offsets_b_expected <- function(root = PILOT_ROOT) {
  if (!exists("tuning_grid", mode = "function") || !exists("TUNING_EXT_GRIDS"))
    stop("offsets_b_expected needs pilot/R/tuning.R sourced")
  grids <- list(cbo = NULL, pso = NULL, ga = TUNING_EXT_GRIDS$ga, sa = TUNING_EXT_GRIDS$sa)
  out <- lapply(names(OFFSETS_B_SOURCE), function(m) {
    g <- tuning_grid(root, m, grids[[m]])
    if (!identical(g$problem, "P-TUNE-SIM") || !identical(g$seeds, 8001:8003))
      stop(m, ": tuning grid problem/seeds are not P-TUNE-SIM / 8001-8003")
    unlist(lapply(g$ids, function(cfg) tuning_run_id(m, cfg, g$seeds)), use.names = FALSE)
  })
  stats::setNames(out, names(OFFSETS_B_SOURCE))
}

#' One ledger, checked: rows present, run_id / method / problem columns as expected, R whole and >= 0.
#' Returns replicates per purpose (named numeric) and the file's sha256.
offsets_b_ledger <- function(dir, run_id, method, problem) {
  f <- file.path(dir, run_id, "sim_ledger.csv")
  d <- utils::read.csv(f, stringsAsFactors = FALSE)
  need <- c("run_id", "method", "problem", "purpose", "R")
  if (length(setdiff(need, names(d)))) stop(f, ": ledger lacks column(s) ", paste(setdiff(need, names(d)), collapse = ","))
  if (!nrow(d)) stop(f, ": ledger has no rows")
  if (!all(d$run_id == run_id)) stop(f, ": run_id column differs from ", run_id)
  if (!all(d$method == method)) stop(f, ": method column differs from ", method)
  if (!all(d$problem == problem)) stop(f, ": problem column is not ", problem, " (",
                                       paste(unique(d$problem), collapse = ","), ")")
  r <- as.numeric(d$R)
  if (any(!is.finite(r) | r < 0 | r != round(r))) stop(f, ": R not a whole non-negative number in every row")
  list(by_purpose = tapply(r, d$purpose, sum), total = sum(r), n_rows = nrow(d),
       sha256 = digest::digest(file = f, algo = "sha256"))
}

#' Verify the import's SHA256SUMS (lines "<sha256>  <run>/sim_ledger.csv") against the files; returns the
#' run ids it lists and the sha256 of SHA256SUMS itself.
offsets_b_verify_import <- function(import_dir) {
  sf <- file.path(import_dir, OFFSETS_B_IMPORT_SUMS)
  if (!file.exists(sf)) stop("import checksum file ", sf, " is absent (run import_pilot_tuning.sh)")
  l <- readLines(sf); l <- l[nzchar(l)]
  h <- sub("^([0-9a-f]{64})  .*$", "\\1", l); p <- sub("^[0-9a-f]{64}  ", "", l)
  if (any(!grepl("^[0-9a-f]{64}  [^/ ]+/sim_ledger\\.csv$", l))) stop(sf, ": malformed line")
  got <- vapply(p, function(x) { f <- file.path(import_dir, x)
    if (file.exists(f)) digest::digest(file = f, algo = "sha256") else NA_character_ }, "")
  bad <- p[is.na(got) | got != h]
  if (length(bad)) stop("import does not verify against ", sf, ": ", paste(bad, collapse = ", "))
  list(runs = dirname(p), sums_sha256 = digest::digest(file = sf, algo = "sha256"))
}

#' Tuning offsets on P-B for cbo, pso, ga, sa. Refuses (stop) on any missing run dir or ledger, any
#' grid size other than n_expected, any TUNE-<m>-* directory outside the expected set in its source dir,
#' any run id the import lists that is not an expected cBO/PSO run, or an import that does not verify.
offsets_b_compute <- function(results_dir, import_dir, expected, n_expected = OFFSETS_B_N_TUNE) {
  ms <- names(OFFSETS_B_SOURCE)
  if (!setequal(names(expected), ms)) stop("expected run ids must be given for ", paste(ms, collapse = ", "))
  bad <- character(0)
  imp <- tryCatch(offsets_b_verify_import(import_dir), error = function(e) { bad <<- c(bad, conditionMessage(e)); NULL })
  imp_expected <- unlist(expected[names(OFFSETS_B_SOURCE)[OFFSETS_B_SOURCE == "import"]], use.names = FALSE)
  if (!is.null(imp) && !setequal(imp$runs, imp_expected))
    bad <- c(bad, sprintf("import lists %d runs, expected the %d cBO/PSO tuning runs (extra: %s; missing: %s)",
                          length(imp$runs), length(imp_expected),
                          paste(utils::head(setdiff(imp$runs, imp_expected), 5), collapse = ","),
                          paste(utils::head(setdiff(imp_expected, imp$runs), 5), collapse = ",")))
  for (m in ms) {
    ids <- expected[[m]]
    src <- if (OFFSETS_B_SOURCE[[m]] == "import") import_dir else results_dir
    if (length(ids) != n_expected[[m]] || anyDuplicated(ids))
      bad <- c(bad, sprintf("%s: %d tuning run ids (%d distinct), expected grid size %d", m, length(ids),
                            length(unique(ids)), n_expected[[m]]))
    present <- list.dirs(src, full.names = FALSE, recursive = FALSE)
    present <- present[startsWith(present, paste0("TUNE-", m, "-"))]
    extra <- setdiff(present, ids)
    if (length(extra)) bad <- c(bad, sprintf("%s: %d TUNE-%s-* run(s) in %s outside the expected grid (%s)", m,
                                             length(extra), m, src, paste(utils::head(extra, 5), collapse = ",")))
    miss <- ids[!file.exists(file.path(src, ids, "sim_ledger.csv"))]
    if (length(miss)) bad <- c(bad, sprintf("%s: %d tuning ledger(s) missing in %s (%s)", m, length(miss), src,
                                            paste(utils::head(miss, 5), collapse = ",")))
    hold <- sprintf("HOLDB-%s-8001", m)
    if (!file.exists(file.path(results_dir, hold, "sim_ledger.csv")))
      bad <- c(bad, sprintf("%s: held-out ledger %s missing", m, file.path(results_dir, hold, "sim_ledger.csv")))
  }
  if (length(bad)) stop("offsets-b REFUSED: ", paste(bad, collapse = "; "))

  per <- lapply(ms, function(m) {
    ids <- expected[[m]]
    src <- if (OFFSETS_B_SOURCE[[m]] == "import") import_dir else results_dir
    hold <- sprintf("HOLDB-%s-8001", m)
    tl <- lapply(ids, function(r) offsets_b_ledger(src, r, m, "P-TUNE-SIM"))
    hl <- offsets_b_ledger(results_dir, hold, m, "P-TUNE-B")
    tt <- tuning_offset_compute(src, ids)$total            # reused: every row, all purposes
    ht <- tuning_offset_compute(results_dir, hold)$total
    if (tt != sum(vapply(tl, `[[`, 0, "total")) || ht != hl$total) stop(m, ": ledger sums disagree")
    hp <- function(p) if (p %in% names(hl$by_purpose)) unname(hl$by_purpose[[p]]) else 0
    tot <- tt + ht
    list(offset = tot / CAMP$n_seeds, total_undivided = tot, tuning_total = tt, holdout_total = ht,
         holdout_search = hp("search"), holdout_rescreen = hp("rescreen"), holdout_cert = hp("cert"),
         holdout_other = ht - hp("search") - hp("rescreen") - hp("cert"),
         n_tuning_runs = length(ids), n_runs = length(ids) + 1L, tuning_source = src,
         tuning_runs = ids, holdout_run = hold, holdout_ledger_sha256 = hl$sha256,
         tuning_ledger_sha256 = stats::setNames(vapply(tl, `[[`, "", "sha256"), ids))
  })
  list(methods = stats::setNames(per, ms), import_dir = import_dir, import_sums_sha256 = imp$sums_sha256,
       results_dir = results_dir, n_evaluation_runs = CAMP$n_seeds, rule = OFFSETS_B_RULE,
       rule_source = OFFSETS_B_RULE_SOURCE, timestamp = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"))
}

#' Plain-decimal JSON numbers (never scientific notation): totals are whole replicates, offsets total / 5.
offsets_b_num <- function(x, digits = 0L) {
  if (length(x) != 1 || !is.finite(x) || x < 0) stop("offsets_b output number not finite and >= 0")
  s <- sprintf(paste0("%.", digits, "f"), x)
  if (!grepl("^[0-9]+(\\.[0-9]+)?$", s)) stop("offsets_b number ", s, " is not a plain decimal")
  s
}

#' Write tuning_offsets_B.json once, atomically (temp file in the same directory, parsed back, renamed).
#' Top-level cbo/pso/ga/sa are the scalar offsets job.sbatch resolve() substitutes for @OB_<m>@.
offsets_b_write <- function(res, out_json) {
  if (file.exists(out_json)) stop(out_json, " exists; tuning offsets B are written once")
  js <- function(x) as.character(jsonlite::toJSON(x, auto_unbox = TRUE))
  ja <- function(x) as.character(jsonlite::toJSON(as.character(x)))
  ms <- names(res$methods)
  meth <- vapply(ms, function(m) { x <- res$methods[[m]]
    sprintf(paste0('    %s: {"offset": %s, "total_undivided": %s, "tuning_total": %s, "holdout_total": %s, ',
                   '"holdout_search": %s, "holdout_rescreen": %s, "holdout_cert": %s, "holdout_other": %s, ',
                   '"n_tuning_runs": %d, "n_runs": %d, "tuning_source": %s, "holdout_run": %s, ',
                   '"holdout_ledger_sha256": %s, "tuning_runs": %s, "tuning_ledger_sha256": %s}'),
            js(m), offsets_b_num(x$offset, 1L), offsets_b_num(x$total_undivided), offsets_b_num(x$tuning_total),
            offsets_b_num(x$holdout_total), offsets_b_num(x$holdout_search), offsets_b_num(x$holdout_rescreen),
            offsets_b_num(x$holdout_cert), offsets_b_num(x$holdout_other), as.integer(x$n_tuning_runs),
            as.integer(x$n_runs), js(x$tuning_source), js(x$holdout_run), js(x$holdout_ledger_sha256),
            ja(x$tuning_runs), ja(unname(x$tuning_ledger_sha256))) }, "")
  txt <- c("{",
           paste0(sprintf('  %s: %s,', vapply(ms, js, ""), vapply(ms, function(m) offsets_b_num(res$methods[[m]]$offset, 1L), "")), collapse = "\n"),
           sprintf('  "n_evaluation_runs": %d,', as.integer(res$n_evaluation_runs)),
           sprintf('  "rule": %s,', js(res$rule)), sprintf('  "rule_source": %s,', js(res$rule_source)),
           sprintf('  "import_dir": %s,', js(res$import_dir)), sprintf('  "import_sums_sha256": %s,', js(res$import_sums_sha256)),
           sprintf('  "results_dir": %s,', js(res$results_dir)), sprintf('  "timestamp": %s,', js(res$timestamp)),
           '  "methods": {', paste(meth, collapse = ",\n"), "  }", "}")
  tmp <- tempfile(pattern = paste0(".", basename(out_json), "."), tmpdir = dirname(out_json))
  on.exit(unlink(tmp), add = TRUE)
  writeLines(txt, tmp)
  back <- jsonlite::fromJSON(tmp, simplifyVector = FALSE)
  for (m in ms) if (abs(as.numeric(back[[m]]) - res$methods[[m]]$offset) > 1e-6 ||
                    abs(as.numeric(back$methods[[m]]$total_undivided) - res$methods[[m]]$total_undivided) > 1e-6)
    stop("written JSON does not parse back to the computed values for ", m)
  if (file.exists(out_json)) stop(out_json, " appeared while writing; not overwritten")
  if (!file.rename(tmp, out_json)) stop("could not rename ", tmp, " to ", out_json)
  invisible(out_json)
}
