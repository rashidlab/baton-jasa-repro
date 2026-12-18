# validate_cert.R -- isolated post-processing validator for one E2 certification
# (PI rulings 2026-10-19 Section 12, condition 3: five all-NA evaluations must yield FAILED, never
# "complete"). Reads only the run's sim_ledger.csv and run_state.rds; sources no harness file and
# writes nothing. Not part of the running harness (run_pilot_run.R does not source it).
#
#   Rscript pilot/R/validate_cert.R <results_root> <run_id> [--R 10000] [--seeds 9001:9005]
#       [--f0 1863cecb928eca56d4e52fe202542630568a5f35] [--min-wall 1] [--se-tol 0.05]
#   exit status 0 = PASS, 1 = FAILED, 2 = usage / unreadable input
#
# PASS only if, for every distinct design selected in run_state.rds (state$selections[[*]]$key),
# ALL of the following hold, else FAILED with every reason listed:
#   1. exactly length(seeds) purpose == "cert" rows for that design (and no cert row for any other
#      theta), one per expected seed (9001-9005), and the run has exactly 5 x n_designs cert rows;
#   2. error_flag FALSE and invalid_design FALSE on every cert row;
#   3. objective, power, type1 finite; power and type1 in [0, 1];
#   4. R == n_rep == the expected R (10,000);
#   5. power_se and type1_se within se_tol (relative, 5%) of the binomial sqrt(p(1-p)/R)
#      (absolute 1e-12 when p is 0 or 1);
#   6. theta of every cert row equal (|diff| <= 1e-9 * max(1, |x|)) to the selected design's
#      theta in run_state.rds AND to the ledger's search row at the selected eval_index;
#   7. git_sha_F0 equal to the frozen F0 SHA;
#   8. wall_s > min_wall (1 s) on every cert row (an evaluation at R = 10,000 cannot be faster).

`%||%` <- function(x, y) if (is.null(x)) y else x

validate_cert <- function(results_root, run_id, R = 10000L, seeds = 9001:9005,
                          f0_sha = "1863cecb928eca56d4e52fe202542630568a5f35",
                          min_wall = 1, se_tol = 0.05) {
  dir <- file.path(results_root, run_id)
  lf <- file.path(dir, "sim_ledger.csv"); sf <- file.path(dir, "run_state.rds")
  if (!file.exists(lf) || !file.exists(sf)) stop("missing sim_ledger.csv or run_state.rds in ", dir)
  d <- utils::read.csv(lf, stringsAsFactors = FALSE, colClasses = c(git_sha_F0 = "character", port = "character"))
  st <- readRDS(sf)
  tcols <- grep("^theta_", names(d), value = TRUE)
  pnames <- sub("^theta_", "", tcols)
  why <- character()
  bad <- function(...) why <<- c(why, sprintf(...))
  same_theta <- function(a, b) all(abs(a - b) <= 1e-9 * pmax(1, abs(a)))

  # selected designs (distinct keys over every policy and checkpoint)
  sel <- Filter(function(s) !is.null(s$key), st$selections)
  if (!length(sel)) bad("run_state has no selected design")
  keys <- unique(vapply(sel, function(s) s$key, ""))
  cert <- d[d$purpose == "cert", , drop = FALSE]
  if (nrow(cert) != length(seeds) * length(keys))
    bad("%d cert rows; expected %d (%d seeds x %d selected design(s))", nrow(cert),
        length(seeds) * length(keys), length(seeds), length(keys))
  used <- logical(nrow(cert))
  per_design <- list()
  for (k in keys) {
    s <- sel[[which(vapply(sel, function(x) identical(x$key, k), TRUE))[1]]]
    extra <- setdiff(names(unlist(s$theta)), pnames)
    if (length(extra)) bad("design %s: selected parameter(s) %s have no theta_ column in the ledger", k, paste(extra, collapse = ","))
    th <- unlist(s$theta)[pnames]
    if (anyNA(th)) { bad("design %s: selected theta lacks parameter(s) %s", k, paste(pnames[is.na(th)], collapse = ",")); next }
    ei <- s$selected_eval_index  # NA for P-BATON selections: no search row matches, so the check fails closed (scope: non-BATON runs)
    srow <- d[d$purpose == "search" & d$eval_index == ei, , drop = FALSE]
    if (nrow(srow) != 1) bad("design %s: %d search rows at selected eval_index %s", k, nrow(srow), format(ei))
    else if (!same_theta(as.numeric(srow[1, tcols]), th))
      bad("design %s: selected theta differs from search row %d", k, srow$row_id)
    m <- vapply(seq_len(nrow(cert)), function(i) same_theta(as.numeric(cert[i, tcols]), th), TRUE)
    used <- used | m
    x <- cert[m, , drop = FALSE]
    tag <- sprintf("design eval_index %s", format(ei))
    if (nrow(x) != length(seeds)) bad("%s: %d cert rows with its theta, expected %d", tag, nrow(x), length(seeds))
    if (!setequal(x$seed, seeds) || anyDuplicated(x$seed))
      bad("%s: cert seeds {%s}, expected {%s} once each", tag, paste(sort(x$seed), collapse = ","), paste(seeds, collapse = ","))
    for (i in seq_len(nrow(x))) {
      r <- x[i, ]; id <- sprintf("%s row %d seed %s", tag, r$row_id, format(r$seed))
      if (!identical(as.logical(r$error_flag), FALSE)) bad("%s: error_flag %s (%s)", id, format(r$error_flag), r$error_msg)
      if (!identical(as.logical(r$invalid_design), FALSE)) bad("%s: invalid_design %s", id, format(r$invalid_design))
      for (v in c("objective", "power", "type1")) if (!is.finite(r[[v]])) bad("%s: %s not finite (%s)", id, v, format(r[[v]]))
      for (v in c("power", "type1")) if (is.finite(r[[v]]) && (r[[v]] < 0 || r[[v]] > 1)) bad("%s: %s = %g outside [0,1]", id, v, r[[v]])
      if (!isTRUE(r$R == R)) bad("%s: R = %s, expected %d", id, format(r$R), R)
      if (!isTRUE(r$n_rep == R)) bad("%s: n_rep = %s, expected %d", id, format(r$n_rep), R)
      for (v in c("power", "type1")) {
        p <- r[[v]]; se <- r[[paste0(v, "_se")]]
        if (!is.finite(p) || !is.finite(se)) { bad("%s: %s_se not checkable (p %s, se %s)", id, v, format(p), format(se)); next }
        b <- sqrt(p * (1 - p) / R)
        ok <- if (b == 0) abs(se) <= 1e-12 else abs(se - b) <= se_tol * b
        if (!ok) bad("%s: %s_se %.6g vs binomial %.6g (tol %g)", id, v, se, b, se_tol)
      }
      if (!identical(as.character(r$git_sha_F0), f0_sha)) bad("%s: git_sha_F0 '%s' != frozen %s", id, r$git_sha_F0, f0_sha)
      if (!isTRUE(r$wall_s > min_wall)) bad("%s: wall_s %s <= %g s (simulator cannot have run R = %d)", id, format(r$wall_s), min_wall, R)
    }
    per_design[[k]] <- x[, c("row_id", "seed", "R", "n_rep", "objective", "power", "type1", "power_se", "type1_se",
                             "error_flag", "wall_s", "host")]
  }
  if (any(!used)) bad("%d cert row(s) whose theta matches no selected design (rows %s)", sum(!used),
                      paste(cert$row_id[!used], collapse = ","))
  verdict <- if (length(why)) "FAILED" else "PASS"
  list(run_id = run_id, verdict = verdict, reasons = why, n_cert_rows = nrow(cert), n_designs = length(keys),
       state_cert_status = vapply(st$certs, function(z) z$status %||% NA_character_, ""), rows = per_design)
}

if (sys.nframe() == 0L) {
  a <- commandArgs(TRUE)
  if (length(a) < 2) { cat("usage: Rscript validate_cert.R <results_root> <run_id> [--R n] [--seeds a:b] [--f0 sha] [--min-wall s] [--se-tol x]\n"); quit(status = 2) }
  opt <- function(flag, def) { i <- match(flag, a); if (is.na(i)) def else a[i + 1] }
  res <- tryCatch(validate_cert(a[1], a[2], R = as.integer(opt("--R", "10000")),
                                seeds = eval(parse(text = opt("--seeds", "9001:9005")), envir = baseenv()),
                                f0_sha = opt("--f0", "1863cecb928eca56d4e52fe202542630568a5f35"),
                                min_wall = as.numeric(opt("--min-wall", "1")), se_tol = as.numeric(opt("--se-tol", "0.05"))),
                  error = function(e) { cat("FAILED (unreadable input):", conditionMessage(e), "\n"); quit(status = 2) })
  cat(sprintf("validate_cert %s: %s (%d cert rows, %d selected design(s); run_state cert status: %s)\n", res$run_id, res$verdict,
              res$n_cert_rows, res$n_designs, paste(res$state_cert_status, collapse = ", ")))
  for (x in res$rows) print(x, row.names = FALSE)
  if (length(res$reasons)) cat(paste0("  - ", res$reasons), sep = "\n")
  quit(status = if (identical(res$verdict, "PASS")) 0 else 1)
}
