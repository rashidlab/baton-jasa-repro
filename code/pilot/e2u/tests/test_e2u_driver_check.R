# test_e2u_driver_check.R -- checks on the outputs of test_e2u_driver.R (breakage items 1, 3, 4, 6, 12), by object count.
#   Rscript test_e2u_driver_check.R <pilot root> <plain HEAD root> <plain working-tree root> <e2u root> <E2c results root> <analysis out>
a <- commandArgs(TRUE)
root <- normalizePath(a[1]); ph <- a[2]; pw <- a[3]; pu <- a[4]; e2c_res <- normalizePath(a[5]); out <- a[6]
nfail <- 0L; npass <- 0L
chk <- function(cond, what) { ok <- isTRUE(cond); cat(if (ok) "PASS" else "FAIL", what, "\n")
  if (ok) npass <<- npass + 1L else nfail <<- nfail + 1L }
runs <- expand.grid(seed = 1001:1005, method = c("pso", "ga", "sa"), stringsAsFactors = FALSE)
VOL <- c("wall_s", "alloc_core_s", "timestamp", "git_sha_H", "git_sha_F0", "host", "port", "cpus_from_job")

# ---- item 1 (driver level): HEAD vs working tree, PILOT_E2U unset ------------------------------------------------------
n1 <- 0L
for (i in seq_len(nrow(runs))) {
  rid <- sprintf("PB-%s-%d", runs$method[i], runs$seed[i])
  sh <- readRDS(file.path(ph, rid, "run_state.rds")); sw <- readRDS(file.path(pw, rid, "run_state.rds"))
  lh <- read.csv(file.path(ph, rid, "sim_ledger.csv")); lw <- read.csv(file.path(pw, rid, "sim_ledger.csv"))
  ch <- read.csv(file.path(ph, rid, "charge_ledger.csv")); cw <- read.csv(file.path(pw, rid, "charge_ledger.csv"))
  same <- identical(sh$history, sw$history) && identical(sh$selections, sw$selections) && identical(sh$certs, sw$certs) &&
    identical(sh$policies, sw$policies) && identical(sh$fairness, sw$fairness) &&
    identical(lh[, setdiff(names(lh), VOL)], lw[, setdiff(names(lw), VOL)]) &&
    identical(ch[, setdiff(names(ch), VOL)], cw[, setdiff(names(cw), VOL)])
  n1 <- n1 + same
}
chk(n1 == 15L, sprintf("item 1: driver runs HEAD vs working tree (PILOT_E2U unset): identical history, selections, certs, policies, fairness, sim and charge ledgers: %d of 15", n1))
s0 <- readRDS(file.path(pw, "PB-pso-1001", "run_state.rds"))
chk(identical(s0$policies, c("P0", "P1-k3", "P1-k10")) && is.null(s0$meta$e2u) && !"point_feasible" %in% names(s0$history),
    "item 1: without E2u the policies are P0, P1-k3, P1-k10, no meta$e2u, no point_feasible column")

# ---- items 3, 4, 6 (driver level, E2u) ---------------------------------------------------------------------------------
src <- function(r) if (r %in% c("PB-pso-1003", "PB-sa-1004")) "results_certrecovery" else "results_live"
cnt <- c(policies = 0, labels = 0, p0 = 0, norescreen = 0, onecert = 0, pf = 0, seeds = 0, n282 = 0, cap = 0, meta = 0)
n_inf <- 0L; n_sel <- 0L
for (i in seq_len(nrow(runs))) {
  m <- runs$method[i]; s <- runs$seed[i]; rid <- sprintf("PBU-%s-%d", m, s)
  st <- readRDS(file.path(pu, rid, "run_state.rds")); h <- st$history
  d <- read.csv(file.path(pu, rid, "sim_ledger.csv"))
  cnt["policies"] <- cnt["policies"] + (identical(st$policies, "P0") && identical(names(st$selections), "P0 1"))
  cnt["labels"] <- cnt["labels"] + identical(st$selections[["P0 1"]]$policy, "P0u")
  ok <- !(is.na(h$objective) | is.na(h$power) | is.na(h$type1))
  o <- h[ok, ][order(h$objective[ok], h$eval_index[ok]), ]
  cnt["p0"] <- cnt["p0"] + identical(st$selections[["P0 1"]]$selected_eval_index, o$eval_index[1])
  cnt["norescreen"] <- cnt["norescreen"] + (sum(d$purpose == "rescreen") == 0L && !length(st$rescreen) &&
    !any(grepl("rescreen", read.csv(file.path(pu, rid, "charge_ledger.csv"))$item)))
  cnt["onecert"] <- cnt["onecert"] + (length(st$certs) == 1L && sum(d$purpose == "cert") == 10L)
  cnt["pf"] <- cnt["pf"] + identical(h$point_feasible, ok & h$power >= 0.81154701 - 1e-12 & h$type1 <= 0.08845299 + 1e-12)
  ds <- d[d$purpose == "search", ]; ds <- ds[order(ds$eval_index), ]
  e2 <- read.csv(file.path(e2c_res, src(sprintf("PB-%s-%d", m, s)), sprintf("PB-%s-%d", m, s), "sim_ledger.csv"))
  e2 <- e2[e2$purpose == "search", ]; e2 <- e2[order(e2$eval_index), ]
  cnt["seeds"] <- cnt["seeds"] + identical(as.numeric(ds$seed[1:3]), as.numeric(e2$seed[1:3]))
  cnt["n282"] <- cnt["n282"] + (nrow(ds) == 282L)
  cap <- read.csv(file.path(pu, rid, "e2u_en_capture.csv"))
  cnt["cap"] <- cnt["cap"] + (nrow(cap) == nrow(d) && !anyNA(cap$EN_null) && !anyNA(cap$EN_alt))
  cnt["meta"] <- cnt["meta"] + isTRUE(st$meta$e2u$active)
  for (k in names(st$selections)) { n_sel <- n_sel + 1L
    n_inf <- n_inf + !isTRUE(h$point_feasible[h$eval_index == st$selections[[k]]$selected_eval_index]) }
}
chk(cnt["policies"] == 15, sprintf("item 3: policies exactly P0 (P0u only; no P1-k3, P1-k10, P-BATON): %d of 15 runs", cnt["policies"]))
chk(cnt["labels"] == 15, sprintf("item 3: selection labelled P0u: %d of 15", cnt["labels"]))
chk(cnt["p0"] == 15, sprintf("item 3: P0u = argmin R 3,000 raw objective over non-errored rows: %d of 15", cnt["p0"]))
chk(cnt["norescreen"] == 15, sprintf("ruling: no re-screen rows, state entries or charges: %d of 15", cnt["norescreen"]))
chk(cnt["onecert"] == 15, sprintf("ruling: one certified design per run (10 cert rows): %d of 15", cnt["onecert"]))
chk(cnt["pf"] == 15, sprintf("item 4: point_feasible = search-buffer constraint check on every history row: %d of 15", cnt["pf"]))
chk(cnt["seeds"] == 15, sprintf("item 6: first 3 search seeds equal E2c's ledger for the same method and seed: %d of 15", cnt["seeds"]))
chk(cnt["n282"] == 15, sprintf("item 6: 282 search evaluations (n_match_B): %d of 15", cnt["n282"]))
chk(cnt["cap"] == 15, sprintf("E0[N]/E1[N] capture: one row per simulator call, no NA: %d of 15", cnt["cap"]))
chk(cnt["meta"] == 15, sprintf("run state carries meta$e2u: %d of 15", cnt["meta"]))
cat(sprintf("INFO stub: %d of %d selected designs point-infeasible (stub raw minimum is infeasible by construction)\n", n_inf, n_sel))

# ---- item 12: analysis row counts --------------------------------------------------------------------------------------
source(file.path(root, "e2u", "analysis_e2u.R"))
pdir <- file.path(dirname(root), "docs", "reviews", "jasa_round1", "e2c-primary-analysis-2026-10-24")
o <- analysis_e2u_run(pu, out, file.path(root, "e2u", "E2U_FREEZE.md"), pdir)
chk(nrow(o$run_policy) == 15L && all(table(o$run_policy$run_id) == 1L), sprintf("item 12: run-policy rows %d = 15 runs x 1 policy (P0u)", nrow(o$run_policy)))
chk(all(o$run_policy$status == "complete" & o$run_policy$verdict %in% c("certified", "unresolved", "not certified")),
    sprintf("item 12: every row has a verdict (complete %d)", sum(o$run_policy$status == "complete")))
chk(sum(o$run_policy$en_capture_seeds == 10L) == 15L && !anyNA(o$run_policy$cert_E0N) && !anyNA(o$run_policy$cert_E1N),
    "item 12: E0[N] and E1[N] from 10 capture seeds for all 15 rows")
e2cp <- read.csv(file.path(pdir, "run_policy.csv"), stringsAsFactors = FALSE)
chk(isTRUE(all.equal(o$baton, e2cp[e2cp$method == "baton", ], check.attributes = FALSE)) && length(unique(o$baton$run_id)) == 5L,
    sprintf("item 12: BATON rows read from the E2c primary readout and equal its CSV (%d rows, %d runs)", nrow(o$baton), length(unique(o$baton$run_id))))
chk(nrow(o$summary) == 3L && all(o$summary$n_runs == 5L), "item 12: summary 3 methods x P0u, 5 runs each")
# failure rows: drop one run's state and one certification, re-run on a copy
tmp <- file.path(tempdir(), "e2u_fail_copy"); unlink(tmp, recursive = TRUE); dir.create(tmp)
invisible(file.copy(file.path(pu, list.files(pu)), tmp, recursive = TRUE))
unlink(file.path(tmp, "PBU-ga-1003", "run_state.rds"))
st <- readRDS(file.path(tmp, "PBU-sa-1002", "run_state.rds")); st$certs <- st$certs[-1]; saveRDS(st, file.path(tmp, "PBU-sa-1002", "run_state.rds"))
of <- analysis_e2u_run(tmp, file.path(tempdir(), "e2u_fail_out"), file.path(root, "e2u", "E2U_FREEZE.md"), pdir)
nf <- sum(of$run_policy$status != "complete")
chk(nrow(of$run_policy) == 15L && nf == 2L && all(grepl("no run state", of$run_policy$status[of$run_policy$run_id == "PBU-ga-1003"])),
    sprintf("item 12: missing search state and missing certification appear as visible failure rows (%d failure rows, 15 rows kept)", nf))
cat(sprintf("E2U DRIVER CHECKS: %d passed, %d failure(s)\n", npass, nfail)); quit(status = nfail > 0, save = "no")
