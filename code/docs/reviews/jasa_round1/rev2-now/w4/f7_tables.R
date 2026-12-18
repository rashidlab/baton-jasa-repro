# f7_tables.R -- W4 recomputation of the Web Appendix F.7 comparator tables from frozen source records.
# Read-only. No simulation. Writes CSVs and a console log next to this script.
#
# Usage (from repo root ~/Downloads/atbo-cluster):
#   Rscript docs/reviews/jasa_round1/rev2-now/w4/f7_tables.R > docs/reviews/jasa_round1/rev2-now/w4/f7_tables.out 2>&1
#
# Inputs
#   E2 raw store (read-only rsync copy of /proj/LAB/USER/e2_ll/results taken 2026-10-20, the copy the
#   primary analysis read; its out/ files are byte-identical to e2-primary-analysis-2026-10-20/*.csv):
#     E2LIVE = <scratch>/75aef8b8-.../scratchpad/e2an/live, E2REC = .../e2an/certrecovery
#   P6 re-evaluation: docs/reviews/jasa_round1/e2-p6-recert-results/{optB_p6_R10k_summary,e2p6_R10k_rows_all}.csv
#   P6 design map: /tmp/claude-1000/e2p6/remote/designs.csv (staged copy of the shared university cluster out/designs.rds)
#   E2 derived: docs/reviews/jasa_round1/e2-primary-analysis-2026-10-20/{run_policy,core_hours,comparisons}.csv
#   Simon: docs/reviews/jasa_round1/pilot-simon-corrected/simon_run_level.csv (regenerated separately, see .out)
#          ~/pilot_r1/results/production/analysis/run_policy.csv (stop reasons)

options(width = 200, stringsAsFactors = FALSE)
ROOT <- normalizePath(".")
OUT <- file.path(ROOT, "docs/reviews/jasa_round1/rev2-now/w4")
E2 <- "/tmp/claude-1000/-home-USER-Downloads-adaptive-trial-bo-paper/75aef8b8-1611-436e-adbb-0af1834863df/scratchpad/e2an"
E2LIVE <- file.path(E2, "live"); E2REC <- file.path(E2, "certrecovery")
P6DIR <- file.path(ROOT, "docs/reviews/jasa_round1/e2-p6-recert-results")
DESIGNS <- "/tmp/claude-1000/e2p6/remote/designs.csv"
E2OUT <- file.path(ROOT, "docs/reviews/jasa_round1/e2-primary-analysis-2026-10-20")
SIMON <- file.path(ROOT, "docs/reviews/jasa_round1/pilot-simon-corrected/simon_run_level.csv")
SIMON_RP <- path.expand("~/pilot_r1/results/production/analysis/run_policy.csv")

Z <- 1.645; NOM <- data.frame(metric = c("power", "type1"), dir = c(">=", "<="), bound = c(0.80, 0.10))
REPORT_METHODS <- c("baton", "pso", "ga", "sa")       # cBO is counted, never tabled
POL <- c("P0", "P1-k10")
`%||%` <- function(x, y) if (is.null(x)) y else x
sha <- function(f) unname(tools::md5sum(f))
cp <- function(k, n) { ci <- stats::binom.test(k, n)$conf.int; sprintf("%d/%d (%.2f, %.2f)", k, n, ci[1], ci[2]) }
mr <- function(x, d = 2) if (!length(x)) "none" else sprintf(paste0("%.", d, "f [%.", d, "f, %.", d, "f]"), median(x), min(x), max(x))
hdr <- function(s) cat("\n==== ", s, " ====\n", sep = "")

# Same rule as pilot/R/certify.R pool_and_classify (re-implemented, not sourced).
classify <- function(power, type1, n_rep) {
  N <- sum(n_rep); w <- n_rep / N
  st <- sapply(seq_len(nrow(NOM)), function(i) {
    x <- if (NOM$metric[i] == "power") power else type1
    p <- sum(w * x); se <- sqrt(p * (1 - p) / N)
    nb <- if (NOM$dir[i] == ">=") p - Z * se else p + Z * se
    c(point = if (NOM$dir[i] == ">=") p >= NOM$bound[i] else p <= NOM$bound[i],
      normal = if (NOM$dir[i] == ">=") nb >= NOM$bound[i] else nb <= NOM$bound[i])
  })
  if (all(st["normal", ])) "certified" else if (all(st["point", ])) "unresolved" else "not certified"
}

# ---------------------------------------------------------------------------------------------------
hdr("1. Scenario B: object count against the frozen manifest (5 methods x seeds 1001-1005)")
runs <- sort(list.files(E2LIVE, pattern = "^PB-(baton|cbo|pso|ga|sa)-100[1-5]$"))
print(table(sub("^PB-([a-z]+)-.*", "\\1", runs)))
stopifnot(length(runs) == 25)

recs <- list(); stop_rows <- list()
for (r in runs) {
  st <- readRDS(file.path(E2LIVE, r, "run_state.rds"))
  nck <- length(st$checkpoints$positions)
  led <- read.csv(file.path(E2LIVE, r, "sim_ledger.csv"))
  certled <- if (r == "PB-sa-1003") read.csv(file.path(E2REC, r, "sim_ledger.csv")) else led
  if (r == "PB-sa-1003") st_c <- readRDS(file.path(E2REC, r, "run_state.rds")) else st_c <- st
  ch <- read.csv(file.path(E2LIVE, r, "charge_ledger.csv"))
  if (r == "PB-sa-1003") ch <- read.csv(file.path(E2REC, r, "charge_ledger.csv"))
  srch <- led[led$purpose == "search", ]
  stop_rows[[r]] <- data.frame(run_id = r, method = st$meta$method, n_checkpoints = nck,
    n_search_rows = nrow(srch), search_errored = sum(srch$error_flag %in% TRUE),
    search_invalid = sum(srch$invalid_design %in% TRUE),
    search_core_h_ledger = sum(srch$alloc_core_s) / 3600,
    cert_core_h_ledger = sum(certled$alloc_core_s[certled$purpose == "cert"]) / 3600,
    stop_reason_state = paste(unlist(st$search$stop_reason %||% NA), collapse = ";"),
    ledger_md5 = sha(file.path(E2LIVE, r, "sim_ledger.csv")))
  for (p in intersect(c(POL, "P-BATON"), unique(ch$policy))) {
    s <- st_c$selections[[paste(p, nck)]]
    key <- s$key
    ce <- st_c$certs[[key]]
    rows <- certled[certled$row_id %in% ce$rows & certled$purpose == "cert", ]
    stopifnot(nrow(rows) == 5, setequal(rows$seed, 9001:9005), all(rows$R == 10000))
    status <- classify(rows$power, rows$type1, rows$n_rep)
    w <- rows$n_rep / sum(rows$n_rep)
    obj <- sum(w * rows$objective); obj_se <- sqrt(sum(w^2 * rows$objective_se^2))
    chp <- ch[ch$policy == p, ]
    item <- function(i) sum(chp$replicates[chp$item == i])
    recs[[length(recs) + 1]] <- data.frame(run_id = r, method = st$meta$method, seed = st$meta$seed, policy = p,
      status_recomputed = status, status_state = ce$status, objective = obj, objective_se = obj_se,
      sel_theta_total_n = s$theta$total_n,
      tuning = item("tuning_offset"), search = item("search"), rescreen = item("rescreen"),
      cert = item("cert"), report = item("report"),
      total = sum(chp$replicates))
  }
}
B <- do.call(rbind, recs); SR <- do.call(rbind, stop_rows)
B$target <- B$total - B$tuning
stopifnot(all(B$status_recomputed == B$status_state))
cat("status recomputed from raw cert rows equals run_state status in all", nrow(B), "run-policy rows\n")

hdr("2. Cross-check against e2-primary-analysis run_policy.csv")
RP <- read.csv(file.path(E2OUT, "run_policy.csv"))
m <- merge(B, RP[, c("run_id", "policy", "status", "certified_objective", "total_workflow", "tuning_offset", "n_search_evals", "stop_reason")],
           by = c("run_id", "policy"))
cat("joined rows:", nrow(m), "\n")
cat("status mismatches:", sum(m$status != m$status_recomputed), "\n")
cc <- m$status == "certified"
cat("objective max |diff| (certified):", max(abs(m$objective[cc] - m$certified_objective[cc])), "\n")
cat("total cost mismatches:", sum(m$total != m$total_workflow), "; tuning mismatches:", sum(m$tuning != m$tuning_offset), "\n")
mm <- merge(SR, unique(RP[, c("run_id", "n_search_evals", "stop_reason")]), by = "run_id")
cat("search-eval count mismatches (ledger rows vs run_policy):", sum(mm$n_search_rows != mm$n_search_evals), "\n")

hdr("3. Scenario B yields, all attempted runs in the denominator (cBO counted, not tabled)")
Y <- do.call(rbind, lapply(split(B[B$policy %in% POL, ], list(B$method[B$policy %in% POL], B$policy[B$policy %in% POL]), drop = TRUE), function(x) {
  k <- sum(x$status_recomputed == "certified")
  data.frame(method = x$method[1], policy = x$policy[1], n_attempted = nrow(x), certified = k,
    unresolved = sum(x$status_recomputed == "unresolved"), not_certified = sum(x$status_recomputed == "not certified"),
    yield_cp95 = cp(k, nrow(x)),
    loss_median_range = mr(x$objective[x$status_recomputed == "certified"]),
    loss_mean = mean(x$objective[x$status_recomputed == "certified"]),
    loss_sd_between_seeds = sd(x$objective[x$status_recomputed == "certified"]),
    max_cert_mcse = max(x$objective_se[x$status_recomputed == "certified"]),
    uncert_objectives = paste(sprintf("%s:%s %.2f", sub("PB-[a-z]+-", "", x$run_id[x$status_recomputed != "certified"]),
                                      x$status_recomputed[x$status_recomputed != "certified"],
                                      x$objective[x$status_recomputed != "certified"]), collapse = "; "))
}))
Y <- Y[order(match(Y$method, c(REPORT_METHODS, "cbo")), Y$policy), ]
print(Y[, setdiff(names(Y), "uncert_objectives")], row.names = FALSE)
cat("\nselected-but-not-certified designs (frozen objective, NOT a certified loss):\n")
print(Y[Y$uncert_objectives != "", c("method", "policy", "uncert_objectives")], row.names = FALSE)
write.csv(Y, file.path(OUT, "f7_scenB_yield_loss.csv"), row.names = FALSE)

hdr("4. Loss difference vs BATON: mean diff, Welch SE (analytic), comparisons.csv seed-bootstrap SE")
CMP <- read.csv(file.path(E2OUT, "comparisons.csv"))
D <- do.call(rbind, lapply(POL, function(p) do.call(rbind, lapply(c("pso", "ga", "sa"), function(me) {
  a <- B$objective[B$policy == p & B$method == me & B$status_recomputed == "certified"]
  b <- B$objective[B$policy == p & B$method == "baton" & B$status_recomputed == "certified"]
  cr <- CMP[CMP$policy == p & CMP$method == me & CMP$problem == "P-B", ]
  data.frame(policy = p, method = me, n_A = length(a), n_B = length(b), diff_mean = mean(a) - mean(b),
    welch_se = sqrt(var(a) / length(a) + var(b) / length(b)),
    cmp_diff_obj = cr$diff_obj, cmp_seed_boot_se = cr$seed_boot_se, cmp_pooled_mcse = cr$pooled_mcse,
    yield_diff_ci = sprintf("[%.1f, %.1f]", cr$yield_diff_ci_lo, cr$yield_diff_ci_hi),
    fisher_p_yield = stats::fisher.test(matrix(c(sum(B$policy == p & B$method == me & B$status_recomputed == "certified"),
                                                 sum(B$policy == p & B$method == me & B$status_recomputed != "certified"),
                                                 sum(B$policy == p & B$method == "baton" & B$status_recomputed == "certified"),
                                                 sum(B$policy == p & B$method == "baton" & B$status_recomputed != "certified")), 2))$p.value)
}))))
print(D, row.names = FALSE, digits = 4)
write.csv(D, file.path(OUT, "f7_scenB_loss_diff.csv"), row.names = FALSE)

hdr("5. P6 (evolveTrial 7565a17) re-evaluation of the same selected designs")
DS <- read.csv(DESIGNS)
P6 <- read.csv(file.path(P6DIR, "optB_p6_R10k_summary.csv"))
RW <- read.csv(file.path(P6DIR, "e2p6_R10k_rows_all.csv"))
# recompute P6 status from the 160 per-seed rows
P6$status_recomputed <- sapply(P6$design_id, function(d) { x <- RW[RW$design_id == d, ]
  stopifnot(nrow(x) == 5, setequal(x$seed, 9001:9005), all(x$n_rep == 10000)); classify(x$power, x$type1, x$n_rep) })
cat("P6 designs:", nrow(P6), "; recomputed status == summary p6_status:", all(P6$status_recomputed == P6$p6_status), "\n")
cat("P6 build check (et_build column present?):", "et_build" %in% names(RW), "\n")
B$design_id <- NA_character_
for (i in seq_len(nrow(B))) {
  if (B$policy[i] == "P-BATON") next
  c1 <- DS[DS$run_id == B$run_id[i] & grepl(paste0("(^|;)", B$policy[i], "(;|$)"), DS$policies), ]
  if (nrow(c1) != 1) { cat("MAP FAIL", B$run_id[i], B$policy[i], nrow(c1), "\n"); next }
  if (abs(c1$frozen_objective - B$objective[i]) > 1e-6 || c1$frozen_status != B$status_recomputed[i])
    cat("MAP VALUE MISMATCH", B$run_id[i], B$policy[i], "\n")
  B$design_id[i] <- c1$design_id
}
B$p6_status <- P6$p6_status[match(B$design_id, P6$design_id)]
B$p6_objective <- P6$objective[match(B$design_id, P6$design_id)]
B$p6_power_lb <- P6$power_lb[match(B$design_id, P6$design_id)]
B$p6_type1_ub <- P6$type1_ub[match(B$design_id, P6$design_id)]
Q <- B[B$policy %in% POL & B$method %in% REPORT_METHODS, ]
T6 <- do.call(rbind, lapply(split(Q, list(Q$method, Q$policy), drop = TRUE), function(x) data.frame(
  method = x$method[1], policy = x$policy[1], n = nrow(x),
  frozen_422eb40 = sprintf("%d/%d", sum(x$status_recomputed == "certified"), nrow(x)),
  p6_7565a17 = sprintf("%d/%d", sum(x$p6_status == "certified"), nrow(x)),
  p6_loss_median_range = mr(x$p6_objective[x$p6_status == "certified"]),
  p6_power_lb_min = min(x$p6_power_lb), p6_type1_ub_max = max(x$p6_type1_ub),
  designs = paste(x$design_id, collapse = ","))))
T6 <- T6[order(match(T6$method, REPORT_METHODS), T6$policy), ]
print(T6, row.names = FALSE, digits = 4)
write.csv(T6, file.path(OUT, "f7_scenB_frozen_vs_p6.csv"), row.names = FALSE)
cat("designs whose status changed frozen -> P6:\n")
print(Q[Q$status_recomputed != Q$p6_status, c("run_id", "policy", "design_id", "status_recomputed", "p6_status", "objective", "p6_objective")], row.names = FALSE)

hdr("6. Cross-seed pairings BATON vs comparator (every BATON run x every comparator run, certified only)")
PR <- do.call(rbind, lapply(POL, function(p) do.call(rbind, lapply(c("pso", "ga", "sa"), function(me) {
  bf <- Q$objective[Q$policy == p & Q$method == "baton" & Q$status_recomputed == "certified"]
  af <- Q$objective[Q$policy == p & Q$method == me & Q$status_recomputed == "certified"]
  b6 <- Q$p6_objective[Q$policy == p & Q$method == "baton" & Q$p6_status == "certified"]
  a6 <- Q$p6_objective[Q$policy == p & Q$method == me & Q$p6_status == "certified"]
  data.frame(policy = p, method = me,
    frozen_baton_lower = sprintf("%d/%d", sum(outer(bf, af, "<")), length(bf) * length(af)),
    p6_baton_lower = sprintf("%d/%d", sum(outer(b6, a6, "<")), length(b6) * length(a6)),
    p6_comparator_designs_below_baton_max = sum(a6 < max(b6)))
}))))
print(PR, row.names = FALSE)
write.csv(PR, file.path(OUT, "f7_scenB_pairings.csv"), row.names = FALSE)

hdr("7. Scenario B cost (replicates, charge ledgers) and allocated core-hours")
CH <- read.csv(file.path(E2OUT, "core_hours.csv"))
C <- do.call(rbind, lapply(split(Q, list(Q$method, Q$policy), drop = TRUE), function(x) data.frame(
  method = x$method[1], policy = x$policy[1],
  search_k = mr(x$search / 1e3, 0), rescreen_k = mr(x$rescreen / 1e3, 0), cert_k = mr(x$cert / 1e3, 0),
  target_problem_k = mr(x$target / 1e3, 0), tuning_offset_per_run_k = mr(x$tuning / 1e3, 0),
  tuning_inclusive_k = mr(x$total / 1e3, 0))))
C <- C[order(match(C$method, REPORT_METHODS), C$policy), ]
print(C, row.names = FALSE)
write.csv(C, file.path(OUT, "f7_scenB_cost.csv"), row.names = FALSE)
SR2 <- merge(SR, CH, by = "run_id")
cat("search core-h ledger vs core_hours.csv max |diff|:", max(abs(SR2$search_core_h_ledger - SR2$search_core_h)), "\n")
cat("cert core-h ledger vs core_hours.csv max |diff| (PB-sa-1003 recovery ledger):", max(abs(SR2$cert_core_h_ledger - SR2$cert_core_h)), "\n")
CH2 <- do.call(rbind, lapply(split(SR2[SR2$method %in% REPORT_METHODS, ], SR2$method[SR2$method %in% REPORT_METHODS]), function(x) data.frame(
  method = x$method[1], search_core_h = mr(x$search_core_h, 1), cert_core_h = mr(x$cert_core_h, 1),
  failed_cert_attempt_core_h = sum(x$failed_cert_attempt_core_h))))
print(CH2, row.names = FALSE)
# core_hours.csv is job-level allocated core-h from run_records.csv (analysis_e2.R:353-367), not the per-evaluation
# alloc_core_s in the sim ledger (which omits surrogate fitting and job overhead). Re-derive it from run_records.
RRL <- read.csv(file.path(E2LIVE, "production/run_records.csv")); RRC <- read.csv(file.path(E2REC, "production/run_records.csv"))
s_rr <- sapply(CH$run_id, function(r) sum(RRL$alloc_core_h[RRL$run_id == r]))
c_rr <- sapply(CH$run_id, function(r) sum((if (r == "PB-sa-1003") RRC else RRL)$alloc_core_h[(if (r == "PB-sa-1003") RRC else RRL)$run_id == paste0("CERT-", r)]))
cat("run_records re-derivation, max |diff| search:", max(abs(s_rr - CH$search_core_h)), " cert:", max(abs(c_rr - CH$cert_core_h)), "\n")
for (me in REPORT_METHODS) { y <- SR2[SR2$method == me, ]; t <- y$search_core_h + y$cert_core_h
  cat(sprintf("  %s search+cert core-h per run %s; sum over 5 runs %.1f; ledger simulation-only search core-h %s\n", me, mr(t, 1), sum(t), mr(y$search_core_h_ledger, 1))) }
TJ <- jsonlite::fromJSON(file.path(E2LIVE, "production/tuning_offsets_B.json"))
cat("tuning (undivided total, offset per run = /5):\n")
for (me in c("pso", "ga", "sa")) cat(sprintf("  %s total %.0f, per-run offset %.0f\n", me, TJ$methods[[me]]$total_undivided, TJ$methods[[me]]$offset))

hdr("8. Scenario B stopping and failure frequency")
SRr <- SR[SR$method %in% REPORT_METHODS, ]
SRr$stop_reason_rp <- RP$stop_reason[match(SRr$run_id, RP$run_id)]
print(do.call(rbind, lapply(split(SRr, SRr$method), function(x) data.frame(method = x$method[1], runs = nrow(x),
  stop = paste(names(table(x$stop_reason_rp)), table(x$stop_reason_rp), sep = " x", collapse = "; "),
  evals = mr(x$n_search_rows, 0), errored_evals = sum(x$search_errored), invalid_evals = sum(x$search_invalid)))), row.names = FALSE)

hdr("9. Simon (corrected pilot run-level file); random search included as the fifth reviewer-facing method")
S <- read.csv(SIMON)
SM <- c(REPORT_METHODS, "random")
print(table(S$mode, S$method, S$policy)[, SM, c("P0", "P1-k10")])
SS <- do.call(rbind, lapply(split(S[S$method %in% SM & ((S$mode == "MC" & S$policy %in% POL) | (S$mode == "exact" & S$policy == "P0")), ],
  ~ mode + method + policy, drop = TRUE), function(x) data.frame(mode = x$mode[1], method = x$method[1], policy = x$policy[1],
  n = nrow(x), certified = cp(sum(x$certified), nrow(x)), exact_feasible = sprintf("%d/%d", sum(x$exact_feasible %in% TRUE), nrow(x)),
  false_cert = sum(x$false_cert %in% TRUE), none_selected = sum(x$final_status %in% c("none selected")),
  status_tab = paste(names(table(x$final_status)), table(x$final_status), sep = ":", collapse = " "),
  ratio_cert = mr(x$ratio[x$certified %in% TRUE], 3), ratio_feas = mr(x$ratio[x$exact_feasible %in% TRUE], 3),
  recovered = sprintf("%d/%d", sum(x$recovered %in% TRUE), nrow(x)),
  evals = mr(x$search_evals, 0), target_k = mr(x$target_replicates / 1e3, 0),
  tuning_k = paste(unique(x$tuning_offset_replicates / 1e3), collapse = ","),
  ever_cert_final_not = sum(x$ever_certified_any_checkpoint & !x$certified))))
SS <- SS[order(SS$mode, match(SS$method, SM), SS$policy), ]
print(SS, row.names = FALSE)
write.csv(SS, file.path(OUT, "f7_simon.csv"), row.names = FALSE)
cat("Fisher p, MC P1-k10 certified yield BATON vs each:\n")
for (me in c("pso", "ga", "sa", "random")) { a <- S[S$mode == "MC" & S$policy == "P1-k10" & S$method == me, ]; b <- S[S$mode == "MC" & S$policy == "P1-k10" & S$method == "baton", ]
  cat(sprintf("  %s: %.3f\n", me, fisher.test(matrix(c(sum(a$certified), sum(!a$certified), sum(b$certified), sum(!b$certified)), 2))$p.value)) }

hdr("10. Simon stop reasons (pilot stage-3 run_policy.csv, MC P1-k10 and exact P0, four methods)")
SRP <- read.csv(SIMON_RP)
SRP <- SRP[grepl("^L[23]-", SRP$run_id) & SRP$method %in% SM, ]
SRP$mode <- ifelse(grepl("-X[0-9]+-", SRP$run_id), "exact", "MC")
SRP <- SRP[(SRP$mode == "MC" & SRP$policy == "P1-k10") | (SRP$mode == "exact" & SRP$policy == "P0"), ]
print(do.call(rbind, lapply(split(SRP, list(SRP$mode, SRP$method), drop = TRUE), function(x) data.frame(mode = x$mode[1], method = x$method[1], n = nrow(x),
  stop = paste(names(table(sub(" \\(.*", "", x$stop_reason))), table(sub(" \\(.*", "", x$stop_reason)), sep = " x", collapse = "; "),
  errored = sum(x$n_errored), invalid = sum(x$n_invalid)))), row.names = FALSE)
cat("\nDone.\n")
