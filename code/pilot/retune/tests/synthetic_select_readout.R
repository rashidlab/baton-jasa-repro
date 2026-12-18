# synthetic_select_readout.R -- local test of retune_select.R and retune_readout.R on fabricated run directories
# (no simulation). Cases: (1) clean selection: Scenario A merge winner (probe improves), Scenario B nearest-to-mean with
# the nearest restart failing the five-seed check (re-selected, as historical seed 2028 -> 2025), frozen cert_design
# (65 rows); (2) second selection into the same directory refused; (3) Scenario A winner failing the five-seed check
# blocks the selection; (4) readout: certified / not certified / unresolved, CP limit exact, dominance states.
#   Rscript synthetic_select_readout.R <pilot/retune> <scratch dir>
a <- commandArgs(TRUE); RR <- normalizePath(a[1]); W <- a[2]; unlink(W, recursive = TRUE); dir.create(W, recursive = TRUE)
TK <- utils::read.delim(file.path(RR, "staged", "t1_tasks.tsv"), stringsAsFactors = FALSE, na.strings = "")
nf <- 0L; ck <- function(ok, msg) { cat(if (ok) "PASS" else "FAIL", msg, "\n"); if (!ok) nf <<- nf + 1L }
mk <- function(root, over = list()) {
  for (i in seq_len(nrow(TK))) {
    t <- TK$task[i]; sd <- file.path(root, paste0("search_", t)); cd <- file.path(root, paste0("selcheck_", t))
    dir.create(sd, recursive = TRUE); dir.create(cd, recursive = TRUE)
    v <- list(N = 100, E0 = 70, obj = 70, p = 0.82, t1 = 0.08, sel = 5L)
    if (TK$group[i] == "A") v <- list(N = 40, E0 = 12, obj = 12, p = 0.85, t1 = 0.01, sel = 5L)
    if (!is.null(over[[t]])) v[names(over[[t]])] <- over[[t]]
    saveRDS(list(smoke_R = 0L, task = t), file.path(sd, "search_result.rds"))
    if (isTRUE(v$skip)) { writeLines("skipped_no_inbounds_seeds", file.path(sd, "SEARCH-STATUS.txt")); unlink(cd, recursive = TRUE); next }
    writeLines("gate_success", file.path(sd, "SEARCH-STATUS.txt"))
    utils::write.csv(data.frame(engine_ok = TRUE), file.path(sd, "evals.csv"), row.names = FALSE)
    utils::write.csv(data.frame(task = t, N_max = v$N, power = v$p, type1 = v$t1, EN_null = v$E0, EN_alt = v$E0 + 30,
                                weighted_EN_N = v$obj, theta_json = sprintf("{\"total_n\":%d}", v$N)), file.path(sd, "candidate.csv"), row.names = FALSE)
    ok <- seq_len(5) <= v$sel
    utils::write.csv(data.frame(R = 10000L, n_rep = 10000L, power = ifelse(ok, 0.82, 0.79), type1 = 0.08, EN_null = v$E0, wall_s = 100),
                     file.path(cd, "rows.csv"), row.names = FALSE)
  }
}
run_sel <- function(root, out) system2("Rscript", c(file.path(RR, "R", "retune_select.R"), "--runs", root, "--tasks",
                                                    file.path(RR, "staged", "t1_tasks.tsv"), "--out", out), stdout = TRUE, stderr = TRUE)
# R01: T05 probe improves (11.5 < 12); R02: T06 probe only ties (no replacement). R24 restarts T13-T17: N 102,105,103,104,104,
# E0 72,73,73,71,74; nearest to mean fails five-seed (sel 2) -> next nearest.
B <- c(T13 = 102, T14 = 105, T15 = 103, T16 = 104, T17 = 104); E <- c(T13 = 72, T14 = 73, T15 = 73, T16 = 71, T17 = 74)
ov <- list(T05 = list(obj = 11.5), T06 = list(obj = 12 - 1e-8), T07 = list(skip = TRUE))   # T07: probe skipped (no evals.csv)
for (t in names(B)) ov[[t]] <- list(N = B[[t]], E0 = E[[t]])
z <- function(x) (x - mean(x)) / sd(x); d <- sqrt(z(B)^2 + z(E)^2); nearest <- names(which.min(d)); ov[[nearest]]$sel <- 2L
second <- names(sort(d))[2]
r1 <- file.path(W, "runs1"); mk(r1, ov); o <- run_sel(r1, file.path(W, "sel1"))
S <- utils::read.csv(file.path(W, "sel1", "selected.csv"), stringsAsFactors = FALSE)
CD <- utils::read.csv(file.path(W, "sel1", "cert_design.csv"), stringsAsFactors = FALSE)
ck(nrow(S) == 8 && nrow(CD) == 65, sprintf("clean selection: 8 designs, %d cert rows", nrow(CD)))
ck(S$task[S$design == "R01"] == "T05", "R01: improving probe T05 replaces the base")
ck(S$task[S$design == "R02"] == "T02", "R02: tie within 1e-6 keeps the base; skipped probe T07 excluded without refusing")
ck(all(CD$design[CD$task == "T05"] == "R01"), "probe winner T05 frozen under design id R01")
ck(S$task[S$design == "R24"] == second, sprintf("R24: nearest %s fails five-seed check, next nearest %s selected", nearest, second))
ck(all(CD$cert_seed[CD$design == "R01"] == 900001:900005) && all(CD$cert_seed[CD$design == "R27"] == 900001:900010), "cert seeds A 900001-5, B 900001-10")
ck(file.exists(file.path(W, "sel1", "variability.csv")), "variability report written")
o2 <- suppressWarnings(run_sel(r1, file.path(W, "sel1"))); ck(!is.null(attr(o2, "status")) && attr(o2, "status") != 0, "second selection refused")
r3 <- file.path(W, "runs3"); ov3 <- ov; ov3$T05$sel <- 4L; mk(r3, ov3); o3 <- suppressWarnings(run_sel(r3, file.path(W, "sel3")))
ck(file.exists(file.path(W, "sel3", "SELECTION-BLOCKED.md")) && !file.exists(file.path(W, "sel3", "cert_design.csv")), "Scenario A winner failing five-seed check blocks the selection")
# readout: all certified except R03 power fails; R28 one task missing
cdir <- file.path(W, "cert1")
for (i in seq_len(nrow(CD))) { d <- CD$design[i]; if (d == "R28" && CD$cert_seed[i] == 900010) next
  b <- file.path(cdir, sprintf("certify_%d", CD$cert_task[i])); dir.create(b, recursive = TRUE)
  pc <- if (d == "R03") 7900 else 8300
  utils::write.csv(data.frame(phase = "certify", design = d, seed = CD$cert_seed[i], R = 10000L, n_rep = 10000L, power_count = pc, type1_count = 800,
                              EN_null = if (d == "R27") 60 else 70, EN_alt = 90, theta_total_n = if (d == "R27") 95 else 100, mode = "p6", dropout = "off",
                              error_flag = FALSE, alloc_core_s = 19 * 100), file.path(b, "rows.csv"), row.names = FALSE)
  utils::write.csv(data.frame(engine_ok = TRUE), file.path(b, "evals.csv"), row.names = FALSE) }
o4 <- suppressWarnings(system2("Rscript", c(file.path(RR, "R", "retune_readout.R"), "--cert", cdir, "--select", file.path(W, "sel1"),
                                           "--spend", "12.5", "--out", file.path(W, "ro1")), stdout = TRUE, stderr = TRUE))
X <- utils::read.csv(file.path(W, "ro1", "t1_cert_designs.csv"), stringsAsFactors = FALSE)
Dm <- utils::read.csv(file.path(W, "ro1", "t1_dominance.csv"), stringsAsFactors = FALSE)
ck(X$verdict[X$design == "R01"] == "certified" && grepl("power", X$verdict[X$design == "R03"]) && X$verdict[X$design == "R28"] == "unresolved",
   "readout verdicts: certified / not certified (power) / unresolved")
ck(abs(X$power_LL[X$design == "R01"] - stats::qbeta(0.05 / 24, 41500, 50000 - 41500 + 1)) < 1e-12, "CP lower limit exact (alpha 0.05/24, pooled 50,000)")
ck(Dm$state[Dm$pair == "R27 vs R25"] == "S1 certified and dominates" && Dm$state[Dm$pair == "R28 vs R24"] == "unresolved", "dominance states")
cat(nf, "FAIL\n"); quit(status = if (nf) 1 else 0)
