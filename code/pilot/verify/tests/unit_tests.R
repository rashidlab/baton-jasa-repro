# unit_tests.R -- deterministic unit tests (plan Section 4): seed lock, release token, scripted registry (T-R3, T-R6),
# Weibull inverse CDF (T-C2), median scales (T-C3, with the echoed scales of a Weibull run), shape 1 vs PWE (T-C4),
# stream alignment of the DGP draw (T-C5), forecast untouched (T-C6, static). Prints one PASS/FAIL line per check.
#   Rscript unit_tests.R <part: policy|m4|m1> <lib> [<frozen hts.cpp> <new hts.cpp> <weibull switch log>]
#   Rscript unit_tests.R readoutB <work dir>      (Stage B readout on a toy layout)
a <- commandArgs(TRUE); PART <- a[1]
VR <- Sys.getenv("VERIFY_ROOT", "/home/USER/Downloads/atbo-cluster/pilot/verify")
n_ok <- 0L; n_bad <- 0L
chk <- function(ok, msg) { ok <- isTRUE(ok); if (ok) n_ok <<- n_ok + 1L else n_bad <<- n_bad + 1L; cat(if (ok) "PASS" else "FAIL", msg, "\n") }
refused <- function(expr) inherits(tryCatch({ force(expr); "ran" }, error = function(e) e), "error")
if (PART == "policy") {
  source(file.path(VR, "R", "verify_policy.R"))
  ok_cases <- list(list("A", "m4", "off", "R01", 43001), list("A", "m4", "on", "R28", 43001), list("A", "m4", "default", "R25", 3025),
                   list("A", "m4", "default", "R27", 4025), list("A", "m1", "weibull", "cohortB_hybrid_H1_bidir", 3025),
                   list("A", "m1", "default", "cohortB_hybrid_H0_bidir", 3025), list("A", "m1", "exponential", "cohortB_hybrid_H0_bidir", 3025),
                   list("B", "m4", "off", "R25", 41010), list("B", "m4", "off", "R01", 41005), list("B", "m1", "weibull", "cohortB_hybrid_minimax_bidir", 42005))
  bad_cases <- list(list("A", "m4", "off", "R01", 3025), list("A", "m4", "off", "R27", 4025), list("A", "m4", "off", "R01", 41001),
                    list("A", "m4", "default", "R24", 3025), list("A", "m4", "default", "R25", 43001), list("A", "m4", "default", "R25", 3026),
                    list("A", "m1", "weibull", "cohortB_hybrid_H1_bidir", 43001), list("A", "m1", "weibull", "cohortB_hybrid_H1_bidir", 42001),
                    list("A", "m1", "weibull", "cohortB_hybrid_H1_bidir", 3026), list("B", "m4", "off", "R01", 41006),
                    list("B", "m4", "off", "R01", 43001), list("B", "m4", "on", "R01", 41001), list("B", "m4", "default", "R25", 3025),
                    list("B", "m4", "off", "R01", 3025), list("B", "m1", "weibull", "cohortB_hybrid_H1_bidir", 42006),
                    list("B", "m1", "weibull", "cohortB_hybrid_H1_bidir", 3025), list("B", "m1", "exponential", "cohortB_hybrid_H1_bidir", 42001),
                    list("A", "m4", "off", "R05", 43001), list("A", "m4", "off", "R01", NA), list("C", "m4", "off", "R01", 43001),
                    list("A", "m4", "off", "R01", c(43001, 43001)))
  for (z in ok_cases) chk(!refused(do.call(verify_seed_check, z)), paste("seed lock admits", paste(unlist(z), collapse = " ")))
  for (z in bad_cases) chk(refused(do.call(verify_seed_check, z)), paste("seed lock refuses", paste(unlist(z), collapse = " ")))
  fz <- tempfile(); writeLines("freeze", fz); tk <- tempfile()
  chk(refused(verify_release_check(tk, fz)), "release: no token file -> refused")
  chk(refused(verify_release_check("", fz)), "release: empty token path -> refused")
  writeLines("PI-RELEASE stageB", tk); chk(refused(verify_release_check(tk, fz)), "release: malformed token -> refused")
  writeLines(sprintf("PI-RELEASE stageB freeze_md5=%s date=2026-10-21", strrep("0", 32)), tk); chk(refused(verify_release_check(tk, fz)), "release: stale freeze md5 -> refused")
  writeLines(c(sprintf("PI-RELEASE stageB freeze_md5=%s date=2026-10-21", unname(tools::md5sum(fz))), "x"), tk); chk(refused(verify_release_check(tk, fz)), "release: two lines -> refused")
  writeLines(sprintf("PI-RELEASE stageB freeze_md5=%s date=2026-10-21", unname(tools::md5sum(fz))), tk); chk(!refused(verify_release_check(tk, fz)), "release: valid token (scratch only) -> admitted (check is not vacuous)")
  chk(!file.exists(file.path(VR, "freeze", "STAGEB_PI_RELEASE.txt")), "no release token exists in the harness freeze directory")
  # Stage B task table against the seed lock: every Stage B row admitted at stage B and refused at stage A; every
  # Stage A row refused at stage B; seeds exactly as freeze Sections 6-7
  TT <- utils::read.delim(file.path(VR, "freeze", "verify_tasks.tsv"), stringsAsFactors = FALSE)
  B <- TT[TT$phase %in% c("stageB_m4", "stageB_m1"), ]; A <- TT[TT$phase %in% c("stageA_m4", "stageA_m1"), ]
  chk(all(mapply(function(m, sw, d, s) !refused(verify_seed_check("B", m, sw, d, s)), B$model, B$switch, B$design, B$seed)),
      sprintf("seed lock admits all %d Stage B task-table rows at stage B", nrow(B)))
  chk(all(mapply(function(m, sw, d, s) refused(verify_seed_check("A", m, sw, d, s)), B$model, B$switch, B$design, B$seed)),
      "seed lock refuses every Stage B task-table row at stage A")
  chk(all(mapply(function(m, sw, d, s) refused(verify_seed_check("B", m, sw, d, s)), A$model, A$switch, A$design, A$seed)),
      "seed lock refuses every Stage A task-table row at stage B")
  want <- c(unlist(lapply(c("R01", "R02", "R03", "R04", "R23", "R24", "R26", "R28"), function(d) paste(d, 41001:41005))),
            paste("R25", 41001:41010), paste("R27", 41001:41010), unlist(lapply(VERIFY_M1_DESIGNS, function(d) paste(d, 42001:42005))))
  chk(setequal(paste(B$design, B$seed), want) && !anyDuplicated(paste(B$design, B$seed)) && nrow(B) == 80 &&
        all(B$R == 10000) && all(B$cpus == 19) && all(B$switch[B$model == "m4"] == "off") && all(B$switch[B$model == "m1"] == "weibull"),
      "Stage B task table: 60 M4 (dropout off) + 20 seamless (Weibull) tasks, one per design x seed, R 10,000, 19 CPUs, seeds as frozen")
}
if (PART == "readoutB") {
  # toy Stage B layout: counts chosen so that both verdicts occur; limits checked against qbeta directly
  W <- a[2]; unlink(W, recursive = TRUE); dir.create(W, recursive = TRUE)
  TT <- utils::read.delim(file.path(VR, "freeze", "verify_tasks.tsv"), stringsAsFactors = FALSE)
  b4 <- TT[TT$phase == "stageB_m4", ]; b1 <- TT[TT$phase == "stageB_m1", ]; b4$seed <- as.integer(b4$seed); b1$seed <- as.integer(b1$seed)
  pc <- c(R01 = 8400, R02 = 8300, R03 = 8200, R04 = 8100, R23 = 8400, R24 = 8350, R25 = 8390, R26 = 8150, R27 = 8250, R28 = 8100)
  tc <- c(R01 = 900, R02 = 850, R03 = 800, R04 = 700, R23 = 760, R24 = 820, R25 = 980, R26 = 600, R27 = 930, R28 = 890)
  nm <- c(R01 = 47, R02 = 31, R03 = 30, R04 = 32, R23 = 124, R24 = 104, R25 = 99, R26 = 116, R27 = 98, R28 = 101)
  mf <- c(R01 = 24, R02 = 24, R03 = 24, R04 = 4, R23 = 24, R24 = 24, R25 = 24, R26 = 4, R27 = 4, R28 = 4)
  mk4 <- function(root, i, stage = "B") { d <- b4$design[i]; o <- file.path(root, paste0("stageB_m4_", b4$task[i])); dir.create(o, recursive = TRUE)
    utils::write.csv(data.frame(design_id = d, seed = b4$seed[i], R = 10000, n_rep = 10000, mode = "p6", row_used = "own", error_flag = FALSE,
      power_count = pc[[d]], type1_count = tc[[d]], power = pc[[d]] / 1e4, type1 = tc[[d]] / 1e4, EN_null = 60 + b4$seed[i] %% 7, EN_alt = 80,
      theta_total_n = nm[[d]], m_family = mf[[d]], alloc_core_s = 1000), file.path(o, "rows.csv"), row.names = FALSE)
    writeLines(c(paste0("stage\t", stage), "switch\toff"), file.path(o, "verify_manifest.txt")) }
  mk1 <- function(root, i) { o <- file.path(root, paste0("stageB_m1_", b1$task[i]), "weibull_m1"); dir.create(o, recursive = TRUE)
    utils::write.csv(data.frame(stage = "B", scenario_id = b1$design[i], seed = b1$seed[i], R = 10000, mode = "weibull", EN_null = 81, EN_alt = 93,
      power = 0.7097, type1 = 0.0036, type1_between = 0.0339, P_conversion_null = 0.0022, P_conversion_alt = 0.6165, alloc_core_s = 700),
      file.path(o, "row.csv"), row.names = FALSE) }
  M4 <- file.path(W, "m4"); M1 <- file.path(W, "m1")
  for (i in seq_len(nrow(b4))) mk4(M4, i); for (i in seq_len(nrow(b1))) mk1(M1, i)
  ro <- function(m4, m1, out, spend = "1.0") system2("Rscript", c(file.path(VR, "R", "verify_readout_B.R"), "--m4", m4, "--m1", m1,
    "--tasks", file.path(VR, "freeze", "verify_tasks.tsv"), "--freeze", file.path(VR, "freeze", "VERIFY_FREEZE.md"), "--spend", spend, "--out", out), stdout = FALSE, stderr = FALSE)
  rc <- ro(M4, M1, file.path(W, "ro")); r <- utils::read.csv(file.path(W, "ro", "stageB_m4_designs.csv"), stringsAsFactors = FALSE)
  s <- utils::read.csv(file.path(W, "ro", "stageB_seamless_designs.csv"), stringsAsFactors = FALSE)
  g <- function(d) r[r$design == d, ]
  chk(rc == 0 && nrow(r) == 10 && nrow(s) == 4 && all(r$verdict != "unresolved"), "readoutB: complete toy layout, exit 0, 10 + 4 designs resolved")
  chk(abs(g("R01")$power_LL - qbeta(0.05 / 24, 42000, 50000 - 42000 + 1)) < 1e-12 && abs(g("R01")$type1_UL - qbeta(1 - 0.05 / 24, 4501, 50000 - 4500)) < 1e-12,
      "readoutB: F1 (R01, m 24, n 50,000) CP limits equal qbeta(a, x, n - x + 1) and qbeta(1 - a, x + 1, n - x)")
  chk(abs(g("R27")$power_LL - qbeta(0.0125, 82500, 100000 - 82500 + 1)) < 1e-12 && abs(g("R27")$type1_UL - qbeta(1 - 0.0125, 9301, 100000 - 9300)) < 1e-12 &&
        g("R27")$n_pooled == 100000, "readoutB: F2 (R27, m 4, ten seeds pooled to n 100,000) CP limits equal qbeta")
  chk(abs(g("R04")$type1_UL - qbeta(1 - 0.0125, 3501, 50000 - 3500)) < 1e-12, "readoutB: F3 (R04, m 4) type I limit equals qbeta")
  s1 <- s[s$design == "cohortB_hybrid_minimax_bidir", ]
  chk(abs(s1$power_LL - qbeta(0.05 / 12, 35485, 50000 - 35485 + 1)) < 1e-12 && abs(s1$type1_between_UL - qbeta(1 - 0.05 / 12, 1696, 50000 - 1695)) < 1e-12 &&
        abs(s1$conv_H1_LL_pw95 - qbeta(0.05, 30825, 50000 - 30825 + 1)) < 1e-12, "readoutB: F4 (m 12) power and between-arm limits and pointwise conversion limit equal qbeta")
  chk(g("R01")$verdict == "certified" && g("R25")$verdict == "not certified (type I)" && all(grepl("^not certified \\(power", s$verdict)),
      "readoutB: verdicts (R01 certified; R25 type I UL > 0.10 not certified; seamless power LL < 0.80 not certified)")
  dm <- utils::read.csv(file.path(W, "ro", "stageB_dominance.csv"), stringsAsFactors = FALSE)
  chk(dm$state[dm$pair == "R27 vs R25"] == "O5 comparator not certified" && dm$state[dm$pair == "R28 vs R24"] %in% c("S1 certified and dominates", "S2 certified, does not dominate"),
      "readoutB: dominance pairs #27 vs #25 and #28 vs #24 classified with the P6 states")
  i <- which(b4$design == "R23" & b4$seed == 41003); unlink(file.path(M4, paste0("stageB_m4_", b4$task[i])), recursive = TRUE)
  j <- which(b1$design == "cohortB_hybrid_H0_bidir" & b1$seed == 42005); unlink(file.path(M1, paste0("stageB_m1_", b1$task[j])), recursive = TRUE)
  rc <- ro(M4, M1, file.path(W, "ro2")); r2 <- utils::read.csv(file.path(W, "ro2", "stageB_m4_designs.csv"), stringsAsFactors = FALSE)
  s2 <- utils::read.csv(file.path(W, "ro2", "stageB_seamless_designs.csv"), stringsAsFactors = FALSE)
  chk(rc == 1 && r2$verdict[r2$design == "R23"] == "unresolved" && s2$verdict[s2$design == "cohortB_hybrid_H0_bidir"] == "unresolved" &&
        sum(r2$verdict == "unresolved") == 1 && sum(s2$verdict == "unresolved") == 1, "readoutB: one missing task -> that design unresolved (M4 and seamless), others unchanged, exit 1")
  R2 <- file.path(W, "m4rerun"); mk4(R2, i)
  rc <- ro(paste(M4, R2, sep = ","), M1, file.path(W, "ro3")); r3 <- utils::read.csv(file.path(W, "ro3", "stageB_m4_designs.csv"), stringsAsFactors = FALSE)
  chk(r3$verdict[r3$design == "R23"] != "unresolved", "readoutB: the missing task supplied by a rerun directory resolves the design")
  mk4(R2, 1); rc <- ro(paste(M4, R2, sep = ","), M1, file.path(W, "ro4")); r4 <- utils::read.csv(file.path(W, "ro4", "stageB_m4_designs.csv"), stringsAsFactors = FALSE)
  chk(r4$verdict[r4$design == "R01"] == "unresolved", "readoutB: a task with two valid outputs (duplicate) -> unresolved")
  unlink(R2, recursive = TRUE); dir.create(R2); mk4(R2, i, stage = "A"); rc <- ro(paste(M4, R2, sep = ","), M1, file.path(W, "ro5"))
  r5 <- utils::read.csv(file.path(W, "ro5", "stageB_m4_designs.csv"), stringsAsFactors = FALSE)
  chk(r5$verdict[r5$design == "R23"] == "unresolved", "readoutB: an output whose manifest is not stage B -> unresolved")
  rc <- ro(M4, M1, file.path(W, "ro6"), spend = "NA")
  chk(rc == 2 && file.exists(file.path(W, "ro6", "NO-VERDICT.txt")) && !file.exists(file.path(W, "ro6", "STAGE-B-READOUT.md")), "readoutB: spend NA -> NO VERDICT, no results")
}
if (PART == "m4") {
  .libPaths(c(a[2], .libPaths())); sl <- evolveTrial:::slice_arm_data_at_time
  # T-R3 / T-R6 scripted registry: 5 patients, cut at 20 months, max follow-up 120
  e <- c(0, 2, 5, 9, 15); Tt <- c(10, 30, 3, 8, 100); C <- c(8, 50, 1, 4, 7)
  reg <- data.frame(id = 1:5, enroll_time = e, true_event_time = Tt, random_censor_time = Inf)
  cut <- 20; av <- pmin(pmax(0, cut - e), 120); ot <- pmin(Tt, av); ev <- as.integer(Tt <= av)
  s0 <- sl(reg, cut, 120, c(0, 6, 12, 24))
  chk(identical(s0$patient_data$observed_time, ot) && identical(s0$patient_data$event_status, ev),
      "T-R3 dropout off (C = Inf): observed = min(T, cut - e, 120), event = T <= min(cut - e, 120) for every patient")
  chk(sum(Tt > av & ot < av) == 0 && s0$metrics$events_total == sum(ev), "T-R3 zero patients censored before the data cut except administratively")
  chk(is.finite(s0$metrics$median_followup) && s0$metrics$median_followup == stats::median(ot) &&
        isTRUE(all.equal(s0$metrics$person_time_total, sum(ot))), "T-R6 median follow-up and person-time finite and equal closed form with C = Inf")
  reg2 <- reg; reg2$random_censor_time <- C; s1 <- sl(reg2, cut, 120, c(0, 6, 12, 24))
  chk(s1$metrics$events_total == sum(Tt <= pmin(C, av)) && s1$metrics$events_total < s0$metrics$events_total &&
        isTRUE(all.equal(s1$metrics$person_time_total, sum(pmin(Tt, C, av)))), "T-R3 positive control: finite C censors (fewer events, closed form)")
  chk(identical(sl(reg2[1, ], 20, 120, c(0, 24))$metrics$events_total, 0L) && identical(sl(reg[1, ], 20, 120, c(0, 24))$metrics$events_total, 1L),
      "T-R3 the [C4]-type case: event at 10, dropout at 8 -> 0 events with dropout, 1 without")
  f <- formals(evolveTrial::run_simulation_pure)
  chk(identical(f$random_dropout, TRUE) && tail(names(f), 1) == "random_dropout", "M4 formal random_dropout = TRUE, appended last (no positional shift)")
  msg <- function(expr) tryCatch({ force(expr); "" }, error = function(e) conditionMessage(e))
  chk(grepl("random_dropout", msg(evolveTrial::run_simulation_pure(random_dropout = NA))) && grepl("random_dropout", msg(evolveTrial::run_simulation_pure(random_dropout = "no"))),
      "M4 random_dropout NA or non-logical refused")
}
if (PART == "m1") {
  .libPaths(c(a[2], .libPaths())); h <- evolveTrial:::hybrid_dgp_times_test_cpp
  cp <- c(0, 6, 12, 24); n <- 1e5
  for (m in c(6, 7.5, 9)) {
    sc <- m / log(2)^(1 / 1.3)
    set.seed(11); u <- runif(n); set.seed(11); t <- h(n, "weibull", rep(log(2) / m, 3), cp, 1.3, sc)
    rel <- max(abs(t - qweibull(u, 1.3, sc, lower.tail = FALSE)) / qweibull(u, 1.3, sc, lower.tail = FALSE))
    chk(rel <= 1e-12, sprintf("T-C2 inverse CDF equals qweibull(u, lower.tail = FALSE) on the same uniforms, median %g (max rel %.2e)", m, rel))
    chk(abs(pweibull(m, 1.3, sc) - 0.5) <= 1e-14, sprintf("T-C3 scale median/log(2)^(1/1.3) gives pweibull(m) = 0.5, m = %g", m))
    set.seed(5); t1 <- h(n, "weibull", rep(log(2) / m, 3), cp, 1, m / log(2)); set.seed(5); t0 <- h(n, "exponential", rep(log(2) / m, 3), cp, 1, 1)
    chk(max(abs(t1 - t0) / t0) <= 1e-12, sprintf("T-C4 shape 1, scale 1/lambda equals the PWE path to 1e-12 relative, median %g", m))
    set.seed(9); invisible(h(57, "weibull", rep(1, 3), cp, 1.3, sc)); sw <- .Random.seed
    set.seed(9); invisible(h(57, "exponential", rep(log(2) / m, 3), cp, 1, 1)); se <- .Random.seed
    chk(identical(sw, se), sprintf("T-C5 Weibull and PWE draws consume the same uniforms (RNG state equal after 57 draws), m = %g", m))
  }
  if (length(a) >= 5) {
    old <- readLines(a[3]); new <- readLines(a[4])
    body_of <- function(L, head) { i <- grep(head, L, fixed = TRUE)[1]; j <- i - 1 + which(L[i:length(L)] == "}")[1]; L[i:j] }
    for (fn in c("List simulate_future_arm_internal(", "double compute_pp_predictive_internal(", "arma::vec simulate_pwe_survival_batch_internal(int n, const arma::vec& lambda,\n"))
      { hd <- sub("\n", "", fn); bo <- body_of(old, hd); bn <- body_of(new, hd)
        chk(length(bo) > 3 && identical(bo, bn), sprintf("T-C6 static: %s unchanged by the patch", hd)) }
    lg <- utils::read.delim(a[5], header = FALSE, colClasses = "character")
    sc <- as.numeric(strsplit(lg$V5[1], ",")[[1]])          # rbind order: rows alt, null, null_between; cols ref, exp (column-major)
    want <- c(6, 6, 7.5, 9, 6, 7.5) / log(2)^(1 / 1.3)
    chk(all(lg$V4 == "weibull") && max(abs(sc - want) / want) <= 1e-14, "T-C3 echoed scales (the ones the wrapper passed) equal median/log(2)^(1/1.3) for ref 6/6/7.5 and exp 9/6/7.5")
  }
}
cat(sprintf("== unit %s: %d PASS, %d FAIL\n", PART, n_ok, n_bad)); quit(status = if (n_bad) 1 else 0)
