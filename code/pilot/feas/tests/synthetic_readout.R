# synthetic_readout.R -- dry run of select_and_readout.R on synthetic rows (no simulation). Local only.
#   Rscript pilot/feas/tests/synthetic_readout.R <work dir>
# Cases: A no screen-feasible point -> INFEASIBLE; B feasible + confirm passes -> FEASIBLE; C feasible + confirm fails
# -> INCONCLUSIVE; D a confirm row missing -> NO OUTCOME; E 12 feasible -> K = 10 frozen, ranking order, second
# selection refused; F timeout (points not evaluated) reported. Also the Section 1.4 objective against the stored
# historical H1 weighted_EN_N (87.667106).
W <- commandArgs(TRUE)[1]; unlink(W, recursive = TRUE); dir.create(W, recursive = TRUE)
HERE <- normalizePath(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), ".."))
RO <- file.path(HERE, "R", "select_and_readout.R"); DES <- file.path(HERE, "design", "design_300.csv")
D <- utils::read.csv(DES, stringsAsFactors = FALSE)
np <- 0L; nf <- 0L
ok <- function(cond, msg) { if (isTRUE(cond)) { np <<- np + 1L; cat("PASS", msg, "\n") } else { nf <<- nf + 1L; cat("FAIL", msg, "\n") } }
run <- function(...) { o <- suppressWarnings(system2("Rscript", c(RO, ...), stdout = TRUE, stderr = TRUE)); list(out = o, rc = attr(o, "status") %||% 0L) }
`%||%` <- function(x, y) if (is.null(x)) y else x
mk <- function(ids, R, power = 0.70, type1 = 0.01, t1b = 0.03, pc = 0.60, pc0 = 0.003, seed = NULL, set = NULL) {
  n <- length(ids)
  data.frame(point_id = ids, set = set %||% D$set[match(ids, D$point_id)], seed = seed %||% (46000L + ids), R = R, status = "ok",
             power = rep_len(power, n), type1 = rep_len(type1, n), type1_between = rep_len(t1b, n), P_conversion = rep_len(pc, n),
             P_conversion_alt = rep_len(pc, n), P_conversion_null = rep_len(pc0, n), E0N = 60 + ids / 10, E1N = 90, nmax_ba = 60L, N_max = 120L,
             obj_minimax = 1, obj_H0 = 1, obj_balanced = 1, obj_H1 = 1, var_power = 1e-4, var_type1 = 1e-5, var_type1_between = 1e-5,
             wall_s = 10, cpus = 19L, alloc_core_s = 190, engine_echo = "weibull", stringsAsFactors = FALSE)
}
put <- function(x, dir, ntask = 10L) { g <- split(x, cut(seq_len(nrow(x)), min(ntask, nrow(x)), labels = FALSE))
  for (i in seq_along(g)) { d <- file.path(dir, sprintf("task_%02d", i)); dir.create(d, recursive = TRUE); utils::write.csv(g[[i]], file.path(d, "rows.csv"), row.names = FALSE) } }
outcome <- function(r) sub("^OUTCOME: *", "", grep("^OUTCOME", r$out, value = TRUE))

# A: high-power points all fail type I or conversion; others underpowered -> INFEASIBLE
x <- mk(1:300, 3000L, power = c(0.85, 0.72), type1 = c(0.12, 0.01))
put(x, file.path(W, "A/rows")); r <- run("--phase", "screen", "--rows", file.path(W, "A/rows"), "--design", DES, "--out", file.path(W, "A/ro"))
ok(identical(outcome(r), "INFEASIBLE") && !file.exists(file.path(W, "A/ro/candidates.csv")), "A: no screen-feasible point -> INFEASIBLE, no candidate file")
fr <- readLines(file.path(W, "A/ro/SCREEN-READOUT.md"))
ok(any(grepl("Maximum power among points meeting the other four screen constraints: 0.7200", fr)), "A: frontier reports max power 0.72 among the other-four-feasible points")

# B/C/D: three screen-feasible points (one barely), confirm variants
x <- mk(1:300, 3000L); x$power[c(5, 150, 299)] <- c(0.86, 0.83, 0.812)
for (cs in c("B", "C", "D")) {
  put(x, file.path(W, cs, "rows")); r <- run("--phase", "screen", "--rows", file.path(W, cs, "rows"), "--design", DES, "--out", file.path(W, cs, "ro"))
  C <- utils::read.csv(file.path(W, cs, "ro/candidates.csv"))
  ok(identical(C$point_id, c(5L, 150L, 299L)) && identical(C$confirm_seed, 47001:47003), paste(cs, ": 3 candidates ranked by smallest standardized margin, seeds 47001-47003"))
  pw <- switch(cs, B = c(0.84, 0.79, 0.80), C = c(0.805, 0.79, 0.80), D = c(0.84, 0.79, 0.80))
  y <- mk(C$point_id, 10000L, power = pw, seed = C$confirm_seed)
  if (cs == "D") y <- y[-1, ]
  put(y, file.path(W, cs, "conf"), 2L)
  r <- run("--phase", "confirm", "--candidates", file.path(W, cs, "ro/candidates.csv"), "--rows", file.path(W, cs, "conf"), "--out", file.path(W, cs, "cro"))
  want <- switch(cs, B = "FEASIBLE", C = "INCONCLUSIVE", D = "NO OUTCOME")
  ok(startsWith(outcome(r), want), sprintf("%s: confirm -> %s (got %s)", cs, want, outcome(r)))
}
# B: alpha and the CP limit (power 0.84 at R = 10,000, alpha = 0.05/15)
s <- utils::read.csv(file.path(W, "B/cro/confirm_scored.csv"))
ok(abs(s$power_cp[1] - stats::qbeta(0.05 / 15, 8400, 1601)) < 1e-12 && s$pass[1] && !s$pass[2], "B: CP lower limit at alpha 0.05/(5K), K = 3; only rank 1 passes")

# E: 12 feasible -> K = 10; refuse re-selection; a tampered candidates file is refused at confirm
x <- mk(1:300, 3000L); x$power[1:12] <- seq(0.82, 0.87, length.out = 12)
put(x, file.path(W, "E/rows")); r <- run("--phase", "screen", "--rows", file.path(W, "E/rows"), "--design", DES, "--out", file.path(W, "E/ro"))
C <- utils::read.csv(file.path(W, "E/ro/candidates.csv"))
ok(nrow(C) == 10L && identical(C$point_id, 12:3), "E: 12 screen-feasible -> K = 10 frozen, highest margin first")
r2 <- run("--phase", "screen", "--rows", file.path(W, "E/rows"), "--design", DES, "--out", file.path(W, "E/ro"))
ok(r2$rc != 0, "E: second selection into the same directory refused")
cat("x\n", file = file.path(W, "E/ro/candidates.csv"), append = TRUE)
r3 <- run("--phase", "confirm", "--candidates", file.path(W, "E/ro/candidates.csv"), "--rows", file.path(W, "E/ro"), "--out", file.path(W, "E/cro"))
ok(r3$rc != 0 && any(grepl("frozen md5", r3$out)), "E: edited candidates.csv refused at confirm")

# F: task timeouts -> not-evaluated points reported, outcome from evaluated rows
x <- mk(setdiff(1:300, 271:300), 3000L)
put(x, file.path(W, "F/rows"), 9L); r <- run("--phase", "screen", "--rows", file.path(W, "F/rows"), "--design", DES, "--out", file.path(W, "F/ro"))
ok(any(grepl("not evaluated 30", readLines(file.path(W, "F/ro/SCREEN-READOUT.md")))) && identical(outcome(r), "INFEASIBLE"), "F: 30 not-evaluated points reported; INFEASIBLE on the evaluated 270")

# objective formula vs the stored historical H1 design (EN_alt 87.1794, nmax_ba 51 + 36 = 87)
objective <- function(E0, E1, Nmax, wN, w0, w1) { wN <- min(max(wN, 0.01), 0.99); EN <- w0 * E0 + w1 * E1
  en <- max(0, min(1, (EN - 12) / 148)); nn <- max(0, min(1, (Nmax - 40) / 160)); o <- (1 - wN) * en + wN * nn
  if (wN > 1 - wN) o * 160 + 40 else o * 148 + 12 }
ok(abs(objective(80.2602, 87.1794, 174, 0, 0, 1) - 87.667106) < 1e-5, "objective: H1 formula reproduces stored weighted_EN_N 87.667106")
cat(sprintf("== synthetic readout: %d PASS, %d FAIL\n", np, nf)); quit(status = nf > 0)
