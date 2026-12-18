# e2u_admission_dryrun.R -- admission dry-run projection for E2u (plan Section D item 9), local, no job, no the shared university cluster call.
# Reads the cap, margin, KillWait and time limits from E2U_FREEZE.md and E2c's measured cost per run (core-h and wall of the
# search and of the certification, e2c-primary-analysis-2026-10-24/core_hours.csv) as the projected cost of the E2u run with
# the same method and seed. Prints (1) unit and tranche worst cases, (2) whether tranche-level admission works in sequence in
# any method order, (3) an event simulation of per-run admission (submit_e2u.sh admit rule: spent + remaining worst case of
# unfinished jobs + unit worst case <= cap - margin, tried at time 0 and after every job end, units in E2U_RUN_ORDER) at the
# E2c cost scaled by 1.0, 1.25 and 1.5 (walls and core-h together, capped at the time limit), and at the worst case.
#   Rscript pilot/e2u/cluster/e2u_admission_dryrun.R <E2U_FREEZE.md> <e2c core_hours.csv> [smoke_spent_core_h]
a <- commandArgs(TRUE)
fzl <- readLines(a[1]); ch <- utils::read.csv(a[2], stringsAsFactors = FALSE)
smoke <- if (length(a) >= 3) as.numeric(a[3]) else 5
num <- function(k) { x <- grep(paste0("^", k, ":"), fzl, value = TRUE); if (length(x) != 1) stop(k); as.numeric(sub("^[^:]*:[[:space:]]*", "", x)) }
str <- function(k) { x <- grep(paste0("^", k, ":"), fzl, value = TRUE); if (length(x) != 1) stop(k); trimws(sub("^[^:]*:", "", x)) }
cap <- num("STAGEV_TOTAL_CAP_CORE_H"); mg <- num("STAGEV_ADMIT_MARGIN_CORE_H"); kw <- num("STAGEV_KILLWAIT_MAX_S")
M <- c("pso", "ga", "sa"); order_m <- strsplit(str("E2U_RUN_ORDER"), ",")[[1]]
Ls <- sapply(M, function(m) num(paste0("E2U_SEARCH_TIME_MIN_", toupper(m)))); Lc <- sapply(M, function(m) num(paste0("E2U_CERT_TIME_MIN_", toupper(m))))
ws <- 16 * (Ls * 60 + kw) / 3600; wc <- 19 * (Lc * 60 + kw) / 3600; wu <- ws + wc
cat(sprintf("cap %.1f, margin %.2f, admissible total %.2f core-h; KillWait %d s; smoke spend assumed %.1f core-h (E2c smoke 4.41)\n", cap, mg, cap - mg, kw, smoke))
for (m in M) cat(sprintf("  %-3s search %d min x16 -> %.3f, certification %d min x19 -> %.3f, unit worst %.3f, tranche worst %.3f core-h\n",
                         m, Ls[m], ws[m], Lc[m], wc[m], wu[m], 5 * wu[m]))
cat(sprintf("  sum of the 15 unit worst cases %.1f core-h\n", 5 * sum(wu)))
ch$method <- sub("^PB-([a-z]+)-.*$", "\\1", ch$run_id); ch$seed <- as.integer(sub("^.*-", "", ch$run_id))
ch <- ch[ch$method %in% M, ]
if (nrow(ch) != 15) stop("E2c core_hours.csv: ", nrow(ch), " PSO/GA/SA rows, expected 15")
meas <- tapply(ch$search_core_h + ch$cert_core_h, ch$method, sum)
cat(sprintf("E2c measured (search + certification, failed attempts excluded): pso %.1f, ga %.1f, sa %.1f, total %.1f core-h\n",
            meas["pso"], meas["ga"], meas["sa"], sum(meas)))

# (2) tranche-level admission in sequence: tranche k admitted iff smoke + measured(previous tranches) + worst(k) <= cap - margin
cat("\nTranche-level admission in sequence (each tranche after the previous one finished, at E2c measured cost):\n")
perms <- list(c("sa", "ga", "pso"), c("sa", "pso", "ga"), c("ga", "sa", "pso"), c("ga", "pso", "sa"), c("pso", "sa", "ga"), c("pso", "ga", "sa"))
any_ok <- FALSE
for (p in perms) {
  spent <- smoke; ok <- TRUE; msg <- character(0)
  for (m in p) { need <- spent + 5 * wu[m]; adm <- need <= cap - mg
    msg <- c(msg, sprintf("%s %.1f + %.1f = %.1f %s", m, spent, 5 * wu[m], need, if (adm) "ok" else "REFUSED"))
    if (!adm) { ok <- FALSE; break }; spent <- spent + meas[m] }
  any_ok <- any_ok || ok
  cat(sprintf("  order %-12s %s\n", paste(p, collapse = ","), paste(msg, collapse = "; ")))
}
cat(sprintf("  tranche-level admission possible in some order: %s -> admission unit = %s\n", any_ok, if (any_ok) "tranche" else "run"))

# (3) per-run event simulation
simulate <- function(scale, worst = FALSE) {
  U <- do.call(rbind, lapply(order_m, function(m) { x <- ch[ch$method == m, ]; x <- x[order(x$seed), ]
    data.frame(method = m, seed = x$seed,
               sw = if (worst) unname(Ls[m]) * 60 else pmin(x$search_wall_h * 3600 * scale, unname(Ls[m]) * 60),
               cw = if (worst) unname(Lc[m]) * 60 else pmin(x$cert_wall_h * 3600 * scale, unname(Lc[m]) * 60), stringsAsFactors = FALSE) }))
  U$state <- "queued"; U$t0 <- NA_real_
  t <- 0; done_core <- smoke; admitted <- 0L; min_head <- Inf; max_conc <- 0L; refused_idle <- FALSE
  rem_worst <- function(i, t) { e <- t - U$t0[i]
    if (e < U$sw[i] - 1e-6) 16 * (Ls[U$method[i]] * 60 - e + kw) / 3600 + 19 * (Lc[U$method[i]] * 60 + kw) / 3600
    else 19 * (Lc[U$method[i]] * 60 - (e - U$sw[i]) + kw) / 3600 }
  spent_run <- function(i, t) { e <- t - U$t0[i]; if (e < U$sw[i] - 1e-6) 16 * e / 3600 else (16 * U$sw[i] + 19 * (e - U$sw[i])) / 3600 }
  repeat {
    run <- which(U$state == "running")
    # admit as many queued units, in order, as the rule allows now
    for (i in which(U$state == "queued")) {
      committed <- done_core + sum(vapply(run, spent_run, 0, t = t)) + sum(vapply(run, rem_worst, 0, t = t))
      head <- cap - mg - (committed + wu[U$method[i]])
      if (head >= 0) { U$state[i] <- "running"; U$t0[i] <- t; admitted <- admitted + 1L; min_head <- min(min_head, head); run <- c(run, i) } else break
    }
    max_conc <- max(max_conc, length(run))
    if (!length(run)) { if (any(U$state == "queued")) refused_idle <- TRUE; break }
    ev <- vapply(run, function(i) { e <- t - U$t0[i]; if (e < U$sw[i] - 1e-6) U$t0[i] + U$sw[i] else U$t0[i] + U$sw[i] + U$cw[i] }, 0)
    if (min(ev) <= t - 1e-6) stop("event simulation did not advance")
    t <- min(ev)
    for (i in run) if (abs(U$t0[i] + U$sw[i] + U$cw[i] - t) < 1e-6) { U$state[i] <- "done"; done_core <- done_core + (16 * U$sw[i] + 19 * U$cw[i]) / 3600 }
  }
  list(admitted = admitted, refused_idle = refused_idle, spent = done_core, makespan_h = t / 3600, min_head = min_head, max_conc = max_conc,
       refused = paste(paste(U$method, U$seed)[U$state == "queued"], collapse = ", "))
}
cat(sprintf("\nPer-run admission (order %s; event simulation, Slurm queue wait ignored):\n", paste(order_m, collapse = ",")))
for (sc in list(list(1, FALSE, "E2c cost x 1.00"), list(1.25, FALSE, "E2c cost x 1.25"), list(1.5, FALSE, "E2c cost x 1.50"), list(1, TRUE, "every job at its time limit"))) {
  r <- simulate(sc[[1]], sc[[2]])
  cat(sprintf("  %-28s admitted %2d of 15, projected spend %7.1f core-h (incl. smoke), makespan %5.1f h, max units in flight %d, min headroom at admission %.1f%s\n",
              sc[[3]], r$admitted, r$spent, r$makespan_h, r$max_conc, r$min_head,
              if (r$refused_idle) paste0("; REFUSED BY THE CAP once idle: ", r$refused) else ""))
}
sc <- seq(1, 1.5, by = 0.01); ok <- vapply(sc, function(k) simulate(k)$admitted == 15L, TRUE)
cat(sprintf("  largest cost multiplier (step 0.01) at which all 15 units are admitted: %s\n", if (any(ok)) format(max(sc[ok])) else "none"))
