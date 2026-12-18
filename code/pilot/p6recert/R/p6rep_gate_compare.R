# Gate 2-4 comparisons for the reported-design harness (run on the shared university cluster: Rscript out/gate_compare.R; log out/gate_compare.log).
H <- "/proj/LAB/USER/e2_ll/harness_p6reported/out"
rd <- function(tag) { fs <- list.files(file.path(H, tag), "^row_.*rds$", recursive = TRUE, full.names = TRUE); setNames(lapply(fs, readRDS), basename(fs)) }
cat("== Gate 2: FALSE path (7565a17, option FALSE, F 0) vs frozen 422eb40, seed 3025, R 500, 2 CPUs\n")
A <- rd("dry_p6false_R500"); B <- rd("dry_frozen_R500")
for (id in c("R01", "R24")) { a <- Filter(function(x) x$row$design_id == id, A)[[1]]; b <- Filter(function(x) x$row$design_id == id, B)[[1]]
  stopifnot(a$row$seed == b$row$seed, a$row$R == b$row$R, a$row$cpus == b$row$cpus)
  cat(sprintf("%s %s: identical(full wrapper output) = %s | power %.4f/%.4f type1 %.4f/%.4f EN0 %.3f/%.3f | futility-stop events identical = %s | builds %s / %s | rows error_flag %s/%s\n",
    id, a$row$sid, identical(a$res, b$res), a$row$power, b$row$power, a$row$type1, b$row$type1, a$row$EN_null, b$row$EN_null,
    identical(a$events$F[order(a$events$F$hyp, a$events$F$time, a$events$F$enrolled), c("hyp","arm","time","enrolled","cap")], b$events$F[order(b$events$F$hyp, b$events$F$time, b$events$F$enrolled), c("hyp","arm","time","enrolled","cap")]),
    a$row$et_build, b$row$et_build, a$row$error_flag, b$row$error_flag)) }
cat("== Gate 3: run_scenarios calls, F, option, per-FORK-worker build (all p6 dry rows)\n")
P <- c(rd("dry_p6_R100"), rd("dry_p6_R100_refrow"))
r <- do.call(rbind, lapply(P, function(x) { W <- x$events$W; data.frame(design = x$row$design_id, seed = x$row$seed, row_used = x$row$row_used,
  calls = x$row$override_calls, F = x$row$override_F, opt = x$row$override_opt, n_worker_pids = length(unique(W$pid)),
  worker_builds = paste(unique(W$build), collapse = ","), worker_frame_opt = paste(unique(W$frame_opt), collapse = ","),
  worker_frame_F = paste(unique(W$frame_F), collapse = ","), hyps = paste(sort(unique(W$hyp)), collapse = ","),
  postT = sum(x$split$after_full_postT), err = x$row$error_flag, msg = substr(x$row$error_msg, 1, 40)) }))
r$n <- 1; print(aggregate(n ~ calls + F + opt + worker_builds + worker_frame_opt + worker_frame_F + hyps + postT, r, sum))
cat("rows:", nrow(r), " min worker pids per row:", min(r$n_worker_pids), " errored rows (all R03, bounds guard):", paste(unique(r$design[r$err]), collapse=","), "\n")
cat("== Gate 4: own row vs reference row (P-SA / P-B), p6, R 100, same seeds\n")
own <- rd("dry_p6_R100"); ref <- rd("dry_p6_R100_refrow")
for (x in ref) { o <- Filter(function(y) y$row$design_id == x$row$design_id && y$row$seed == x$row$seed, own)[[1]]
  cat(sprintf("%s seed %d: own %s vs ref %s identical(full output) = %s\n", x$row$design_id, x$row$seed, o$row$scenario_row, x$row$scenario_row, identical(o$res, x$res))) }
cat("== Gate 4 detail: which output elements differ (own vs reference row)\n")
for (x in ref) { o <- Filter(function(y) y$row$design_id == x$row$design_id && y$row$seed == x$row$seed, own)[[1]]
  m1 <- o$res; m2 <- x$res; dn <- names(m1)[!mapply(identical, as.list(unname(m1)), as.list(unname(m2)))]
  v1 <- attr(m1, "variance"); v2 <- attr(m2, "variance"); vd <- names(v1)[!mapply(identical, as.list(unname(v1)), as.list(unname(v2)))]
  sim <- c("power","type1","EN_null","EN_alt","EE_null","EE_alt","ET_null","ET_alt","PET_eff_null","PET_eff_alt","PET_fut_null","PET_fut_alt")
  cat(sprintf("%s seed %d: differing values {%s}; differing variances {%s}; simulation metrics identical = %s; n_rep identical = %s; futility events identical = %s\n",
    x$row$design_id, x$row$seed, paste(dn, collapse=","), paste(vd, collapse=","), identical(unname(m1[sim]), unname(m2[sim])),
    identical(attr(m1,"n_rep"), attr(m2,"n_rep")), identical(nrow(o$events$F), nrow(x$events$F)))) }
