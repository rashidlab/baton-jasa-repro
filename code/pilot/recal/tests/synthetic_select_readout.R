# synthetic_select_readout.R -- dry run of the frozen selection and the F4 readout on synthetic rows (no simulation).
#   Rscript synthetic_select_readout.R <pilot/recal/R/recal_select_readout.R> <work dir>
# Searches: 1 minimax gate success (certifiable), 2 H0 gate success (power 0.802 at certification -> not certified),
# 3 balanced lost (no result: FAILED SEARCH), 4 H1 gate success but one certification seed row missing -> unresolved.
# Then: Stage 2 gate pass selected, Stage 2 verification failing nominal = failed search, F0 validated fallback selected.
# Also: a smoke-run result is refused, a non-weibull call fails the search, a second selection is refused, an edited
# cert_design.csv is refused at readout.
a <- commandArgs(TRUE); SR <- normalizePath(a[1]); W <- a[2]
unlink(W, recursive = TRUE); dir.create(W, recursive = TRUE)
PN <- c("eff_sa", "fut_sa", "ev_sa", "nmax_sa", "pp_go", "pp_nogo", "eff_ba", "fut_ba", "ev_ba", "n_add_ba", "hr_margin", "prior_strength", "n_intervals")
TH <- c(0.88, 0.36, 23, 79, 0.81, 0.28, 0.89, 0.045, 49, 30.76, 0.155, 0.236, 3)
SID <- c("cohortB_hybrid_minimax_bidir", "cohortB_hybrid_H0_bidir", "cohortB_hybrid_balanced_bidir", "cohortB_hybrid_H1_bidir")
np <- 0L; nf <- 0L; ck <- function(ok, what) { if (isTRUE(ok)) np <<- np + 1L else nf <<- nf + 1L; cat(if (isTRUE(ok)) "PASS" else "FAIL", what, "\n") }
run <- function(...) system2("Rscript", c(SR, ...), stdout = TRUE, stderr = TRUE)
mk <- function(base, t, echo = "weibull", smoke = 0L, keep = TRUE, path = "s1", power = 0.83) {
  d <- file.path(base, paste0("search_", t)); dir.create(d, recursive = TRUE)
  utils::write.csv(data.frame(call = 1:4, site = c("bo", "bo", "gate", "verify"), R = c(3000, 3000, 10000, 10000),
                              engine_echo = c("weibull", echo, "weibull", "weibull"), switch_calls = 3), file.path(d, "evals.csv"), row.names = FALSE)
  if (!keep) return(invisible())
  th <- as.list(stats::setNames(TH + c(0, 0, 0, t, rep(0, 9)), PN))
  met <- list(power = power, type1 = 0.04, type1_between = 0.03, P_conversion = 0.6, P_conversion_null = 0.01, EN_null = 70, EN_alt = 90)
  res <- if (path == "s1") list(early_exit = TRUE, early_exit_reason = "validation_success", best_theta = unlist(th), best_objective = 60 + t,
              verification = list(metrics = met, n_rep = 10000L), fit_stage1 = list(history = data.frame(x = seq_len(200))))
    else list(best_theta = th, best_objective = 60 + t, verification = unlist(met),   # F0 non-early-exit return shape
              fit_stage1 = list(history = data.frame(x = seq_len(200)), best_objective = 70), fit_stage2 = list(best_objective = 60 + t),
              fit_stage3 = list(best_objective = NA_real_), diagnostics = list(validated_fallback_used = path == "fallback"))
  saveRDS(list(result = res, scenario_id = SID[t], seed = c(50001L, 51001L, 52001L, 53001L)[t], smoke_R = smoke), file.path(d, "search_result.rds"))
}
S1 <- file.path(W, "srch"); mk(S1, 1); mk(S1, 2); mk(S1, 3, keep = FALSE); mk(S1, 4)
o <- run("--phase", "select", "--search", S1, "--out", file.path(W, "sel"))
sel <- utils::read.csv(file.path(W, "sel", "selected.csv")); cd <- utils::read.csv(file.path(W, "sel", "cert_design.csv"))
ck(identical(sel$philosophy, c("minimax", "H0", "H1")), "three designs selected; balanced (no result) is a FAILED SEARCH")
ck(any(grepl("balanced .*FAILED SEARCH", o)), "readout lists the failed search")
ck(nrow(cd) == 15L && all(cd$cert_seed == rep(48001:48005, 3)) && all(cd$point_id == 1:15), "cert_design: 3 designs x seeds 48001-48005")
ck(file.exists(file.path(W, "sel", "selected.md5")) && file.exists(file.path(W, "sel", "cert_design.md5")), "md5 written with the selection")
ck(!is.null(attr(suppressWarnings(run("--phase", "select", "--search", S1, "--out", file.path(W, "sel"))), "status")), "second selection refused")
S2 <- file.path(W, "srch2"); mk(S2, 1, echo = "exponential"); mk(S2, 2, smoke = 200L); mk(S2, 3); mk(S2, 4)
o2 <- run("--phase", "select", "--search", S2, "--out", file.path(W, "sel2"))
ck(any(grepl("minimax .*FAILED SEARCH.*not echoing weibull", o2)), "a non-weibull call fails the search")
ck(any(grepl("H0 .*FAILED SEARCH.*smoke run", o2)), "a smoke result is not a search")
# coordinator decision 6: a gate pass at Stage 2/3 (F0 final R 10,000 verification at nominal) selects F0's design
S3 <- file.path(W, "srch3"); mk(S3, 1, path = "s2"); mk(S3, 2, path = "s2", power = 0.79); mk(S3, 3, path = "fallback"); mk(S3, 4, keep = FALSE)
o3 <- run("--phase", "select", "--search", S3, "--out", file.path(W, "sel3"))
s3 <- utils::read.csv(file.path(W, "sel3", "selected.csv"))
ck(identical(s3$philosophy, c("minimax", "balanced")), "Stage 2 gate pass (minimax) and validated fallback (balanced) selected")
ck(identical(s3$gate_stage, c("Stage 2 final verification", "Stage 1 gate (F0 validated fallback)")), "gate stage recorded")
ck(any(grepl("H0 .*FAILED SEARCH.*no gate pass \\(Stage 2 final verification metrics fail", o3)), "Stage 2 verification below nominal power: failed search")
ck(any(grepl("H1 .*FAILED SEARCH.*no search_result", o3)), "no result by --time: failed search")
# certification rows (seamless_screen.R layout)
C <- file.path(W, "cert"); dir.create(C)
pw <- c(minimax = 0.83, H0 = 0.802, H1 = 0.85)
for (i in 1:3) {
  x <- cd[cd$set == sel$philosophy[i], ]; if (i == 3) x <- x[-5, ]
  r <- data.frame(point_id = x$point_id, set = x$set, seed = x$cert_seed, R = 10000L, x[PN], status = "ok", power = pw[[i]], type1 = 0.05,
                  type1_between = 0.03, P_conversion = 0.62, P_conversion_alt = 0.62, P_conversion_null = 0.01, E0N = 70 + i, E1N = 90, engine_echo = "weibull")
  dir.create(file.path(C, paste0("certify_", i))); utils::write.csv(r, file.path(C, paste0("certify_", i), "rows.csv"), row.names = FALSE)
}
run("--phase", "readout", "--cert", C, "--select", file.path(W, "sel"), "--out", file.path(W, "ro"))
f4 <- utils::read.csv(file.path(W, "ro", "f4_recal.csv"))
ck(f4$verdict[1] == "certified", "minimax certified (power 0.83, n 50,000)")
ck(grepl("^not certified \\(power\\)", f4$verdict[2]), "H0 not certified on power (0.802: LL < 0.80 at alpha 0.05/20)")
ck(f4$verdict[3] == "unresolved", "H1 unresolved (one seed row missing)")
ck(abs(f4$power_LL[1] - stats::qbeta(0.05 / 20, 41500, 50000 - 41500 + 1)) < 1e-12, "power LL = exact CP at alpha 0.05/20 on pooled counts (F4-R)")
ck(isTRUE(f4$Pc_H0_le_0.10[1]) && f4$Pc_H1_LL95[1] > 0.5, "conversion probabilities reported pointwise")
cat("x\n", file = file.path(W, "sel", "cert_design.csv"), append = TRUE)
ck(!is.null(attr(suppressWarnings(run("--phase", "readout", "--cert", C, "--select", file.path(W, "sel"), "--out", file.path(W, "ro2"))), "status")), "edited cert_design.csv refused at readout")
cat(sprintf("synthetic_select_readout: %d PASS, %d FAIL\n", np, nf)); quit(status = if (nf) 1 else 0)
