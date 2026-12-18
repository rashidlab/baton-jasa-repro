# local_checks.R -- local tests of the Stage II driver outputs (not evidence; R 200 smoke runs).
#   Rscript local_checks.R <smoke dir> [<smoke dir> ...]          (1)-(2)
#   Rscript local_checks.R --paths <screen rows.csv> <point_id>    (3) needs the recal_search.R environment variables
# (1) every wrapper call: EN_total = w_null E0 + w_alt E1 and weighted_EN_N = Section 1.4 formula with the
#     philosophy's weights (live engine outputs); echo weibull on every call.
# (2) warm-start rows in the BATON history: objective = the same formula on the stored Stage I outcomes; feasible flag
#     = BATON is_feasible under the stored constraints; gate constraints nominal.
# (3) the search wrapper (F0 parser path, staged CSV) and the Stage I / certification wrapper (seamless_screen.R,
#     build_wrapper path) give identical outcomes for the same theta, seed, R and workers.
W <- list(cohortB_hybrid_minimax_bidir = c(0.99, 0.5, 0.5), cohortB_hybrid_H0_bidir = c(0.01, 1, 0),
          cohortB_hybrid_balanced_bidir = c(0.01, 0.5, 0.5), cohortB_hybrid_H1_bidir = c(0.01, 0, 1))
obj <- function(E0, E1, Nmax, w) { EN <- w[2] * E0 + w[3] * E1
  en <- pmax(0, pmin(1, (EN - 12) / 148)); nn <- pmax(0, pmin(1, (Nmax - 40) / 160)); o <- (1 - w[1]) * en + w[1] * nn
  if (w[1] > 0.5) o * 160 + 40 else o * 148 + 12 }
a <- commandArgs(TRUE); np <- 0L; nf <- 0L
ck <- function(ok, what) { if (isTRUE(ok)) np <<- np + 1L else nf <<- nf + 1L; cat(if (isTRUE(ok)) "PASS" else "FAIL", what, "\n") }
if (a[1] != "--paths") {
  for (d in a) {
    sid <- sub("^scenario (\\S+) .*", "\\1", readLines(file.path(d, "manifest.txt"))[1]); w <- W[[sid]]
    ev <- utils::read.csv(file.path(d, "evals.csv"))
    Nmax <- 2 * (round(ev$nmax_sa) + as.integer(ev$n_add_ba))
    ck(all(abs(ev$EN_total - (w[2] * ev$EN_null + w[3] * ev$EN_alt)) < 1e-9), sprintf("%s EN_total = w0 E0 + w1 E1 on %d live calls", sid, nrow(ev)))
    ck(all(abs(ev$weighted_EN_N - mapply(function(a, b, n) obj(a, b, n, w), ev$EN_null, ev$EN_alt, Nmax)) < 1e-9), sprintf("%s weighted_EN_N formula on live calls", sid))
    ck(all(ev$engine_echo == "weibull" & ev$switch_calls > 0), sprintf("%s echo weibull on every call", sid))
    r <- readRDS(file.path(d, "search_result.rds")); h <- r$result$fit_stage1$history; hw <- h[h$iter == 0L, ]
    on <- if (sid == "cohortB_hybrid_minimax_bidir") "weighted_EN_N" else "EN_total"
    Nw <- 2 * (round(hw$nmax_sa) + as.integer(hw$n_add_ba))
    want <- if (on == "EN_total") w[2] * hw$EN_null + w[3] * hw$EN_alt else mapply(function(a, b, n) obj(a, b, n, w), hw$EN_null, hw$EN_alt, Nw)
    ck(nrow(hw) == nrow(utils::read.csv(file.path(Sys.getenv("RECAL_ROOT"), "staged", "warm_start.csv"))) && all(abs(hw$objective - want) < 1e-9), sprintf("%s warm-start objective (%s) on %d rows", sid, on, nrow(hw)))
    cs <- r$result$constraints$stage1; tb <- BATON:::parse_constraints(cs)
    ck(all(vapply(seq_len(nrow(hw)), function(i) BATON:::is_feasible(hw$metrics[[i]], tb), TRUE) == hw$feasible), sprintf("%s warm-start feasible flags", sid))
    ck(any(grepl("gate constraints \\(nominal\\): power 0.8 type1 0.1 type1_between 0.1 P_conversion 0.5 P_conversion_null 0.1",
                 readLines(sub("/?$", ".log", d)))), sprintf("%s gate checked at nominal (type1_between 0.10)", sid))
  }
} else {
  rows <- utils::read.csv(a[2]); pid <- as.integer(a[3]); x <- rows[rows$point_id == pid, ]
  F0 <- Sys.getenv("VERIFY_F0_DIR"); RR <- Sys.getenv("RECAL_ROOT")
  suppressPackageStartupMessages({ library(tidyverse); library(BATON) })
  old <- setwd(F0)
  suppressMessages(suppressWarnings({ source("R/scenario_parser.R"); source("R/warmstart_core.R"); source("R/scenario_configs.R"); source("R/warmstart_wrappers.R") }))
  sc <- suppressMessages(parse_warmstart_scenarios(file.path(RR, "staged", "cohortB_hybrid_recal.csv"), verbose = FALSE))
  source(file.path(Sys.getenv("VERIFY_ROOT"), "R", "verify_m1_switch.R")); verify_m1_install("weibull", tempfile())
  PN <- c("eff_sa", "fut_sa", "ev_sa", "nmax_sa", "pp_go", "pp_nogo", "eff_ba", "fut_ba", "ev_ba", "n_add_ba", "hr_margin", "prior_strength", "n_intervals")
  for (s in names(sc)) {
    w0 <- sc[[s]]$wrapper; e <- new.env(parent = environment(w0)); assign("fidelity_levels", c(low = x$R, med = x$R, high = x$R), envir = e); environment(w0) <- e
    th <- as.list(x[PN]); for (p in c("nmax_sa", "ev_sa", "ev_ba", "n_intervals")) th[[p]] <- as.integer(round(th[[p]]))
    r <- w0(th, fidelity = "low", seed = x$seed)
    m <- c("power", "type1", "type1_between", "P_conversion", "P_conversion_null", "EN_null", "EN_alt")
    ck(isTRUE(all.equal(unlist(r[m]), unlist(x[c("power", "type1", "type1_between", "P_conversion", "P_conversion_null", "E0N", "E1N")]), check.attributes = FALSE, tolerance = 1e-12)),
       sprintf("%s search wrapper = seamless_screen wrapper (point %d, seed %d, R %d)", s, pid, x$seed, x$R))
  }
  setwd(old)
}
cat(sprintf("local_checks: %d PASS, %d FAIL\n", np, nf)); quit(status = if (nf) 1 else 0)
