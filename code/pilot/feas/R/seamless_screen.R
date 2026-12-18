# seamless_screen.R -- Stage I seamless feasibility driver (SEAMLESS-FEASIBILITY-PLAN.md Section 3.1, ruling 21j).
# One historical production wrapper (create_hybrid_wrapper_simple via build_wrapper of the staged
# multiseed_sensitivity_e54c5bb1.R, evaluated from the F0 worktree as verify_seamless.R does), the M1 Weibull switch
# installed in-process (sourced from pilot/verify/R/verify_m1_switch.R, no instrument), then for each design row
# wrapper(theta, "high", seed) with fidelity "high" set to R. One CSV row per point, appended as each point finishes,
# so a task that hits --time keeps its finished rows (the readout marks the rest "not evaluated").
#   Rscript seamless_screen.R --design <csv> --rows <i:j> --R <n> --seed-col <col> --out <dir>
#     screen:  --design design_300.csv  --rows 1:30 ... --R 3000  --seed-col eval_seed
#     confirm: --design candidates.csv  --rows 1:5  ...  --R 10000 --seed-col confirm_seed
#     smoke:   --design design_300.csv  --rows 297:300   --R 200   --seed-col smoke_seed (column added by the caller)
# Environment: VERIFY_ROOT (pilot/verify: switch, staged script, frozen vectors), VERIFY_F0_DIR (F0 worktree at
# 1863cecb, cwd for sourcing), VERIFY_EXPECTED_LIB (the M1 evolveTrial library), SLURM_CPUS_PER_TASK (workers).
# Objectives: computed here from the returned E0[N], E1[N] and N_max = 2 x nmax_ba with the Section 1.4 / WW:1268-1312
# formula and each philosophy's mapped weights, never from per-philosophy wrappers built on raw CSV rows.
`%||%` <- function(x, y) if (is.null(x)) y else x
a <- commandArgs(TRUE)
opt <- function(f, def = NULL) { i <- match(f, a); if (is.na(i)) { if (is.null(def)) stop("missing ", f); def } else a[i + 1] }
DES <- opt("--design"); RW <- as.integer(strsplit(opt("--rows"), ":")[[1]]); R <- as.integer(opt("--R"))
SEEDCOL <- opt("--seed-col"); OUT <- opt("--out"); SID <- opt("--wrapper-row", "cohortB_hybrid_balanced_bidir")
VR <- Sys.getenv("VERIFY_ROOT"); F0 <- Sys.getenv("VERIFY_F0_DIR"); LIB <- Sys.getenv("VERIFY_EXPECTED_LIB")
stopifnot(nzchar(VR), nzchar(F0), nzchar(LIB), length(RW) == 2L, R > 0L)
if (dir.exists(OUT) && length(list.files(OUT))) stop("output directory not empty: ", OUT)
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
F0_SHA <- "1863cecb928eca56d4e52fe202542630568a5f35"
if (!identical(system2("git", c("-C", F0, "rev-parse", "HEAD"), stdout = TRUE), F0_SHA)) stop("F0 worktree not at 1863cecb")
MS <- file.path(VR, "staged", "multiseed_sensitivity_e54c5bb1.R"); MS_MD5 <- "004d3c7a3050cae52f1444120ad46a04"
if (!identical(unname(tools::md5sum(MS)), MS_MD5)) stop("staged multiseed_sensitivity.R md5 mismatch")
SW <- file.path(VR, "R", "verify_m1_switch.R")

PN <- c("eff_sa", "fut_sa", "ev_sa", "nmax_sa", "pp_go", "pp_nogo", "eff_ba", "fut_ba", "ev_ba", "n_add_ba",
        "hr_margin", "prior_strength", "n_intervals")
D <- utils::read.csv(DES, stringsAsFactors = FALSE)
if (!all(c("point_id", SEEDCOL, PN) %in% names(D))) stop("design file lacks point_id, ", SEEDCOL, " or a parameter column")
D <- D[seq(RW[1], RW[2]), , drop = FALSE]
if (anyNA(D[, c(SEEDCOL, PN)])) stop("NA in the design rows")

suppressPackageStartupMessages({ library(dplyr); library(tibble); library(readr); library(purrr) })
loadNamespace("evolveTrial")
if (dirname(normalizePath(getNamespaceInfo("evolveTrial", "path"))) != normalizePath(LIB)) stop("evolveTrial not from ", LIB)
old <- setwd(F0)
suppressMessages(source("R/warmstart_wrappers.R"))
ex <- parse(MS)
keep <- vapply(ex, function(e) is.call(e) && identical(e[[1]], as.name("<-")) &&
                 as.character(e[[2]]) %in% c("theta_names_by_type", "build_wrapper"), TRUE)
if (sum(keep) != 2L) stop("staged script: expected 2 definitions, found ", sum(keep))
for (e in ex[keep]) eval(e, globalenv())
w <- build_wrapper(SID, NULL)
setwd(old)
we <- environment(w)
workers <- as.integer(Sys.getenv("SLURM_CPUS_PER_TASK"))
if (!identical(as.integer(we$cached_num_workers), workers)) stop("wrapper cached ", we$cached_num_workers, " workers, expected ", workers)
e <- new.env(parent = we); fl <- we$fidelity_levels; fl[["high"]] <- R; assign("fidelity_levels", fl, envir = e); environment(w) <- e
if (!setequal(theta_names_by_type$hybrid, c(PN, "hr_threshold_sa")) || length(theta_names_by_type$hybrid) != 14L)
  stop("staged hybrid theta names differ from the 13 searched parameters + hr_threshold_sa")

source(SW)
LOG <- file.path(OUT, "switch_calls.tsv")
verify_m1_install("weibull", LOG)
d <- utils::packageDescription("evolveTrial", lib.loc = LIB)

# Section 1.4 objective (WW:1268-1312, static normalization; w_N regularized to [0.01, 0.99]; minimax w_null =
# w_alt = 0.5 per scenario_configs.R:175, irrelevant to the order at w_N = 0.99)
PHIL <- list(minimax = c(wN = 1, w0 = 0.5, w1 = 0.5), H0 = c(wN = 0, w0 = 1, w1 = 0),
             balanced = c(wN = 0, w0 = 0.5, w1 = 0.5), H1 = c(wN = 0, w0 = 0, w1 = 1))
objective <- function(E0, E1, Nmax, p) {
  wN <- min(max(p[["wN"]], 0.01), 0.99); EN <- p[["w0"]] * E0 + p[["w1"]] * E1
  en <- max(0, min(1, (EN - 12) / (160 - 12))); nn <- max(0, min(1, (Nmax - 40) / (200 - 40)))
  o <- (1 - wN) * en + wN * nn
  if (wN > 1 - wN) o * (200 - 40) + 40 else o * (160 - 12) + 12
}
CSV <- file.path(OUT, "rows.csv")
for (i in seq_len(nrow(D))) {
  th <- as.list(D[i, PN]); for (p in c("nmax_sa", "ev_sa", "ev_ba", "n_intervals")) th[[p]] <- as.integer(round(th[[p]]))
  th$hr_threshold_sa <- 1.0
  th <- th[theta_names_by_type$hybrid]
  seed <- as.integer(D[[SEEDCOL]][i])
  n0 <- if (file.exists(LOG)) length(readLines(LOG)) else 0L
  t0 <- Sys.time()
  setwd(F0); res <- tryCatch(w(th, fidelity = "high", seed = seed), error = function(err) structure(list(msg = conditionMessage(err)), class = "feas_err")); setwd(old)
  wall <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  lg <- if (file.exists(LOG)) readLines(LOG) else character(0)
  new <- if (length(lg) > n0) lg[(n0 + 1):length(lg)] else character(0)
  echo <- if (length(new)) paste(sort(unique(vapply(strsplit(new, "\t"), `[`, "", 4))), collapse = ",") else "none"
  ok <- !inherits(res, "feas_err")
  g <- function(n) if (ok && n %in% names(res) && length(res[[n]]) == 1L) as.numeric(res[[n]]) else NA_real_
  nmax_ba <- as.integer(as.integer(th$nmax_sa) + as.integer(th$n_add_ba))   # WW get_int + resolve_hybrid_sample_size
  E0 <- g("EN_null"); E1 <- g("EN_alt"); Nmax <- 2 * nmax_ba
  row <- data.frame(point_id = D$point_id[i], set = D$set[i] %||% NA_character_, seed = seed, R = R,
                    as.data.frame(D[i, PN]), status = if (ok) "ok" else paste("error:", res$msg),
                    power = g("power"), type1 = g("type1"), type1_between = g("type1_between"),
                    P_conversion = g("P_conversion"), P_conversion_alt = g("P_conversion_alt"), P_conversion_null = g("P_conversion_null"),
                    E0N = E0, E1N = E1, nmax_ba = nmax_ba, N_max = Nmax,
                    obj_minimax = if (ok) objective(E0, E1, Nmax, PHIL$minimax) else NA_real_,
                    obj_H0 = if (ok) objective(E0, E1, Nmax, PHIL$H0) else NA_real_,
                    obj_balanced = if (ok) objective(E0, E1, Nmax, PHIL$balanced) else NA_real_,
                    obj_H1 = if (ok) objective(E0, E1, Nmax, PHIL$H1) else NA_real_,
                    var_power = g("var_power"), var_type1 = g("var_type1"), var_type1_between = g("var_type1_between"),
                    wall_s = wall, cpus = workers, alloc_core_s = wall * workers, engine_echo = echo, switch_calls = length(new),
                    host = Sys.info()[["nodename"]], job = Sys.getenv("SLURM_JOB_ID"), lib = LIB, et_version = d$Version,
                    m1_patch_md5 = d$VerifyM1PatchMD5 %||% "none",
                    switch_md5 = unname(tools::md5sum(SW)), driver_md5 = unname(tools::md5sum(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))),
                    timestamp = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), stringsAsFactors = FALSE)
  utils::write.table(row, CSV, sep = ",", row.names = FALSE, col.names = !file.exists(CSV), append = file.exists(CSV), qmethod = "double")
  cat(sprintf("point %d seed %d R %d: %s power %.4f type1 %.4f t1b %.4f Pc %.4f Pc0 %.4f E0 %.1f E1 %.1f Nmax %d echo %s wall %.1f s\n",
              row$point_id, seed, R, row$status, row$power, row$type1, row$type1_between, row$P_conversion,
              row$P_conversion_null, E0, E1, as.integer(Nmax), echo, wall))
}
