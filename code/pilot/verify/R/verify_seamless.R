# verify_seamless.R -- one seamless (Scenario B hybrid) design x one seed, the historical evaluation path of the
# stored rows (multiseed_sensitivity.R at atbo-r1-fix e54c5bb1: build_wrapper + load_design, wrapper(theta,
# fidelity = "high", seed)), with the M1 switch injected (R/verify_m1_switch.R). No paper-repo edit: the script's
# function definitions are evaluated from a staged copy (md5 checked), never the script's top level.
#   Rscript verify_seamless.R --stage A|B|test --design <sid> --seed <s> --R <n> --mode default|exponential|weibull|none
#       --instrument 0|1 --out <dir>
# Environment: VERIFY_ROOT (harness), VERIFY_F0_DIR (F0 worktree at 1863cecb, the cwd for sourcing),
# VERIFY_EXPECTED_LIB (the evolveTrial library that must be loaded), SLURM_CPUS_PER_TASK (workers),
# VERIFY_RELEASE_TOKEN and VERIFY_FREEZE (Stage B only). --stage test skips the seed lock (local tests only; such
# rows are labelled stage test and are never evidence).
`%||%` <- function(x, y) if (is.null(x)) y else x
a <- commandArgs(TRUE)
opt <- function(f, def = NULL) { i <- match(f, a); if (is.na(i)) { if (is.null(def)) stop("missing ", f); def } else a[i + 1] }
STAGE <- opt("--stage"); SID <- opt("--design"); SEED <- as.integer(opt("--seed")); R <- as.integer(opt("--R"))
MODE <- opt("--mode"); INS <- opt("--instrument") == "1"; OUT <- opt("--out")
VR <- Sys.getenv("VERIFY_ROOT"); F0 <- Sys.getenv("VERIFY_F0_DIR"); LIB <- Sys.getenv("VERIFY_EXPECTED_LIB")
stopifnot(nzchar(VR), nzchar(F0), nzchar(LIB), STAGE %in% c("A", "B", "test"), MODE %in% c("default", "exponential", "weibull", "none"))
source(file.path(VR, "R", "verify_policy.R"))
if (STAGE == "B") verify_release_check(Sys.getenv("VERIFY_RELEASE_TOKEN"), Sys.getenv("VERIFY_FREEZE"))
if (STAGE != "test") {
  if (MODE == "none") stop("--mode none is test-only")
  verify_seed_check(STAGE, "m1", MODE, SID, SEED)
  if (STAGE == "A" && R != 10000L) stop("Stage A seamless R is 10,000 (plan Section 6)")
  if (STAGE == "B" && R != 10000L) stop("Stage B seamless R per seed is 10,000")
}
if (dir.exists(OUT) && length(list.files(OUT))) stop("output directory not empty: ", OUT)
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
F0_SHA <- "1863cecb928eca56d4e52fe202542630568a5f35"
if (!identical(system2("git", c("-C", F0, "rev-parse", "HEAD"), stdout = TRUE), F0_SHA)) stop("F0 worktree not at 1863cecb")
if (length(system2("git", c("-C", F0, "status", "--porcelain", "--untracked-files=no"), stdout = TRUE))) stop("F0 worktree has modified tracked files")
MS <- file.path(VR, "staged", "multiseed_sensitivity_e54c5bb1.R"); MS_MD5 <- "004d3c7a3050cae52f1444120ad46a04"
PARAM_MD5 <- c(cohortB_hybrid_minimax_bidir = "9b169910d76512cae79c94ff39c6e540", cohortB_hybrid_H0_bidir = "80dc99ebd6293992f2438de5cb439ccd",
               cohortB_hybrid_balanced_bidir = "69688c7d8e16ba258eecc4b380964875", cohortB_hybrid_H1_bidir = "f620415e2ad6137c43da74c67e996e2c")
if (!SID %in% names(PARAM_MD5)) stop("not a seamless verification design: ", SID)
if (!identical(unname(tools::md5sum(MS)), MS_MD5)) stop("staged multiseed_sensitivity.R md5 mismatch")
PB <- file.path(VR, "staged", "hybrid_params")
pf <- file.path(PB, SID, paste0(SID, "_best_design.csv"))
if (!identical(unname(tools::md5sum(pf)), PARAM_MD5[[SID]])) stop("parameter file md5 mismatch: ", SID)

suppressPackageStartupMessages({ library(dplyr); library(tibble); library(readr); library(purrr) })
loadNamespace("evolveTrial")
if (dirname(normalizePath(getNamespaceInfo("evolveTrial", "path"))) != normalizePath(LIB)) stop("evolveTrial not from ", LIB)
old <- setwd(F0)
suppressMessages(source("R/warmstart_wrappers.R"))
ex <- parse(MS)
keep <- vapply(ex, function(e) is.call(e) && identical(e[[1]], as.name("<-")) &&
                 as.character(e[[2]]) %in% c("theta_names_by_type", "detect_trial_type", "load_design", "build_wrapper"), TRUE)
if (sum(keep) != 4L) stop("staged script: expected 4 definitions, found ", sum(keep))
for (e in ex[keep]) eval(e, globalenv())
theta <- load_design(SID, PB, "hybrid")
w <- build_wrapper(SID, NULL)
setwd(old)
we <- environment(w)
workers <- as.integer(Sys.getenv("SLURM_CPUS_PER_TASK"))
if (!identical(as.integer(we$cached_num_workers), workers)) stop("wrapper cached ", we$cached_num_workers, " workers, expected ", workers)
if (!identical(unname(we$fidelity_levels[["high"]]), 10000)) stop("F0 high fidelity is not 10,000")
if (R != 10000L) { e <- new.env(parent = we); fl <- we$fidelity_levels; fl[["high"]] <- R
  assign("fidelity_levels", fl, envir = e); environment(w) <- e }
source(file.path(VR, "R", "verify_m1_switch.R"))
if (MODE != "none") verify_m1_install(MODE, file.path(OUT, "switch_calls.tsv"))
if (INS) verify_m1_instrument_install(file.path(OUT, "trials"))
d <- utils::packageDescription("evolveTrial", lib.loc = LIB)
t0 <- Sys.time(); pt0 <- proc.time()
setwd(F0); res <- w(theta, fidelity = "high", seed = SEED); setwd(old)
wall <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
g <- function(n) if (n %in% names(res)) as.numeric(res[[n]]) else NA_real_
row <- data.frame(stage = STAGE, scenario_id = SID, seed = SEED, R = R, mode = MODE, instrument = INS,
                  EN_null = g("EN_null"), EN_alt = g("EN_alt"), power = g("power"), type1 = g("type1"),
                  type1_between = g("type1_between"), P_conversion_null = g("P_conversion_null"),
                  P_conversion_alt = g("P_conversion_alt"), wall_s = wall, cpus = workers, alloc_core_s = wall * workers,
                  host = Sys.info()[["nodename"]], job = Sys.getenv("SLURM_JOB_ID"), lib = LIB,
                  et_version = d$Version, m1_patch_md5 = d$VerifyM1PatchMD5 %||% "none",
                  param_md5 = PARAM_MD5[[SID]], script_md5 = MS_MD5,
                  harness_md5 = paste(substr(tools::md5sum(file.path(VR, "R", c("verify_seamless.R", "verify_m1_switch.R", "verify_policy.R"))), 1, 8), collapse = ";"),
                  timestamp = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), stringsAsFactors = FALSE)
saveRDS(list(row = row, res = res, theta = theta, log = if (MODE != "none") verify_m1_read_log(file.path(OUT, "switch_calls.tsv"))),
        file.path(OUT, "result.rds"))
utils::write.csv(row, file.path(OUT, "row.csv"), row.names = FALSE)
cat(sprintf("%s seed %d R %d mode %s: power %.4f type1 %.4f type1_between %.4f EN0 %.4f EN1 %.4f wall %.1f s\n",
            SID, SEED, R, MODE, row$power, row$type1, row$type1_between, row$EN_null, row$EN_alt, wall))
