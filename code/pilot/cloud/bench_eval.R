# bench_eval.R -- throughput benchmark of one search evaluation (TIMING ONLY, never evidence): the frozen P6 driver
# p6rep.R, unchanged, on the corrected engine (M4 library, dropout switch OFF = the Tier 1 search model), at the
# search fidelity R = 3,000 (--allow-test-R) and the frozen search worker count (SLURM_CPUS_PER_TASK = 16).
# Same steps as verify_m4_run.R except the seed lock (no evidence row is produced) and the R rule.
#   Rscript bench_eval.R --switch off --out <dir> --designs-file <dir>/designs_verify.rds <p6rep.R arguments>
# Environment as run_case.sh (VERIFY_ROOT, P6R_*, PILOT_*, VERIFY_DESIGNS_SRC = the staging record copy).
a <- commandArgs(TRUE)
opt <- function(flag, def = NULL) { i <- match(flag, a); if (is.na(i)) { if (is.null(def)) stop("missing ", flag); def } else a[i + 1] }
SW <- opt("--switch"); OUT <- opt("--out"); VR <- Sys.getenv("VERIFY_ROOT"); LIB <- Sys.getenv("P6R_EXPECTED_LIB")
stopifnot(SW == "off", nzchar(VR), nzchar(LIB), identical(opt("--allow-test-R"), "1"))
d <- utils::packageDescription("evolveTrial", lib.loc = LIB)
if (!identical(d$VerifyM4PatchMD5, "83de2c8b2de1902630eddf00c334b508")) stop("not the M4 library")
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
DZ <- readRDS(Sys.getenv("VERIFY_DESIGNS_SRC")); DZ$designs$seeds <- opt("--seeds")
saveRDS(DZ, opt("--designs-file"))
loadNamespace("evolveTrial", lib.loc = LIB)
source(file.path(VR, "R", "verify_m4_switch.R"))
verify_m4_install(SW, file.path(OUT, "switch_calls.tsv"), file.path(OUT, "probe"))
source(file.path(Sys.getenv("P6R_ROOT"), "R", "p6rep.R"))
