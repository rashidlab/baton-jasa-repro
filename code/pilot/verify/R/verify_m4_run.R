# verify_m4_run.R -- M4 run wrapper (the Stage V stageV_p6g.R pattern). Runs the FROZEN P6 verification driver
# pilot/p6recert/R/p6rep.R unchanged (sourced from the deployed P6 harness) against the verify/p6-nodropout library.
#   Rscript verify_m4_run.R --stage A|B --switch off|on|default --vinstrument trial|none <all p6rep.R arguments>
# What it adds (nothing else changes):
#   1. Stage B: refuses without a valid PI release token (verify_policy.R verify_release_check);
#   2. seed lock (verify_seed_check) on the --designs / --seeds that p6rep.R will run, before anything is loaded;
#   3. checks the library p6rep.R will load (P6R_EXPECTED_LIB) is the M4 build (DESCRIPTION VerifyM4PatchMD5 and
#      VerifyM4DriverMD5, formal random_dropout = TRUE);
#   4. installs the M4 switch (R/verify_m4_switch.R) and, with --vinstrument trial, the Stage A per-trial instrument,
#      in the evolveTrial namespace before p6rep.R installs the P6 override on top;
#   5. p6rep.R admits only the seeds in its staging record: a copy of designs_reported.rds is written into the output
#      directory with the seeds column of every design set to the seeds this run was admitted for (other columns
#      unchanged), and p6rep.R is pointed at it (--designs-file must name <out>/designs_verify.rds);
#   6. writes verify_manifest.txt before p6rep.R runs.
`%||%` <- function(x, y) if (is.null(x)) y else x
a <- commandArgs(TRUE)
opt <- function(flag, def = NULL) { i <- match(flag, a); if (is.na(i)) { if (is.null(def)) stop("missing ", flag); def } else a[i + 1] }
STAGE <- opt("--stage"); SW <- opt("--switch"); VI <- opt("--vinstrument")
OUT <- opt("--out"); LIB <- Sys.getenv("P6R_EXPECTED_LIB"); VR <- Sys.getenv("VERIFY_ROOT")
stopifnot(STAGE %in% c("A", "B"), SW %in% c("off", "on", "default"), VI %in% c("trial", "none"), nzchar(VR), nzchar(LIB))
source(file.path(VR, "R", "verify_policy.R"))
if (STAGE == "B") verify_release_check(Sys.getenv("VERIFY_RELEASE_TOKEN"), Sys.getenv("VERIFY_FREEZE"))
ids <- strsplit(opt("--designs"), ",")[[1]]; seeds <- as.integer(strsplit(opt("--seeds"), ",")[[1]])
if (any(ids == "all") || opt("--seeds") == "own") stop("verify runs name their designs and seeds explicitly")
for (id in ids) verify_seed_check(STAGE, "m4", SW, id, seeds)
R <- as.integer(opt("--R"))
want_R <- if (STAGE == "B") 10000L else if (SW == "default") 10000L else 2000L
if (!identical(R, want_R)) stop("stage ", STAGE, " switch ", SW, ": R must be ", want_R)
if (STAGE == "B" && VI != "none") stop("Stage B runs without the per-trial instrument")
DF_IN <- Sys.getenv("VERIFY_DESIGNS_SRC")                     # deployed P6 staging record, read-only
DF_OUT <- file.path(OUT, "designs_verify.rds")
if (!identical(normalizePath(opt("--designs-file"), mustWork = FALSE), normalizePath(DF_OUT, mustWork = FALSE)))
  stop("--designs-file must be ", DF_OUT)
PM <- "83de2c8b2de1902630eddf00c334b508"; DM <- "54763b77b65793392c016d07c14acd7d"
d <- utils::packageDescription("evolveTrial", lib.loc = LIB)
if (!identical(d$VerifyM4PatchMD5, PM) || !identical(d$VerifyM4DriverMD5, DM)) stop("library ", LIB, " is not the M4 build")
if (dir.exists(OUT) && length(list.files(OUT))) stop("output directory not empty: ", OUT)
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
DZ <- readRDS(DF_IN)
if (unname(tools::md5sum(DF_IN)) != Sys.getenv("VERIFY_DESIGNS_SRC_MD5")) stop("staging record md5 mismatch")
DZ$designs$seeds <- paste(seeds, collapse = ",")
saveRDS(DZ, DF_OUT)
loadNamespace("evolveTrial", lib.loc = LIB)
if (dirname(normalizePath(getNamespaceInfo("evolveTrial", "path"))) != normalizePath(LIB)) stop("evolveTrial not from ", LIB)
self <- file.path(VR, "R", "verify_m4_run.R"); sw_src <- file.path(VR, "R", "verify_m4_switch.R")
source(sw_src)
verify_m4_install(SW, file.path(OUT, "switch_calls.tsv"), file.path(OUT, "probe"))
if (VI == "trial") {
  source(file.path(Sys.getenv("P6R_ROOT"), "R", "p6rep_protocol.R"))   # p6r_hypothesis (two-arm and single-arm rule)
  verify_m4_instrument_install(file.path(OUT, "trials"), function(env) p6r_hypothesis(env))
}
p6rep <- file.path(Sys.getenv("P6R_ROOT"), "R", "p6rep.R")
writeLines(c(sprintf("stage\t%s", STAGE), sprintf("switch\t%s", SW), sprintf("vinstrument\t%s", VI), sprintf("lib\t%s", LIB),
             sprintf("VerifyM4PatchMD5\t%s", d$VerifyM4PatchMD5), sprintf("P6RecertEvolveTrialSHA\t%s", d$P6RecertEvolveTrialSHA %||% "NA"),
             sprintf("p6rep.R_md5\t%s", unname(tools::md5sum(p6rep))), sprintf("verify_m4_run.R_md5\t%s", unname(tools::md5sum(self))),
             sprintf("verify_m4_switch.R_md5\t%s", unname(tools::md5sum(sw_src))),
             sprintf("verify_policy.R_md5\t%s", unname(tools::md5sum(file.path(VR, "R", "verify_policy.R")))),
             sprintf("designs\t%s", paste(ids, collapse = ",")), sprintf("seeds\t%s", paste(seeds, collapse = ",")),
             sprintf("args\t%s", paste(a, collapse = " ")), sprintf("job\t%s", Sys.getenv("SLURM_JOB_ID")),
             sprintf("time\t%s", format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"))), file.path(OUT, "verify_manifest.txt"))
source(p6rep)      # reads commandArgs(TRUE) itself (ignores --stage/--switch/--vinstrument) and ends with quit()
