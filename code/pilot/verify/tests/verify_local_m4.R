# verify_local_m4.R -- one local test case of the M4 engine through the real F0 wrapper of the design's own scenario
# row (F0 1863cecb, as p6rep.R) and the P6 protocol override (p6r_protocol.R, mode p6). Test-only, laptop, no Slurm.
#   Rscript verify_local_m4.R --lib <evolveTrial lib> --design R01..R28 --R <n> --seed <s> --workers <w>
#       --switch off|on|default|none --instrument 0|1 --out <file.rds>
# --switch none installs nothing (needed for the frozen 7565a17 library, which has no random_dropout formal).
`%||%` <- function(x, y) if (is.null(x)) y else x
a <- commandArgs(TRUE)
opt <- function(f, def = NULL) { i <- match(f, a); if (is.na(i)) { if (is.null(def)) stop("missing ", f); def } else a[i + 1] }
LIB <- opt("--lib"); ID <- opt("--design"); R <- as.integer(opt("--R")); SEED <- as.integer(opt("--seed"))
W <- as.integer(opt("--workers")); SW <- opt("--switch"); INS <- opt("--instrument") == "1"; OUT <- opt("--out")
stopifnot(SW %in% c("off", "on", "default", "none"), !file.exists(OUT), R <= 2000L)
.libPaths(c(LIB, "/home/USER/R_libs_frozen/jasa_r1_v040", .libPaths()))
Sys.setenv(BATON_DISABLE_KSNAP = "1", SLURM_CPUS_PER_TASK = as.character(W))
VR <- Sys.getenv("VERIFY_ROOT", "/home/USER/Downloads/atbo-cluster/pilot/verify")
F0 <- "/home/USER/Downloads/atbo-f0"; F0_SHA <- "1863cecb928eca56d4e52fe202542630568a5f35"
PB <- "/home/USER/Downloads/adaptive-trial-bo-paper/results/pipeline_v04_nosnap"
D <- list(R01 = "cohortA_H0_fut", R02 = "cohortA_admissible_fut", R03 = "cohortA_minimax_fut", R04 = "cohortA_admissible_EN_fut",
          R23 = "doublet_triplet_H0_fut", R24 = "doublet_triplet_admissible_fut", R25 = "doublet_triplet_minimax_fut",
          R26 = "doublet_triplet_admissible_EN_fut", R27 = "doublet_triplet_admissible_N_fut", R28 = "doublet_triplet_balanced_fut")
MD5 <- c(R01 = "35fea2a655b9", R02 = "5cc09f665b60", R03 = "8e94b628a77e", R04 = "2a4d4729faff", R23 = "6b476076e576",
         R24 = "9f4e3187d878", R25 = "6fa1d7086ffa", R26 = "4469975ca651", R27 = "f36640c71ec1", R28 = "882e429fe1cf")
sid <- D[[ID]]; multi <- grepl("^doublet", sid)
suppressPackageStartupMessages(library(evolveTrial))
if (dirname(normalizePath(getNamespaceInfo("evolveTrial", "path"))) != normalizePath(LIB)) stop("evolveTrial not from ", LIB)
if (!identical(system2("git", c("-C", F0, "rev-parse", "HEAD"), stdout = TRUE), F0_SHA)) stop("F0 not at 1863cecb")
pf <- file.path(PB, if (multi) "cohortB_multiarm" else "cohortB_singlearm", sid, paste0(sid, "_best_design.csv"))
if (substr(unname(tools::md5sum(pf)), 1, 12) != MD5[[ID]]) stop("parameter file md5 mismatch for ", ID)
tn <- c("total_n", "eff", "fut", "ev", "beat", "margin", "margin_E", "margin_F", "hr_margin", "prior_strength", "n_intervals")
d <- utils::read.csv(pf, stringsAsFactors = FALSE)
th <- stats::setNames(lapply(tn, function(nm) { r <- d[d$parameter == nm & d$type == "design_parameter", ]
  if (!nrow(r)) r <- d[d$parameter == nm, ]; if (!nrow(r)) NA_real_ else as.numeric(r$value[1]) }), tn)
wd <- setwd(F0)
suppressMessages(suppressWarnings(source("R/scenario_parser.R", local = globalenv())))
sc <- suppressMessages(suppressWarnings(parse_warmstart_scenarios(
  if (multi) "scenarios/cohortB_multiarm_production.csv" else "scenarios/cohortB_singlearm_production.csv", verbose = FALSE)))
setwd(wd)
w <- sc[[which(vapply(sc, function(s) s$scenario_id %||% "", "") == sid)]]$wrapper
we <- environment(w); e <- new.env(parent = we); fl <- we$fidelity_levels; fl[["high"]] <- R
assign("fidelity_levels", fl, envir = e); environment(w) <- e
ev <- file.path(tempdir(), "ev"); dir.create(ev)
Sys.setenv(P6R_E2_HARNESS = file.path(VR, "..", "p6recert"))
source(file.path(VR, "..", "p6recert", "R", "p6rep_protocol.R"))    # E2 p6r_protocol.R + p6rep hypothesis rule
# --order m4first reproduces the shared university cluster job order (verify_m4_run.R installs the M4 switch, then p6rep.R installs
# the P6 protocol wrapper on top of it): the two-wrapper case that read NA in equivalence attempt 2.
ORD <- opt("--order", "p6first")
source(file.path(VR, "R", "verify_m4_switch.R"))
if (ORD == "m4first" && SW != "none") verify_m4_install(SW, file.path(tempdir(), "switch.tsv"), file.path(tempdir(), "probe"))
p6r_install("p6", "split", ev_dir = ev, expected_lib = LIB); p6r_set_ev_dir(ev)
if (ORD != "m4first" && SW != "none") verify_m4_install(SW, file.path(tempdir(), "switch.tsv"), file.path(tempdir(), "probe"))
OD <- opt("--outdir", "")
TRD <- if (nzchar(OD)) file.path(OD, "trials") else file.path(tempdir(), "trials")
if (INS) verify_m4_instrument_install(TRD, p6r_hypothesis)
t0 <- Sys.time()
old <- setwd(F0); res <- w(th, fidelity = "high", seed = SEED); setwd(old)
wall <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
m <- if (is.list(res) && !is.null(res$metrics)) res$metrics else res
saveRDS(list(res = m, wall = wall, design = ID, switch = SW,
             log = if (SW != "none") verify_m4_read_log(file.path(tempdir(), "switch.tsv")),
             probe = if (SW != "none") verify_m4_read_probe(file.path(tempdir(), "probe")),
             trials = if (INS) verify_m4_read_trials(TRD)), OUT)
if (nzchar(OD)) utils::write.csv(data.frame(design_id = ID, R = R, seed = SEED, power = m[["power"]], type1 = m[["type1"]],
  EN_null = m[["EN_null"]], EN_alt = m[["EN_alt"]], PET_fut_null = m[["PET_fut_null"]], PET_fut_alt = m[["PET_fut_alt"]],
  error_flag = FALSE, alloc_core_s = wall * W), file.path(OD, "rows.csv"), row.names = FALSE)
cat(sprintf("%s %s R %d seed %d switch %s instr %s: power %.4f type1 %.4f EN0 %.3f wall %.1f s\n", ID, basename(LIB), R,
            SEED, SW, INS, m[["power"]], m[["type1"]], m[["EN_null"]], wall))
