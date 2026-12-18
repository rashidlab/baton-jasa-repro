#!/usr/bin/env Rscript
# build_tier1_summary.R -- committed summaries of the Tier 1 retune (PI ruling 2026-10-22a) for the
# manuscript. Reads the off-cluster copy of the Tier 1 outputs (default ~/pilot_r1/retune_t1, which is
# not in the repository) and the committed readout in results/retune_t1/, and writes into
# results/retune_t1/:
#   t1_summary_designs.csv  one row per certified design, in the columns the main-text t34 block reads
#   t1_cert_seeds.csv       one row per design and certification seed (counts, rates, E0[N], E1[N], wall)
#   t1_search_summary.csv   one row per search (initial design, evaluations, wall time, status, selection)
#   t1_restart_variability.csv  Scenario B between-restart variability (checked against select_t1a)
#   t1_provenance.csv       certification build (BATON, evolveTrial commit, M4 patch, F0 commit, dropout)
# The pooled power and type I counts, E0[N], E0[N] MCSE and E1[N] must reproduce
# results/retune_t1/t1_cert_designs.csv (the readout of pilot/retune/R/retune_readout.R) exactly at the
# precision that file stores; the script stops otherwise. No simulation is run.
#
# Usage (from the repository root):
#   Rscript scripts/build_tier1_summary.R [off-cluster dir, default ~/pilot_r1/retune_t1]

args <- commandArgs(trailingOnly = TRUE)
src_dir <- path.expand(if (length(args) >= 1) args[1] else "~/pilot_r1/retune_t1")
out_dir <- "results/retune_t1"
sbatch_file <- "pilot/retune/cluster/retune.sbatch"
stopifnot(dir.exists(src_dir), dir.exists(out_dir), file.exists(sbatch_file))

read_csv_base <- function(f) utils::read.csv(f, stringsAsFactors = FALSE)
cp_lo <- function(x, n, a) if (x == 0) 0 else stats::qbeta(a, x, n - x + 1)
cp_hi <- function(x, n, a) if (x == n) 1 else stats::qbeta(1 - a, x + 1, n - x)
mcse_mean <- function(v) stats::sd(v) / sqrt(length(v))
# CSV files written by write.csv keep 15 significant digits, so a value read back can differ from the
# recomputed double in the last stored digit; compare at that precision (relative 1e-14). Counts are
# compared as exact integers.
same15 <- function(a, b) isTRUE(all(abs(a - b) <= 1e-14 * pmax(1, abs(b))))

# ---------------------------------------------------------------------------------------------
# Committed readout (the reference) and the frozen design map
# ---------------------------------------------------------------------------------------------
ref <- read_csv_base(file.path(out_dir, "t1_cert_designs.csv"))
cert_design <- read_csv_base(file.path(out_dir, "cert_design.csv"))
cert_tasks <- read_csv_base(file.path(out_dir, "t1_cert_tasks.csv"))
selected <- read_csv_base(file.path(src_dir, "select_t1a", "selected.csv"))
var_restarts <- read_csv_base(file.path(src_dir, "select_t1a", "variability_restarts.csv"))
stopifnot(nrow(ref) == 8, all(ref$verdict == "certified"), nrow(cert_design) == 65,
          nrow(cert_tasks) == 65, all(cert_tasks$status == "ok"),
          setequal(ref$design, selected$design))
# The committed cert_design.csv is the frozen selection output
stopifnot(unname(tools::md5sum(file.path(out_dir, "cert_design.csv"))) ==
            unname(tools::md5sum(file.path(src_dir, "select_t1a", "cert_design.csv"))))

# ---------------------------------------------------------------------------------------------
# Per-seed certification rows: c1a, with the logged infrastructure rerun c1a_r for any task whose
# c1a directory has no valid row (tasks 21 and 50). Exactly one valid row per task, as in the readout.
# ---------------------------------------------------------------------------------------------
cert_roots <- c(c1a = file.path(src_dir, "c1a"), c1a_r = file.path(src_dir, "c1a_r"))
valid_row <- function(dir, design, seed) {
  f <- file.path(dir, "rows.csv"); e <- file.path(dir, "evals.csv")
  if (!file.exists(f) || !file.exists(e)) return(NULL)
  r <- read_csv_base(f); ev <- read_csv_base(e)
  ok <- nrow(r) == 1 && identical(r$phase, "certify") && identical(r$error_flag, FALSE) &&
    identical(r$design, design) && isTRUE(r$seed == seed) && isTRUE(r$R == 10000 && r$n_rep == 10000) &&
    identical(r$mode, "p6") && identical(r$dropout, "off") && all(ev$engine_ok)
  if (ok) r else NULL
}
seed_rows <- do.call(rbind, lapply(seq_len(nrow(cert_design)), function(i) {
  t <- cert_design$cert_task[i]; d <- cert_design$design[i]; s <- cert_design$cert_seed[i]
  hits <- lapply(names(cert_roots), function(k) {
    r <- valid_row(file.path(cert_roots[[k]], sprintf("certify_%d", t)), d, s)
    if (is.null(r)) NULL else cbind(r, source = k, stringsAsFactors = FALSE)
  })
  hits <- Filter(Negate(is.null), hits)
  if (length(hits) != 1) stop("certification task ", t, ": ", length(hits), " valid rows (need exactly one)")
  cbind(cert_task = t, hits[[1]])
}))
stopifnot(nrow(seed_rows) == 65,
          identical(sort(seed_rows$cert_task[seed_rows$source == "c1a_r"]), c(21L, 50L)))

t1_cert_seeds <- data.frame(
  design = seed_rows$design, cert_task = seed_rows$cert_task, scenario_id = seed_rows$scenario_id,
  seed = seed_rows$seed, source = seed_rows$source, R = seed_rows$R, n_rep = seed_rows$n_rep,
  power_count = seed_rows$power_count, power = seed_rows$power,
  type1_count = seed_rows$type1_count, type1 = seed_rows$type1,
  E0N = seed_rows$EN_null, E1N = seed_rows$EN_alt, N_max = seed_rows$theta_total_n,
  workers = seed_rows$workers, baton_version = seed_rows$baton_version,
  wall_s = seed_rows$wall_s, alloc_core_s = seed_rows$alloc_core_s, stringsAsFactors = FALSE)
t1_cert_seeds <- t1_cert_seeds[order(t1_cert_seeds$design, t1_cert_seeds$seed), ]

# ---------------------------------------------------------------------------------------------
# Pooled per-design summary, checked against the committed readout
# ---------------------------------------------------------------------------------------------
summ <- do.call(rbind, lapply(ref$design, function(d) {
  x <- t1_cert_seeds[t1_cert_seeds$design == d, ]
  r <- ref[ref$design == d, ]
  cd <- cert_design[cert_design$design == d, ]
  stopifnot(nrow(x) == r$tasks, length(unique(cd$scenario_id)) == 1, length(unique(cd$theta_json)) == 1,
            length(unique(x$N_max)) == 1)
  theta <- jsonlite::fromJSON(cd$theta_json[1])
  n <- sum(x$n_rep); xp <- sum(x$power_count); xt <- sum(x$type1_count)
  a <- 0.05 / r$m
  data.frame(
    design = d, task = r$task, sid = cd$scenario_id[1], family = r$family, m_family = r$m, alpha = a,
    seeds = paste(range(x$seed), collapse = "-"), n_seeds = nrow(x),
    seed_min = min(x$seed), seed_max = max(x$seed),
    N_max = x$N_max[1], ev = as.integer(theta$ev), n_pooled = n,
    power_count = xp, power = xp / n, power_LL_sim = cp_lo(xp, n, a), power_LL_pw95 = cp_lo(xp, n, 0.05),
    type1_count = xt, type1 = xt / n, type1_UL_sim = cp_hi(xt, n, a), type1_UL_pw95 = cp_hi(xt, n, 0.05),
    E0N = mean(x$E0N), E0N_mcse = mcse_mean(x$E0N), E1N = mean(x$E1N), E1N_mcse = mcse_mean(x$E1N),
    certified = cp_lo(xp, n, a) >= 0.80 && cp_hi(xt, n, a) <= 0.10,
    theta_json = cd$theta_json[1], stringsAsFactors = FALSE)
}))

# Exact reproduction of the readout (counts as integers, the rest at stored precision)
ref_xp <- round(ref$power * ref$n_pooled); ref_xt <- round(ref$type1 * ref$n_pooled)
checks <- c(
  n_pooled = identical(as.numeric(summ$n_pooled), as.numeric(ref$n_pooled)),
  power_count = identical(as.numeric(summ$power_count), as.numeric(ref_xp)),
  type1_count = identical(as.numeric(summ$type1_count), as.numeric(ref_xt)),
  power = same15(summ$power, ref$power), type1 = same15(summ$type1, ref$type1),
  power_LL = same15(summ$power_LL_sim, ref$power_LL), type1_UL = same15(summ$type1_UL_sim, ref$type1_UL),
  E0N = same15(summ$E0N, ref$E0N), E0N_mcse = same15(summ$E0N_mcse, ref$E0N_mcse),
  E1N = same15(summ$E1N, ref$E1N), N_max = identical(as.numeric(summ$N_max), as.numeric(ref$N_max)),
  seeds = identical(summ$seeds, ref$seeds), m = identical(as.numeric(summ$m_family), as.numeric(ref$m)),
  certified = all(summ$certified))
if (!all(checks)) stop("Tier 1 summary does not reproduce t1_cert_designs.csv: ",
                       paste(names(checks)[!checks], collapse = ", "))

# ---------------------------------------------------------------------------------------------
# Search summary: one row per search T01-T24 (evals.csv, manifest.txt, SEARCH-STATUS.txt, search log)
# ---------------------------------------------------------------------------------------------
mem_gb <- as.integer(sub(".*--mem=([0-9]+)G.*", "\\1",
                         grep("^#SBATCH --mem=", readLines(sbatch_file), value = TRUE)))
stopifnot(length(mem_gb) == 1)
log_files <- list.files(file.path(src_dir, "logs"), "^search_T[0-9]+_[0-9]+\\.log$", full.names = TRUE)
search_dirs <- sort(list.files(file.path(src_dir, "t1a"), "^search_T[0-9]+$", full.names = TRUE))
stopifnot(length(search_dirs) == 24)
t1_search <- do.call(rbind, lapply(search_dirs, function(sd) {
  task <- sub("^search_", "", basename(sd))
  man <- readLines(file.path(sd, "manifest.txt"))
  head1 <- strsplit(man[1], " ")[[1]]
  field <- function(k) head1[match(k, head1) + 1]
  status <- trimws(readLines(file.path(sd, "SEARCH-STATUS.txt"))[1])
  ev <- read_csv_base(file.path(sd, "evals.csv"))
  lf <- grep(sprintf("/search_%s_", task), log_files, value = TRUE)
  stopifnot(length(lf) == 1)
  lg <- readLines(lf)
  summ_line <- grep(sprintf("^\\[retune\\] %s ", task), lg, value = TRUE)
  stopifnot(length(summ_line) == 1)
  n_calls <- as.integer(sub(".*: ([0-9]+) wrapper calls.*", "\\1", summ_line))
  wall_min <- as.numeric(sub(".*wall ([0-9.]+) min.*", "\\1", summ_line))
  n_init <- sum(grepl("\\(iter 00, ", lg))
  warm_skip <- any(grepl("skipping random initialization", lg))
  site_n <- function(s) sum(ev$site == s)
  stopifnot(n_calls == nrow(ev), all(ev$engine_ok), all(ev$phase == "search"),
            all(ev$R[ev$site == "bo"] == 3000), all(ev$R[ev$site %in% c("gate", "warmstart")] == 10000),
            n_calls == site_n("bo") + site_n("gate") + site_n("warmstart"),
            xor(n_init > 0, warm_skip), n_init <= site_n("bo"))
  budget <- as.integer(sub(".*=", "", grep("^env BO_BUDGET_S1=", man, value = TRUE)))
  sel <- selected[selected$task == task, ]
  vr <- var_restarts[var_restarts$task == task, ]
  sc_rows <- read_csv_base(file.path(src_dir, "t1a", paste0("selcheck_", task), "rows.csv"))
  sc_pass <- sum(sc_rows$strict_feasible)
  cand <- read_csv_base(file.path(sd, "candidate.csv"))
  stopifnot(nrow(cand) == 1, cand$task == task, cand$status == status)
  data.frame(
    task = task, design = field("design"), role = field("role"), protocol = field("protocol"),
    scenario_id = field("scenario"), search_seed = as.integer(field("seed")),
    workers = as.integer(field("workers")), mem_gb = mem_gb, baton_version = field("baton_version"),
    status = status, n_init = n_init, n_warmstart = site_n("warmstart"), n_bo = site_n("bo"),
    n_gate = site_n("gate"), n_total = n_calls, budget_s1 = budget, wall_min = wall_min,
    gate_N_max = cand$N_max, gate_E0N = cand$EN_null, gate_power = cand$power, gate_type1 = cand$type1,
    selcheck_seeds = paste(range(sc_rows$seed), collapse = "-"), selcheck_R = unique(sc_rows$R),
    selcheck_pass = sc_pass, selected = nrow(sel) == 1,
    selected_design = if (nrow(sel) == 1) sel$design else NA_character_,
    selection_rule = if (nrow(sel) == 1) sel$rule else NA_character_,
    restart = if (nrow(vr) == 1) vr$restart else NA_integer_,
    distance_rank = if (nrow(vr) == 1) vr$rank else NA_integer_,
    stringsAsFactors = FALSE)
}))
# Selection record consistency: every selected search passed its five-seed check at all five seeds
stopifnot(sum(t1_search$selected) == 8, all(t1_search$selcheck_pass[t1_search$selected] == 5),
          all(t1_search$status == "gate_success"),
          identical(sort(t1_search$task[t1_search$selected]), sort(selected$task)),
          all(selected$sel_feasible == t1_search$selcheck_pass[match(selected$task, t1_search$task)]))

# ---------------------------------------------------------------------------------------------
# Between-restart variability, Scenario B (gate values of the five restarts per criterion), recomputed
# from the search rows and checked against the frozen select_t1a/variability.csv (readout Section 3)
# ---------------------------------------------------------------------------------------------
var_ref <- read_csv_base(file.path(src_dir, "select_t1a", "variability.csv"))
rs <- t1_search[t1_search$role == "restart", ]
t1_var <- do.call(rbind, lapply(sort(unique(rs$design)), function(d) {
  x <- rs[rs$design == d, ]
  data.frame(design = d, restarts = nrow(x),
             N_max_mean = mean(x$gate_N_max), N_max_sd = stats::sd(x$gate_N_max),
             N_max_min = min(x$gate_N_max), N_max_max = max(x$gate_N_max),
             E0N_mean = mean(x$gate_E0N), E0N_sd = stats::sd(x$gate_E0N),
             E0N_min = min(x$gate_E0N), E0N_max = max(x$gate_E0N),
             five_seed_feasible = sum(x$selcheck_pass == 5), stringsAsFactors = FALSE)
}))
var_ref <- var_ref[match(t1_var$design, var_ref$design), ]
for (v in setdiff(names(t1_var), "design"))
  if (!same15(t1_var[[v]], var_ref[[v]])) stop("restart variability mismatch: ", v)
checks <- c(checks, `restart variability` = TRUE)

# ---------------------------------------------------------------------------------------------
# Certification build provenance: one value per field across every certification manifest used
# ---------------------------------------------------------------------------------------------
man_files <- file.path(cert_roots[seed_rows$source], sprintf("certify_%d", seed_rows$cert_task), "manifest.txt")
stopifnot(all(file.exists(man_files)))
man_field <- function(prefix) {
  v <- unique(vapply(man_files, function(f) {
    l <- grep(paste0("^", prefix, " "), readLines(f), value = TRUE)
    stopifnot(length(l) == 1); l
  }, character(1)))
  if (length(v) != 1) stop("certification manifests disagree on ", prefix)
  v
}
et <- strsplit(man_field("evolveTrial"), " ")[[1]]
f0 <- strsplit(man_field("F0"), " ")[[1]]
bt <- strsplit(man_field("BATON"), " ")[[1]]
t1_prov <- data.frame(
  baton_version = bt[2], evolvetrial_version = et[2], evolvetrial_commit = et[4],
  m4_patch_md5 = et[7], f0_git = f0[length(f0)],
  dropout = unique(seed_rows$dropout), mode = unique(seed_rows$mode),
  n_manifests = length(man_files), stringsAsFactors = FALSE)
stopifnot(nrow(t1_prov) == 1, et[3] == "P6", et[5] == "M4", et[6] == "patch",
          identical(t1_prov$baton_version, "0.4.0"), identical(t1_prov$dropout, "off"))

# ---------------------------------------------------------------------------------------------
# Write
# ---------------------------------------------------------------------------------------------
utils::write.csv(summ, file.path(out_dir, "t1_summary_designs.csv"), row.names = FALSE)
utils::write.csv(t1_cert_seeds, file.path(out_dir, "t1_cert_seeds.csv"), row.names = FALSE)
utils::write.csv(t1_search, file.path(out_dir, "t1_search_summary.csv"), row.names = FALSE)
utils::write.csv(t1_var, file.path(out_dir, "t1_restart_variability.csv"), row.names = FALSE)
utils::write.csv(t1_prov, file.path(out_dir, "t1_provenance.csv"), row.names = FALSE)
cat("Tier 1 summaries written to", out_dir, "\n")
cat("  designs:", nrow(summ), " seed rows:", nrow(t1_cert_seeds), " searches:", nrow(t1_search), "\n")
cat("  reproduction checks passed:", paste(names(checks), collapse = ", "), "\n")
