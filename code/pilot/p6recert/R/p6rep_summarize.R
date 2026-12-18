# p6rep_summarize.R -- fail-closed summary of the P6 verification of the 10 reported designs, implementing
# p6-reported-designs-prelaunch-2026-10-20.md Sections 2, 3.3 and 3.4 exactly.
#   Rscript p6rep_summarize.R --dirs out/<tag> --designs-file out/designs_reported.rds --frozen-dir staged/frozen
#       --certify <E2 pilot>/R/certify.R --R 10000 --out <prefix> [--test 1]
# --test 1 is required for any R != 10,000 (dry-run rows) and labels every output "TEST (R = ...)".
#
# Certification (3.3): pooled counts over the design's 5 seeds; exact one-sided Clopper-Pearson, power lower limit
# qbeta(a, x, n - x + 1), type I upper limit qbeta(1 - a, x + 1, n - x) (the frozen family's convention,
# reconstruct/freshseed_family.R:50); simultaneous a = 0.05/m with m = 24 (#1-3, #23-25), 4 (#27-28), 4 (#4, #26);
# pointwise a = 0.05 reported beside and deciding nothing. Certified = power LL >= 0.80 and type I UL <= 0.10.
# pool_and_classify (E2 certify.R, z 1.645) is logged in its own column and decides nothing.
# Paired (3.4): per-seed P6 minus frozen (422eb40) for power, type I, E0[N]; mean and between-seed SE.
# Dominance (Section 2): #28 vs #24, #27 vs #25; N_max no larger and P6 E0[N] no larger, at least one strictly
# smaller, on point estimates; E0[N] difference with MCSE sqrt(se_a^2 + se_b^2) (seeds differ: 4025-4029 vs 3025-3029).
# State per #27/#28: S1 certified and dominates; S2 certified, does not dominate; S3 not certified; O5 comparator not
# certified; O6 not evaluated (errored or missing seed rows). Fail-closed: a design with any missing, duplicated or
# errored seed row is O6 ("not evaluated") and the others continue.
a <- commandArgs(TRUE)
opt <- function(f, d = NULL) { i <- match(f, a); if (is.na(i)) { if (is.null(d)) stop("missing ", f); d } else a[i + 1] }
source(opt("--certify"))                               # pool_and_classify (logged only)
dirs <- strsplit(opt("--dirs"), ",")[[1]]; R <- as.integer(opt("--R")); test <- identical(opt("--test", "0"), "1")
if (R != 10000L && !test) stop("R != 10,000 requires --test 1")
if (R == 10000L && test) stop("--test 1 is for dry-run R only")
DZ <- readRDS(opt("--designs-file")); dz <- DZ$designs; FD <- opt("--frozen-dir"); PFX <- opt("--out")
if (any(file.exists(paste0(PFX, c("_designs.csv", "_paired.csv", "_dominance.csv", "_report.txt"))))) stop("refusing to overwrite ", PFX, "_*")
LBL <- if (test) sprintf("TEST (R = %d per seed; machinery check, not an estimate)", R) else "P6 (evolveTrial 7565a17, F = 6)"

fs <- unlist(lapply(dirs, function(d) list.files(d, "^row_.*\\.rds$", recursive = TRUE, full.names = TRUE)))
rows <- do.call(rbind, lapply(fs, function(f) readRDS(f)$row))
if (is.null(rows)) stop("FAILED: no rows found")
rows <- rows[rows$mode == "p6" & rows$R == R & rows$row_used == "own", , drop = FALSE]

cp_lo <- function(x, n, al) if (x == 0) 0 else stats::qbeta(al, x, n - x + 1)
cp_hi <- function(x, n, al) if (x == n) 1 else stats::qbeta(1 - al, x + 1, n - x)
mse <- function(v) stats::sd(v) / sqrt(length(v))
# self-check: the CP functions reproduce the frozen family's printed limits from its counts
fsum <- utils::read.csv(file.path(FD, "freshseed_simultaneous_summary.csv"), stringsAsFactors = FALSE)
dsum <- utils::read.csv(file.path(FD, "scenB_dominating_FRESHSEED_2026-10_seeds4025-4029_summary.csv"), stringsAsFactors = FALSE)
for (v in list(fsum, dsum)) for (i in seq_len(nrow(v))) {
  f <- if (v$direction[i] == "upper") cp_hi else cp_lo
  if (abs(f(v$count[i], v$R_pooled[i], 0.05 / v$m_family[i]) - v$cp_simultaneous[i]) > 1e-12 ||
      abs(f(v$count[i], v$R_pooled[i], 0.05) - v$cp_pointwise95[i]) > 1e-12) stop("CP self-check failed on frozen row ", i)
}
fz <- DZ$frozen_rows                                   # per-seed frozen 422eb40 rows (staged, md5-checked at staging)

# 422eb40 comparator fields (shared by evaluated designs and O6 designs): frozen fresh-seed pooled values for paired
# designs, the heritage gate value otherwise (#4, #26: single seed, unpaired)
f422_fields <- function(d, al, seeds) {
  z <- fz[fz$scenario_id == d$sid, ]
  if (d$paired) {
    z <- z[order(z$seed), ]
    if (!identical(as.integer(z$seed), seeds)) stop(d$design_id, ": frozen seeds do not match")
    zc <- round(z$power * 10000); zt <- round(z$type1 * 10000)
    data.frame(f422_label = "422eb40 fresh-seed (frozen)", f422_power = sum(zc) / 50000, f422_type1 = sum(zt) / 50000,
               f422_power_LL_sim = cp_lo(sum(zc), 50000, al), f422_type1_UL_sim = cp_hi(sum(zt), 50000, al),
               f422_E0N = mean(z$EN_null), stringsAsFactors = FALSE)
  } else
    data.frame(f422_label = "422eb40 gate value (single seed, heritage CSV)", f422_power = d$heritage_power,
               f422_type1 = d$heritage_type1, f422_power_LL_sim = NA_real_, f422_type1_UL_sim = NA_real_,
               f422_E0N = NA_real_, stringsAsFactors = FALSE)
}

why_all <- character(0); out <- list(); pair <- list()
for (i in seq_len(nrow(dz))) {
  d <- dz[i, ]; seeds <- as.integer(strsplit(d$seeds, ",")[[1]])
  x <- rows[rows$design_id == d$design_id, , drop = FALSE]
  why <- character(0)
  for (s in seeds) { k <- x[x$seed == s, , drop = FALSE]
    if (nrow(k) != 1L) why <- c(why, sprintf("seed %d: %d rows", s, nrow(k)))
    else {
      if (!identical(k$error_flag, FALSE)) why <- c(why, sprintf("seed %d: error_flag (%s)", s, k$error_msg))
      if (k$instrument != "split") why <- c(why, sprintf("seed %d: instrument %s", s, k$instrument))
      if (k$override_calls != 1L || k$override_F != "6" || k$override_opt != "TRUE") why <- c(why, sprintf("seed %d: override %d/%s/%s", s, k$override_calls, k$override_F, k$override_opt))
      if (!isTRUE(k$n_rep == R)) why <- c(why, sprintf("seed %d: n_rep %s", s, k$n_rep))
      if (!isTRUE(k$mapping_ok)) why <- c(why, sprintf("seed %d: mapping", s))
      if (k$param_md5 != d$md5) why <- c(why, sprintf("seed %d: parameter md5", s))
    } }
  if (any(!x$seed %in% seeds)) why <- c(why, "rows at seeds outside the design's frozen seeds")
  base <- data.frame(design_id = d$design_id, no = d$no, sid = d$sid, label = LBL, seeds = d$seeds,
                     family = d$family, m_family = d$m_family, N_max = d$theta_total_n, stringsAsFactors = FALSE)
  if (length(why)) { why_all <- c(why_all, paste0(d$design_id, ": ", why))
    # O6: P6 fields stay absent (NA after the row merge) but the frozen 422eb40 comparator is still carried, labelled
    out[[i]] <- cbind(base, state = "O6 not evaluated", evaluated = FALSE, f422_fields(d, 0.05 / d$m_family, seeds), note = paste(why, collapse = " | ")); next }
  x <- x[order(x$seed), ]
  n <- sum(x$n_rep); xp <- sum(x$power_count); xt <- sum(x$type1_count); al <- 0.05 / d$m_family
  pc <- pool_and_classify(data.frame(power = x$power, type1 = x$type1, objective = x$objective_weighted_EN_N,
                                     objective_se = NA_real_, n_rep = x$n_rep),
                          data.frame(metric = c("power", "type1"), dir = c(">=", "<="), bound = c(0.8, 0.1), stringsAsFactors = FALSE))
  r <- data.frame(base, evaluated = TRUE, n_pooled = n,
    power_count = xp, power = xp / n, power_LL_sim = cp_lo(xp, n, al), power_LL_pw95 = cp_lo(xp, n, 0.05),
    type1_count = xt, type1 = xt / n, type1_UL_sim = cp_hi(xt, n, al), type1_UL_pw95 = cp_hi(xt, n, 0.05),
    alpha_sim = al, power_meets_sim = cp_lo(xp, n, al) >= 0.80, type1_meets_sim = cp_hi(xt, n, al) <= 0.10,
    E0N = mean(x$EN_null), E0N_mcse = mse(x$EN_null), E1N = mean(x$EN_alt), E1N_mcse = mse(x$EN_alt),
    fut_after_full_preT_null = mean(x$fut_after_full_preT_null), fut_after_full_preT_alt = mean(x$fut_after_full_preT_alt),
    fut_before_full_null = mean(x$fut_before_full_null), fut_before_full_alt = mean(x$fut_before_full_alt),
    PET_fut_null = mean(x$PET_fut_null), PET_fut_alt = mean(x$PET_fut_alt),
    pool_and_classify_logged = pc$status, alloc_core_h = sum(x$alloc_core_s) / 3600,
    et_build = paste(unique(x$et_build), collapse = ","), stringsAsFactors = FALSE)
  r$certified <- r$power_meets_sim & r$type1_meets_sim
  r$state <- if (r$certified) "certified" else paste0("not certified (", paste(c(if (!r$power_meets_sim) "power", if (!r$type1_meets_sim) "type I"), collapse = " and "), ")")
  # 422eb40 beside P6 (separate labelled columns): frozen fresh-seed pooled values for paired designs, gate value otherwise
  r <- cbind(r, f422_fields(d, al, seeds))
  if (d$paired) {
    z <- fz[fz$scenario_id == d$sid, ]; z <- z[order(z$seed), ]
    {                                                    # per-seed pairing (in --test mode: machinery check only, R differs)
      dp <- x$power - z$power; dt <- x$type1 - z$type1; de <- x$EN_null - z$EN_null
      pr <- data.frame(design_id = d$design_id, sid = d$sid, seeds = d$seeds, label = LBL,
        d_power = mean(dp), d_power_se = mse(dp), d_type1 = mean(dt), d_type1_se = mse(dt), d_E0N = mean(de), d_E0N_se = mse(de))
      pr$trigger_type1_rise <- pr$d_type1 > 3 * pr$d_type1_se || pr$d_type1 > 0.01
      pair[[length(pair) + 1]] <- pr
    }
  }
  r$note <- ""
  out[[i]] <- r
}
res <- do.call(function(...) rbind(..., make.row.names = FALSE),
               lapply(out, function(o) { nm <- unique(unlist(lapply(out, names))); o[setdiff(nm, names(o))] <- NA; o[nm] }))
for (cn in c("certified", "E0N", "E0N_mcse")) if (!cn %in% names(res)) res[[cn]] <- if (cn == "certified") NA else NA_real_  # all-O6 case
pair_df <- if (length(pair)) do.call(rbind, pair) else data.frame()

# dominance (Section 2)
dom <- do.call(rbind, lapply(list(c("R28", "R24"), c("R27", "R25")), function(p) {
  A <- res[res$design_id == p[1], ]; B <- res[res$design_id == p[2], ]
  ev <- isTRUE(A$evaluated) && isTRUE(B$evaluated)
  dE <- if (ev) A$E0N - B$E0N else NA_real_; se <- if (ev) sqrt(A$E0N_mcse^2 + B$E0N_mcse^2) else NA_real_
  dominates <- ev && A$N_max <= B$N_max && A$E0N <= B$E0N && (A$N_max < B$N_max || A$E0N < B$E0N)
  state <- if (!isTRUE(A$evaluated)) "O6 not evaluated" else if (!isTRUE(B$evaluated)) "O6 comparator not evaluated" else
    if (!B$certified) "O5 comparator not certified" else if (!A$certified) "S3 not certified" else
    if (dominates) "S1 certified and dominates" else "S2 certified, does not dominate"
  data.frame(design = A$sid, comparator = B$sid, label = LBL, N_max = A$N_max, N_max_comp = B$N_max,
             E0N = A$E0N, E0N_comp = B$E0N, E0N_diff = dE, E0N_diff_mcse = se, dominates = dominates,
             design_certified = A$certified, comparator_certified = B$certified, state = state, stringsAsFactors = FALSE)
}))

trig <- c(if (any(!res$evaluated)) sprintf("not evaluated: %s", paste(res$sid[!res$evaluated], collapse = ", ")),
          if (any(res$evaluated & !res$certified %in% TRUE)) sprintf("not certified: %s", paste(res$sid[res$evaluated & !res$certified %in% TRUE], collapse = ", ")),
          if (nrow(pair_df) && any(pair_df$trigger_type1_rise)) sprintf("paired type I rise > 3 SE or > 0.01: %s", paste(pair_df$sid[pair_df$trigger_type1_rise], collapse = ", ")),
          sprintf("MAIN:933 state %s: %s", dom$design, dom$state))
utils::write.csv(res, paste0(PFX, "_designs.csv"), row.names = FALSE)
utils::write.csv(pair_df, paste0(PFX, "_paired.csv"), row.names = FALSE)
utils::write.csv(dom, paste0(PFX, "_dominance.csv"), row.names = FALSE)
rep <- c(sprintf("p6rep_summarize %s | %s | rows read %d from %s", format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), LBL, nrow(rows), paste(dirs, collapse = ",")),
         "CP self-check against the frozen family's printed limits: PASS",
         sprintf("designs evaluated %d of %d; certified %d", sum(res$evaluated), nrow(res), sum(res$certified %in% TRUE)),
         if (length(why_all)) c("fail-closed reasons:", paste0("  - ", why_all)),
         "PI decision triggers (none pre-authorized):", paste0("  - ", trig))
writeLines(rep, paste0(PFX, "_report.txt")); cat(rep, sep = "\n")
