# p6r_summarize.R -- fail-closed validation and per-design pooling of P6 recertification rows (plan Sections 3-4,
# breakage item 6). Reads row_*.rds under the given output directories; writes nothing unless every expected
# (design, seed) row is present exactly once and clean.
#   Rscript p6r_summarize.R --dirs out/<tag1>[,out/<tag2>] --designs all|D01,D02 --seeds 9001[,9002..] --R 10000
#       --mode p6 --designs-file out/designs.rds --certify <E2 pilot>/R/certify.R --write <summary.csv> [--test 1]
a <- commandArgs(TRUE)
opt <- function(f, d = NULL) { i <- match(f, a); if (is.na(i)) { if (is.null(d)) stop("missing ", f); d } else a[i + 1] }
source(opt("--certify"))
dirs <- strsplit(opt("--dirs"), ",")[[1]]; R <- as.integer(opt("--R")); seeds <- as.integer(strsplit(opt("--seeds"), ",")[[1]])
mode <- opt("--mode"); test <- identical(opt("--test", "0"), "1")
dz <- readRDS(opt("--designs-file"))$designs
ids <- if (identical(opt("--designs"), "all")) dz$design_id else strsplit(opt("--designs"), ",")[[1]]
fs <- unlist(lapply(dirs, function(d) list.files(d, "^row_.*\\.rds$", recursive = TRUE, full.names = TRUE)))
rows <- do.call(rbind, lapply(fs, function(f) readRDS(f)$row))
why <- character(0); bad <- function(...) why <<- c(why, sprintf(...))
if (is.null(rows)) stop("FAILED: no rows found")
rows <- rows[rows$mode == mode & rows$R == R & rows$seed %in% seeds & rows$design_id %in% ids, , drop = FALSE]
for (id in ids) for (s in seeds) {
  x <- rows[rows$design_id == id & rows$seed == s, , drop = FALSE]
  if (nrow(x) != 1L) { bad("%s seed %d: %d rows (expected 1)", id, s, nrow(x)); next }
  if (!identical(x$error_flag, FALSE)) bad("%s seed %d: error_flag (%s)", id, s, x$error_msg)
  if (x$test_R != test) bad("%s seed %d: test_R %s", id, s, x$test_R)
  if (x$instrument != "split") bad("%s seed %d: instrument %s (split required for the timing split)", id, s, x$instrument)
  if (any(!is.finite(c(x$power, x$type1, x$objective, x$fut_before_full_null, x$fut_before_full_alt))))
    bad("%s seed %d: non-finite output", id, s)
  if (x$override_calls != 1L) bad("%s seed %d: %d override calls", id, s, x$override_calls)
}
if (length(why)) { cat("FAILED\n"); cat(paste0("  - ", why), sep = "\n"); quit(status = 1) }
cn <- data.frame(metric = c("power", "type1"), dir = c(">=", "<="), bound = c(0.8, 0.1), stringsAsFactors = FALSE)
out <- do.call(rbind, lapply(ids, function(id) {
  x <- rows[rows$design_id == id, , drop = FALSE]
  pc <- pool_and_classify(x[, c("power", "type1", "objective", "objective_se", "n_rep")], cn)
  w <- x$n_rep / sum(x$n_rep); N <- sum(x$n_rep); pw <- function(v) sum(w * x[[v]])
  ct <- pc$constraints
  data.frame(design_id = id, run_ids = x$run_ids[1], seeds = paste(sort(x$seed), collapse = ","), N = N,
             p6_status = pc$status, power = ct$estimate[1], power_se = ct$se[1], power_lb = ct$normal_bound[1],
             type1 = ct$estimate[2], type1_se = ct$se[2], type1_ub = ct$normal_bound[2],
             objective = pc$objective, objective_se = pc$objective_se,
             fut_before_full_null = pw("fut_before_full_null"), fut_after_full_preT_null = pw("fut_after_full_preT_null"),
             fut_before_full_alt = pw("fut_before_full_alt"), fut_after_full_preT_alt = pw("fut_after_full_preT_alt"),
             fut_after_full_postT_any = sum(x$fut_after_full_postT_null + x$fut_after_full_postT_alt),
             frozen_status = x$frozen_status[1], frozen_power = x$frozen_power[1], frozen_power_lb = x$frozen_power_lb[1],
             frozen_type1 = x$frozen_type1[1], frozen_type1_ub = x$frozen_type1_ub[1], frozen_objective = x$frozen_objective[1],
             wall_s = sum(x$wall_s), alloc_core_h = sum(x$alloc_core_s) / 3600, stringsAsFactors = FALSE)
}))
utils::write.csv(out, opt("--write"), row.names = FALSE)
cat(sprintf("PASS: %d designs x %d seed(s); P6 status: %s\n", length(ids), length(seeds),
            paste(names(table(out$p6_status)), table(out$p6_status), collapse = ", ")))
