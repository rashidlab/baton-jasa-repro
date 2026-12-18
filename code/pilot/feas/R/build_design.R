# build_design.R -- Stage I seamless feasibility screen: the 300-point design matrix of
# SEAMLESS-FEASIBILITY-PLAN.md Section 3.2 (ruling 2026-10-21j). Runs LOCALLY only; the CSV is shipped to the shared university cluster.
#   Rscript pilot/feas/R/build_design.R [--paper <paper repo>] [--out pilot/feas/design/design_300.csv]
# Sets, in point_id order:
#   1-100   H-LHS      the 100 historical initial points (RDS history_combined, iter == 0, ordered by eval_id;
#                      identical in all four runs, checked); vectors only, outcomes not reused
#   101-200 N-LHS      maximin LHS (lhs::maximinLHS) over the 13 searched bounds, set.seed(45001)
#   201-248 PERT-grid  per frozen vector: eff_sa in {0.75,0.80,0.85,0.90} x nmax_sa in {v, v+15, v+30}, others at v
#   249-296 PERT-local per frozen vector (seed 45101-45104 in vector order below): 12 points, each coordinate
#                      uniform on v_j +/- 0.15 x range_j, clipped
#   297-300 ANCHOR     the four frozen vectors (staged best_design.csv, md5 as VERIFY_FREEZE)
# Also writes smoke_4.csv next to it: the ANCHOR rows plus smoke_seed 45201-45204 (smoke phase, R = 200).
# Vector order (PERT-grid, PERT-local, ANCHOR): minimax, H0, balanced, H1 (the Stage A table order).
# Bounds: RDS$bounds$stage1 (identical across the four runs, checked). Every point is clipped to the bounds; the four
# integer parameters of the search (nmax_sa, ev_sa, ev_ba, n_intervals) are rounded; n_add_ba stays continuous as in
# the search (the wrapper truncates it with as.integer, WW get_int). eval_seed = 46000 + point_id.
a <- commandArgs(TRUE)
opt <- function(f, def) { i <- match(f, a); if (is.na(i)) def else a[i + 1] }
PAPER <- opt("--paper", path.expand("~/Downloads/adaptive-trial-bo-paper"))
HERE <- normalizePath(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), ".."))
ALB <- normalizePath(file.path(HERE, "..", ".."))
OUT <- opt("--out", file.path(HERE, "design", "design_300.csv"))

SIDS <- c("cohortB_hybrid_minimax_bidir", "cohortB_hybrid_H0_bidir", "cohortB_hybrid_balanced_bidir", "cohortB_hybrid_H1_bidir")
PARAM_MD5 <- c(cohortB_hybrid_minimax_bidir = "9b169910d76512cae79c94ff39c6e540", cohortB_hybrid_H0_bidir = "80dc99ebd6293992f2438de5cb439ccd",
               cohortB_hybrid_balanced_bidir = "69688c7d8e16ba258eecc4b380964875", cohortB_hybrid_H1_bidir = "f620415e2ad6137c43da74c67e996e2c")
INT <- c("nmax_sa", "ev_sa", "ev_ba", "n_intervals")

rds <- lapply(SIDS, function(s) readRDS(file.path(PAPER, "results/pipeline_v04/cohortB_hybrid", s, paste0(s, "_warmstart_result.rds"))))
B <- rds[[1]]$bounds$stage1
for (r in rds[-1]) if (!identical(r$bounds$stage1, B)) stop("stage1 bounds differ across the four runs")
PN <- names(B)
stopifnot(length(PN) == 13L, identical(B$nmax_sa, c(20, 100)))
lo <- vapply(B, `[`, 1, 1); hi <- vapply(B, `[`, 1, 2); rg <- hi - lo

fix <- function(m) {                       # clip to bounds, round the search's integer parameters
  m <- as.data.frame(m)[, PN]
  for (p in PN) { m[[p]] <- pmin(pmax(m[[p]], lo[[p]]), hi[[p]]); if (p %in% INT) m[[p]] <- round(m[[p]]) }
  m
}

# H-LHS
h0 <- lapply(rds, function(r) { h <- as.data.frame(r$history_combined); h <- h[h$iter == 0, ]; h[order(h$eval_id), PN] })
for (x in h0[-1]) if (!isTRUE(all.equal(h0[[1]], x, check.attributes = FALSE, tolerance = 0))) stop("iter == 0 points differ across runs")
H <- h0[[1]]; rownames(H) <- NULL
stopifnot(nrow(H) == 100L)
for (p in PN) if (any(H[[p]] < lo[[p]] | H[[p]] > hi[[p]])) stop("historical point out of bounds: ", p)

# N-LHS
set.seed(45001)
U <- lhs::maximinLHS(100, 13)
N <- fix(sweep(sweep(U, 2, rg, `*`), 2, lo, `+`) |> `colnames<-`(PN))

# frozen vectors
V <- do.call(rbind, lapply(SIDS, function(s) {
  f <- file.path(ALB, "pilot/verify/staged/hybrid_params", s, paste0(s, "_best_design.csv"))
  if (!identical(unname(tools::md5sum(f)), PARAM_MD5[[s]])) stop("frozen vector md5 mismatch: ", s)
  d <- utils::read.csv(f, stringsAsFactors = FALSE); d <- d[d$type == "design_parameter", ]
  v <- setNames(as.numeric(d$value[match(PN, d$parameter)]), PN)
  if (anyNA(v)) stop("frozen vector incomplete: ", s)
  as.data.frame(as.list(v))
}))
for (p in PN) if (any(V[[p]] < lo[[p]] | V[[p]] > hi[[p]])) stop("frozen vector out of bounds: ", p)

# PERT-grid
G <- do.call(rbind, lapply(seq_along(SIDS), function(k) {
  g <- expand.grid(eff = c(0.75, 0.80, 0.85, 0.90), dn = c(0, 15, 30))
  m <- V[rep(k, nrow(g)), ]; m$eff_sa <- g$eff; m$nmax_sa <- V$nmax_sa[k] + g$dn
  cbind(fix(m), src = sprintf("%s eff_sa=%.2f nmax_sa+%d", SIDS[k], g$eff, g$dn))
}))
# PERT-local
L <- do.call(rbind, lapply(seq_along(SIDS), function(k) {
  set.seed(45100 + k)
  z <- matrix(stats::runif(12 * 13, -1, 1), 12, 13, byrow = TRUE)
  m <- matrix(unlist(V[k, PN]), 12, 13, byrow = TRUE) + sweep(z, 2, 0.15 * rg, `*`)
  colnames(m) <- PN
  cbind(fix(m), src = sprintf("%s local seed %d #%d", SIDS[k], 45100 + k, 1:12))
}))

D <- rbind(cbind(set = "H-LHS", fix(H), src = sprintf("historical iter0 eval_id %d", 1:100)),
           cbind(set = "N-LHS", N, src = sprintf("maximinLHS seed 45001 #%d", 1:100)),
           cbind(set = "PERT-grid", G),
           cbind(set = "PERT-local", L),
           cbind(set = "ANCHOR", V, src = SIDS))
stopifnot(nrow(D) == 300L)
D <- data.frame(point_id = 1:300, eval_seed = 46000L + 1:300, D, stringsAsFactors = FALSE)
D <- D[, c("point_id", "set", "eval_seed", PN, "src")]
dir.create(dirname(OUT), recursive = TRUE, showWarnings = FALSE)
utils::write.csv(D, OUT, row.names = FALSE)
# recheck: written values are the values in memory (write.csv uses 15 significant digits)
R <- utils::read.csv(OUT, stringsAsFactors = FALSE)
stopifnot(max(abs(as.matrix(R[, PN]) - as.matrix(D[, PN]))) < 1e-12)
# smoke file: the four ANCHOR rows with smoke seeds 45201-45204 (R = 200, not evidence; seeds disjoint from all ranges)
SM <- D[D$set == "ANCHOR", ]; SM$smoke_seed <- 45200L + seq_len(nrow(SM))
SMF <- file.path(dirname(OUT), "smoke_4.csv"); utils::write.csv(SM, SMF, row.names = FALSE)
dup <- duplicated(D[, PN])
cat(sprintf("design_300: %d rows; sets %s; duplicate vectors %d (%s); md5 %s\n", nrow(D),
            paste(names(table(D$set)), table(D$set), sep = "=", collapse = " "), sum(dup),
            paste(D$point_id[dup], collapse = ","), unname(tools::md5sum(OUT))))
cat(sprintf("smoke_4: %d rows; md5 %s\n", nrow(SM), unname(tools::md5sum(SMF))))
