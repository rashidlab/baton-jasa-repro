# grid_lattices_manifest.R
# Builds every grid-comparator lattice offline (no simulator call) and writes them, with a summary
# table, to docs/reviews/jasa_round1/multistart-eval/grid/. PLAN_GRID_ARM_2026-11-09.md Section 3.2
# and Section 5 item 1; PI directive 2026-11-10 requirements 4 and 5.
#
# The n_match values below are PROVISIONAL. They are the plan's current values. Scenario B's final
# value comes from the BATON 0.9.5 search-evaluation counts (directive requirement 7), Scenario A's
# from the same runs, and the Simon values are the plan's. Nothing here may be tuned after any
# performance is seen.
#
#   R_LIBS=$HOME/R/library-baton095:$HOME/R/library PILOT_ROOT=<pilot> Rscript R/grid_lattices_manifest.R [outdir]

HOME_ <- Sys.getenv("HOME")
LIB095 <- normalizePath(file.path(HOME_, "R", "library-baton095"), mustWork = TRUE)
if (normalizePath(.libPaths()[1], mustWork = FALSE) != LIB095) {
  stop("first library path is ", .libPaths()[1], ", not ", LIB095)
}
PILOT_ROOT <- Sys.getenv("PILOT_ROOT"); if (!nzchar(PILOT_ROOT)) stop("set PILOT_ROOT")
source(file.path(PILOT_ROOT, "R", "job_header.R"))
source(file.path(PILOT_ROOT, "R", "problems.R"))
source(file.path(PILOT_ROOT, "R", "opt_common.R"))
source(file.path(PILOT_ROOT, "R", "opt_grid.R"))

# The stored F0 runs that problems.R reads for search constraints live in the main repo checkout.
# Bounds do not depend on them. Point the two paths at the checkout that holds them when needed.
STORED_ROOT <- Sys.getenv("ATBO_STORED_ROOT", file.path(HOME_, "Downloads", "adaptive-trial-bo-paper"))
if (!file.exists(PILOT_PSA_STORED)) PILOT_PSA_STORED <- sub(PILOT_MAIN_REPO, STORED_ROOT, PILOT_PSA_STORED, fixed = TRUE)
if (!file.exists(PILOT_PB_STORED)) PILOT_PB_STORED <- sub(PILOT_MAIN_REPO, STORED_ROOT, PILOT_PB_STORED, fixed = TRUE)

args <- commandArgs(TRUE)
OUT <- if (length(args) >= 1) args[1] else file.path(dirname(PILOT_ROOT),
  "docs/reviews/jasa_round1/multistart-eval/grid")
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)

# Provisional matched budgets (plan Section 3.2 table) and the plan's expected point counts.
SPEC <- list(
  list(name = "scenB_matched",   problem = "P-B",        n_match = 282,  plan_points = 256L, explicit = NULL),
  list(name = "scenA_matched",   problem = "P-SA",       n_match = 123,  plan_points = 96L,  explicit = NULL),
  list(name = "scenA_ladder2",   problem = "P-SA",       n_match = 256,  plan_points = 256L, explicit = 2L),
  list(name = "scenA_ladder3",   problem = "P-SA",       n_match = 6561, plan_points = 6561L, explicit = 3L),
  list(name = "simon_exact_s3",  problem = "P-SIM-X-3",  n_match = 500,  plan_points = 500L, explicit = NULL),
  list(name = "simon_exact_s6",  problem = "P-SIM-X-6",  n_match = 500,  plan_points = 500L, explicit = NULL),
  list(name = "simon_exact_s11", problem = "P-SIM-X-11", n_match = 500,  plan_points = 500L, explicit = NULL),
  list(name = "simon_mc_s3",     problem = "P-SIM-MC-3", n_match = 300,  plan_points = 256L, explicit = NULL),
  list(name = "simon_mc_s6",     problem = "P-SIM-MC-6", n_match = 300,  plan_points = 256L, explicit = NULL),
  list(name = "simon_mc_s11",    problem = "P-SIM-MC-11", n_match = 300, plan_points = 256L, explicit = NULL))

probs <- list()
get_problem <- function(id) {
  if (is.null(probs[[id]])) probs[[id]] <<- pilot_problem(id, 1L)
  probs[[id]]
}

rows <- lapply(SPEC, function(s) {
  p <- get_problem(s$problem)
  fam <- grid_family(p$id)
  lev_explicit <- if (is.null(s$explicit)) NULL else setNames(rep(s$explicit, length(p$param_names)), p$param_names)
  lat <- grid_lattice(p$bounds, p$integer_params, n_match = s$n_match, priority = GRID_PRIORITY[[fam]],
                      fixed = GRID_FIXED[[fam]], levels = lev_explicit)
  # A ladder rung given by explicit levels must also be what the rule produces at its n_match.
  if (!is.null(lev_explicit)) {
    chk <- grid_lattice(p$bounds, p$integer_params, n_match = s$n_match, priority = GRID_PRIORITY[[fam]],
                        fixed = GRID_FIXED[[fam]])
    stopifnot(identical(unname(chk$levels), unname(lat$levels)), isTRUE(all.equal(chk$design, lat$design)))
  }
  d <- cbind(lattice_row = seq_len(lat$points), as.data.frame(lat$design))
  f <- paste0("lattice_", s$name, ".tsv")
  utils::write.table(d, file.path(OUT, f), sep = "\t", quote = FALSE, row.names = FALSE)
  data.frame(lattice = s$name, problem = s$problem, n_match_used = s$n_match,
             n_match_status = if (grepl("^scenA_ladder", s$name)) "ladder rung (budget multiple of matched)" else "PROVISIONAL",
             construction = if (is.null(s$explicit)) "rule" else "explicit levels (equals the rule at this n_match)",
             levels_per_parameter = paste(sprintf("%s=%d", names(lat$levels), lat$levels), collapse = ";"),
             fixed_parameters = paste(lat$fixed, collapse = ";"),
             points = lat$points, unspent = lat$unspent, plan_points = s$plan_points,
             matches_plan = lat$points == s$plan_points, file = f, stringsAsFactors = FALSE)
})
S <- do.call(rbind, rows)
utils::write.table(S, file.path(OUT, "grid_lattice_summary.tsv"), sep = "\t", quote = FALSE, row.names = FALSE)
options(width = 200)
print(S[, c("lattice", "n_match_used", "points", "unspent", "plan_points", "matches_plan")], row.names = FALSE)
print(S[, c("lattice", "levels_per_parameter")], row.names = FALSE)
cat("matches_plan:", sum(S$matches_plan), "of", nrow(S), "\n")
cat("wrote", nrow(S), "lattice files and grid_lattice_summary.tsv to", OUT, "\n")
