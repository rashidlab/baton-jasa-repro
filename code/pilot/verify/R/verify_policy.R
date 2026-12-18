# verify_policy.R -- frozen policy of the corrective-verification program (PI ruling 2026-10-21d; plan
# rev2-now/CORRECTIVE-VERIFICATION-PLAN.md Sections 5-7 with commit 60d826c7 corrections). Pure functions, no I/O
# except the release-token read. Every production run calls verify_seed_check() before any simulation.
#
# Seed lock (plan Section 5 with the Stage A allowlist). A run is (stage, model, switch, design, seed):
#   model "m4" = single-arm / between-arm P6 engine; switch off (dropout removed, the corrected model), on (dropout
#               passed TRUE explicitly: the paired historical comparator), default (switch not passed).
#   model "m1" = seamless engine; switch weibull (corrected model), exponential (passed explicitly), default (not passed).
# Stage A:  m4 off/on: seed 43001 only, every one of the ten designs.
#           m4 default: allowlist only, R25 3025 and R27 4025 (T-R2 full-R reproduction of stored P6 rows).
#           m1 default/exponential/weibull: allowlist seed 3025 only (identity with stored rows and pairing), the
#           four seamless designs.
# Stage B:  m4 off only: 41001-41005, plus 41006-41010 for R25 and R27 (R = 100,000). m1 weibull only: 42001-42005
#           (D4 amended to 50,000). Everything else refused, including 42006-42010 (reserved, unused under D4).
# Every seed not admitted above is refused: all historical seeds (2025-2029, 3025-3029, 4025-4029, ...) for any
# corrected run, Stage B seeds in Stage A, the Stage A seed 43001 in Stage B.

VERIFY_M4_DESIGNS <- c("R01", "R02", "R03", "R04", "R23", "R24", "R25", "R26", "R27", "R28")
VERIFY_M1_DESIGNS <- c("cohortB_hybrid_minimax_bidir", "cohortB_hybrid_H0_bidir", "cohortB_hybrid_balanced_bidir",
                       "cohortB_hybrid_H1_bidir")
VERIFY_STAGEB_M4_100K <- c("R25", "R27")

verify_allowed_seeds <- function(stage, model, switch, design) {
  if (model == "m4") {
    if (!design %in% VERIFY_M4_DESIGNS) return(integer(0))
    if (stage == "A") {
      if (switch %in% c("off", "on")) return(43001L)
      if (switch == "default") return(switch(design, R25 = 3025L, R27 = 4025L, integer(0)))
    }
    if (stage == "B" && switch == "off")
      return(if (design %in% VERIFY_STAGEB_M4_100K) 41001L:41010L else 41001L:41005L)
  }
  if (model == "m1") {
    if (!design %in% VERIFY_M1_DESIGNS) return(integer(0))
    if (stage == "A" && switch %in% c("default", "exponential", "weibull")) return(3025L)
    if (stage == "B" && switch == "weibull") return(42001L:42005L)
  }
  integer(0)
}

# Stops (fail closed) unless every seed is admitted; returns TRUE invisibly.
verify_seed_check <- function(stage, model, switch, design, seeds) {
  if (!identical(stage, "A") && !identical(stage, "B")) stop("seed lock: stage must be A or B")
  if (!model %in% c("m4", "m1")) stop("seed lock: model must be m4 or m1")
  seeds <- suppressWarnings(as.integer(seeds))
  if (!length(seeds) || anyNA(seeds) || anyDuplicated(seeds)) stop("seed lock: seeds missing, non-integer or duplicated")
  ok <- verify_allowed_seeds(stage, model, switch, design)
  bad <- setdiff(seeds, ok)
  if (length(bad)) stop(sprintf("seed lock REFUSED: stage %s model %s switch %s design %s seed(s) %s (admitted: %s)",
                                stage, model, switch, design, paste(bad, collapse = ","),
                                if (length(ok)) paste(range(ok), collapse = "-") else "none"))
  invisible(TRUE)
}

# Stage B release token (PI ruling 2026-10-21d execution item 4). The file must exist and hold exactly one line
#   PI-RELEASE stageB freeze_md5=<md5 of VERIFY_FREEZE.md> date=<YYYY-MM-DD>
# whose md5 equals the current freeze file. It is written by the coordinator only after the PI's explicit release.
# It does not exist at build time; absent, malformed or stale -> stop.
verify_release_check <- function(token_file, freeze_file) {
  if (!nzchar(token_file) || !file.exists(token_file))
    stop("Stage B REFUSED: no PI release token (", token_file, "); Stage B needs the PI's explicit release")
  L <- readLines(token_file, warn = FALSE)
  if (length(L) != 1L || !grepl("^PI-RELEASE stageB freeze_md5=[0-9a-f]{32} date=[0-9]{4}-[0-9]{2}-[0-9]{2}$", L))
    stop("Stage B REFUSED: malformed release token ", token_file)
  want <- sub("^.*freeze_md5=([0-9a-f]{32}).*$", "\\1", L)
  if (!identical(want, unname(tools::md5sum(freeze_file))))
    stop("Stage B REFUSED: release token names freeze md5 ", want, ", current freeze is ", unname(tools::md5sum(freeze_file)))
  invisible(TRUE)
}
