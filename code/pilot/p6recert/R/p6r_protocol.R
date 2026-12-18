# p6r_protocol.R -- simulator protocol and in-process instrumentation for the E2 P6 recertification
# (docs/reviews/jasa_round1/e2-p6-recert-plan.md Sections 2-3, breakage items 1-3). Mirrors the smoke overlay
# harness/smoke/R/p6_protocol.R: nothing on disk is edited; evolveTrial functions are wrapped in this process only.
#
# Modes (one per process):
#   p6       evolveTrial 7565a17, options(evolveTrial.looks_stop_at_final = TRUE), min_follow_up_at_final 0 -> 6
#   p6false  evolveTrial 7565a17, option FALSE, F0 value 0 passed through (the 422eb40 behavior by design)
#   frozen   evolveTrial 422eb40 (E2 frozen library), F0 value 0 passed through (reference only)
# Every run_scenarios call is counted with the F and option values it received (item 1).
#
# Instrumentation (item 2 and item 3), levels:
#   none   no further wrapping (used once in the dry run to show the wrappers below are output-neutral)
#   probe  interim_check wrapped: the first call in every process (master or FORK worker) per hypothesis writes one
#          W line with the worker pid, the evolveTrial build field read from disk, the library directory, and the
#          looks_stop_at_final / min_follow_up_at_final values found in the simulating frame
#   split  probe + one F line per futility stop: hypothesis, arm, look time, the arm's enrolled count and cap, the
#          trial's last enrollment time, and the frame's max_trial_time, F and looks_stop_at_final. Read-only
#          introspection of the caller frame (simulate_chunk inside run_simulation_pure); no RNG is consumed.
# Workers are FORK children (F0 wrapper cluster_type "auto" on Linux), so they inherit the wrapped namespace and the
# options of the master at fork time; they report through files in .p6r$ev_dir (one file per pid).

P6R_CONST <- list(et_sha = "7565a17c625573d2a697d0d4a85efb2fa6c58ad9", F_p6 = 6, F0 = 0,
                  build_field = "P6RecertEvolveTrialSHA")
.p6r <- new.env(parent = emptyenv())

`%||%` <- function(x, y) if (is.null(x)) y else x

p6r_install <- function(mode = c("p6", "p6false", "frozen"), instrument = c("split", "probe", "none"), ev_dir,
                        expected_lib) {
  mode <- match.arg(mode); instrument <- match.arg(instrument)
  if (isTRUE(.p6r$installed)) stop("p6r_install called twice in one process")
  ns <- asNamespace("evolveTrial")
  lib <- dirname(normalizePath(getNamespaceInfo("evolveTrial", "path")))
  if (lib != normalizePath(expected_lib)) stop("evolveTrial loaded from ", lib, ", expected ", expected_lib)
  has_opt <- "looks_stop_at_final" %in% names(formals(ns$run_simulation_pure))
  build <- utils::packageDescription("evolveTrial", lib.loc = lib)[[P6R_CONST$build_field]]
  if (mode %in% c("p6", "p6false")) {
    if (!has_opt) stop("mode ", mode, ": installed evolveTrial has no looks_stop_at_final (not the P6 build)")
    if (!identical(build, P6R_CONST$et_sha)) stop("evolveTrial build ", build %||% "NA", " != ", P6R_CONST$et_sha)
  } else {
    if (has_opt) stop("mode frozen: evolveTrial has looks_stop_at_final; not 422eb40")
    if (!is.null(build)) stop("mode frozen: evolveTrial carries a P6 build field")
  }
  if (mode == "p6") options(evolveTrial.looks_stop_at_final = TRUE)
  if (mode == "p6false") options(evolveTrial.looks_stop_at_final = FALSE)
  .p6r$mode <- mode; .p6r$instrument <- instrument; .p6r$lib <- lib; .p6r$ev_dir <- ev_dir
  .p6r$F_target <- if (mode == "p6") P6R_CONST$F_p6 else P6R_CONST$F0
  .p6r$opt_expected <- switch(mode, p6 = TRUE, p6false = FALSE, frozen = NA)
  .p6r$seen_F <- numeric(0); .p6r$seen_opt <- logical(0); .p6r$seen_mtt <- numeric(0)

  orig_rs <- get("run_scenarios", envir = ns)
  .p6r$orig_rs <- orig_rs
  wrapped_rs <- function(base_args, ...) {
    if (!identical(base_args$min_follow_up_at_final, P6R_CONST$F0))
      stop("F0 min_follow_up_at_final is ", format(base_args$min_follow_up_at_final), ", expected 0 (WW:460/824)")
    base_args$min_follow_up_at_final <- .p6r$F_target
    .p6r$seen_F <- c(.p6r$seen_F, base_args$min_follow_up_at_final)
    .p6r$seen_opt <- c(.p6r$seen_opt, if (is.na(.p6r$opt_expected)) NA else
      isTRUE(getOption("evolveTrial.looks_stop_at_final", FALSE)))
    .p6r$seen_mtt <- c(.p6r$seen_mtt, as.numeric(base_args$max_trial_time %||% NA))
    .p6r$orig_rs(base_args, ...)
  }
  utils::assignInNamespace("run_scenarios", wrapped_rs, ns = "evolveTrial")

  if (instrument != "none") {
    orig_ic <- get("interim_check", envir = ns)
    .p6r$orig_ic <- orig_ic
    if (!identical(names(formals(orig_ic)), c("state", "current_time", "args", "diagnostics")))
      stop("interim_check formals changed: ", paste(names(formals(orig_ic)), collapse = ","))
    wrapped_ic <- function(state, current_time, args, diagnostics = FALSE) {
      fr <- parent.frame()
      hyp <- p6r_hypothesis(fr)
      p6r_probe(fr, hyp)
      before <- state$stop_futility_per_sim_row
      out <- .p6r$orig_ic(state, current_time, args, diagnostics = diagnostics)
      if (identical(.p6r$instrument, "split")) {
        hit <- names(before)[out$stop_futility_per_sim_row[names(before)] > before]
        if (length(hit)) p6r_log_fut(fr, hyp, hit, current_time, out, args)
      }
      out
    }
    utils::assignInNamespace("interim_check", wrapped_ic, ns = "evolveTrial")
  }
  .p6r$installed <- TRUE
  invisible(TRUE)
}

# Null vs alternative from the true medians of the simulating call (F0 wrapper: scenario 1 null = both arms at the
# reference median; scenario 2 alt). Read from the run_simulation_pure frame, the enclosure of simulate_chunk.
p6r_hypothesis <- function(fr) {
  m <- tryCatch(get("weibull_median_true_arms", envir = fr, inherits = TRUE), error = function(e) NULL)
  if (is.null(m) || length(m) != 2L) return("unknown")
  if (isTRUE(all.equal(unname(m[1]), unname(m[2])))) "null" else "alt"
}

p6r_frame_val <- function(fr, nm) tryCatch(get(nm, envir = fr, inherits = TRUE), error = function(e) NA)

p6r_ev_file <- function() file.path(.p6r$ev_dir, sprintf("ev_%d.tsv", Sys.getpid()))

p6r_probe <- function(fr, hyp) {
  key <- paste(Sys.getpid(), hyp)
  if (key %in% .p6r$probed) return(invisible())
  .p6r$probed <- c(.p6r$probed, key)
  desc <- utils::packageDescription("evolveTrial", lib.loc = .p6r$lib)
  line <- paste("W", hyp, Sys.getpid(), desc[[P6R_CONST$build_field]] %||% "none",
                dirname(normalizePath(getNamespaceInfo("evolveTrial", "path"))),
                format(p6r_frame_val(fr, "looks_stop_at_final")), format(p6r_frame_val(fr, "min_follow_up_at_final")),
                format(getOption("evolveTrial.looks_stop_at_final", NA)), sep = "\t")
  cat(line, "\n", sep = "", file = p6r_ev_file(), append = TRUE)
}

p6r_log_fut <- function(fr, hyp, arms, t, st, args) {
  cap <- args$max_total_patients_per_arm
  lines <- vapply(arms, function(a) paste("F", hyp, Sys.getpid(), a, sprintf("%.10g", t), st$enrolled_counts[[a]],
                                          if (is.null(cap)) NA else cap[[a]],
                                          sprintf("%.10g", p6r_frame_val(fr, "last_enroll_time")),
                                          sprintf("%.10g", p6r_frame_val(fr, "max_trial_time")),
                                          format(p6r_frame_val(fr, "min_follow_up_at_final")),
                                          format(p6r_frame_val(fr, "looks_stop_at_final")), sep = "\t"), "")
  cat(paste0(lines, "\n"), sep = "", file = p6r_ev_file(), append = TRUE)
}

# Assert: exactly n run_scenarios calls since `from`, all with the mode's F and option value (breakage 1).
p6r_check_calls <- function(from, n) {
  idx <- seq.int(from + 1L, length.out = n)
  s <- .p6r$seen_F; o <- .p6r$seen_opt
  ok <- length(s) == from + n && all(s[idx] == .p6r$F_target) &&
    (if (is.na(.p6r$opt_expected)) all(is.na(o[idx])) else all(o[idx] == .p6r$opt_expected))
  list(ok = ok, n_calls = length(s) - from, F_values = unique(s[idx]), option_values = unique(o[idx]),
       max_trial_time = unique(.p6r$seen_mtt[idx]))
}

p6r_ncalls <- function() length(.p6r$seen_F)

# Read the per-process event files of one evaluation. Returns list(W = data.frame, F = data.frame).
p6r_read_events <- function(ev_dir) {
  fs <- list.files(ev_dir, "^ev_[0-9]+\\.tsv$", full.names = TRUE)
  L <- as.character(unlist(lapply(fs, readLines, warn = FALSE)))
  if (!length(L)) return(list(W = NULL, F = NULL))
  sp <- strsplit(L, "\t", fixed = TRUE)
  typ <- vapply(sp, `[`, "", 1)
  W <- do.call(rbind, lapply(sp[typ == "W"], function(z) data.frame(
    hyp = z[2], pid = as.integer(z[3]), build = z[4], lib = z[5], frame_opt = z[6], frame_F = z[7], opt = z[8],
    stringsAsFactors = FALSE)))
  Fv <- do.call(rbind, lapply(sp[typ == "F"], function(z) data.frame(
    hyp = z[2], pid = as.integer(z[3]), arm = z[4], time = as.numeric(z[5]), enrolled = as.integer(z[6]),
    cap = as.numeric(z[7]), last_enroll = as.numeric(z[8]), max_trial_time = as.numeric(z[9]),
    frame_F = as.numeric(z[10]), frame_opt = z[11], stringsAsFactors = FALSE)))
  if (any(!typ %in% c("W", "F"))) stop("unparseable event line(s) in ", ev_dir)
  list(W = W, F = Fv)
}

# Futility-stop timing split for the target arm (plan Section 3). Categories (counts and proportions of R trials):
#   before_full     the arm stopped with enrolled < cap (before its full enrollment)
#   after_full_preT the arm stopped with enrolled >= cap at a look strictly before T* = min(last enrollment + F,
#                   max_trial_time)
#   after_full_postT the arm stopped with enrolled >= cap at a look at or after T* (P6 must give 0; the 422eb40 path
#                   looks to max_trial_time with F = 0, so it can be positive there)
# Fails closed: the per-hypothesis total must equal round(PET_fut x R) from the wrapper output exactly.
p6r_split <- function(Fv, target_arm, R, pet_fut) {
  out <- list()
  for (h in c("null", "alt")) {
    x <- if (is.null(Fv)) Fv else Fv[Fv$hyp == h & Fv$arm == target_arm, , drop = FALSE]
    n <- if (is.null(x)) 0L else nrow(x)
    pet_n <- round(pet_fut[[h]] * R)
    if (n != pet_n) stop(sprintf("split %s: %d logged futility stops != PET_fut x R = %d", h, n, pet_n))
    if (n && anyNA(x$cap)) stop("split: arm cap missing in interim args")
    full <- if (n) x$enrolled >= x$cap else logical(0)
    tstar <- if (n) pmin(x$last_enroll + x$frame_F, x$max_trial_time) else numeric(0)
    a <- sum(!full); b <- sum(full & x$time < tstar); c <- sum(full & x$time >= tstar)
    out[[h]] <- data.frame(hyp = h, R = R, fut_total = n, before_full = a, after_full_preT = b, after_full_postT = c,
                           p_before_full = a / R, p_after_full_preT = b / R, p_after_full_postT = c / R,
                           se_before_full = sqrt(a / R * (1 - a / R) / R), se_after_full_preT = sqrt(b / R * (1 - b / R) / R))
  }
  do.call(rbind, out)
}

# New evaluation: fresh event directory; forget which processes have been probed.
p6r_set_ev_dir <- function(dir) {
  if (dir.exists(dir) && length(list.files(dir))) stop("event directory not empty: ", dir)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  .p6r$ev_dir <- dir; .p6r$probed <- character(0)
  invisible(dir)
}
