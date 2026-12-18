# verify_m4_switch.R -- harness injection of the M4 no-dropout switch (plan Section 3.1, D10: no paper-repo or CSV
# edit) and the Stage A per-trial instrument. In-process namespace wrappers only; FORK workers inherit them.
#
# Switch (run_scenarios wrapper, the Stage V pattern):
#   off      base_args$random_dropout <- FALSE   (corrected model)
#   on       base_args$random_dropout <- TRUE    (explicit; must equal the 7565a17 output bit for bit)
#   default  nothing passed (the formal's default TRUE); the incoming base_args must not carry random_dropout
# run_scenarios silently drops arguments run_simulation_pure lacks (SD:1268), so the switch refuses to install on a
# build without the random_dropout formal, and every worker reports the value it simulated with (probe below).
# Probe: interim_check wrapper; the first call in each process appends "P <pid> <random_dropout seen in the
# simulating frame>" to <dir>/probe_<pid>.tsv. No random numbers are consumed.
#
# Stage A instrument (verify_m4_instrument_install): run_simulation_pure is replaced by a copy whose inner
# simulate_chunk loop carries two inserted read-only calls, one at the start of each trial and one before tick();
# the copy is checked to equal the original once the two calls are removed. Records per trial: chunk (first index),
# trial index, hypothesis, RNG-state digest at trial start, final time, per-arm final N, final events, interim and
# final efficacy/futility flags, the random_dropout value; per analysis (every slice_arm_data_at_time call):
# ordinal, interim or final, data-cut time, RNG digest, patients with follow-up, events, and patients censored
# before the cut other than administratively (C < min(T, available follow-up)). One TSV per process, flushed per trial.

`%||%` <- function(x, y) if (is.null(x)) y else x
.vm4 <- new.env(parent = emptyenv())

verify_rng_digest <- function() {
  s <- get0(".Random.seed", envir = globalenv(), inherits = FALSE)
  if (is.null(s)) return("none")
  sprintf("%d:%.17g", s[2], sum(as.double(s) * seq_along(s)))
}

verify_m4_install <- function(switch, log_file, probe_dir, ns = asNamespace("evolveTrial")) {
  if (!switch %in% c("off", "on", "default")) stop("M4 switch must be off, on or default")
  if (isTRUE(.vm4$installed)) stop("verify_m4_install called twice")
  if (!"random_dropout" %in% names(formals(ns$run_simulation_pure)))
    stop("installed evolveTrial has no random_dropout formal: not the verify/p6-nodropout build (fail closed)")
  if (!identical(formals(ns$run_simulation_pure)$random_dropout, TRUE)) stop("random_dropout default is not TRUE")
  if (file.exists(log_file)) stop("switch log exists: ", log_file)
  dir.create(probe_dir, recursive = TRUE, showWarnings = FALSE)
  .vm4$switch <- switch; .vm4$log <- log_file; .vm4$probe_dir <- probe_dir; .vm4$n <- 0L; .vm4$probed <- FALSE
  orig_rs <- get("run_scenarios", envir = ns); .vm4$orig_rs <- orig_rs
  utils::assignInNamespace("run_scenarios", function(base_args, ...) {
    if (!is.null(base_args$random_dropout)) stop("M4 switch: incoming base_args already carry random_dropout")
    if (.vm4$switch != "default") base_args$random_dropout <- (.vm4$switch == "on")
    .vm4$n <- .vm4$n + 1L
    cat(sprintf("%d\t%d\t%s\t%s\n", .vm4$n, Sys.getpid(), .vm4$switch, format(base_args$random_dropout %||% "absent")),
        file = .vm4$log, append = TRUE)
    .vm4$orig_rs(base_args, ...)
  }, ns = "evolveTrial")
  orig_ic <- get("interim_check", envir = ns); .vm4$orig_ic <- orig_ic
  if (!identical(names(formals(orig_ic)), c("state", "current_time", "args", "diagnostics"))) stop("interim_check formals changed")
  utils::assignInNamespace("interim_check", function(state, current_time, args, diagnostics = FALSE) {
    if (!identical(.vm4$probe_pid, Sys.getpid())) {
      .vm4$probe_pid <- Sys.getpid()
      # Read the value the simulating function actually holds: walk the call stack for the run_simulation_pure frame
      # (the environment that binds both random_dropout and simulate_chunk), whether it is on the stack itself or is
      # the enclosure of a simulate_chunk frame. Independent of how many wrappers sit around interim_check (the
      # parent.frame() lookup read NA when the P6 protocol wrapper was installed on top of this one).
      rd <- verify_m4_seen_value()
      cat(sprintf("P\t%d\t%s\n", Sys.getpid(), format(rd)), file = file.path(.vm4$probe_dir, sprintf("probe_%d.tsv", Sys.getpid())), append = TRUE)
    }
    .vm4$in_ic <- TRUE; on.exit(.vm4$in_ic <- FALSE)
    .vm4$orig_ic(state, current_time, args, diagnostics = diagnostics)
  }, ns = "evolveTrial")
  .vm4$installed <- TRUE
  invisible(TRUE)
}

verify_m4_seen_value <- function() {
  is_rsp <- function(e) !is.null(e) && is.environment(e) && exists("random_dropout", envir = e, inherits = FALSE) &&
    exists("simulate_chunk", envir = e, inherits = FALSE)
  for (i in rev(seq_len(sys.nframe()))) {
    fr <- sys.frame(i); if (is_rsp(fr)) return(get("random_dropout", envir = fr, inherits = FALSE))
    fe <- environment(sys.function(i)); if (is_rsp(fe)) return(get("random_dropout", envir = fe, inherits = FALSE))
  }
  NA
}

# Expected per-process probe value for a switch (default and on: TRUE).
verify_m4_expected <- function(switch) if (switch == "off") "FALSE" else "TRUE"

verify_m4_read_probe <- function(probe_dir) {
  fs <- list.files(probe_dir, "^probe_[0-9]+\\.tsv$", full.names = TRUE)
  if (!length(fs)) return(NULL)
  x <- do.call(rbind, lapply(fs, function(f) utils::read.delim(f, header = FALSE, colClasses = "character")))
  data.frame(pid = x$V2, value = x$V3, stringsAsFactors = FALSE)
}
verify_m4_read_log <- function(log_file) {
  if (!file.exists(log_file)) return(NULL)
  x <- utils::read.delim(log_file, header = FALSE, colClasses = "character")
  data.frame(call = as.integer(x$V1), pid = x$V2, switch = x$V3, passed = x$V4, stringsAsFactors = FALSE)
}

# ---- Stage A per-trial instrument ---------------------------------------------------------------------------------
.vm4_trial_start <- function(env) {
  .vm4$buf <- character(0); .vm4$k <- 0L
  .vm4$trial <- list(sim = get("sim_idx", env), chunk = min(get("sim_indices", env)), rng0 = verify_rng_digest())
}
.vm4_trial_end <- function(env) {
  g <- function(n) get(n, envir = env, inherits = TRUE)
  st <- g("state"); tr <- .vm4$trial
  arms <- names(g("final_n_vec"))
  f <- function(v) paste(format(unname(v[arms])), collapse = ",")
  line <- paste("T", Sys.getpid(), .vm4$hyp_fun(env), tr$chunk, tr$sim, tr$rng0, sprintf("%.10g", g("final_time")),
                paste(arms, collapse = ","), f(g("final_n_vec")), f(g("final_events_vec")),
                f(st$stop_efficacy_per_sim_row), f(st$stop_futility_per_sim_row), f(g("final_eff_vec")),
                f(g("final_fut_vec")), format(g("random_dropout")), sep = "\t")
  cat(paste0(c(.vm4$buf, line), "\n"), sep = "", file = file.path(.vm4$dir, sprintf("trials_%d.tsv", Sys.getpid())), append = TRUE)
  .vm4$buf <- character(0)
}

verify_m4_instrument_install <- function(dir, hyp_fun, ns = asNamespace("evolveTrial")) {
  if (isTRUE(.vm4$instrumented)) stop("instrument installed twice")
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  .vm4$dir <- dir; .vm4$hyp_fun <- hyp_fun
  rsp <- get("run_simulation_pure", envir = ns)
  b <- body(rsp)
  # locate `simulate_chunk <- function(...) {...}` and its `for (sim_idx in sim_indices)` loop
  i_sc <- which(vapply(as.list(b), function(e) is.call(e) && identical(e[[1]], as.name("<-")) &&
                         identical(e[[2]], as.name("simulate_chunk")), TRUE))
  if (length(i_sc) != 1L) stop("instrument: simulate_chunk definition not found exactly once")
  fdef <- b[[i_sc]][[3]]; fb <- fdef[[3]]
  i_for <- which(vapply(as.list(fb), function(e) is.call(e) && identical(e[[1]], as.name("for")) &&
                          identical(e[[2]], as.name("sim_idx")), TRUE))
  if (length(i_for) != 1L) stop("instrument: trial loop not found exactly once")
  lb <- fb[[i_for]][[4]]
  i_tick <- which(vapply(as.list(lb), function(e) identical(e, quote(tick())), TRUE))
  if (length(i_tick) != 1L) stop("instrument: tick() not found exactly once in the trial loop")
  s_call <- quote(.verify_trial_start(environment())); e_call <- quote(.verify_trial_end(environment()))
  L <- as.list(lb)
  L <- c(L[1], s_call, L[2:(i_tick - 1L)], e_call, L[i_tick:length(L)])
  nb <- as.call(L)
  # neutrality of the edit: removing the two inserted calls gives the original loop body exactly
  chk <- as.call(Filter(function(e) !(identical(e, s_call) || identical(e, e_call)), as.list(nb)))
  if (!identical(chk, lb)) stop("instrument: edited loop body does not reduce to the original")
  fb[[i_for]][[4]] <- nb; fdef[[3]] <- fb; b[[i_sc]][[3]] <- fdef
  new <- rsp; body(new) <- b
  # the inserted calls are resolved from the namespace's parent chain: bind them in globalenv (search path)
  assign(".verify_trial_start", .vm4_trial_start, envir = globalenv())
  assign(".verify_trial_end", .vm4_trial_end, envir = globalenv())
  utils::assignInNamespace("run_simulation_pure", new, ns = "evolveTrial")
  s0 <- get("slice_arm_data_at_time", envir = ns); .vm4$orig_slice <- s0
  utils::assignInNamespace("slice_arm_data_at_time", function(registry_df, calendar_time, max_follow_up, interval_cutpoints) {
    out <- .vm4$orig_slice(registry_df, calendar_time, max_follow_up, interval_cutpoints)
    if (!is.null(.vm4$trial)) {
      r <- registry_df[!is.na(registry_df$id), , drop = FALSE]
      av <- pmin(pmax(0, calendar_time - r$enroll_time), max_follow_up); keep <- av > 0
      nonadm <- sum(r$random_censor_time[keep] < pmin(r$true_event_time[keep], av[keep]))
      .vm4$k <- .vm4$k + 1L
      .vm4$buf <- c(.vm4$buf, paste("S", Sys.getpid(), .vm4$trial$sim, .vm4$k, if (isTRUE(.vm4$in_ic)) "interim" else "final",
                                    sprintf("%.10g", calendar_time), verify_rng_digest(), sum(keep),
                                    out$metrics$events_total, nonadm, sep = "\t"))
    }
    out
  }, ns = "evolveTrial")
  .vm4$instrumented <- TRUE
  invisible(TRUE)
}

# Read the instrument files: list(T = trial table, S = analysis table). Each trial's S lines precede its T line in
# its process file; trial key = file + T-line ordinal. Stops on any unparseable line or trailing S lines.
verify_m4_read_trials <- function(dir) {
  fs <- list.files(dir, "^trials_[0-9]+\\.tsv$", full.names = TRUE)
  TT <- list(); SS <- list()
  for (f in fs) {
    L <- readLines(f, warn = FALSE); L <- L[nzchar(L)]
    sp <- strsplit(L, "\t", fixed = TRUE); ty <- vapply(sp, `[`, "", 1)
    if (any(!ty %in% c("T", "S")) || (length(ty) && ty[length(ty)] != "T")) stop("unparseable instrument file ", f)
    tid <- cumsum(ty == "T"); key <- paste0(basename(f), ":", ifelse(ty == "T", tid, tid + 1L))
    TT[[f]] <- do.call(rbind, lapply(which(ty == "T"), function(i) { z <- sp[[i]]; data.frame(key = key[i], pid = z[2],
      hyp = z[3], chunk = as.integer(z[4]), sim = as.integer(z[5]), rng0 = z[6], final_time = as.numeric(z[7]),
      arms = z[8], n = z[9], events = z[10], stop_eff = z[11], stop_fut = z[12], final_eff = z[13], final_fut = z[14],
      random_dropout = z[15], stringsAsFactors = FALSE) }))
    if (any(ty == "S")) SS[[f]] <- do.call(rbind, lapply(which(ty == "S"), function(i) { z <- sp[[i]]; data.frame(key = key[i],
      k = as.integer(z[4]), kind = z[5], time = as.numeric(z[6]), rng = z[7], n = as.integer(z[8]),
      events = as.integer(z[9]), nonadmin = as.integer(z[10]), stringsAsFactors = FALSE) }))
  }
  list(T = do.call(rbind, TT), S = do.call(rbind, SS))
}
