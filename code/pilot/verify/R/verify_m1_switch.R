# verify_m1_switch.R -- harness injection of the M1 seamless Weibull switch (plan Section 3.2 item 7, D10) and the
# Stage A per-trial instrument. In-process namespace wrappers only; mclapply FORK workers inherit them.
#
# Switch: evolveTrial::compute_hybrid_oc_rcpp is wrapped (sim_fun_hybrid calls it as evolveTrial::, WW:1403):
#   weibull      scenario_params$event_model <- "weibull" (the F0 wrapper already passes weibull_shape = 1.3, WW:1220)
#   exponential  scenario_params$event_model <- "exponential" (explicit; must equal 422eb40 bit for bit)
#   default      nothing set; incoming scenario_params must not carry event_model
# The worker split recurses through the namespace binding (HSR:58-70), so each worker call is wrapped and logged
# too. The wrapper never raises an "unused argument" error (sim_fun_hybrid would silently retry, WW:1413).
# The returned list is checked: weibull/exponential must echo event_model, default must not carry it.
# Instrument (Stage A): R-level compute_hybrid_oc_cpp is wrapped: it saves the RNG state, calls the original
# (whose output is returned unchanged), restores the state and replays run_hybrid_simulations_cpp for the
# alternative then the null scenario (the order and generator calls of compute_hybrid_oc_cpp, HTS:1386-1390), and
# requires (a) the RNG state after the replay to equal the state after the original call and (b) the replayed trials
# to reproduce the original power, type I and E[N] exactly. The null-between per-trial frame is captured from the
# R-level run_hybrid_simulations_cpp call (no extra draws). Records go to <dir>/trials_<pid>_<n>.rds.

`%||%` <- function(x, y) if (is.null(x)) y else x
.vm1 <- new.env(parent = emptyenv())

verify_m1_install <- function(mode, log_file, ns = asNamespace("evolveTrial")) {
  if (!mode %in% c("weibull", "exponential", "default")) stop("M1 switch must be weibull, exponential or default")
  if (isTRUE(.vm1$installed)) stop("verify_m1_install called twice")
  if (file.exists(log_file)) stop("switch log exists: ", log_file)
  if (mode != "default" && !exists("hybrid_dgp_times_test_cpp", envir = ns, inherits = FALSE))
    stop("installed evolveTrial is not the verify/hybrid-weibull build (fail closed)")
  .vm1$mode <- mode; .vm1$log <- log_file; .vm1$orig <- get("compute_hybrid_oc_rcpp", envir = ns)
  utils::assignInNamespace("compute_hybrid_oc_rcpp", function(hybrid_theta, base_args, scenario_params, ...) {
    em_in <- scenario_params$event_model
    if (!is.null(em_in) && !identical(em_in, .vm1$mode)) stop("M1 switch: incoming event_model ", em_in, " != ", .vm1$mode)
    if (.vm1$mode != "default") scenario_params$event_model <- .vm1$mode
    out <- .vm1$orig(hybrid_theta, base_args, scenario_params, ...)
    echo <- out$event_model %||% "absent"
    cat(sprintf("%d\t%s\t%s\t%s\t%s\n", Sys.getpid(), .vm1$mode, format(em_in %||% "absent"), echo,
                if (is.null(out$weibull)) "NA" else paste(sprintf("%.15g", out$weibull$scales), collapse = ",")),
        file = .vm1$log, append = TRUE)
    want <- if (.vm1$mode == "default") "absent" else .vm1$mode
    if (!identical(echo, want)) stop("M1 switch: engine echoed event_model ", echo, ", expected ", want)
    out
  }, ns = "evolveTrial")
  .vm1$installed <- TRUE
  invisible(TRUE)
}

verify_m1_read_log <- function(log_file) {
  if (!file.exists(log_file)) return(NULL)
  x <- utils::read.delim(log_file, header = FALSE, colClasses = "character")
  data.frame(pid = x$V1, mode = x$V2, received = x$V3, echo = x$V4, scales = x$V5, stringsAsFactors = FALSE)
}

verify_m1_instrument_install <- function(dir, ns = asNamespace("evolveTrial")) {
  if (isTRUE(.vm1$instrumented)) stop("instrument installed twice")
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  .vm1$dir <- dir; .vm1$k <- 0L
  oc0 <- get("compute_hybrid_oc_cpp", envir = ns); rs0 <- get("run_hybrid_simulations_cpp", envir = ns)
  .vm1$oc0 <- oc0; .vm1$rs0 <- rs0
  save_rec <- function(rec) { .vm1$k <- .vm1$k + 1L
    saveRDS(rec, file.path(.vm1$dir, sprintf("trials_%d_%d.rds", Sys.getpid(), .vm1$k))) }
  utils::assignInNamespace("compute_hybrid_oc_cpp", function(n_sim, theta_list, base_args_list, scenario_params_list, null_scenario_list) {
    s0 <- get(".Random.seed", envir = globalenv())
    out <- .vm1$oc0(n_sim, theta_list, base_args_list, scenario_params_list, null_scenario_list)
    s1 <- get(".Random.seed", envir = globalenv())
    assign(".Random.seed", s0, envir = globalenv())
    alt <- .vm1$rs0(n_sim, theta_list, base_args_list, scenario_params_list)
    nul <- .vm1$rs0(n_sim, theta_list, base_args_list, null_scenario_list)
    if (!identical(get(".Random.seed", envir = globalenv()), s1)) stop("M1 instrument: replay RNG state differs (fail closed)")
    ok <- identical(mean(alt$is_success), out$power) && identical(mean(nul$is_success), out$type1) &&
      isTRUE(all.equal(mean(alt$total_n), out$EN_alt, tolerance = 1e-12)) && isTRUE(all.equal(mean(nul$total_n), out$EN_null, tolerance = 1e-12))
    if (!ok) stop("M1 instrument: replayed trials do not reproduce the engine aggregates (fail closed)")
    save_rec(list(kind = "oc", pid = Sys.getpid(), n_sim = n_sim, start = sprintf("%d:%.17g", s0[2], sum(as.double(s0) * seq_along(s0))), alt = alt, null = nul,
                  event_model = scenario_params_list$event_model %||% "absent"))
    out
  }, ns = "evolveTrial")
  utils::assignInNamespace("run_hybrid_simulations_cpp", function(n_sim, theta_list, base_args_list, scenario_params_list) {
    out <- .vm1$rs0(n_sim, theta_list, base_args_list, scenario_params_list)
    save_rec(list(kind = "null_between", pid = Sys.getpid(), n_sim = n_sim, null_between = out,
                  event_model = scenario_params_list$event_model %||% "absent"))
    out
  }, ns = "evolveTrial")
  .vm1$instrumented <- TRUE
  invisible(TRUE)
}

# Records: per worker process one "oc" record (alternative and null trials; `start` = digest of the RNG state at
# the call, i.e. right after set.seed(worker seed), identical across conditions for the same worker) followed by one
# "null_between" record (same pid, next index). The readout pairs workers across conditions by `start`.
verify_m1_read_trials <- function(dir) {
  fs <- list.files(dir, "^trials_[0-9]+_[0-9]+\\.rds$", full.names = TRUE)
  r <- lapply(fs, readRDS)
  k <- as.integer(sub("^trials_[0-9]+_([0-9]+)\\.rds$", "\\1", basename(fs)))
  r[order(vapply(r, function(z) as.integer(z$pid), 1L), k)]
}
