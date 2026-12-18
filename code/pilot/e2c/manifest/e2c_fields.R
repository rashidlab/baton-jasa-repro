# e2c_fields.R -- field-by-field E2 vs E2c comparison of everything a P-B run is built from (E2c freeze Section 1).
#   collect: Rscript e2c_fields.R collect <out.rds>     (run through the desktop launcher, once without and once with
#            PILOT_E2C=1 and the E2c library; builds the P-B problem exactly as run_pilot_run.R does, with 16 workers)
#   compare: Rscript e2c_fields.R compare <e2.rds> <e2c.rds> <out.tsv>
# Fields: the problem object (bounds, integers, objective, weights and normalization in the F0 wrapper closure,
# constraints nominal and search, buffer, R values, certification seeds, F0 commit, BATON n_init), every method's
# driver configuration (cbo-5, pso-8, ga-4, sa-s3; BATON F0-CONF), the selection and certification constants, the
# fairness fingerprint components, and the simulator (evolveTrial build, formals, engine switches). Each field is
# recorded as a value (short) or a sha256 of its deparse (long).
a <- commandArgs(TRUE)
dg <- function(x) digest_text(paste(deparse(x, control = c("keepNA", "keepInteger", "digits17")), collapse = "\n"))
val <- function(x) { s <- paste(deparse(x, control = c("keepNA", "keepInteger", "digits17")), collapse = " ")
  if (nchar(s) > 160) paste0("sha256:", substr(dg(x), 1, 16)) else s }

if (a[1] == "collect") {
  root <- Sys.getenv("PILOT_ROOT")
  source(file.path(root, "R", "job_header.R")); hdr <- pilot_job_header(quiet = TRUE)
  source(file.path(root, "R", "run_driver.R")); pilot_source_all()
  e2c <- identical(Sys.getenv("PILOT_E2C"), "1")
  if (e2c) { source(file.path(root, "e2c", "R", "e2c_engine.R")); e2c_activate() }
  p <- pilot_problem("P-B", 16L)
  we <- environment(p$wrapper)
  F <- list()
  add <- function(group, k, v) F[[length(F) + 1L]] <<- data.frame(group = group, field = k, value = val(v), stringsAsFactors = FALSE)
  for (k in c("id", "scenario_id", "param_names", "bounds", "integer_params", "objective_name", "minimize",
              "constraints_nominal", "constraints_search", "R_search", "R_rescreen", "R_cert", "workers", "f0_sha",
              "f0_csv", "trial_type", "baton_n_init", "fidelity_levels", "mode"))
    add("problem", k, p[[k]])
  add("problem", "stored_run (sha256)", unname(tools::md5sum(p$stored_run)))
  add("certification", "cert_seeds", p$cert_seeds)
  cl <- sort(ls(we, all.names = TRUE))
  for (k in cl) { v <- get(k, envir = we); if (!is.function(v)) add("F0 wrapper closure", k, v) }
  add("F0 wrapper", "wrapper body (sha256)", deparse(body(p$wrapper)))
  add("F0 wrapper", "convert body (sha256)", deparse(body(p$convert)))
  add("F0 wrapper", "simulate body (sha256)", deparse(body(p$simulate)))
  for (m in list(c("cbo", "cbo-5"), c("pso", "pso-8"), c("ga", "ga-4"), c("sa", "sa-s3"))) {
    mc <- driver_method_config(m[1], p, m[2])
    add("method config", paste(m[2], "config"), mc$config); add("method config", paste(m[2], "grid_n_init"), mc$grid_n_init)
  }
  add("method config", "cbo_n_init_for(P-B)", cbo_n_init_for(p))
  add("method config", "BATON F0-CONF env", BATON_F0_CONF_ENV)
  add("method config", "run_baton_psa defaults (sha256)", deparse(get(if (e2c && exists(".e2c_run_baton_psa")) ".e2c_run_baton_psa" else "run_baton_psa")))
  for (f in c("tuning_grids.yml", "tuning_grids_ext.yml")) add("method config", f, unname(tools::md5sum(file.path(root, "config", f))))
  for (fn in c("driver_select", "driver_checkpoints", "rescreen_designs", "select_policy", "build_charges", "check_charges",
               "driver_search", "certify_mc", "certify_design", "certify_all_selected", "evaluate", "make_eval_fn",
               "run_cbo", "run_pso", "run_ga", "run_sa", "run_baton_psa", "baton_decorate", "sim_seed"))
    if (exists(fn)) add("harness function (sha256)", fn, deparse(get(fn)))
  add("certification", "CERT_Z", CERT_Z)
  add("certification", "pool_and_classify (sha256)", deparse(pool_and_classify))
  fp <- fairness_fingerprint(p)
  for (k in names(fp)) add("fairness fingerprint", k, fp[[k]])
  ns <- asNamespace("evolveTrial"); d <- utils::packageDescription("evolveTrial")
  add("simulator", "evolveTrial Version", d$Version)
  add("simulator", "evolveTrial build field (P6RecertEvolveTrialSHA)", d$P6RecertEvolveTrialSHA %||% "none (422eb40)")
  add("simulator", "evolveTrial M4 patch (VerifyM4PatchMD5)", d$VerifyM4PatchMD5 %||% "none")
  add("simulator", "run_simulation_pure formals", names(formals(ns$run_simulation_pure)))
  add("simulator", "run_scenarios formals (as F0 sees them)", names(formals(evolveTrial::run_scenarios)))
  add("simulator", "engine switches in process", if (e2c) "M4 off (random_dropout FALSE) + P6 (F 0 -> 6, looks_stop_at_final TRUE), echo per call" else "none")
  add("simulator", "option evolveTrial.looks_stop_at_final", getOption("evolveTrial.looks_stop_at_final", NA))
  add("simulator", "BATON Version", as.character(utils::packageVersion("BATON")))
  saveRDS(do.call(rbind, F), a[2]); cat("collected", length(F), "fields ->", a[2], "\n")
} else if (a[1] == "compare") {
  x <- readRDS(a[2]); y <- readRDS(a[3])
  m <- merge(x, y, by = c("group", "field"), all = TRUE, suffixes = c("_E2", "_E2c"), sort = FALSE)
  m$same <- !is.na(m$value_E2) & !is.na(m$value_E2c) & m$value_E2 == m$value_E2c
  utils::write.table(m, a[4], sep = "\t", row.names = FALSE, quote = FALSE)
  cat(sprintf("%d fields, %d identical, %d differ:\n", nrow(m), sum(m$same), sum(!m$same)))
  print(m[!m$same, c("group", "field")], row.names = FALSE)
}
