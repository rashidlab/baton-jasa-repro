# test_e2c_engine_guard.R -- desktop test that the E2c echo check can fail (run through a launcher that sets the job
# environment, test R only). Mode "ok": one P-B evaluation passes the echo. Mode "flip": a first evaluation passes, then the
# P6 option is switched off in the master before a second evaluation; the echo must end the process with status 3 and
# ENGINE-FAIL.txt. Mode "dropout": the M4 switch's recorded value is changed to "on" before a call (workers simulate with
# dropout); the echo must fail the same way.
#   Rscript test_e2c_engine_guard.R ok|flip|dropout
mode <- commandArgs(TRUE)[1]
root <- Sys.getenv("PILOT_ROOT")
source(file.path(root, "R", "job_header.R")); hdr <- pilot_job_header(check_port = FALSE, quiet = TRUE)
source(file.path(root, "R", "run_driver.R")); pilot_source_all()
source(file.path(root, "e2c", "R", "e2c_engine.R")); e2c_activate()
p <- pilot_problem("P-B", as.integer(Sys.getenv("SLURM_CPUS_PER_TASK")))
th <- as.list(stats::setNames((p$bounds$lower + p$bounds$upper) / 2, p$bounds$name))
for (k in p$integer_params) th[[k]] <- round(th[[k]])
r1 <- p$simulate(th, p$R_search, 6801L)
cat(sprintf("call 1: power %.4f type1 %.4f n_rep %d\n", r1$power, r1$type1, r1$n_rep))
if (mode == "flip") options(evolveTrial.looks_stop_at_final = FALSE)
if (mode == "dropout") E2C$ns$.vm4$switch <- "on"
if (mode != "ok") { r2 <- p$simulate(th, p$R_search, 6802L); cat("call 2 returned (the guard did NOT fire)\n"); quit(status = 0) }
cat("GUARD TEST ok mode done\n")
