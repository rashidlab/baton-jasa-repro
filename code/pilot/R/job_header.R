# Pilot job header and environment guards (plan Section 2, breakage items 3-6 and 16).
#
# Every pilot R job calls pilot_job_header() first. It asserts the frozen library,
# the package versions, the K-snap toggle, the absence of BO_* variables, the worker
# setting and the port registry ownership, echoes every setting, and returns them.
# No fallbacks: a failed assertion stops the job.

PILOT_FROZEN_LIB <- Sys.getenv("PILOT_FROZEN_LIB", "/home/USER/R_libs_frozen/jasa_r1_v040")
PILOT_COMP_LIB <- Sys.getenv("PILOT_COMP_LIB", "/home/USER/R_libs_frozen/jasa_r1_pilot_comp")
PILOT_F0_DIR <- Sys.getenv("PILOT_F0_DIR", "/home/USER/Downloads/atbo-f0")
PILOT_F0_SHA <- "1863cecb928eca56d4e52fe202542630568a5f35"
PILOT_ROOT <- if (nzchar(Sys.getenv("PILOT_ROOT"))) Sys.getenv("PILOT_ROOT") else
  "/home/USER/Downloads/adaptive-trial-bo-paper/pilot"
PILOT_RESULTS <- normalizePath(Sys.getenv("PILOT_RESULTS", file.path(PILOT_ROOT, "results")), mustWork = FALSE)
PILOT_BATON_VERSION <- "0.4.0"
PILOT_ET_VERSION <- "0.0.0.9001"

if (!exists("%||%", mode = "function")) {
  `%||%` <- function(x, y) if (is.null(x)) y else x
}

# Registry ownership check for R_PARALLEL_PORT (breakage 16). The registry is
# written by pilot/bin/port_registry.sh under flock; each line is
# "<port> <owner_pid> <class> <job_name> <timestamp>".
pilot_check_port <- function(port = Sys.getenv("R_PARALLEL_PORT"),
                             owner = Sys.getenv("PILOT_JOB_PID"),
                             registry = Sys.getenv("PILOT_PORT_REGISTRY")) {
  if (!nzchar(port)) stop("R_PARALLEL_PORT is not set")
  if (!grepl("^[0-9]+$", port)) stop("R_PARALLEL_PORT is not a fixed port: ", port)
  if (!nzchar(owner)) stop("PILOT_JOB_PID is not set (job not launched by run_job.sh)")
  if (!nzchar(registry) || !file.exists(registry)) stop("port registry not found: ", registry)
  reg <- readLines(registry, warn = FALSE)
  reg <- reg[nzchar(reg)]
  f <- strsplit(reg, " +")
  ports <- vapply(f, `[`, "", 1)
  pids <- vapply(f, `[`, "", 2)
  hit <- which(ports == port)
  if (length(hit) == 0) stop("port ", port, " is not in the registry")
  if (length(hit) > 1) stop("port ", port, " is registered ", length(hit), " times (shared port)")
  if (pids[hit] != owner) {
    stop("port ", port, " is registered to pid ", pids[hit], ", not to this job (pid ", owner,
         "): shared port")
  }
  invisible(TRUE)
}

pilot_job_header <- function(check_port = TRUE, quiet = FALSE) {
  lp <- .libPaths()
  if (normalizePath(lp[1], mustWork = FALSE) != PILOT_FROZEN_LIB) {
    stop("first library path is ", lp[1], ", not the frozen library ", PILOT_FROZEN_LIB)
  }
  for (pk in c("BATON", "evolveTrial")) {
    loc <- find.package(pk, quiet = TRUE)
    if (length(loc) == 0) stop(pk, " not found")
    if (dirname(normalizePath(loc)) != PILOT_FROZEN_LIB) {
      stop(pk, " resolves to ", loc, ", not the frozen library")
    }
  }
  vb <- as.character(utils::packageVersion("BATON", lib.loc = PILOT_FROZEN_LIB))
  ve <- as.character(utils::packageVersion("evolveTrial", lib.loc = PILOT_FROZEN_LIB))
  if (vb != PILOT_BATON_VERSION) stop("BATON version ", vb, " != ", PILOT_BATON_VERSION)
  if (ve != PILOT_ET_VERSION) stop("evolveTrial version ", ve, " != ", PILOT_ET_VERSION)
  # If already loaded, the loaded namespace must be the frozen one.
  for (pk in c("BATON", "evolveTrial")) {
    if (pk %in% loadedNamespaces()) {
      p <- dirname(normalizePath(getNamespaceInfo(pk, "path")))
      if (p != PILOT_FROZEN_LIB) stop(pk, " namespace loaded from ", p)
    }
  }
  if (!identical(Sys.getenv("BATON_DISABLE_KSNAP"), "1")) {
    stop("BATON_DISABLE_KSNAP must be '1'; got '", Sys.getenv("BATON_DISABLE_KSNAP"), "'")
  }
  ev <- Sys.getenv()
  bo <- names(ev)[startsWith(names(ev), "BO_") | names(ev) %in% c("QUICK_MODE", "MC_CORES")]
  if (length(bo) > 0) stop("leaked environment variables present: ", paste(bo, collapse = ", "))
  cpus <- Sys.getenv("SLURM_CPUS_PER_TASK")
  if (!grepl("^[0-9]+$", cpus) || as.integer(cpus) < 1) {
    stop("SLURM_CPUS_PER_TASK must be a positive integer; got '", cpus, "'")
  }
  if (check_port) pilot_check_port()
  info <- list(
    libPaths = paste(lp, collapse = ":"),
    BATON = paste0(vb, " @ ", find.package("BATON")),
    evolveTrial = paste0(ve, " @ ", find.package("evolveTrial")),
    BATON_DISABLE_KSNAP = Sys.getenv("BATON_DISABLE_KSNAP"),
    SLURM_CPUS_PER_TASK = cpus,
    R_PARALLEL_PORT = Sys.getenv("R_PARALLEL_PORT"),
    PILOT_JOB_PID = Sys.getenv("PILOT_JOB_PID"),
    PILOT_JOB_NAME = Sys.getenv("PILOT_JOB_NAME"),
    PILOT_PRODUCTION = Sys.getenv("PILOT_PRODUCTION"),
    R_LIBS = Sys.getenv("R_LIBS"), R_LIBS_USER = Sys.getenv("R_LIBS_USER"),
    host = Sys.info()[["nodename"]], R = R.version.string,
    time = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"))
  if (!quiet) {
    cat("== PILOT R HEADER ==\n")
    for (k in names(info)) cat(sprintf("  %-20s %s\n", k, info[[k]]))
  }
  invisible(info)
}
