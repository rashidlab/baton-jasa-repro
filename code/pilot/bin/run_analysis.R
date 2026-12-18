# run_analysis.R -- run the prespecified analysis (pilot/R/analysis.R). No simulator call.
#   Rscript pilot/bin/run_analysis.R <results_dir> <state_dir> <out.md> <out_dir> <stage> [runs=regex] [label=..]
suppressPackageStartupMessages(library(utils))
args_file <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])
root <- normalizePath(file.path(dirname(args_file), ".."))
source(file.path(root, "R", "analysis.R"))
a <- commandArgs(TRUE)
if (length(a) < 5) stop("usage: run_analysis.R <results_dir> <state_dir> <out.md> <out_dir> <stage> [runs=regex] [label=..]")
kv <- function(key, default) { h <- grep(paste0("^", key, "="), a, value = TRUE); if (length(h)) sub("^[^=]*=", "", h[1]) else default }
rx <- kv("runs", "")
runs <- if (nzchar(rx)) an_runs(a[1], rx) else NULL
o <- analysis_run(a[1], a[2], a[3], a[4], a[5], runs = runs, label = kv("label", "production"),
                  repo_root = normalizePath(file.path(root, "..")))
cat(sprintf("ANALYSIS stage %s: %d run-policy rows, %d comparisons, %d classified items, %d gates; cost ordering written %s; report %s\n",
            a[5], nrow(o$run_policy), nrow(o$comparisons), nrow(o$classification), nrow(o$gates), o$ordering_written, a[3]))
