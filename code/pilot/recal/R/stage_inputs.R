# stage_inputs.R -- Stage II inputs (SEAMLESS-FEASIBILITY-PLAN.md Section 4.1; rulings 2026-10-21j, 2026-10-21k).
# Local, run once; outputs are frozen by md5 in RECAL_FREEZE.md.
#   Rscript stage_inputs.R --f0-csv <F0>/scenarios/cohortB_hybrid_production.csv
#                          --screen <feas_stageI>/select_scr1/screen_scored.csv --out <pilot/recal/staged>
# (1) staged/cohortB_hybrid_recal.csv: the four bidirectional seamless rows of the F0 CSV, unchanged except a new
#     `seed` column (read at F0 R/scenario_parser.R:659): minimax 50001, H0 51001, balanced 52001, H1 53001
#     (order minimax, H0, balanced, H1 as in Stage I and Stage A).
# (2) staged/warm_start.csv: the documented warm start (coordinator decision 2+3, 2026-10-21): ALL Stage I screen
#     evaluations with status ok and engine echo weibull (300 of 300), each with its Stage I Weibull outcome at
#     R = 3,000 (seed 46000 + point_id): the 100 historical LHS initial points (H-LHS) re-evaluated on the corrected
#     engine, 100 new LHS points (N-LHS), the PERT points and the four frozen vectors (ANCHOR 297-300). It stands in
#     for the historical n_init 100 LHS. No historical exponential outcome is read.
a <- commandArgs(TRUE)
opt <- function(f) { i <- match(f, a); if (is.na(i)) stop("missing ", f); a[i + 1] }
F0CSV <- opt("--f0-csv"); SCR <- opt("--screen"); OUT <- opt("--out")
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)

SEEDS <- c(cohortB_hybrid_minimax_bidir = 50001L, cohortB_hybrid_H0_bidir = 51001L,
           cohortB_hybrid_balanced_bidir = 52001L, cohortB_hybrid_H1_bidir = 53001L)
df <- utils::read.csv(F0CSV, stringsAsFactors = FALSE, na.strings = c("", "NA"), comment.char = "#", check.names = FALSE)
if ("seed" %in% names(df)) stop("F0 CSV already has a seed column")
x <- df[match(names(SEEDS), df$scenario_id), , drop = FALSE]
if (anyNA(x$scenario_id)) stop("F0 CSV lacks one of the four bidirectional seamless rows")
if (!all(x$trial_type == "hybrid" & x$stopping_structure == "bidirectional")) stop("rows are not hybrid bidirectional")
x$seed <- unname(SEEDS[x$scenario_id])
utils::write.csv(x, file.path(OUT, "cohortB_hybrid_recal.csv"), row.names = FALSE, na = "NA")

PN <- c("eff_sa", "fut_sa", "ev_sa", "nmax_sa", "pp_go", "pp_nogo", "eff_ba", "fut_ba", "ev_ba", "n_add_ba",
        "hr_margin", "prior_strength", "n_intervals")
s <- utils::read.csv(SCR, stringsAsFactors = FALSE)
if (nrow(s) != 300L || anyDuplicated(s$point_id)) stop("Stage I screen readout is not the 300-point screen")
keep <- s$status == "ok" & s$engine_echo == "weibull"
if (any(!keep)) cat(sprintf("excluded %d Stage I rows (failed or not weibull): %s\n", sum(!keep), paste(s$point_id[!keep], collapse = ",")))
w <- s[keep, , drop = FALSE]
if (sum(w$set == "ANCHOR") != 4L || !setequal(w$point_id[w$set == "ANCHOR"], 297:300)) stop("anchors 297-300 missing")
if (!all(w$R == 3000L & w$seed == 46000L + w$point_id)) stop("a warm-start row is not an R = 3,000 Stage I screen row")
for (p in c("nmax_sa", "ev_sa", "ev_ba", "n_intervals")) w[[p]] <- round(w[[p]])
ws <- data.frame(point_id = w$point_id, set = w$set, stage1_seed = w$seed, R = w$R, w[, PN],
                 power = w$power, type1 = w$type1, type1_between = w$type1_between, P_conversion = w$P_conversion,
                 P_conversion_alt = w$P_conversion_alt, P_conversion_null = w$P_conversion_null,
                 EN_null = w$E0N, EN_alt = w$E1N, var_power = w$var_power, var_type1 = w$var_type1,
                 var_type1_between = w$var_type1_between, engine_echo = w$engine_echo,
                 screen_feasible = w$screen_feasible, stringsAsFactors = FALSE)
ws <- ws[order(ws$point_id), ]
if (anyNA(ws[, c(PN, "power", "type1", "type1_between", "P_conversion", "P_conversion_null", "EN_null", "EN_alt")]))
  stop("NA in warm-start rows")
utils::write.csv(ws, file.path(OUT, "warm_start.csv"), row.names = FALSE)
cat(sprintf("staged: 4 scenario rows (seeds %s); warm start %d rows (%s; %d screen-feasible)\n",
            paste(SEEDS, collapse = ","), nrow(ws), paste(names(table(ws$set)), table(ws$set), collapse = " "), sum(ws$screen_feasible)))
cat(sprintf("md5 %s  cohortB_hybrid_recal.csv\nmd5 %s  warm_start.csv\nmd5 %s  screen readout (input)\n",
            tools::md5sum(file.path(OUT, "cohortB_hybrid_recal.csv")), tools::md5sum(file.path(OUT, "warm_start.csv")),
            tools::md5sum(SCR)))
