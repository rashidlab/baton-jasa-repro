#!/usr/bin/env Rscript
# Workflow cost statement (plan D.1). Committed inputs only; no simulation, no cluster access.
# Writes results/retune_t1/workflow_cost.csv. Basis tags: measured / derived / projection.
suppressMessages(library(data.table)); d <- "results/retune_t1/"
s  <- fread(paste0(d, "t1_search_summary.csv")); cs <- fread(paste0(d, "t1_cert_seeds.csv"))
ck <- fread(paste0(d, "acceptance_check_rows.csv")); xk <- fread(paste0(d, "acceptance_check_rows_xphil_probes.csv"))
xp <- fread("results/retune_xphil/xphil_probe_summary.csv"); sa <- fread(paste0(d, "sacct_pull_2026-10-27.tsv"), sep = "|")
ledger_total <- 1213.299   # T1-READOUT.md section 4, allocation on the Tier 1 ledger
# search core-h = wall x 16 workers (all 24 searches ran with 16 workers, asserted)
stopifnot(all(s$workers == 16), nrow(ck) == 120, nrow(xk) == 35)
ck[, task := as.character(task)]; kw <- ck[, .(kw = sum(wall_s) / 3600, kc = sum(alloc_core_s) / 3600), by = task]
s <- merge(s, kw, by = "task"); s[, `:=`(sw = wall_min / 60, sc = wall_min / 60 * 16, tw = wall_min / 60 + kw)]
grp <- list(`Scenario A, three designs jointly` = list(sprintf("T%02d", 1:7), c("R01", "R02", "R03")),
            `B H0-Optimal R23` = list(sprintf("T%02d", 8:12), "R23"), `B Admissible R24` = list(sprintf("T%02d", 13:17), "R24"),
            `B Minimax R25` = list(sprintf("T%02d", 18:22), "R25"), `R28 (single search)` = list("T24", "R28"))
plan <- c(99.9, 360.9, 274.4, 366.7, 64.7); plan_ser <- c(6.2, 22.4, 17.1, 22.9, 4.0); plan_cp <- c(2.2, 6.4, 3.8, 9.5, 3.8)
rows <- list(); i <- 0
for (g in names(grp)) {
  i <- i + 1; ss <- s[task %in% grp[[g]][[1]]]; cz <- cs[design %in% grp[[g]][[2]]]
  core <- sum(ss$sc) + sum(ss$kc) + sum(cz$alloc_core_s) / 3600
  ser  <- sum(ss$sw) + sum(ss$kw) + sum(cz$wall_s) / 3600
  # critical path: restarts run concurrently; path = longest (search + its check), then the longest certification seed.
  # Scenario A: warm-start probes wait for base searches, so longest base chain + longest probe chain.
  cp <- if (i == 1) max(ss[role == "base", tw]) + max(ss[role == "probe", tw]) else max(ss$tw)
  cp <- cp + max(cz$wall_s) / 3600
  stopifnot(round(core, 1) == plan[i], round(ser, 1) == plan_ser[i], round(cp, 1) == plan_cp[i])
  rows[[i]] <- data.table(item = g, core_h = core, serial_wall_h = ser, critical_path_h_16cores = cp, basis = "measured (core-h, serial); derived (critical path)",
    note = sprintf("%d searches, %d check seeds, %d cert seeds", nrow(ss), nrow(ck[task %in% ss$task]), nrow(cz)))
}
comp <- sum(sapply(rows, `[[`, "core_h"))
# R27 (secondary scenario) is on the ledger but not in the D.1 table; include it so the component sum reconciles
r27 <- s[design == "R27"]; c27 <- cs[design == "R27", sum(alloc_core_s) / 3600]
rows[[6]] <- data.table(item = "R27 (single search, on ledger, not in D.1 table)", core_h = r27$sc + r27$kc + c27, serial_wall_h = r27$tw + sum(cs[design == "R27", wall_s]) / 3600,
  critical_path_h_16cores = NA_real_, basis = "measured", note = "1 search, 5 check seeds, 10 cert seeds")
comp <- comp + rows[[6]]$core_h
rows[[7]] <- data.table(item = "Component sum, all 8 designs", core_h = comp, serial_wall_h = NA_real_, critical_path_h_16cores = NA_real_, basis = "derived", note = "plan reports 1,203.2 over D.1 rows (see report)")
rows[[8]] <- data.table(item = "sacct total, Tier 1 ledger jobs", core_h = sum(sa$CPUTimeRAW) / 3600, serial_wall_h = NA_real_, critical_path_h_16cores = NA_real_, basis = "measured (sacct CPUTimeRAW)", note = sprintf("%d jobs, includes 2 smoke jobs and scheduler allocation overhead", nrow(sa)))
rows[[9]] <- data.table(item = "T1-READOUT ledger total", core_h = ledger_total, serial_wall_h = NA_real_, critical_path_h_16cores = NA_real_, basis = "measured", note = "T1-READOUT.md section 4")
# reverted cross-philosophy warm-start probes, reported separately (ruling 26d)
rows[[10]] <- data.table(item = "Reverted xphil probes X03-X09, search (7)", core_h = sum(xp$wall_min_ts) / 60 * 16, serial_wall_h = sum(xp$wall_min_ts) / 60, critical_path_h_16cores = max(xp$wall_min_ts) / 60, basis = "measured (wall x 16 workers)", note = "reported separately, not part of recommended workflow")
rows[[11]] <- data.table(item = "Reverted xphil probes X03-X09, checks (35 seeds)", core_h = sum(xk$alloc_core_s) / 3600, serial_wall_h = sum(xk$wall_s) / 3600, critical_path_h_16cores = NA_real_, basis = "measured", note = "reported separately")
rows[[12]] <- data.table(item = "Certification, all designs (Tier 1 seeds)", core_h = sum(cs$alloc_core_s) / 3600, serial_wall_h = sum(cs$wall_s) / 3600, critical_path_h_16cores = NA_real_, basis = "measured", note = sprintf("%d seeds, wall x allocated CPUs", nrow(cs)))
# queue and calendar from sacct (observations, not projections)
sa[, `:=`(sub = as.POSIXct(Submit, format = "%Y-%m-%dT%H:%M:%S", tz = "America/New_York"), st = as.POSIXct(Start, format = "%Y-%m-%dT%H:%M:%S", tz = "America/New_York"), en = as.POSIXct(End, format = "%Y-%m-%dT%H:%M:%S", tz = "America/New_York"))]
sa[, wait_h := as.numeric(difftime(st, sub, units = "hours"))]
rows[[13]] <- data.table(item = "Queue wait, Submit to Start, all jobs: median / max h", core_h = NA_real_, serial_wall_h = median(sa$wait_h), critical_path_h_16cores = max(sa$wait_h), basis = "measured (sacct)", note = "columns hold median then max wait in hours; partition mix in sacct pull")
rows[[14]] <- data.table(item = "Calendar span, first Submit to last End (h)", core_h = NA_real_, serial_wall_h = as.numeric(difftime(max(sa$en), min(sa$sub), units = "hours")), critical_path_h_16cores = NA_real_, basis = "measured (sacct)", note = "includes idle gaps between staged submissions and operator decisions; shared cluster, not cloud")
res <- rbindlist(rows); fwrite(res, paste0(d, "workflow_cost.csv")); print(res[, .(item, core_h = round(core_h, 1), serial_wall_h = round(serial_wall_h, 2), critical_path_h_16cores = round(critical_path_h_16cores, 2))])
