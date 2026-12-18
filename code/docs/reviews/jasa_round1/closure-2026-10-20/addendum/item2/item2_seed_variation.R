# R3.4 read-only analysis: across-seed variation of stored Scenario B (E2 P-B) designs.
# Base R + data.table. Reads only; writes CSVs next to this script. No simulation.
suppressMessages(library(data.table))
J <- path.expand("~/Downloads/atbo-cluster/docs/reviews/jasa_round1")
out <- path.expand("~/Downloads/atbo-cluster/docs/reviews/jasa_round1/closure-2026-10-20/addendum/item2")
rows <- fread(file.path(J, "e2-p6-recert-results/e2p6_R10k_rows_all.csv"))
summ <- fread(file.path(J, "e2-p6-recert-results/optB_p6_R10k_summary.csv"))
rp   <- fread(file.path(J, "e2-primary-analysis-2026-10-20/run_policy.csv"))
pn <- c("total_n","eff","fut","ev","beat","margin","hr_margin","prior_strength","n_intervals")
lo <- c(80,0.95,0.20,5,1,0,0,0.05,6); hi <- c(170,0.99,0.80,25,16,0.50,0.25,0.50,16)  # pilot/R/problems.R:27-30
names(lo) <- names(hi) <- pn
# design vectors (constant within design_id: checked)
th <- rows[, lapply(.SD, function(x) x[1]), by = design_id, .SDcols = paste0("theta_", pn)]
setnames(th, paste0("theta_", pn), pn)
chk <- rows[, .(n_distinct = uniqueN(paste(theta_total_n, theta_eff, theta_fut, theta_ev, theta_beat, theta_margin, theta_hr_margin, theta_prior_strength, theta_n_intervals))), by = design_id]
stopifnot(all(chk$n_distinct == 1L))
# P6 pooled: power/type1/objective from summary; EN pooled across 5 seeds (equal R) with across-seed SE
en <- rows[, .(EN_null = mean(EN_null), EN_null_se = sd(EN_null)/sqrt(.N),
               EN_alt = mean(EN_alt), EN_alt_se = sd(EN_alt)/sqrt(.N), n_seed_rows = .N), by = design_id]
fro <- rows[, .(frozen_objective_se = frozen_objective_se[1]), by = design_id]
d <- Reduce(function(a, b) merge(a, b, by = "design_id"), list(th, summ, en, fro))
d[, method := sub("^(HOLDB-|PB-)", "", sub("-[0-9]+$", "", run_ids))]
d[, seed := as.integer(sub(".*-([0-9]+)$", "\\1", run_ids))]
d[, frozen_power_se := (frozen_power - frozen_power_lb) / 1.645]
d[, frozen_type1_se := (frozen_type1_ub - frozen_type1) / 1.645]
d <- merge(d, rp[policy == "P0", .(run_id, hist_run_status = status, hist_cert_obj = certified_objective, hist_cert_obj_mcse = certified_objective_mcse)],
           by.x = "run_ids", by.y = "run_id", all.x = TRUE)
d[, scope := fifelse(grepl("^HOLDB", run_ids), "holdout_excluded", fifelse(method == "cbo", "cbo_internal_excluded", "reportable"))]
setorder(d, design_id)
long_cols <- c("design_id","run_ids","method","seed","scope")
wide <- d[, c(long_cols, pn,
  "frozen_status","frozen_power","frozen_power_se","frozen_power_lb","frozen_type1","frozen_type1_se","frozen_type1_ub","frozen_objective","frozen_objective_se",
  "p6_status","power","power_se","power_lb","type1","type1_se","type1_ub","objective","objective_se","EN_null","EN_null_se","EN_alt","EN_alt_se"), with = FALSE]
fwrite(wide, file.path(out, "item2_per_design_table.csv"))
# ---- spread summary
spread <- function(x, nm) { q <- quantile(x, c(.25,.75), names = FALSE, type = 7)
  data.table(parameter = nm, n = length(x), min = min(x), max = max(x), range = max(x)-min(x), IQR = q[2]-q[1],
             mean = mean(x), sd = sd(x), CV = if (abs(mean(x)) > 0) sd(x)/abs(mean(x)) else NA_real_,
             range_frac_of_bound = (max(x)-min(x))/(hi[nm]-lo[nm]), IQR_frac_of_bound = (q[2]-q[1])/(hi[nm]-lo[nm])) }
sp <- function(dd, set) rbindlist(lapply(pn, function(p) spread(dd[[p]], p)))[, set := set]
B <- d[method == "baton"]
R <- d[scope == "reportable"]
S <- rbind(sp(B, "BATON_5_seeds"), sp(R[method != "baton"], "comparators_GA_PSO_SA_18_designs"), sp(R, "all_reportable_23_designs"))
# parameter-loss association (P6 objective), BATON-only and all reportable: Spearman (descriptive, n small)
assoc <- function(dd, set) rbindlist(lapply(pn, function(p) data.table(set = set, parameter = p,
   spearman_vs_P6_objective = if (uniqueN(dd[[p]]) > 1) suppressWarnings(cor(dd[[p]], dd$objective, method = "spearman")) else NA_real_)))
A <- rbind(assoc(B, "BATON_5_seeds"), assoc(R, "all_reportable_23_designs"))
S <- merge(S, A, by = c("set","parameter"), all.x = TRUE)
# identification label: pre-declared rule, descriptive only
S[, id_label := fifelse(range_frac_of_bound <= 0.10, "tight (range <= 10% of search bound)",
               fifelse(range_frac_of_bound <= 0.35, "moderate", "weak (range > 35% of search bound)"))]
setorder(S, set, range_frac_of_bound)
fwrite(S, file.path(out, "item2_parameter_spread.csv"))
# ---- pairwise near-equal-loss analysis, BATON seeds and all reportable (P6 objective)
pw <- function(dd, set) { ids <- dd$design_id; res <- list()
  for (i in 1:(nrow(dd)-1)) for (j in (i+1):nrow(dd)) {
    a <- dd[i]; b <- dd[j]
    nd <- abs((unlist(a[, ..pn]) - unlist(b[, ..pn])) / (hi - lo)); nd <- nd[names(nd) != "margin"]  # margin is inert in between-arm designs (part2 line 21)
    res[[length(res)+1]] <- data.table(set = set, A = a$design_id, B = b$design_id, methodA = a$method, methodB = b$method,
      d_obj = a$objective - b$objective, se_d = sqrt(a$objective_se^2 + b$objective_se^2),
      maxnorm_param_dist = max(nd), param_most_different = names(nd)[which.max(nd)], total_n_diff = abs(a$total_n - b$total_n),
      l1_norm_dist = sum(nd)) }
  rbindlist(res) }
P <- rbind(pw(B, "BATON_5_seeds"), pw(R, "all_reportable_23_designs"))
P[, abs_d_obj := abs(d_obj)]
fwrite(P, file.path(out, "item2_pairwise_loss_vs_design_distance.csv"))
# ---- figure-ready long CSV
L <- melt(d[, (pn) := lapply(.SD, as.numeric), .SDcols = pn][scope == "reportable", c("design_id","run_ids","method","seed", pn, "p6_status","frozen_status","objective","type1","power"), with = FALSE],
          id.vars = c("design_id","run_ids","method","seed","p6_status","frozen_status","objective","type1","power"),
          variable.name = "parameter", value.name = "value")
L[, parameter := as.character(parameter)]
L[, norm_by_bound := (value - lo[parameter]) / (hi[parameter] - lo[parameter])]
rng <- L[, .(rmin = min(value), rmax = max(value)), by = parameter]
L <- merge(L, rng, by = "parameter"); L[, norm_by_observed := fifelse(rmax > rmin, (value - rmin)/(rmax - rmin), NA_real_)]; L[, c("rmin","rmax") := NULL]
L[, shape_key := method]
setorder(L, design_id, parameter)
fwrite(L, file.path(out, "item2_figure_long.csv"))
cat("designs total", nrow(d), " reportable", nrow(R), " BATON", nrow(B), "\n")
