# enumerate_designs.R -- E2 P6 recertification, plan Section 1 (e2-p6-recert-plan.md). READ-ONLY.
# Reads run_state.rds (selections, certs) and sim_ledger.csv (cert rows: wall/cost) of the 29 E2 runs
# (25 PB + 4 HOLDB); PB-sa-1003 from results_certrecovery (its original cert rows are NA). Never re-derives a
# selection. Writes designs.rds / designs.csv to <out_dir> (outside results/).
#   Rscript enumerate_designs.R <e2_ll root> <out_dir>
a <- commandArgs(TRUE); root <- a[1]; out <- a[2]
stopifnot(dir.exists(root), dir.exists(out))
runs <- c(sprintf("PB-%s-%d", rep(c("baton", "cbo", "ga", "pso", "sa"), each = 5), 1001:1005),
          sprintf("HOLDB-%s-8001", c("cbo", "ga", "pso", "sa")))
src <- setNames(file.path(root, "results", runs), runs)
src["PB-sa-1003"] <- file.path(root, "results_certrecovery", "PB-sa-1003")
stopifnot(length(runs) == 29L, all(file.exists(file.path(src, "run_state.rds"))))
PN <- c("total_n", "eff", "fut", "ev", "beat", "margin", "hr_margin", "prior_strength", "n_intervals")
rows <- list(); per_run <- list()
for (r in runs) {
  st <- readRDS(file.path(src[r], "run_state.rds"))
  led <- utils::read.csv(file.path(src[r], "sim_ledger.csv"), stringsAsFactors = FALSE,
                         colClasses = c(git_sha_F0 = "character", port = "character"))
  cert <- led[led$purpose == "cert", , drop = FALSE]
  sel <- Filter(function(s) !is.null(s$key), st$selections)
  keys <- unique(vapply(sel, function(s) s$key, ""))
  per_run[[r]] <- data.frame(run_id = r, n_selections = length(sel), n_distinct = length(keys))
  for (k in keys) {
    ss <- sel[vapply(sel, function(s) identical(s$key, k), TRUE)]
    th <- unlist(ss[[1]]$theta)
    if (!setequal(names(th), PN)) stop(r, ": theta names ", paste(names(th), collapse = ","))
    th <- th[PN]
    # guard (breakage 4): every selection with this key has the same theta; key string reproduces theta
    for (s in ss) if (!isTRUE(all.equal(unlist(s$theta)[PN], th, tolerance = 0))) stop(r, ": same key, different theta")
    kv <- as.numeric(trimws(strsplit(k, "|", fixed = TRUE)[[1]]))
    if (length(kv) != length(PN) || any(abs(kv - th) > 1e-9 * pmax(1, abs(th))))
      stop(r, ": key does not reproduce theta (", k, ")")
    for (ip in c("total_n", "ev", "n_intervals")) if (abs(th[ip] - round(th[ip])) > 0) stop(r, ": ", ip, " not integer")
    ce <- st$certs[[k]]
    if (is.null(ce)) stop(r, ": no cert for selected key")
    m <- vapply(seq_len(nrow(cert)), function(i)
      all(abs(as.numeric(cert[i, paste0("theta_", PN)]) - th) <= 1e-9 * pmax(1, abs(th))), TRUE)
    cr <- cert[m, , drop = FALSE]
    if (nrow(cr) != 5L || !setequal(cr$seed, 9001:9005) || any(cr$error_flag) || any(cr$R != 10000))
      stop(r, ": cert rows for selected design are not 5 clean R = 10,000 rows (", nrow(cr), ")")
    cs <- ce$constraints
    rows[[length(rows) + 1L]] <- data.frame(
      run_id = r, key = k, policies = paste(vapply(ss, function(s) s$policy, ""), collapse = ";"),
      as.list(th), frozen_status = ce$status, frozen_N = ce$replicates,
      frozen_power = cs$estimate[cs$metric == "power"], frozen_power_lb = cs$normal_bound[cs$metric == "power"],
      frozen_type1 = cs$estimate[cs$metric == "type1"], frozen_type1_ub = cs$normal_bound[cs$metric == "type1"],
      frozen_objective = ce$objective, frozen_objective_se = ce$objective_se,
      cert_wall_s_mean = mean(cr$wall_s), cert_wall_s_max = max(cr$wall_s), cert_cpus = unique(cr$cpus)[1],
      cert_alloc_core_s_mean = mean(cr$alloc_core_s), cert_hosts = paste(unique(cr$host), collapse = ";"),
      git_sha_F0 = unique(cr$git_sha_F0)[1], stringsAsFactors = FALSE, check.names = FALSE)
  }
}
d <- do.call(rbind, rows); pr <- do.call(rbind, per_run)
d$design_id <- sprintf("D%02d", match(d$key, unique(d$key)))
u <- d[!duplicated(d$key), , drop = FALSE]
cat(sprintf("runs %d; selections-design rows %d; distinct designs (global, exact key) %d; expected 32: %s\n",
            nrow(pr), nrow(d), nrow(u), if (nrow(u) == 32L) "MATCH" else "MISMATCH"))
print(pr[pr$n_distinct != 1, ], row.names = FALSE)
if (any(duplicated(d$key))) { cat("keys shared by several runs:\n"); print(d[d$key %in% d$key[duplicated(d$key)], c("run_id", "design_id")]) }
cat(sprintf("frozen F0 SHA(s): %s\n", paste(unique(d$git_sha_F0), collapse = ",")))
cat("frozen status counts:\n"); print(table(u$frozen_status))
cat(sprintf("frozen cert wall s per R=10,000 eval: mean %.0f, range %.0f-%.0f; cpus %s\n",
            mean(u$cert_wall_s_mean), min(u$cert_wall_s_mean), max(u$cert_wall_s_max), paste(unique(u$cert_cpus), collapse = ",")))
saveRDS(list(designs = u, all_rows = d, per_run = pr, created = Sys.time()), file.path(out, "designs.rds"))
utils::write.csv(u[, setdiff(names(u), "key")], file.path(out, "designs.csv"), row.names = FALSE)
