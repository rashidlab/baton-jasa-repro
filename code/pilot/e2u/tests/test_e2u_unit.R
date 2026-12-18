# test_e2u_unit.R -- desktop unit tests of E2u (plan rev2-now/E2U-PLAN-2026-10-24.md breakage items 1-4, 6-8), no simulator.
#   Rscript test_e2u_unit.R <pilot root (working tree)> <pilot root at HEAD (git archive)> <E2c results root, ~/pilot_r1/e2c>
# Item 1 runs the frozen PSO/GA/SA configurations on an analytic toy with the HEAD optimizer files and with the working
# tree's files (PILOT_E2U unset; e2u_mode.R also sourced but not activated) and requires identical histories. Items 2-4, 7,
# 8 activate E2u in this process over a desktop stand-in for e2c_activate() (E2C$active set by hand; the Tier 1 engine is
# a the shared university cluster object and is checked by the smoke, item 5).
a <- commandArgs(TRUE)
root <- normalizePath(a[1]); head_root <- normalizePath(a[2]); e2c_res <- normalizePath(a[3])
lib_comp <- "/home/USER/R_libs_frozen/jasa_r1_pilot_comp"
if (dir.exists(lib_comp)) .libPaths(c(lib_comp, .libPaths()))
`%||%` <- function(x, y) if (is.null(x)) y else x
nfail <- 0L; npass <- 0L
chk <- function(cond, what) { ok <- isTRUE(cond); cat(if (ok) "PASS" else "FAIL", what, "\n")
  if (ok) npass <<- npass + 1L else nfail <<- nfail + 1L }
Sys.unsetenv(c("PILOT_E2U", "PILOT_PRODUCTION"))

# ---- analytic toy (as tests/helper_opt_toy.R: raw optimum x = (0, 0) is infeasible; Deb optimum on the power boundary) --
toy_problem <- function() list(id = "TOY-2D", param_names = c("x1", "x2"),
  bounds = data.frame(name = c("x1", "x2"), lower = c(0, 0), upper = c(20, 0.45)), integer_params = "x1",
  objective_name = "toy_objective", minimize = TRUE,
  constraints_nominal = data.frame(metric = c("power", "type1"), dir = c(">=", "<="), bound = c(0.8, 0.1)),
  constraints_search = data.frame(metric = c("power", "type1"), dir = c(">=", "<="), bound = c(0.8, 0.1)),
  R_search = 3000, objective_upper = 30)
toy_eval <- function(noise_seed = 777L) {
  cnt <- new.env(); cnt$rows <- 0L
  function(theta_df) {
    g <- 0.15 * theta_df$x1 + 2 * theta_df$x2; n <- nrow(theta_df)
    set.seed(noise_seed + cnt$rows)                     # clobbers the caller's stream, as the simulator does
    out <- data.frame(objective = theta_df$x1 + 10 * theta_df$x2 + stats::rnorm(n, 0, 0.02),
                      power = 1 - exp(-g) + stats::rnorm(n, 0, 0.005),
                      type1 = 0.3 * exp(-(0.1 * theta_df$x1 + 2 * theta_df$x2)) + stats::rnorm(n, 0, 0.002))
    cnt$rows <- cnt$rows + n
    out
  }
}
g1 <- yaml::read_yaml(file.path(root, "config", "tuning_grids.yml"))
gx <- yaml::read_yaml(file.path(root, "config", "tuning_grids_ext.yml"))
cfg_of <- function(ent, id) ent[[match(id, vapply(ent, `[[`, "", "id"))]]$config
CFG <- list(pso = cfg_of(g1$pso, "pso-8"), ga = cfg_of(g1$ga, "ga-4"), sa = cfg_of(gx$sa_sann, "sa-s3"))
N_TOY <- 60L

load_opt <- function(r, with_e2u = FALSE) {
  e <- new.env(parent = globalenv())
  for (f in c("opt_common.R", "opt_pso.R", "opt_ga.R", "opt_sa.R", "select.R")) sys.source(file.path(r, "R", f), envir = e)
  if (with_e2u) sys.source(file.path(root, "e2u", "R", "e2u_mode.R"), envir = e)
  e
}
run_all <- function(e, seed = 6101L) lapply(c(pso = "pso", ga = "ga", sa = "sa"), function(m)
  get(paste0("run_", m), envir = e)(toy_problem(), N_TOY, seed, toy_eval(), CFG[[m]]))

# ---- item 1: E2c path unchanged ---------------------------------------------------------------------------------------
eH <- load_opt(head_root); eW <- load_opt(root); eW2 <- load_opt(root, with_e2u = TRUE)
rH <- run_all(eH); rW <- run_all(eW); rW2 <- run_all(eW2)
for (m in names(rH)) {
  chk(identical(rH[[m]]$history, rW[[m]]$history) && identical(rH[[m]]$stop_reason, rW[[m]]$stop_reason),
      sprintf("item 1: %s toy search, HEAD vs working tree (PILOT_E2U unset): identical history (%d rows)", m, nrow(rH[[m]]$history)))
  chk(identical(rH[[m]]$history, rW2[[m]]$history),
      sprintf("item 1: %s toy search, HEAD vs working tree with e2u_mode.R sourced but not activated: identical history", m))
  chk(!"point_feasible" %in% names(rW[[m]]$history), sprintf("item 1: %s history without E2u has no point_feasible column", m))
}
for (m in names(rH)) {
  db <- rH[[m]]$history[eH$deb_best_index(rH[[m]]$history, toy_problem()), ]
  chk(isTRUE(db$search_feasible), sprintf("item 2 (contrast): %s under Deb (E2c path): Deb-best design is feasible (objective %.3f)", m, db$objective))
}

# ---- PILOT_E2U=1 without PILOT_E2C=1 is refused ------------------------------------------------------------------------
eR <- new.env(); sys.source(file.path(root, "e2u", "R", "e2u_mode.R"), envir = eR)
Sys.setenv(PILOT_E2U = "1"); Sys.unsetenv("PILOT_E2C")
chk(grepl("requires PILOT_E2C=1", tryCatch(eR$e2u_activate(run_id = "x"), error = conditionMessage)), "PILOT_E2U=1 without PILOT_E2C=1 -> refused")
Sys.unsetenv("PILOT_E2U")

# ---- activate E2u over a desktop stand-in for e2c_activate() ----------------------------------------------------------
Sys.setenv(PILOT_ROOT = root, PILOT_E2C = "1", PILOT_E2U = "1",
           PILOT_E2C_FREEZE = file.path(root, "e2c", "E2C_FREEZE.md"), PILOT_E2U_FREEZE = file.path(root, "e2u", "E2U_FREEZE.md"))
source(file.path(root, "R", "job_header.R")); source(file.path(root, "R", "run_driver.R")); pilot_source_all()
source(file.path(root, "e2c", "R", "e2c_engine.R"))
invisible(e2c_freeze()); E2C$active <- TRUE                    # desktop stand-in: engine not installed (the shared university cluster object)
pool_e2c <- e2c_pool_and_classify
source(file.path(root, "e2u", "R", "e2u_mode.R"))
chk(!exists("e2u_policy_filter") && !exists("e2u_state_meta"), "sourcing e2u_mode.R alone defines no driver hook")
e2u_activate(run_id = "TEST-e2u-unit")
chk(exists("e2u_policy_filter", mode = "function") && identical(pool_and_classify, e2u_pool_and_classify) &&
      identical(select_p0, e2u_select_p0) && identical(rescreen_designs, e2u_no_rescreen) && identical(rank_candidates, e2u_rank_candidates) &&
      !exists("e2u_select_p1"),
    "e2u_activate: selection, ranking and certification replaced; policy hook defined")
chk(inherits(tryCatch(e2u_activate(run_id = "x"), error = function(e) e), "error"), "e2u_activate twice -> error")

# ---- item 2 / 4: raw objective; selected raw best is point-infeasible; point_feasible recorded -------------------------
rU <- lapply(c(pso = "pso", ga = "ga", sa = "sa"), function(m)
  get(paste0("run_", m))(toy_problem(), N_TOY, 6101L, toy_eval(), CFG[[m]]))
for (m in names(rU)) {
  h <- rU[[m]]$history
  s <- select_p0(h)
  r <- h[h$eval_index == s$selected_eval_index, ]
  chk(identical(s$selected_eval_index, h$eval_index[order(h$objective, h$eval_index)][1]),
      sprintf("item 2: %s P0u = argmin raw objective over the history", m))
  chk(sum(!r$point_feasible) == 1L, sprintf("item 2: %s selected raw-best design point-infeasible: %d of 1 (objective %.3f, power %.3f; Deb best %.3f)",
                                            m, sum(!r$point_feasible), r$objective, r$power,
                                            rH[[m]]$history$objective[eH$deb_best_index(rH[[m]]$history, toy_problem())]))
  chk(r$objective < 9.0, sprintf("item 2: %s raw search goes below the constrained optimum 9.297 (best raw %.3f)", m, r$objective))
  v <- violation(h, toy_problem())
  chk("point_feasible" %in% names(h) && identical(h$point_feasible, is.finite(v) & v == 0) && identical(h$point_feasible, h$search_feasible),
      sprintf("item 4: %s history keeps point_feasible = violation() == 0 (%d of %d feasible)", m, sum(h$point_feasible), nrow(h)))
  chk(!identical(rU[[m]]$history$objective, rW[[m]]$history$objective),
      sprintf("item 2: %s trajectory differs from the Deb run with the same seed and evaluator", m))
}
tr <- make_budget_tracker(toy_problem(), toy_eval(), 5L)
chk(isTRUE(tr$e2u_raw) && identical(tr$penalized(list(objective = 3.5, feasible = FALSE, violation = 2)), 3.5) &&
      identical(tr$penalized(list(objective = NA_real_, feasible = FALSE, violation = Inf)), 1e6) &&
      identical(tr$penalized(list(objective = Inf, feasible = TRUE, violation = 0)), 1e6),
    "item 2: tr$penalized = raw objective; non-finite -> 1e6; feasibility ignored")
chk(isTRUE(tr$check_anchor(1e9)), "item 2: anchor assertion off (objective above the anchor accepted)")

# ---- item 3: selection never filters by feasibility -------------------------------------------------------------------
set.seed(6111)
H <- data.frame(eval_index = 1:30, x1 = 1:30, objective = c(5, 7, 1, 9, NA, 2, 3, seq(10, 32, length.out = 23)),
                power = 0.5, type1 = 0.05, search_feasible = FALSE)
H$power[H$eval_index %in% c(4, 8, 9)] <- 0.9; H$search_feasible[H$eval_index %in% c(4, 8, 9)] <- TRUE
H$power[5] <- NA
s0 <- select_p0(H)
chk(identical(s0$selected_eval_index, 3L) && identical(s0$selected_point_feasible, FALSE) && identical(s0$errored_search, 5L),
    "item 3: P0u returns the raw-best row (infeasible, eval 3); errored row 5 excluded")
chk(identical(e2u_policy_filter(c("P0", "P1-k3", "P1-k10")), "P0"), "item 3: driver policy filter keeps P0 only (P0u only, ruling 2026-10-24)")
chk(identical(e2u_rescreen_k(10L), 0L), "item 3: driver re-screen depth under E2u = 0 (no re-screen)")
chk(grepl("no re-screen", tryCatch(rescreen_designs(list(), toy_problem(), "k", H[1, ]), error = conditionMessage)),
    "item 3: rescreen_designs refuses to run under E2u")
chk(inherits(tryCatch(e2u_policy_filter(c("P0", "P1-k3", "P1-k10", "P-BATON")), error = function(e) e), "error"), "item 3: P-BATON refused")

# ---- item 8: certification family -------------------------------------------------------------------------------------
fu <- e2u_freeze()
chk(fu$m == 30L && abs(fu$alpha - 0.05 / 30) < 1e-15 && identical(fu$cert_seeds, 940001:940010) && fu$cert_R == 10000L,
    sprintf("item 8: E2U_FAMILY_M %d, E2U_ALPHA %.9f (= 0.05/30), seeds 940001-940010, R 10,000", fu$m, fu$alpha))
cn <- data.frame(metric = c("power", "type1"), dir = c(">=", "<="), bound = c(0.8, 0.1), stringsAsFactors = FALSE)
mk <- function(xp, xt) data.frame(power = xp / 1e4, type1 = xt / 1e4, objective = 60, objective_se = 0.1, n_rep = 1e4)[rep(1, 10), ]
r <- pool_and_classify(mk(8100, 900), cn)
chk(abs(r$constraints$cp_bound[1] - qbeta(0.05 / 30, 81000, 1e5 - 81000 + 1)) < 1e-12 &&
      abs(r$constraints$cp_bound[2] - qbeta(1 - 0.05 / 30, 9001, 1e5 - 9000)) < 1e-12 && grepl("^E2u", r$rule),
    "item 8: E2u bounds = exact CP at alpha 0.05/30 (both checks)")
chk(e2c_freeze()$m == 160L && abs(e2c_freeze()$alpha - 0.05 / 160) < 1e-15, "item 8: E2c freeze state restored after an E2u call (m 160)")
xs <- 80000:81000
x30 <- xs[which(vapply(xs, function(x) qbeta(0.05 / 30, x, 1e5 - x + 1) >= 0.8, TRUE))[1]]
x160 <- xs[which(vapply(xs, function(x) qbeta(0.05 / 160, x, 1e5 - x + 1) >= 0.8, TRUE))[1]]
mk10 <- function(xp) { d <- mk(8000, 900); d$power <- (floor(xp / 10) + c(xp %% 10, rep(0, 9))) / 1e4; d }   # integer counts per seed
ru <- pool_and_classify(mk10(x30), cn); rc <- pool_e2c(mk10(x30), cn)
chk(x30 < x160 && ru$status == "certified" && rc$status == "unresolved",
    sprintf("item 8: power count %d/100000 certified at m 30, unresolved at m 160 (m 160 needs %d)", x30, x160))

# ---- item 6 / 7: seeds and configurations -----------------------------------------------------------------------------
chk(identical(sim_seed("search", 1001, 1:3), 1001 * 1e5 + 1:3) && identical(sim_seed("rescreen", 1001, 1:3), (1001 + 50000) * 1000 + 1:3),
    "item 6: derived seed rules unchanged (search s x 1e5 + i, re-screen (s + 50000) x 1000 + j)")
src <- function(r) if (r %in% c("PB-pso-1003", "PB-sa-1004")) "results_certrecovery" else "results_live"
n6 <- 0L
for (m in c("pso", "ga", "sa")) for (s in 1001:1005) {
  rid <- sprintf("PB-%s-%d", m, s)
  d <- utils::read.csv(file.path(e2c_res, src(rid), rid, "sim_ledger.csv"), stringsAsFactors = FALSE)
  d <- d[d$purpose == "search", ]; d <- d[order(d$eval_index), ]
  n6 <- n6 + identical(as.numeric(d$seed[1:3]), sim_seed("search", s, 1:3))
}
chk(n6 == 15L, sprintf("item 6: E2c ledgers' first 3 search seeds = sim_seed('search', seed, 1:3): %d of 15 PSO/GA/SA runs", n6))
st <- readRDS(file.path(e2c_res, "results_live", "PB-ga-1001", "run_state.rds"))
fz_sha <- sub("^E2U_INPUT_SHA256_TUNING_CHOICE_EXT: ", "", grep("^E2U_INPUT_SHA256_TUNING_CHOICE_EXT: ", readLines(Sys.getenv("PILOT_E2U_FREEZE")), value = TRUE))
tc_f <- file.path(e2c_res, "results_live", "production", "tuning_choice_ext.json")
chk(identical(unname(system2("sha256sum", tc_f, stdout = TRUE) |> sub(pattern = " .*$", replacement = "")), fz_sha),
    "item 7: E2c tuning_choice_ext.json sha256 = E2U_INPUT_SHA256_TUNING_CHOICE_EXT")
tc <- jsonlite::fromJSON(tc_f)
chk(identical(tc$methods$ga$chosen, fu$config[["ga"]]) && identical(tc$methods$sa$chosen, fu$config[["sa"]]) && identical(fu$config[["pso"]], "pso-8"),
    sprintf("item 7: freeze configs = tuning_choice_ext.json choices (ga %s, sa %s) and pso-8", tc$methods$ga$chosen, tc$methods$sa$chosen))
nf <- 0L; n7 <- 0L
for (m in c("pso", "ga", "sa")) for (s in 1001:1005) {
  rid <- sprintf("PB-%s-%d", m, s)
  st <- readRDS(file.path(e2c_res, src(rid), rid, "run_state.rds"))
  mc <- driver_method_config(m, NULL, fu$config[[m]])
  same <- identical(mc$config_id, st$meta$config_id) && identical(names(mc$config), names(st$meta$config)) &&
    all(vapply(names(mc$config), function(k) identical(mc$config[[k]], st$meta$config[[k]]), TRUE))
  nf <- nf + length(mc$config); n7 <- n7 + same
}
chk(n7 == 15L, sprintf("item 7: driver_method_config under E2u = E2c run records' config, field by field: %d of 15 runs (%d fields)", n7, nf))

cat(sprintf("E2U UNIT TESTS: %d passed, %d failure(s)\n", npass, nfail)); quit(status = nfail > 0, save = "no")
