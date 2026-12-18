# Shared manuscript and supplement checks for the frozen the platform trial sensitivity data.
.gpe_dir <- "../docs/reviews/jasa_round1/gp-fit-sensitivity-20261115/evolve"
.gpe_files <- c("METADATA.csv", "ATTEMPTS.csv", "HELDOUT_RUNS.csv",
                "HELDOUT_PAIRED.csv", "HELDOUT_SEEDS.csv", "DESIGN_PARAMETERS.csv")
stopifnot(all(file.exists(file.path(.gpe_dir, .gpe_files))))
gp_evolve_metadata <- read.csv(file.path(.gpe_dir, "METADATA.csv"), stringsAsFactors = FALSE)
stopifnot(!anyDuplicated(gp_evolve_metadata$key))
gp_evolve_meta <- setNames(gp_evolve_metadata$value, gp_evolve_metadata$key)
.gpe_numeric_keys <- c("planned_candidate_slots", "observed_candidates", "family_m", "alpha",
                       "R_per_seed", "n_seeds", "pooled_R", "workers", "search_pairs",
                       "n_init", "q", "budget_s1", "R_low", "R_gate", "gate_candidates")
stopifnot(all(.gpe_numeric_keys %in% names(gp_evolve_meta)))
gp_evolve_config <- setNames(as.numeric(gp_evolve_meta[.gpe_numeric_keys]), .gpe_numeric_keys)
stopifnot(all(is.finite(gp_evolve_config)),
          gp_evolve_config[["planned_candidate_slots"]] == 6L,
          gp_evolve_config[["search_pairs"]] == 3L,
          gp_evolve_config[["family_m"]] == 12L,
          gp_evolve_config[["R_per_seed"]] == 10000L,
          gp_evolve_config[["n_seeds"]] == 5L,
          gp_evolve_config[["pooled_R"]] == 50000L,
          gp_evolve_config[["workers"]] == 16L,
          gp_evolve_config[["n_init"]] == 60L,
          gp_evolve_config[["q"]] == 3L,
          gp_evolve_config[["budget_s1"]] == 700L,
          gp_evolve_config[["R_low"]] == 3000L,
          gp_evolve_config[["R_gate"]] == 10000L,
          gp_evolve_config[["gate_candidates"]] == 10L)
gp_evolve_attempts <- read.csv(file.path(.gpe_dir, "ATTEMPTS.csv"), stringsAsFactors = FALSE)
gp_evolve_runs <- read.csv(file.path(.gpe_dir, "HELDOUT_RUNS.csv"), stringsAsFactors = FALSE)
gp_evolve_pairs <- read.csv(file.path(.gpe_dir, "HELDOUT_PAIRED.csv"), stringsAsFactors = FALSE)
gp_evolve_seeds <- read.csv(file.path(.gpe_dir, "HELDOUT_SEEDS.csv"), stringsAsFactors = FALSE)
gp_evolve_parameters <- read.csv(file.path(.gpe_dir, "DESIGN_PARAMETERS.csv"), stringsAsFactors = FALSE)
stopifnot(nrow(gp_evolve_attempts) == gp_evolve_config[["planned_candidate_slots"]],
          nrow(gp_evolve_runs) == gp_evolve_config[["observed_candidates"]],
          !anyDuplicated(gp_evolve_attempts$task), !anyDuplicated(gp_evolve_runs$task),
          !anyDuplicated(gp_evolve_pairs$search_seed),
          !anyDuplicated(gp_evolve_seeds[c("task", "seed")]),
          all(gp_evolve_runs$task %in% gp_evolve_attempts$task),
          nrow(gp_evolve_seeds) == nrow(gp_evolve_runs) * gp_evolve_config[["n_seeds"]],
          all(table(gp_evolve_seeds$task) == gp_evolve_config[["n_seeds"]]),
          all(gp_evolve_seeds$R == gp_evolve_config[["R_per_seed"]]),
          all(gp_evolve_seeds$workers == gp_evolve_config[["workers"]]),
          all(gp_evolve_runs$n == gp_evolve_config[["pooled_R"]]),
          gp_evolve_config[["family_m"]] >= 2 * nrow(gp_evolve_runs),
          abs(gp_evolve_config[["alpha"]] - 0.05 / gp_evolve_config[["family_m"]]) < 1e-12)
.gpe_attempt_index <- match(gp_evolve_runs$task, gp_evolve_attempts$task)
stopifnot(setequal(unique(gp_evolve_seeds$task), gp_evolve_runs$task),
          setequal(gp_evolve_parameters$task, gp_evolve_runs$task),
          !anyDuplicated(gp_evolve_parameters$task),
          identical(gp_evolve_runs$arm, gp_evolve_attempts$role[.gpe_attempt_index]),
          identical(gp_evolve_runs$search_seed, gp_evolve_attempts$seed[.gpe_attempt_index]),
          all(!gp_evolve_seeds$error_flag),
          all(is.finite(gp_evolve_seeds$power_count)),
          all(is.finite(gp_evolve_seeds$type1_count)),
          all(is.finite(gp_evolve_seeds$weighted_EN_N)),
          all(is.finite(gp_evolve_seeds$EN_null)),
          all(is.finite(gp_evolve_seeds$EN_alt)),
          all(is.finite(gp_evolve_seeds$variance_EN_null)),
          all(gp_evolve_seeds$variance_EN_null >= 0),
          all(gp_evolve_seeds$power_count == round(gp_evolve_seeds$power_count)),
          all(gp_evolve_seeds$type1_count == round(gp_evolve_seeds$type1_count)),
          all(gp_evolve_seeds$power_count >= 0 & gp_evolve_seeds$power_count <= gp_evolve_seeds$R),
          all(gp_evolve_seeds$type1_count >= 0 & gp_evolve_seeds$type1_count <= gp_evolve_seeds$R))
.gpe_seed_run <- match(gp_evolve_seeds$task, gp_evolve_runs$task)
stopifnot(identical(gp_evolve_seeds$arm, gp_evolve_runs$arm[.gpe_seed_run]),
          identical(gp_evolve_seeds$search_seed, gp_evolve_runs$search_seed[.gpe_seed_run]))
.gpe_totals <- aggregate(cbind(power_count, type1_count, R) ~ task, gp_evolve_seeds, sum)
.gpe_totals <- .gpe_totals[match(gp_evolve_runs$task, .gpe_totals$task), ]
.gpe_means <- aggregate(cbind(EN_null, EN_alt, weighted_EN_N) ~ task, gp_evolve_seeds, mean)
.gpe_means <- .gpe_means[match(gp_evolve_runs$task, .gpe_means$task), ]
.gpe_variance <- aggregate(variance_EN_null ~ task, gp_evolve_seeds, sum)
.gpe_variance <- .gpe_variance[match(gp_evolve_runs$task, .gpe_variance$task), ]
stopifnot(all(.gpe_totals$power_count == gp_evolve_runs$power_count),
          all(.gpe_totals$type1_count == gp_evolve_runs$type1_count),
          all(.gpe_totals$R == gp_evolve_runs$n),
          all(abs(.gpe_means$EN_null - gp_evolve_runs$EN0) < 1e-10),
          all(abs(.gpe_means$EN_alt - gp_evolve_runs$EN1) < 1e-10),
          all(abs(.gpe_means$weighted_EN_N - gp_evolve_runs$objective) < 1e-10),
          all(abs(sqrt(.gpe_variance$variance_EN_null) / gp_evolve_config[["n_seeds"]] -
                  gp_evolve_runs$EN0_MCSE) < 1e-10))
.gpe_baseline <- gp_evolve_runs[gp_evolve_runs$arm == "baseline", ]
.gpe_warmfix <- gp_evolve_runs[gp_evolve_runs$arm == "warmfix", ]
.gpe_baseline <- .gpe_baseline[match(gp_evolve_pairs$search_seed, .gpe_baseline$search_seed), ]
.gpe_warmfix <- .gpe_warmfix[match(gp_evolve_pairs$search_seed, .gpe_warmfix$search_seed), ]
stopifnot(!anyNA(.gpe_baseline$task), !anyNA(.gpe_warmfix$task),
          all(abs(.gpe_baseline$objective - gp_evolve_pairs$baseline_objective) < 1e-10),
          all(abs(.gpe_warmfix$objective - gp_evolve_pairs$warmfix_objective) < 1e-10))
.gpe_alpha <- gp_evolve_config[["alpha"]]
.gpe_n <- gp_evolve_runs$n
.gpe_power_k <- gp_evolve_runs$power_count
.gpe_type1_k <- gp_evolve_runs$type1_count
.gpe_lower <- ifelse(.gpe_power_k == 0, 0, qbeta(.gpe_alpha, .gpe_power_k, .gpe_n - .gpe_power_k + 1))
.gpe_upper <- ifelse(.gpe_type1_k == .gpe_n, 1, qbeta(1 - .gpe_alpha, .gpe_type1_k + 1, .gpe_n - .gpe_type1_k))
stopifnot(all(abs(.gpe_lower - gp_evolve_runs$power_lower) < 1e-10),
          all(abs(.gpe_upper - gp_evolve_runs$type1_upper) < 1e-10),
          all(abs(.gpe_power_k / .gpe_n - gp_evolve_runs$power) < 1e-12),
          all(abs(.gpe_type1_k / .gpe_n - gp_evolve_runs$type1) < 1e-12),
          all(abs(gp_evolve_pairs$warmfix_objective - gp_evolve_pairs$baseline_objective -
                  gp_evolve_pairs$difference) < 1e-10))
.gpe_pair_mcse <- vapply(gp_evolve_pairs$search_seed, function(search_seed) {
  d <- gp_evolve_seeds[gp_evolve_seeds$search_seed == search_seed, ]
  b <- d[d$arm == "baseline", ]
  w <- d[d$arm == "warmfix", ]
  b <- b[order(b$seed), ]
  w <- w[order(w$seed), ]
  stopifnot(identical(b$seed, w$seed), nrow(b) == gp_evolve_config[["n_seeds"]])
  sd(w$weighted_EN_N - b$weighted_EN_N) / sqrt(nrow(b))
}, numeric(1))
stopifnot(all(abs(.gpe_pair_mcse - gp_evolve_pairs$paired_MCSE) < 1e-10))
gp_evolve_runs$eligible_certified <- gp_evolve_runs$acceptance_pass &
  gp_evolve_runs$power_lower >= globals$constraints$single_arm$power_min &
  gp_evolve_runs$type1_upper <= globals$constraints$single_arm$type1_max
gp_evolve_certified <- tapply(gp_evolve_runs$eligible_certified, gp_evolve_runs$arm, sum)
gp_evolve_search_seeds <- sort(unique(gp_evolve_attempts$seed))
gp_evolve_verification_seeds <- sort(unique(gp_evolve_seeds$seed))
gp_evolve_loss_difference <- gp_evolve_pairs$difference

# Verify the statements about pairing and the five-seed acceptance checks.
gp_evolve_controls <- read.csv(file.path(.gpe_dir, "PAIR_CONTROLS.csv"), stringsAsFactors = FALSE)
stopifnot(nrow(gp_evolve_controls) == 3L * gp_evolve_config[["search_pairs"]],
          !anyDuplicated(gp_evolve_controls[c("seed", "metric")]),
          all(gp_evolve_controls$initial_identical), all(gp_evolve_controls$arguments_identical),
          all(gp_evolve_controls$input_identical), all(gp_evolve_controls$rng_identical),
          all(gp_evolve_controls$start_identical),
          all(gp_evolve_controls$range_max_abs_difference < 1e-8),
          all(gp_evolve_controls$loglik_abs_difference < 1e-8))
.gpe_acceptance <- vapply(gp_evolve_attempts$task, function(task) {
  path <- file.path(.gpe_dir, "frozen", paste0(task, "_acceptance.csv"))
  stopifnot(file.exists(path))
  d <- read.csv(path, stringsAsFactors = FALSE)
  stopifnot(nrow(d) == gp_evolve_config[["n_seeds"]],
            all(d$workers == gp_evolve_config[["workers"]]),
            all(d$R == gp_evolve_config[["R_per_seed"]]), all(!d$error_flag))
  all(d$strict_feasible)
}, logical(1))
stopifnot(identical(unname(.gpe_acceptance),
                    tolower(as.character(gp_evolve_attempts$acceptance_pass)) == "true"),
          all(.gpe_acceptance))
