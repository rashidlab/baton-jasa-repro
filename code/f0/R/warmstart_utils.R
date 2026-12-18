#' warmstart_utils.R
#' Shared helpers for normalizing bounds and histories across warmstart stages
#'
#' SCHEMA DOCUMENTATION FOR bo_calibrate initial_history:
#' =====================================================
#' The following columns are accessed internally by bo_calibrate() and its
#' helper functions (fit_surrogates, generate_diagnostics, etc.):
#'
#' REQUIRED COLUMNS:
#' - All parameter columns from names(bounds) [numeric]
#' - objective [numeric] - the objective metric value
#' - fidelity [character] - "low", "med", or "high"
#' - feasible [logical] - whether constraints are satisfied
#' - theta [list] - list of named numeric vectors (parameter values)
#' - unit_x [list] - list of named numeric vectors (params scaled to [0,1])
#' - metrics [list] - list of named numeric vectors (all metric values)
#' - variance [list] - list of named numeric vectors (MC variances)
#' - n_rep [integer] - number of MC replications used
#' - theta_id [character] - unique identifier for theta (for deduplication)
#'
#' The bo_calibrate validation (lines 170-196) only checks param columns,
#' objective, fidelity, and feasible. But internal functions like
#' fit_surrogates() and generate_diagnostics() access the list columns.
#'
#' Use validate_initial_history() and prepare_initial_history() to ensure
#' all required columns exist before passing to bo_calibrate().

library(tidyverse)

#' Normalize bounds to ensure proper names and structure
#'
#' @param bounds List of bounds (each element: c(lower, upper))
#' @param ref_names Character vector of expected parameter names (optional)
#' @return Normalized bounds list with proper names and numeric values
normalize_bounds <- function(bounds, ref_names = names(bounds)) {
  # STRICT VALIDATION: Bounds MUST have names
  # Do NOT invent synthetic names - fail fast to surface configuration bugs

  if (is.null(names(bounds)) || any(names(bounds) == "" | is.na(names(bounds)))) {
    stop(
      "`bounds` must have proper parameter names. ",
      "Found unnamed or empty-named bounds.\n",
      "  Bounds structure: ", paste(capture.output(str(bounds, max.level = 1)), collapse = "\n  "),
      "\n  Expected names: ", if (!is.null(ref_names)) paste(ref_names, collapse = ", ") else "(none provided)",
      "\n\nThis usually indicates a configuration error in:\n",
      "  - scenario CSV parsing (check bounds_stage* columns)\n",
      "  - adaptive_stage_transition() bounds refinement\n",
      "  - stage_transition_fn custom logic\n",
      "\nDo NOT invent synthetic parameter names - fix the root cause instead."
    )
  }

  # Optional: Validate that bounds names match expected ref_names
  if (!is.null(ref_names) && length(ref_names) > 0) {
    if (length(bounds) != length(ref_names)) {
      stop(sprintf(
        "Bounds length (%d) doesn't match reference names length (%d)\n  Bounds: %s\n  Expected: %s",
        length(bounds), length(ref_names),
        paste(names(bounds), collapse = ", "),
        paste(ref_names, collapse = ", ")
      ))
    }

    # Check for mismatches (but allow different ordering)
    missing_in_bounds <- setdiff(ref_names, names(bounds))
    extra_in_bounds <- setdiff(names(bounds), ref_names)

    if (length(missing_in_bounds) > 0 || length(extra_in_bounds) > 0) {
      warning(
        "Bounds names don't match expected parameter names:\n",
        if (length(missing_in_bounds) > 0)
          paste0("  Missing: ", paste(missing_in_bounds, collapse = ", "), "\n"),
        if (length(extra_in_bounds) > 0)
          paste0("  Extra: ", paste(extra_in_bounds, collapse = ", "), "\n")
      )
    }
  }

  # Ensure each element is a length-2 numeric vector
  # Preserve names before lapply (which returns unnamed list)
  param_names_original <- names(bounds)
  bounds <- lapply(param_names_original, function(param_name) {
    b <- bounds[[param_name]]
    if (length(b) != 2) {
      stop(sprintf("Bounds for '%s' must have length 2, got %d",
                   param_name, length(b)))
    }
    as.numeric(b)
  })
  names(bounds) <- param_names_original

  bounds
}

#' Normalize history by unpacking theta and ensuring param/metric columns exist
#'
#' @param history Data frame from BO
#' @param param_names Character vector of parameter names expected in history
#' @param metric_names Optional character vector of metric names to ensure presence
#' @return Tibble with theta unpacked, required columns present (filled with NA if missing)
normalize_history <- function(history, param_names, metric_names = NULL) {
  # Return NULL unchanged
  if (is.null(history)) return(NULL)

  # Guard: empty param_names
  if (length(param_names) == 0) {
    warning("[SCHEMA] normalize_history called with empty param_names",
            immediate. = TRUE, call. = FALSE)
    return(tibble::as_tibble(history))
  }

  # For zero-row histories, create empty tibble with proper columns
  # This ensures schema consistency even when filtering produces empty results
  if (nrow(history) == 0) {
    # Build column schema
    cols <- list()

    # Preserve existing columns
    for (col in names(history)) {
      cols[[col]] <- history[[col]]
    }

    # Add missing param columns
    for (p in param_names) {
      if (!p %in% names(cols)) {
        cols[[p]] <- numeric(0)
      }
    }

    # Add missing metric columns
    if (!is.null(metric_names)) {
      for (m in metric_names) {
        if (!m %in% names(cols)) {
          cols[[m]] <- numeric(0)
        }
      }
    }

    return(tibble::as_tibble(cols))
  }

  # OPTIMIZED: Unpack theta using data.table::rbindlist instead of map_dfr
  if ("theta" %in% names(history)) {
    theta_df <- tryCatch({
      theta_list <- lapply(history$theta, function(th) {
        if (is.null(th) || length(th) == 0) {
          # Return NA placeholder row to maintain alignment (rbindlist drops NULLs)
          return(list(.placeholder_na = NA_real_))
        }
        as.list(unlist(th))
      })
      result_df <- if (requireNamespace("data.table", quietly = TRUE)) {
        as.data.frame(data.table::rbindlist(theta_list, fill = TRUE))
      } else {
        dplyr::bind_rows(theta_list)
      }
      # Remove placeholder column if it was added
      if (".placeholder_na" %in% names(result_df)) {
        result_df$.placeholder_na <- NULL
      }
      result_df
    }, error = function(e) {
      # Fallback to original method if rbindlist fails
      purrr::map_dfr(history$theta, as.data.frame)
    })

    existing_params <- intersect(names(theta_df), names(history))
    cols_to_keep <- setdiff(names(history), c("theta", existing_params))
    history <- dplyr::bind_cols(
      history[, cols_to_keep, drop = FALSE],
      theta_df
    )
  }

  # Ensure all params exist
  for (p in param_names) {
    if (!p %in% names(history)) {
      history[[p]] <- NA_real_
    }
  }

  # Ensure metrics exist if requested
  if (!is.null(metric_names)) {
    for (m in metric_names) {
      if (!m %in% names(history)) {
        history[[m]] <- NA_real_
      }
    }
  }

  tibble::as_tibble(history)
}

#' Ensure theta column is unpacked into parameter columns
#'
#' This function robustly handles the theta list-column, ensuring parameter
#' values are available as regular columns. It handles edge cases:
#' - theta column doesn't exist (already unpacked)
#' - theta column has NULL entries (from bind_rows of mixed schemas)
#' - theta column has valid entries that need unpacking
#' - parameters already exist as columns (just drop theta)
#'
#' @param history Data frame from BO, possibly with theta list-column
#' @param param_names Character vector of expected parameter names
#' @param verbose Logical: print diagnostic messages?
#' @return Tibble with theta unpacked (or dropped) and params as columns
#'
ensure_theta_unpacked <- function(history, param_names, verbose = FALSE) {
  if (is.null(history) || nrow(history) == 0) {
    return(history)
  }

 # Case 1: No theta column - nothing to unpack
  if (!"theta" %in% names(history)) {
    if (verbose) cat("  ensure_theta_unpacked: No theta column present\n")
    return(tibble::as_tibble(history))
  }

  # Case 2: Check if parameters are already present as columns
  params_present <- intersect(param_names, names(history))
  params_missing <- setdiff(param_names, names(history))

  if (length(params_missing) == 0) {
    # All parameters already exist as columns - just drop theta
    if (verbose) cat("  ensure_theta_unpacked: Params already unpacked, dropping theta\n")
    history <- history %>% dplyr::select(-theta)
    return(tibble::as_tibble(history))
  }

  # Case 3: Need to unpack theta - but handle NULL entries
  theta_list <- history$theta
  non_null_mask <- !sapply(theta_list, is.null)
  n_non_null <- sum(non_null_mask)
  n_null <- sum(!non_null_mask)

  if (verbose) {
    cat(sprintf("  ensure_theta_unpacked: %d non-null, %d null theta entries\n",
                n_non_null, n_null))
  }

  if (n_non_null == 0) {
    # All theta entries are NULL - parameters must come from existing columns
    if (verbose) cat("  ensure_theta_unpacked: All theta NULL, using existing columns\n")
    history <- history %>% dplyr::select(-theta)

    # Add missing param columns as NA
    for (p in params_missing) {
      history[[p]] <- NA_real_
    }
    return(tibble::as_tibble(history))
  }

  # Case 4: Mixed NULL and non-NULL theta entries

  # Strategy: Extract params from theta where available, fill from columns otherwise

  # Initialize parameter columns
  for (p in params_missing) {
    history[[p]] <- NA_real_
  }

  # Extract values from non-NULL theta entries
  for (i in which(non_null_mask)) {
    theta_i <- theta_list[[i]]
    if (!is.null(theta_i) && is.list(theta_i)) {
      for (p in names(theta_i)) {
        if (p %in% names(history)) {
          history[[p]][i] <- theta_i[[p]]
        }
      }
    }
  }

  # For NULL theta entries, check if values already exist in param columns
  # (they might from a previous unpacking or from metrics)
  # This is already handled by the initialization above

  # Drop theta column
  history <- history %>% dplyr::select(-theta)

  if (verbose) {
    cat(sprintf("  ensure_theta_unpacked: Unpacked %d entries, filled %d from columns\n",
                n_non_null, n_null))
  }

  tibble::as_tibble(history)
}

#' Coerce integer parameters to integers (rounded)
#' @param df Data frame with parameter columns
#' @param integer_params Character vector of integer parameter names
#' @return Data frame with integer params coerced
coerce_integer_params <- function(df, integer_params) {
  if (is.null(df) || length(integer_params) == 0) return(df)
  for (p in integer_params) {
    if (p %in% names(df)) {
      df[[p]] <- as.integer(round(df[[p]]))
    }
  }
  df
}

#' Pack parameter columns back into theta and unit_x list-columns
#'
#' This function recreates the theta and unit_x list-columns that bo_calibrate() expects.
#' It's the inverse of ensure_theta_unpacked() - packs individual parameter
#' columns back into list-columns named "theta" and "unit_x".
#'
#' bo_calibrate() accesses these internally:
#' - history$theta[[idx]] at lines 401, 514
#' - history$unit_x[[idx]] in generate_diagnostics (line 1242)
#'
#' When budget <= nrow(initial_history), bo_calibrate skips the BO loop and goes
#' straight to diagnostics, which REQUIRES unit_x to exist.
#'
#' @param history Data frame with individual parameter columns
#' @param param_names Character vector of parameter names to pack into theta
#' @param bounds Named list of bounds for computing unit_x (required for unit scaling)
#' @param verbose Logical: print diagnostic messages?
#' @return Tibble with theta and unit_x list-columns added
#'
ensure_theta_packed <- function(history, param_names, bounds = NULL, verbose = FALSE) {
  if (is.null(history) || nrow(history) == 0) {
    return(history)
  }

  # Check that all required parameters exist
  missing_params <- setdiff(param_names, names(history))
  if (length(missing_params) > 0) {
    warning(sprintf(
      "[SCHEMA] ensure_theta_packed: missing parameter columns: %s. Filling with NA.",
      paste(missing_params, collapse = ", ")
    ), immediate. = TRUE, call. = FALSE)
    for (p in missing_params) {
      history[[p]] <- NA_real_
    }
  }

  # === THETA: Pack parameter columns into theta list-column ===
  need_theta <- TRUE
  if ("theta" %in% names(history)) {
    # Verify it's a proper list column with valid entries
    if (is.list(history$theta) && length(history$theta) == nrow(history) &&
        !any(sapply(history$theta, is.null))) {
      need_theta <- FALSE
      if (verbose) cat("  ensure_theta_packed: theta column already present and valid\n")
    } else {
      if (verbose) cat("  ensure_theta_packed: theta column exists but invalid, rebuilding\n")
    }
  }

  if (need_theta) {
    theta_list <- vector("list", nrow(history))
    for (i in seq_len(nrow(history))) {
      theta_i <- as.list(history[i, param_names, drop = FALSE])
      names(theta_i) <- param_names
      theta_i <- unlist(theta_i)
      theta_list[[i]] <- theta_i
    }
    history$theta <- theta_list
    if (verbose) {
      cat(sprintf("  ensure_theta_packed: Created theta list-column from %d parameters\n",
                  length(param_names)))
    }
  }

 # === UNIT_X: Pack scaled [0,1] parameters into unit_x list-column ===
  need_unit_x <- TRUE
  if ("unit_x" %in% names(history)) {
    # Verify it's a proper list column with valid entries
    if (is.list(history$unit_x) && length(history$unit_x) == nrow(history) &&
        !any(sapply(history$unit_x, is.null))) {
      need_unit_x <- FALSE
      if (verbose) cat("  ensure_theta_packed: unit_x column already present and valid\n")
    } else {
      if (verbose) cat("  ensure_theta_packed: unit_x column exists but invalid, rebuilding\n")
    }
  }

  if (need_unit_x) {
    if (is.null(bounds)) {
      # Cannot compute unit_x without bounds - create placeholder with raw values
      # This may cause issues in generate_diagnostics but at least won't crash
      warning("[SCHEMA] ensure_theta_packed: bounds not provided, using raw param values for unit_x",
              immediate. = TRUE, call. = FALSE)
      history$unit_x <- history$theta  # Use theta as fallback
    } else {
      # Scale parameters to [0,1] using bounds
      unit_x_list <- vector("list", nrow(history))
      for (i in seq_len(nrow(history))) {
        theta_i <- history$theta[[i]]
        unit_i <- numeric(length(param_names))
        names(unit_i) <- param_names
        for (p in param_names) {
          lower <- bounds[[p]][1]
          upper <- bounds[[p]][2]
          if (!is.null(lower) && !is.null(upper) && upper > lower) {
            unit_i[p] <- (theta_i[p] - lower) / (upper - lower)
          } else {
            unit_i[p] <- 0.5  # Default to midpoint if bounds invalid
          }
        }
        unit_x_list[[i]] <- unit_i
      }
      history$unit_x <- unit_x_list
      if (verbose) {
        cat(sprintf("  ensure_theta_packed: Created unit_x list-column (scaled to [0,1])\n"))
      }
    }
  }

  tibble::as_tibble(history)
}

#' Validate initial_history has all columns required by bo_calibrate
#'
#' Checks that all required columns exist and have correct types/structure.
#' This catches schema issues BEFORE passing to bo_calibrate, providing
#' clear error messages instead of cryptic purrr errors.
#'
#' @param history Data frame to validate
#' @param bounds Named list of bounds (for param name validation)
#' @param verbose Logical: print validation details?
#' @return List with $valid (logical), $errors (character vector), $warnings (character vector)
#'
validate_initial_history <- function(history, bounds, verbose = FALSE) {
  errors <- character()
  warnings <- character()

  if (is.null(history)) {
    return(list(valid = TRUE, errors = errors, warnings = c("history is NULL")))
  }

  if (nrow(history) == 0) {
    return(list(valid = TRUE, errors = errors, warnings = c("history has 0 rows")))
  }

  param_names <- names(bounds)

  # Check parameter columns
  missing_params <- setdiff(param_names, names(history))
  if (length(missing_params) > 0) {
    errors <- c(errors, sprintf("Missing parameter columns: %s", paste(missing_params, collapse = ", ")))
  }

  # Check required scalar columns
  required_scalar <- c("objective", "feasible", "fidelity", "n_rep")
  for (col in required_scalar) {
    if (!col %in% names(history)) {
      errors <- c(errors, sprintf("Missing required column: %s", col))
    }
  }

  # Check required list columns
  required_list <- c("theta", "unit_x", "metrics", "variance")
  for (col in required_list) {
    if (!col %in% names(history)) {
      errors <- c(errors, sprintf("Missing list column: %s", col))
    } else if (!is.list(history[[col]])) {
      errors <- c(errors, sprintf("Column '%s' must be a list, got %s", col, class(history[[col]])[1]))
    } else {
      # Check for NULL entries in list column
      null_count <- sum(sapply(history[[col]], is.null))
      if (null_count > 0) {
        errors <- c(errors, sprintf("Column '%s' has %d NULL entries", col, null_count))
      }
    }
  }

  # Check theta_id (optional but recommended)
  if (!"theta_id" %in% names(history)) {
    warnings <- c(warnings, "Missing theta_id column (optional but used for deduplication)")
  }

  valid <- length(errors) == 0

  if (verbose) {
    cat("validate_initial_history:\n")
    cat("  Rows:", nrow(history), "\n")
    cat("  Columns:", paste(names(history), collapse = ", "), "\n")
    cat("  Valid:", valid, "\n")
    if (length(errors) > 0) {
      cat("  Errors:\n")
      for (e in errors) cat("    -", e, "\n")
    }
    if (length(warnings) > 0) {
      cat("  Warnings:\n")
      for (w in warnings) cat("    -", w, "\n")
    }
  }

  list(valid = valid, errors = errors, warnings = warnings)
}

#' Prepare initial_history with all columns required by bo_calibrate
#'
#' This is the SINGLE POINT OF RESPONSIBILITY for schema compliance.
#' Takes a filtered history and ensures ALL required columns exist
#' with proper types and values.
#'
#' @param history Data frame with at least parameter columns and basic metrics
#' @param bounds Named list of bounds (each element: c(lower, upper))
#' @param objective Character: name of the objective metric
#' @param constraint_names Character vector of constraint metric names
#' @param verbose Logical: print preparation details?
#' @return Tibble ready to pass to bo_calibrate as initial_history
#'
prepare_initial_history <- function(history, bounds, objective, constraint_names = NULL, verbose = FALSE) {
  if (is.null(history) || nrow(history) == 0) {
    return(NULL)
  }

  param_names <- names(bounds)
  n_rows <- nrow(history)

  if (verbose) {
    cat("prepare_initial_history: Processing", n_rows, "rows\n")
  }

  # === 1. Ensure parameter columns exist ===
  for (p in param_names) {
    if (!p %in% names(history)) {
      warning(sprintf("[SCHEMA] Adding missing param column '%s' with NA", p), immediate. = TRUE)
      history[[p]] <- NA_real_
    }
  }

  # === 2. Ensure theta list-column ===
  theta_was_rebuilt <- FALSE
  if (!"theta" %in% names(history) || !is.list(history$theta) ||
      any(sapply(history$theta, is.null))) {
    if (verbose) cat("  Creating theta list-column\n")
    theta_list <- vector("list", n_rows)
    for (i in seq_len(n_rows)) {
      theta_i <- unlist(as.list(history[i, param_names, drop = FALSE]))
      names(theta_i) <- param_names
      theta_list[[i]] <- theta_i
    }
    history$theta <- theta_list
    theta_was_rebuilt <- TRUE  # Force rebuild of related columns
  }

  # === 3. Ensure unit_x list-column (scaled to [0,1]) ===
  if (!"unit_x" %in% names(history) || !is.list(history$unit_x) ||
      any(sapply(history$unit_x, is.null))) {
    if (verbose) cat("  Creating unit_x list-column\n")
    unit_x_list <- vector("list", n_rows)
    for (i in seq_len(n_rows)) {
      theta_i <- history$theta[[i]]
      unit_i <- numeric(length(param_names))
      names(unit_i) <- param_names
      for (p in param_names) {
        lower <- bounds[[p]][1]
        upper <- bounds[[p]][2]
        if (!is.null(lower) && !is.null(upper) && upper > lower) {
          unit_i[p] <- (theta_i[p] - lower) / (upper - lower)
          # Clamp to [0,1] in case values are at boundary
          unit_i[p] <- max(0, min(1, unit_i[p]))
        } else {
          unit_i[p] <- 0.5
        }
      }
      unit_x_list[[i]] <- unit_i
    }
    history$unit_x <- unit_x_list
  }

  # === 4. Ensure metrics list-column ===
  # REQUIRED metrics: objective + constraint metrics
  required_metrics <- unique(c(objective, constraint_names))
  required_metrics <- required_metrics[!is.na(required_metrics)]

  # Check if we need to fix the metrics list
  # Strategy: PRESERVE all existing metrics, only ADD missing required ones
  has_metrics <- "metrics" %in% names(history) && is.list(history$metrics)
  has_nulls <- has_metrics && any(sapply(history$metrics, is.null))

  # Determine if we need to rebuild/augment metrics
  need_fix_metrics <- FALSE
  if (!has_metrics || has_nulls) {
    need_fix_metrics <- TRUE
  } else {
    # Check if all rows have the required metrics with valid VALUES
    for (i in seq_len(n_rows)) {
      entry <- history$metrics[[i]]
      if (is.null(entry)) {
        need_fix_metrics <- TRUE
        break
      }
      # Check that all required metrics exist as names
      if (!all(required_metrics %in% names(entry))) {
        need_fix_metrics <- TRUE
        break
      }
      # CRITICAL: Check that values are valid (not NULL, have length 1)
      # fit_surrogates uses map_dbl which requires length-1 returns
      for (m in required_metrics) {
        val <- entry[[m]]
        if (is.null(val) || length(val) != 1) {
          need_fix_metrics <- TRUE
          break
        }
      }
      if (need_fix_metrics) break
    }
  }

  if (verbose) {
    # Debug: Show metrics status before fix
    cat(sprintf("  Metrics check: has_metrics=%s, has_nulls=%s, need_fix=%s\n",
                has_metrics, has_nulls, need_fix_metrics))
    if (has_metrics) {
      cat(sprintf("  metrics column length: %d, is.list: %s\n",
                  length(history$metrics), is.list(history$metrics)))
      if (length(history$metrics) > 0) {
        first_entry <- history$metrics[[1]]
        cat(sprintf("  First entry: is.null=%s, class=%s, length=%d\n",
                    is.null(first_entry), paste(class(first_entry), collapse=","), length(first_entry)))
        if (!is.null(first_entry) && length(first_entry) > 0) {
          cat(sprintf("  First entry names: %s\n", paste(names(first_entry), collapse = ", ")))
          # Check access to first required metric across ALL entries
          test_metric <- required_metrics[1]
          bad_indices <- c()
          for (idx in seq_along(history$metrics)) {
            entry <- history$metrics[[idx]]
            if (is.null(entry)) {
              bad_indices <- c(bad_indices, paste0(idx, ":NULL_entry"))
            } else if (!test_metric %in% names(entry)) {
              bad_indices <- c(bad_indices, paste0(idx, ":missing_", test_metric))
            } else {
              val <- entry[[test_metric]]
              if (is.null(val) || length(val) != 1) {
                bad_indices <- c(bad_indices, paste0(idx, ":bad_val(null=", is.null(val), ",len=", length(val), ")"))
              }
            }
          }
          if (length(bad_indices) > 0) {
            cat(sprintf("  WARNING: Bad entries for %s: %s\n", test_metric, paste(bad_indices, collapse = ", ")))
          } else {
            cat(sprintf("  All %d entries have valid %s\n", length(history$metrics), test_metric))
          }
        }
      }
    }
    cat(sprintf("  Required metrics: %s\n", paste(required_metrics, collapse = ", ")))
  }

  if (need_fix_metrics) {
    if (verbose) cat("  Ensuring metrics list-column has required metrics:", paste(required_metrics, collapse = ", "), "\n")

    metrics_list <- vector("list", n_rows)
    for (i in seq_len(n_rows)) {
      # START with existing metrics to PRESERVE all simulator-returned metrics
      if (has_metrics && !is.null(history$metrics[[i]])) {
        existing <- history$metrics[[i]]
        # Ensure it's a named numeric vector
        metrics_i <- as.numeric(existing)
        names(metrics_i) <- names(existing)
      } else {
        metrics_i <- numeric()
      }

      # ADD any missing required metrics
      for (m in required_metrics) {
        if (!m %in% names(metrics_i) || is.null(metrics_i[[m]])) {
          val <- NA_real_

          # Try to get from history column first
          if (m %in% names(history)) {
            col_val <- history[[m]][i]
            # Handle list columns
            if (is.list(col_val)) {
              col_val <- col_val[[1]]
            }
            if (!is.null(col_val) && length(col_val) == 1 && !is.na(col_val)) {
              val <- as.numeric(col_val)
            }
          }

          # If still NA and this is the objective, try the objective column
          if (is.na(val) && m == objective && "objective" %in% names(history)) {
            obj_val <- history$objective[i]
            if (!is.null(obj_val) && length(obj_val) == 1 && !is.na(obj_val)) {
              val <- as.numeric(obj_val)
            }
          }

          metrics_i[m] <- val
        }
      }

      # Ensure no NULL values in the vector (convert to NA)
      metrics_i[sapply(metrics_i, is.null)] <- NA_real_

      metrics_list[[i]] <- metrics_i
    }
    history$metrics <- metrics_list

    if (verbose && length(metrics_list) > 0) {
      cat(sprintf("  Metrics list entry structure: %d metrics, names: %s\n",
                  length(metrics_list[[1]]), paste(names(metrics_list[[1]]), collapse = ", ")))
    }
  }

  # === 4b. Coerce any list-type metrics entries to named numeric vectors ===
  # Some warmstart rows store metrics as R lists instead of named numeric vectors.
  # Single-bracket access metrics_i["name"] on a list returns a sub-list, which
  # breaks downstream arithmetic (e.g., val * (1 - val) in variance computation).
  for (i in seq_len(n_rows)) {
    entry <- history$metrics[[i]]
    if (!is.null(entry) && is.list(entry) && !is.numeric(entry)) {
      history$metrics[[i]] <- unlist(entry)
    }
  }

  # === 5. Ensure variance list-column ===
  # Strategy: PRESERVE existing variance values, only ADD for missing metrics
  has_variance <- "variance" %in% names(history) && is.list(history$variance)
  has_null_variance <- has_variance && any(sapply(history$variance, is.null))

  # Check if variance needs fixing (missing, has NULLs, or doesn't cover all metrics)
  need_fix_variance <- FALSE
  if (!has_variance || has_null_variance) {
    need_fix_variance <- TRUE
  } else {
    # Check that variance entries cover all metrics with valid VALUES
    for (i in seq_len(n_rows)) {
      var_entry <- history$variance[[i]]
      met_entry <- history$metrics[[i]]
      if (is.null(var_entry) || !all(names(met_entry) %in% names(var_entry))) {
        need_fix_variance <- TRUE
        break
      }
      # CRITICAL: Check that variance values are valid (not NULL, have length 1)
      for (m in names(met_entry)) {
        val <- var_entry[[m]]
        if (is.null(val) || length(val) != 1) {
          need_fix_variance <- TRUE
          break
        }
      }
      if (need_fix_variance) break
    }
  }

  if (need_fix_variance) {
    if (verbose) cat("  Ensuring variance list-column covers all metrics\n")
    variance_list <- vector("list", n_rows)
    for (i in seq_len(n_rows)) {
      metrics_i <- history$metrics[[i]]
      metric_names <- names(metrics_i)

      # START with existing variance to PRESERVE simulator-returned values
      if (has_variance && !is.null(history$variance[[i]])) {
        existing <- history$variance[[i]]
        var_i <- as.numeric(existing)
        names(var_i) <- names(existing)
      } else {
        var_i <- numeric()
      }

      n_rep_i <- if ("n_rep" %in% names(history)) history$n_rep[i] else 200
      if (is.null(n_rep_i) || is.na(n_rep_i)) n_rep_i <- 200

      # ADD variance for any metrics that don't have it
      for (m in metric_names) {
        if (!m %in% names(var_i) || is.null(var_i[[m]]) || is.na(var_i[[m]])) {
          # Compute default variance based on metric value
          val <- metrics_i[m]
          if (!is.null(val) && length(val) == 1 && !is.na(val)) {
            if (val >= 0 && val <= 1) {
              # Binomial variance for proportions
              var_i[m] <- max(val * (1 - val) / n_rep_i, 1e-6)
            } else {
              # For non-proportion metrics, use a default small variance
              var_i[m] <- 1e-4
            }
          } else {
            var_i[m] <- NA_real_
          }
        }
      }

      variance_list[[i]] <- var_i
    }
    history$variance <- variance_list
  }

  # === 6. Ensure scalar columns ===
  if (!"n_rep" %in% names(history)) {
    if (verbose) cat("  Adding default n_rep = 200\n")
    history$n_rep <- 200L
  }
  history$n_rep <- as.integer(history$n_rep)

  if (!"fidelity" %in% names(history)) {
    if (verbose) cat("  Adding default fidelity = 'low'\n")
    history$fidelity <- "low"
  }

  if (!"feasible" %in% names(history)) {
    warning("[SCHEMA] 'feasible' column missing - setting all to FALSE", immediate. = TRUE)
    history$feasible <- FALSE
  }

  if (!"objective" %in% names(history)) {
    if (objective %in% names(history)) {
      history$objective <- history[[objective]]
    } else {
      stop(sprintf("Cannot create 'objective' column: '%s' not found in history", objective))
    }
  }

  # === 7. Ensure theta_id column ===
  if (!"theta_id" %in% names(history)) {
    if (verbose) cat("  Creating theta_id column\n")
    history$theta_id <- sapply(history$unit_x, function(u) {
      paste(sprintf("%.4f", u), collapse = "_")
    })
  }

  # === 8. Ensure bookkeeping columns ===
  if (!"iter" %in% names(history)) {
    history$iter <- 0L
  }
  if (!"eval_id" %in% names(history)) {
    history$eval_id <- seq_len(n_rows)
  }

  # === 9. CRITICAL: Filter out rows with NA objective ===
  # bo_calibrate's GP fitting crashes on NA values in training data
  # This is a final safety net - NAs should ideally be prevented at the wrapper level
  n_before_na <- nrow(history)
  na_mask <- is.na(history$objective)
  if (any(na_mask)) {
    history <- history[!na_mask, , drop = FALSE]
    n_dropped <- sum(na_mask)
    if (verbose) {
      cat(sprintf("  ⚠️  Dropped %d rows with NA objective (GP cannot handle NAs)\n", n_dropped))
    }
    warning(sprintf(
      "[WARMSTART] Dropped %d rows with NA objective. This indicates simulator/wrapper errors. Consider fixing the wrapper to return fallback values instead of NA.",
      n_dropped
    ), immediate. = TRUE, call. = FALSE)
  }

  if (nrow(history) == 0) {
    if (verbose) cat("  All rows had NA objective - returning NULL\n")
    return(NULL)
  }

  # === 10. Final validation ===
  validation <- validate_initial_history(history, bounds, verbose = FALSE)
  if (!validation$valid) {
    stop(sprintf(
      "prepare_initial_history failed validation:\n  %s",
      paste(validation$errors, collapse = "\n  ")
    ))
  }

  if (verbose) {
    cat("  Validation passed. Ready for bo_calibrate.\n")
  }

  tibble::as_tibble(history)
}

#' Combine multiple histories, normalizing schemas before binding
#'
#' This function safely combines histories from different stages by:
#' 1. Tagging each history with a stage identifier (preserving alignment with stages vector)
#' 2. Unpacking theta columns in all histories
#' 3. Using bind_rows to combine (which handles missing columns)
#'
#' @param histories List of data frames
#' @param stages Optional character vector of same length as original histories to tag stage
#' @param param_names Optional character vector of parameter names for theta unpacking
#' @return Tibble with combined histories
combine_histories <- function(histories, stages = NULL, param_names = NULL) {
  if (length(histories) == 0) return(tibble::tibble())

  # Guard against stages/histories length mismatch
  if (!is.null(stages) && length(stages) != length(histories)) {
    warning(sprintf("[SCHEMA] stages length (%d) != histories length (%d). Stage labels may be incorrect.",
            length(stages), length(histories)), immediate. = TRUE, call. = FALSE)
  }

  # Tag with stages BEFORE filtering NULLs to preserve alignment
  if (!is.null(stages) && length(stages) == length(histories)) {
    histories <- Map(function(h, s) {
      if (is.null(h) || (is.data.frame(h) && nrow(h) == 0)) return(NULL)
      h$stage <- s
      h
    }, histories, stages)
  }

  # Now filter out NULL histories
  histories <- Filter(Negate(is.null), histories)
  if (length(histories) == 0) return(tibble::tibble())

  # Unpack theta in all histories if param_names provided
  if (!is.null(param_names)) {
    histories <- lapply(histories, function(h) {
      if (is.null(h) || nrow(h) == 0) return(h)
      ensure_theta_unpacked(h, param_names, verbose = FALSE)
    })
  }

  # Final filter in case theta unpacking produced NULLs
  histories <- Filter(Negate(is.null), histories)
  if (length(histories) == 0) return(tibble::tibble())

  dplyr::bind_rows(histories)
}

# ============================================================================
# STAGE TRANSITION SAFEGUARDS
# ============================================================================

#' Conservative quantile-based bound narrowing
#'
#' Narrows bounds based on observed feasible designs, with safeguards:
#' - Uses quantiles (not min/max) to avoid over-narrowing
#' - Enforces minimum width relative to original bounds
#' - Requires minimum number of feasible designs before narrowing
#' - Softens narrowing when feasible rate is low
#'
#' @param history Data frame from previous stage
#' @param bounds Current bounds (named list)
#' @param original_bounds Original wide bounds (for minimum width calculation)
#' @param quantile_range Numeric vector of length 2: quantiles to use (default c(0.05, 0.95))
#' @param min_width_frac Numeric: minimum width as fraction of original (default 0.30)
#' @param min_feasible Integer: minimum feasible designs required for narrowing (default 10)
#' @param soften_threshold Numeric: if feasible rate < this, soften narrowing (default 0.10)
#' @param soften_factor Numeric: multiply narrowing by this when softening (default 0.5)
#' @param verbose Logical: print narrowing details?
#'
#' @return List with:
#'   - bounds: narrowed bounds
#'   - narrowed: logical, whether any narrowing was applied
#'   - diagnostics: details about the narrowing decisions
#'
narrow_bounds_conservative <- function(
  history,
  bounds,
  original_bounds = bounds,
  quantile_range = c(0.05, 0.95),
  min_width_frac = 0.30,
  min_feasible = 10,
  soften_threshold = 0.10,
  soften_factor = 0.5,
  verbose = TRUE
) {

  # Guard: NULL or empty history
  if (is.null(history) || nrow(history) == 0) {
    return(list(
      bounds = bounds,
      narrowed = FALSE,
      diagnostics = list(
        n_total = 0,
        n_feasible = 0,
        feasible_rate = NA_real_,
        softened = FALSE,
        params_narrowed = character(),
        params_skipped = character(),
        reason_skipped = "empty_history"
      )
    ))
  }

  diagnostics <- list(
    n_total = nrow(history),
    n_feasible = sum(history$feasible, na.rm = TRUE),
    feasible_rate = NA_real_,
    softened = FALSE,
    params_narrowed = character(),
    params_skipped = character()
  )

  # Check feasible designs
  feasible <- history[history$feasible == TRUE, , drop = FALSE]
  n_feasible <- nrow(feasible)
  n_total <- nrow(history)
  feasible_rate <- n_feasible / n_total

  diagnostics$feasible_rate <- feasible_rate

  # Guard: not enough feasible designs

  if (n_feasible < min_feasible) {
    if (verbose) {
      cat(sprintf("  Skipping bound narrowing: only %d feasible designs (need %d)\n",
                  n_feasible, min_feasible))
    }
    diagnostics$reason_skipped <- "insufficient_feasible"
    return(list(bounds = bounds, narrowed = FALSE, diagnostics = diagnostics))
  }

  # Determine if we should soften narrowing
  soften <- feasible_rate < soften_threshold
  if (soften) {
    diagnostics$softened <- TRUE
    if (verbose) {
      cat(sprintf("  Softening narrowing: feasible rate %.1f%% < %.1f%% threshold\n",
                  100 * feasible_rate, 100 * soften_threshold))
    }
  }

  # Narrow each parameter
  new_bounds <- bounds
  any_narrowed <- FALSE

  for (param in names(bounds)) {
    if (!param %in% names(feasible)) {
      diagnostics$params_skipped <- c(diagnostics$params_skipped, param)
      next
    }

    values <- feasible[[param]]
    if (all(is.na(values))) {
      diagnostics$params_skipped <- c(diagnostics$params_skipped, param)
      next
    }

    # Current and original widths
    current_lower <- bounds[[param]][1]
    current_upper <- bounds[[param]][2]
    current_width <- current_upper - current_lower

    orig_lower <- original_bounds[[param]][1]
    orig_upper <- original_bounds[[param]][2]
    orig_width <- orig_upper - orig_lower

    # Compute quantile-based range
    q_range <- quantile(values, probs = quantile_range, na.rm = TRUE)
    q_lower <- q_range[1]
    q_upper <- q_range[2]
    q_width <- q_upper - q_lower

    # Apply softening if needed (narrow less aggressively)
    if (soften) {
      # Blend towards current bounds
      q_lower <- soften_factor * q_lower + (1 - soften_factor) * current_lower
      q_upper <- soften_factor * q_upper + (1 - soften_factor) * current_upper
      q_width <- q_upper - q_lower
    }

    # Enforce minimum width
    min_width <- min_width_frac * orig_width
    if (q_width < min_width) {
      # Expand symmetrically to meet minimum width
      center <- (q_lower + q_upper) / 2
      q_lower <- center - min_width / 2
      q_upper <- center + min_width / 2
    }

    # Clamp to original bounds (never expand beyond original)
    q_lower <- max(q_lower, orig_lower)
    q_upper <- min(q_upper, orig_upper)

    # If clamping reduced width below minimum, expand the other direction
    actual_width <- q_upper - q_lower
    if (actual_width < min_width) {
      shortfall <- min_width - actual_width
      # Try to expand on the side that wasn't clamped
      if (q_lower == orig_lower && q_upper < orig_upper) {
        # Lower was clamped, expand upper
        q_upper <- min(q_upper + shortfall, orig_upper)
      } else if (q_upper == orig_upper && q_lower > orig_lower) {
        # Upper was clamped, expand lower
        q_lower <- max(q_lower - shortfall, orig_lower)
      }
      # Note: if both were clamped, we accept the narrower width (can't exceed original bounds)
    }

    # Only update if actually narrower
    if (q_lower > current_lower || q_upper < current_upper) {
      new_bounds[[param]] <- c(q_lower, q_upper)
      any_narrowed <- TRUE
      diagnostics$params_narrowed <- c(diagnostics$params_narrowed, param)

      if (verbose) {
        cat(sprintf("  %s: [%.3f, %.3f] -> [%.3f, %.3f] (%.0f%% of original)\n",
                    param, current_lower, current_upper, q_lower, q_upper,
                    100 * (q_upper - q_lower) / orig_width))
      }
    }
  }

  if (verbose && !any_narrowed) {
    cat("  No parameters narrowed (all within acceptable range)\n")
  }

  list(bounds = new_bounds, narrowed = any_narrowed, diagnostics = diagnostics)
}

#' Filter history for new constraints
#'
#' When adding constraints in later stages, filter history to only include
#' rows that have the required metrics (not NA). This prevents poisoning
#' the GP surrogate with incomplete data.
#'
#' @param history Data frame from previous stage(s)
#' @param new_constraints Named list of new constraints being added
#' @param verbose Logical: print filtering details?
#'
#' @return List with:
#'   - history: filtered history (or NULL if all rows dropped)
#'   - n_original: original row count
#'   - n_retained: retained row count
#'   - metrics_checked: names of metrics that were checked
#'
filter_history_for_new_constraints <- function(history, new_constraints, verbose = TRUE) {

  if (is.null(history) || nrow(history) == 0) {
    return(list(history = NULL, n_original = 0, n_retained = 0, metrics_checked = character()))
  }

  n_original <- nrow(history)
  required_metrics <- names(new_constraints)

  if (length(required_metrics) == 0) {
    return(list(history = history, n_original = n_original,
                n_retained = n_original, metrics_checked = character()))
  }

  # Check which metrics are available
  metrics_present <- intersect(required_metrics, names(history))
  metrics_missing <- setdiff(required_metrics, names(history))

  if (length(metrics_missing) > 0 && verbose) {
    cat(sprintf("  Warning: Constraint metrics not in history columns: %s\n",
                paste(metrics_missing, collapse = ", ")))
    cat("  Will check metrics list-column if available\n")
  }

  # Build mask: TRUE if row has all required metrics (not NA)
  keep_mask <- rep(TRUE, n_original)

  for (metric in required_metrics) {
    if (metric %in% names(history)) {
      # Check column directly
      keep_mask <- keep_mask & !is.na(history[[metric]])
    } else if ("metrics" %in% names(history) && is.list(history$metrics)) {
      # Check metrics list-column
      has_metric <- sapply(history$metrics, function(m) {
        if (is.null(m)) return(FALSE)
        metric %in% names(m) && !is.na(m[[metric]])
      })
      keep_mask <- keep_mask & has_metric
    } else {
      # Metric not available anywhere - drop all rows
      if (verbose) {
        cat(sprintf("  ⚠️  Metric '%s' not found in history - dropping all rows\n", metric))
      }
      keep_mask <- rep(FALSE, n_original)
      break
    }
  }

  filtered <- history[keep_mask, , drop = FALSE]
  n_retained <- nrow(filtered)

  if (verbose) {
    cat(sprintf("  Filtered history for new constraints: %d -> %d rows (%.1f%% retained)\n",
                n_original, n_retained, 100 * n_retained / n_original))
    if (n_retained == 0) {
      cat("  ⚠️  No rows have all required constraint metrics - Stage will use random init\n")
    }
  }

  list(
    history = if (n_retained > 0) filtered else NULL,
    n_original = n_original,
    n_retained = n_retained,
    metrics_checked = required_metrics
  )
}

#' Determine if a stage should be skipped based on dimension reduction and convergence
#'
#' Implements adaptive stage-skipping logic:
#' - Skip if active dimensions <= threshold after dimension reduction
#' - Skip if previous stage converged (based on improvement stagnation)
#'
#' @param active_dims Integer: number of active (non-fixed) dimensions
#' @param dim_threshold Integer: skip if active_dims <= this (default 1)
#' @param prev_stage_history Data frame: history from previous stage
#' @param prev_converged Logical: whether previous stage showed convergence (default FALSE
#' @param objective Character: objective metric name
#' @param improvement_threshold Numeric: relative improvement threshold for convergence (default 1e-3)
#' @param patience Integer: base number of recent batches to check for improvement (default 3).
#'   If `scale_patience_by_dims = TRUE`, this is scaled: min(max(patience, active_dims*3), patience_max)
#' @param scale_patience_by_dims Logical: scale patience window with dimensionality? (default TRUE)
#' @param patience_max Integer: maximum patience when scaling by dims (default 15)
#' @param min_eval_for_early_stop Integer: minimum evaluations required before early stopping allowed (default 15)
#' @param verbose Logical: print skip decision details?
#'
#' @return List with:
#'   - skip: logical, whether to skip the stage
#'   - reason: character, reason for skipping (or NULL if not skipping)
#'   - diagnostics: additional details
#'
should_skip_stage <- function(
  active_dims,
  dim_threshold = 1,
  prev_stage_history = NULL,
  prev_converged = FALSE,
  objective = "EN",
  improvement_threshold = 1e-3,
  patience = 5,
  scale_patience_by_dims = TRUE,
  patience_max = 15,
  min_eval_for_early_stop = 15,
  verbose = TRUE
) {
  # Compute effective patience: scale with dimensionality but cap
  # Formula: min(max(base_patience, active_dims * 3), patience_max)
  effective_patience <- patience
  if (scale_patience_by_dims && active_dims > 0) {
    dim_scaled_patience <- active_dims * 3
    effective_patience <- min(max(patience, dim_scaled_patience), patience_max)
    if (verbose && effective_patience != patience) {
      cat(sprintf("  → Early stopping patience scaled: %d → %d (based on %d active dims)\n",
                  patience, effective_patience, active_dims))
    }
  }

  diagnostics <- list(
    active_dims = active_dims,
    dim_threshold = dim_threshold,
    prev_converged = prev_converged,
    checked_improvement = FALSE,
    best_improvement = NA_real_,
    effective_patience = effective_patience,
    patience_scaled = scale_patience_by_dims && (effective_patience != patience)
  )

  # Check 1: Low dimensionality
  if (active_dims <= dim_threshold) {
    reason <- sprintf("active_dims (%d) <= threshold (%d)", active_dims, dim_threshold)
    if (verbose) {
      cat(sprintf("  → Skipping stage: %s\n", reason))
    }
    return(list(skip = TRUE, reason = reason, diagnostics = diagnostics))
  }

  # Check 2: Previous stage converged
  if (prev_converged) {
    reason <- "previous stage converged"
    if (verbose) {
      cat(sprintf("  → Skipping stage: %s\n", reason))
    }
    return(list(skip = TRUE, reason = reason, diagnostics = diagnostics))
  }

  # Check 3: Check improvement in previous stage history
  if (!is.null(prev_stage_history) && nrow(prev_stage_history) > 0) {
    diagnostics$checked_improvement <- TRUE

    # Require minimum evaluations before early stopping is allowed
    if (nrow(prev_stage_history) < min_eval_for_early_stop) {
      if (verbose) {
        cat(sprintf("  → Early stopping disabled: only %d evals (min required: %d)\n",
                    nrow(prev_stage_history), min_eval_for_early_stop))
      }
      return(list(skip = FALSE, reason = NULL, diagnostics = diagnostics))
    }

    # Get feasible designs
    feasible <- prev_stage_history[prev_stage_history$feasible == TRUE, , drop = FALSE]

    if (nrow(feasible) >= effective_patience + 1) {
      # Get objective values (sorted by iteration/order)
      if ("iter" %in% names(feasible)) {
        feasible <- feasible[order(feasible$iter), ]
      }

      obj_col <- if (objective %in% names(feasible)) objective else "objective"
      if (obj_col %in% names(feasible)) {
        obj_values <- feasible[[obj_col]]
        obj_values <- obj_values[!is.na(obj_values)]

        if (length(obj_values) >= effective_patience + 1) {
          # Check improvement in last 'effective_patience' evaluations
          n <- length(obj_values)
          recent <- obj_values[(n - effective_patience + 1):n]
          earlier <- obj_values[(n - effective_patience):(n - 1)]

          # Best improvement in recent window
          best_recent <- min(recent)
          best_earlier <- min(earlier)

          # Compute relative improvement (works for any objective including zero/negative)
          # Only skip division if best_earlier is exactly zero
          if (best_earlier != 0) {
            rel_improvement <- (best_earlier - best_recent) / abs(best_earlier)
            diagnostics$best_improvement <- rel_improvement

            if (rel_improvement < improvement_threshold) {
              reason <- sprintf("no improvement in last %d evaluations (%.2e < %.2e threshold)",
                               effective_patience, rel_improvement, improvement_threshold)
              if (verbose) {
                cat(sprintf("  → Skipping stage: %s\n", reason))
              }
              return(list(skip = TRUE, reason = reason, diagnostics = diagnostics))
            }
          } else if (best_recent == best_earlier) {
            # Both are zero - stagnation
            diagnostics$best_improvement <- 0
            reason <- sprintf("no improvement in last %d evaluations (stagnant at zero)",
                             effective_patience)
            if (verbose) {
              cat(sprintf("  → Skipping stage: %s\n", reason))
            }
            return(list(skip = TRUE, reason = reason, diagnostics = diagnostics))
          }
        }
      }
    }
  }

  if (verbose) {
    cat("  → Proceeding with stage (no skip conditions met)\n")
  }

  list(skip = FALSE, reason = NULL, diagnostics = diagnostics)
}

#' Check if stage has converged based on recent history
#'
#' @param history Data frame: stage history
#' @param objective Character: objective metric name
#' @param patience Integer: number of batches to check (default 3)
#' @param improvement_threshold Numeric: relative improvement threshold (default 1e-3)
#' @param acq_flatline_threshold Numeric: acquisition flatline threshold (default NULL = disabled)
#'
#' @return List with:
#'   - converged: logical
#'   - reason: character or NULL
#'   - best_objective: best feasible objective value
#'
# ============================================================================
# HISTORY AUGMENTATION FOR INSUFFICIENT WARM-START
# ============================================================================

#' Augment insufficient history with random designs
#'
#' Instead of clearing history when there aren't enough points for GP fitting,
#' this function PRESERVES existing evaluations and generates placeholder rows
#' with random designs to reach the minimum required points.
#'
#' The placeholder rows have:
#' - Random parameter values within bounds
#' - objective = NA (will trigger fresh evaluation by bo_calibrate)
#' - feasible = FALSE (conservative default)
#' - All required list-columns (theta, unit_x, metrics, variance)
#'
#' bo_calibrate will evaluate these placeholder designs in its first batch,
#' effectively augmenting the initial exploration while retaining valuable
#' information from previous stage evaluations.
#'
#' @param history Data frame of existing evaluations (possibly insufficient)
#' @param bounds Named list of parameter bounds (each element: c(lower, upper))
#' @param min_points Integer: minimum points needed for GP fitting
#' @param objective Character: objective metric name
#' @param constraint_names Character vector: constraint metric names
#' @param seed Integer: RNG seed for reproducibility
#' @param verbose Logical: print augmentation details?
#'
#' @return Augmented data frame with >= min_points rows, or NULL if history is empty
#'
augment_history_with_random_designs <- function(
  history,
  bounds,
  min_points,
  objective = "EN",
  constraint_names = NULL,
  seed = NULL,
  verbose = TRUE
) {
  # Handle empty history
  if (is.null(history) || nrow(history) == 0) {
    if (verbose) {
      cat("  augment_history: No existing history to augment, returning NULL\n")
    }
    return(NULL)
  }

  n_existing <- nrow(history)
  n_needed <- min_points - n_existing

  # No augmentation needed

  if (n_needed <= 0) {
    if (verbose) {
      cat(sprintf("  augment_history: %d existing >= %d needed, no augmentation required\n",
                  n_existing, min_points))
    }
    return(history)
  }

  if (verbose) {
    cat(sprintf("  ✓ Augmenting history: %d existing + %d random = %d points (min=%d)\n",
                n_existing, n_needed, n_existing + n_needed, min_points))
  }

  # Set seed for reproducibility
  if (!is.null(seed)) {
    set.seed(seed)
  }

  param_names <- names(bounds)
  n_params <- length(param_names)

  # Generate random designs using Latin Hypercube Sampling for better coverage
  # Fall back to uniform random if lhs not available
  random_designs <- tryCatch({
    if (requireNamespace("lhs", quietly = TRUE)) {
      lhs_sample <- lhs::randomLHS(n_needed, n_params)
      # Scale from [0,1] to actual bounds
      design_matrix <- matrix(0, nrow = n_needed, ncol = n_params)
      for (i in seq_len(n_params)) {
        p <- param_names[i]
        lower <- bounds[[p]][1]
        upper <- bounds[[p]][2]
        design_matrix[, i] <- lower + lhs_sample[, i] * (upper - lower)
      }
      design_matrix
    } else {
      # Fallback to uniform random
      design_matrix <- matrix(0, nrow = n_needed, ncol = n_params)
      for (i in seq_len(n_params)) {
        p <- param_names[i]
        lower <- bounds[[p]][1]
        upper <- bounds[[p]][2]
        design_matrix[, i] <- runif(n_needed, lower, upper)
      }
      design_matrix
    }
  }, error = function(e) {
    # Final fallback
    design_matrix <- matrix(0, nrow = n_needed, ncol = n_params)
    for (i in seq_len(n_params)) {
      p <- param_names[i]
      lower <- bounds[[p]][1]
      upper <- bounds[[p]][2]
      design_matrix[, i] <- runif(n_needed, lower, upper)
    }
    design_matrix
  })

  # Create placeholder data frame
  placeholder_rows <- data.frame(matrix(nrow = n_needed, ncol = 0))

  # Add parameter columns
  for (i in seq_len(n_params)) {
    placeholder_rows[[param_names[i]]] <- random_designs[, i]
  }

  # Add scalar columns with placeholder values
  # objective = NA signals that these need evaluation
  placeholder_rows$objective <- NA_real_
  placeholder_rows$feasible <- FALSE
  placeholder_rows$fidelity <- "low"
  placeholder_rows$n_rep <- 0L  # 0 indicates not yet evaluated
  placeholder_rows$iter <- -1L  # -1 indicates augmented/placeholder
  placeholder_rows$eval_id <- seq(from = max(history$eval_id, na.rm = TRUE) + 1,
                                   length.out = n_needed)

  # Create theta list-column
  theta_list <- vector("list", n_needed)
  for (i in seq_len(n_needed)) {
    theta_i <- as.numeric(placeholder_rows[i, param_names])
    names(theta_i) <- param_names
    theta_list[[i]] <- theta_i
  }
  placeholder_rows$theta <- theta_list

  # Create unit_x list-column (scaled to [0,1])
  unit_x_list <- vector("list", n_needed)
  for (i in seq_len(n_needed)) {
    theta_i <- theta_list[[i]]
    unit_i <- numeric(n_params)
    names(unit_i) <- param_names
    for (p in param_names) {
      lower <- bounds[[p]][1]
      upper <- bounds[[p]][2]
      if (upper > lower) {
        unit_i[p] <- (theta_i[p] - lower) / (upper - lower)
      } else {
        unit_i[p] <- 0.5
      }
    }
    unit_x_list[[i]] <- unit_i
  }
  placeholder_rows$unit_x <- unit_x_list

  # Create theta_id for deduplication
  placeholder_rows$theta_id <- sapply(unit_x_list, function(u) {
    paste(sprintf("%.4f", u), collapse = "_")
  })

  # Create empty metrics list-column
  required_metrics <- unique(c(objective, constraint_names))
  required_metrics <- required_metrics[!is.na(required_metrics)]

  metrics_list <- vector("list", n_needed)
  for (i in seq_len(n_needed)) {
    metrics_i <- rep(NA_real_, length(required_metrics))
    names(metrics_i) <- required_metrics
    metrics_list[[i]] <- metrics_i
  }
  placeholder_rows$metrics <- metrics_list

  # Create empty variance list-column
  variance_list <- vector("list", n_needed)
  for (i in seq_len(n_needed)) {
    var_i <- rep(NA_real_, length(required_metrics))
    names(var_i) <- required_metrics
    variance_list[[i]] <- var_i
  }
  placeholder_rows$variance <- variance_list

  # Combine with existing history using bind_rows (handles column mismatches)
  augmented <- dplyr::bind_rows(history, tibble::as_tibble(placeholder_rows))

  if (verbose) {
    n_feasible_existing <- sum(history$feasible, na.rm = TRUE)
    cat(sprintf("    Preserved %d feasible designs from previous stage\n", n_feasible_existing))
  }

  augmented
}

#' Augment history by evaluating random designs
#'
#' When there aren't enough points for GP fitting, this function:
#' 1. Generates random designs using Latin Hypercube Sampling
#' 2. Evaluates each design with the wrapper at specified fidelity
#' 3. Formats results into proper history schema
#' 4. Appends to existing history
#'
#' This preserves valuable feasible designs from previous stages while
#' adding enough points to enable GP fitting.
#'
#' @param history Data frame of existing evaluations
#' @param wrapper Function: simulator wrapper with signature function(theta, fidelity, seed, ...)
#' @param bounds Named list of parameter bounds (each element: c(lower, upper))
#' @param n_augment Integer: number of random designs to evaluate
#' @param fidelity Character: fidelity level for evaluations (default "low")
#' @param objective Character: objective metric name
#' @param constraint_names Character vector: constraint metric names
#' @param seed Integer: RNG seed for reproducibility
#' @param verbose Logical: print progress
#'
#' @return Augmented data frame with n_augment additional evaluated rows
#'
augment_with_evaluated_designs <- function(
  history,
  wrapper,
  bounds,
  n_augment,
  fidelity = "low",
  objective = "EN",
  constraint_names = NULL,
  seed = NULL,
  verbose = TRUE
) {
  if (n_augment <= 0) {
    return(history)
  }

  if (verbose) {
    cat(sprintf("    Evaluating %d random designs at %s fidelity...\n", n_augment, fidelity))
  }

  # Set seed for reproducibility
  if (!is.null(seed)) {
    set.seed(seed)
  }

  param_names <- names(bounds)
  n_params <- length(param_names)

  # Generate random designs using Latin Hypercube Sampling
  random_designs <- tryCatch({
    if (requireNamespace("lhs", quietly = TRUE)) {
      lhs_sample <- lhs::randomLHS(n_augment, n_params)
      design_matrix <- matrix(0, nrow = n_augment, ncol = n_params)
      for (i in seq_len(n_params)) {
        p <- param_names[i]
        lower <- bounds[[p]][1]
        upper <- bounds[[p]][2]
        design_matrix[, i] <- lower + lhs_sample[, i] * (upper - lower)
      }
      design_matrix
    } else {
      design_matrix <- matrix(0, nrow = n_augment, ncol = n_params)
      for (i in seq_len(n_params)) {
        p <- param_names[i]
        lower <- bounds[[p]][1]
        upper <- bounds[[p]][2]
        design_matrix[, i] <- runif(n_augment, lower, upper)
      }
      design_matrix
    }
  }, error = function(e) {
    design_matrix <- matrix(0, nrow = n_augment, ncol = n_params)
    for (i in seq_len(n_params)) {
      p <- param_names[i]
      lower <- bounds[[p]][1]
      upper <- bounds[[p]][2]
      design_matrix[, i] <- runif(n_augment, lower, upper)
    }
    design_matrix
  })

  # Evaluate each design
  new_rows <- list()
  max_eval_id <- if (!is.null(history) && nrow(history) > 0) {
    max(history$eval_id, na.rm = TRUE)
  } else {
    0
  }

  for (i in seq_len(n_augment)) {
    # Build theta
    theta <- as.list(random_designs[i, ])
    names(theta) <- param_names

    # Evaluate with wrapper
    eval_seed <- if (!is.null(seed)) seed + i * 1000 else NULL
    result <- tryCatch({
      wrapper(theta, fidelity = fidelity, seed = eval_seed)
    }, error = function(e) {
      if (verbose) {
        cat(sprintf("      Design %d evaluation failed: %s\n", i, e$message))
      }
      NULL
    })

    if (is.null(result)) next

    # Create history row
    row <- data.frame(
      iter = -1L,  # -1 indicates augmentation
      eval_id = max_eval_id + i,
      fidelity = fidelity,
      n_rep = if ("n_rep" %in% names(result)) result["n_rep"] else 200L,
      stringsAsFactors = FALSE
    )

    # Add parameter columns
    for (p in param_names) {
      row[[p]] <- theta[[p]]
    }

    # Add objective
    if (objective %in% names(result)) {
      row$objective <- result[[objective]]
    } else if ("EN" %in% names(result)) {
      row$objective <- result[["EN"]]
    } else {
      row$objective <- NA_real_
    }

    # Check feasibility against constraints
    row$feasible <- TRUE
    if (!is.null(constraint_names)) {
      for (cn in constraint_names) {
        if (cn %in% names(result)) {
          row[[cn]] <- result[[cn]]
        }
      }
      # Note: feasibility check would need constraint specs, so leave as TRUE
      # bo_calibrate will recompute feasibility anyway
    }

    # Add all metrics from result
    for (mn in names(result)) {
      if (!mn %in% names(row)) {
        row[[mn]] <- result[[mn]]
      }
    }

    # Create list columns
    theta_vec <- unlist(theta)
    names(theta_vec) <- param_names
    row$theta <- list(theta_vec)

    # Create unit_x
    unit_x <- numeric(n_params)
    names(unit_x) <- param_names
    for (p in param_names) {
      lower <- bounds[[p]][1]
      upper <- bounds[[p]][2]
      if (upper > lower) {
        unit_x[p] <- (theta[[p]] - lower) / (upper - lower)
      } else {
        unit_x[p] <- 0.5
      }
    }
    row$unit_x <- list(unit_x)

    # Create theta_id
    row$theta_id <- paste(sprintf("%.4f", unit_x), collapse = "_")

    # Create metrics list
    metrics <- as.numeric(result)
    names(metrics) <- names(result)
    row$metrics <- list(metrics)

    # Create variance list (estimate from MC)
    n_rep <- if (!is.null(result["n_rep"])) result["n_rep"] else 200
    variance <- sapply(names(result), function(m) {
      val <- result[[m]]
      if (is.na(val) || is.null(val)) return(NA_real_)
      if (val >= 0 && val <= 1) {
        max(val * (1 - val) / n_rep, 1e-6)
      } else {
        1e-4
      }
    })
    row$variance <- list(variance)

    new_rows[[length(new_rows) + 1]] <- row
  }

  if (length(new_rows) == 0) {
    if (verbose) {
      cat("      ⚠️  All augmentation evaluations failed\n")
    }
    return(history)
  }

  # Combine new rows
  new_df <- dplyr::bind_rows(new_rows)

  if (verbose) {
    n_feasible_new <- sum(new_df$objective >= 0, na.rm = TRUE)  # Rough feasibility proxy
    cat(sprintf("      Evaluated %d designs (best objective: %.2f)\n",
                nrow(new_df),
                min(new_df$objective, na.rm = TRUE)))
  }

  # Append to history
  augmented <- dplyr::bind_rows(history, new_df)

  if (verbose) {
    cat(sprintf("    Augmented history: %d total rows (%d from previous + %d new)\n",
                nrow(augmented),
                if (!is.null(history)) nrow(history) else 0,
                nrow(new_df)))
  }

  augmented
}

check_stage_convergence <- function(
  history,
  objective = "EN",
  patience = 3,
  improvement_threshold = 1e-3,
  acq_flatline_threshold = NULL
) {

  if (is.null(history) || nrow(history) == 0) {
    return(list(converged = FALSE, reason = NULL, best_objective = NA_real_))
  }

  feasible <- history[history$feasible == TRUE, , drop = FALSE]
  if (nrow(feasible) == 0) {
    return(list(converged = FALSE, reason = NULL, best_objective = NA_real_))
  }

  obj_col <- if (objective %in% names(feasible)) objective else "objective"
  if (!obj_col %in% names(feasible)) {
    return(list(converged = FALSE, reason = NULL, best_objective = NA_real_))
  }

  obj_values <- feasible[[obj_col]]
  obj_values <- obj_values[!is.na(obj_values)]

  # Guard: all objective values are NA
  if (length(obj_values) == 0) {
    return(list(converged = FALSE, reason = NULL, best_objective = NA_real_))
  }

  best_objective <- min(obj_values)

  if (length(obj_values) < patience + 1) {
    return(list(converged = FALSE, reason = NULL, best_objective = best_objective))
  }

  # Check improvement stagnation
  n <- length(obj_values)
  cummin_obj <- cummin(obj_values)

  # Improvement in last 'patience' steps
  recent_best <- cummin_obj[n]
  earlier_best <- cummin_obj[n - patience]

  # Compute relative improvement (works for any objective including zero/negative)
  # Only skip division if earlier_best is exactly zero
  if (earlier_best != 0) {
    rel_improvement <- (earlier_best - recent_best) / abs(earlier_best)

    if (rel_improvement < improvement_threshold) {
      return(list(
        converged = TRUE,
        reason = sprintf("improvement stagnation (%.2e < %.2e)", rel_improvement, improvement_threshold),
        best_objective = best_objective
      ))
    }
  } else if (recent_best == earlier_best) {
    # Both are zero - stagnation
    return(list(
      converged = TRUE,
      reason = sprintf("improvement stagnation (no change from zero)"),
      best_objective = best_objective
    ))
  }

  # Check acquisition flatline (if available and threshold set)
  if (!is.null(acq_flatline_threshold) && "acq_score" %in% names(history)) {
    recent_acq <- tail(history$acq_score, patience)
    recent_acq <- recent_acq[!is.na(recent_acq)]

    if (length(recent_acq) >= patience && all(recent_acq < acq_flatline_threshold)) {
      return(list(
        converged = TRUE,
        reason = sprintf("acquisition flatline (max=%.2e < %.2e)", max(recent_acq), acq_flatline_threshold),
        best_objective = best_objective
      ))
    }
  }

  list(converged = FALSE, reason = NULL, best_objective = best_objective)
}
