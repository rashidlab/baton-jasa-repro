# Copyright (c) 2026. For not-for-profit research and educational use only; all
# other rights reserved. See the LICENSE file for full terms.

# analyze_constraint_coverage.R
# Empirical analysis of constraint satisfaction for reviewer response

library(dplyr)
library(tidyr)

cat("=== Constraint Coverage Analysis ===\n\n")

# Collect all best design results
results <- data.frame()

# Single-arm production results
sa_files <- list.files("results/production_singlearm", pattern = "_best_design.csv", full.names = TRUE)
for (f in sa_files) {
  df <- tryCatch(read.csv(f), error = function(e) NULL)
  if (!is.null(df) && nrow(df) > 0 && "value" %in% names(df)) {
    power_val <- df$value[df$parameter == "power"]
    type1_val <- df$value[df$parameter == "type1"]
    if (length(power_val) > 0 && length(type1_val) > 0) {
      results <- rbind(results, data.frame(
        source = "single_arm",
        design = gsub("_best_design.csv", "", basename(f)),
        power = as.numeric(as.character(power_val[1])),
        type1 = as.numeric(as.character(type1_val[1]))
      ))
    }
  }
}

# Multi-arm production results
ma_files <- list.files("results/multiarm_run", pattern = "_best_design.csv", full.names = TRUE)
for (f in ma_files) {
  df <- tryCatch(read.csv(f), error = function(e) NULL)
  if (!is.null(df) && nrow(df) > 0 && "value" %in% names(df)) {
    power_val <- df$value[df$parameter == "power"]
    type1_val <- df$value[df$parameter == "type1"]
    if (length(power_val) > 0 && length(type1_val) > 0) {
      results <- rbind(results, data.frame(
        source = "multi_arm",
        design = gsub("_best_design.csv", "", basename(f)),
        power = as.numeric(as.character(power_val[1])),
        type1 = as.numeric(as.character(type1_val[1]))
      ))
    }
  }
}

cat("Found", nrow(results), "designs with results\n\n")

if (nrow(results) > 0) {
  # Calculate constraint satisfaction
  results$power_satisfied <- results$power >= 0.80
  results$type1_satisfied <- results$type1 <= 0.10
  results$both_satisfied <- results$power_satisfied & results$type1_satisfied
  results$power_margin <- results$power - 0.80
  results$type1_margin <- 0.10 - results$type1

  cat("Individual Design Results:\n")
  print(results[, c("source", "design", "power", "type1", "both_satisfied")])

  cat("\n\nCoverage Summary by Source:\n")
  for (src in unique(results$source)) {
    subset_df <- results[results$source == src, ]
    cat(sprintf("\n%s (n=%d):\n", src, nrow(subset_df)))
    cat(sprintf("  Power coverage: %.1f%%\n", 100 * mean(subset_df$power_satisfied)))
    cat(sprintf("  Type I coverage: %.1f%%\n", 100 * mean(subset_df$type1_satisfied)))
    cat(sprintf("  Joint coverage: %.1f%%\n", 100 * mean(subset_df$both_satisfied)))
  }

  cat("\n\nOverall Coverage:\n")
  cat(sprintf("  n = %d designs\n", nrow(results)))
  cat(sprintf("  Power ≥ 0.80: %.1f%%\n", 100 * mean(results$power_satisfied)))
  cat(sprintf("  Type I ≤ 0.10: %.1f%%\n", 100 * mean(results$type1_satisfied)))
  cat(sprintf("  Both satisfied: %.1f%%\n", 100 * mean(results$both_satisfied)))

  cat("\n\nCorrelation between Power and Type I estimates:\n")
  if (nrow(results) >= 3) {
    cor_test <- cor.test(results$power, results$type1)
    cat(sprintf("Pearson r = %.3f (p = %.4f)\n", cor_test$estimate, cor_test$p.value))
  }

  cat("\n\nMargin Analysis (how close to boundary):\n")
  cat(sprintf("  Power margin: mean = %.3f, SD = %.3f\n", mean(results$power_margin), sd(results$power_margin)))
  cat(sprintf("  Type I margin: mean = %.3f, SD = %.3f\n", mean(results$type1_margin), sd(results$type1_margin)))

  # Save results
  write.csv(results, "results/constraint_coverage_analysis.csv", row.names = FALSE)
  cat("\n\nResults saved to results/constraint_coverage_analysis.csv\n")
}
