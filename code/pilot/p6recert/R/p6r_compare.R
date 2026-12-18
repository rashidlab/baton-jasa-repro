# p6r_compare.R -- dry-run comparisons of two P6 recert rows (same design, seed, R): identical() of the raw F0
# wrapper output and the differences in the main outputs.  Rscript p6r_compare.R <row_a.rds> <row_b.rds> <label>
a <- commandArgs(TRUE); A <- readRDS(a[1]); B <- readRDS(a[2])
for (k in c("design_id", "seed", "R")) if (!identical(A$row[[k]], B$row[[k]])) stop("rows differ in ", k)
v <- c("power", "type1", "objective", "EN_null", "EN_alt", "PET_fut_null", "PET_fut_alt", "PET_eff_null", "PET_eff_alt")
same <- identical(A$res, B$res)
cat(sprintf("%s: %s seed %d R %d | %s (%s) vs %s (%s) | identical(raw output) = %s\n", a[3], A$row$design_id, A$row$seed, A$row$R,
            A$row$mode, A$row$instrument, B$row$mode, B$row$instrument, same))
print(data.frame(metric = v, a = unlist(A$row[v]), b = unlist(B$row[v]), diff = unlist(A$row[v]) - unlist(B$row[v])), row.names = FALSE)
