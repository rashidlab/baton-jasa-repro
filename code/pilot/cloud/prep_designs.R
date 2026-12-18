# prep_designs.R -- rebuild the P6 staging record (designs_reported.rds, the shared university cluster md5 b46b598ebd47f6854ac8b1e7ee2591ba)
# from a the shared university cluster designs_verify.rds, which verify_m4_run.R wrote from it by replacing only the seeds column.
#   Rscript prep_designs.R <the shared university cluster designs_verify.rds> <out designs_reported.rds>
# Prints the md5 of the rebuilt file and whether it equals the shared university cluster staging md5. Equality is not required: the
# binding check is that the designs_verify.rds the cloud run writes is identical() to the shared university cluster one
# (compare_equiv.R), i.e. p6rep.R reads the same object on both platforms.
a <- commandArgs(TRUE)
DZ <- readRDS(a[1])
fr <- DZ$frozen_rows
if (!all(c("scenario_id", "seed") %in% names(fr))) stop("frozen_rows lacks scenario_id/seed columns")
DZ$designs$seeds <- vapply(DZ$designs$sid, function(s) paste(sort(unique(fr$seed[fr$scenario_id == s])), collapse = ","), "", USE.NAMES = FALSE)
saveRDS(DZ, a[2])
md5 <- unname(tools::md5sum(a[2]))
cat(sprintf("rebuilt %s md5 %s (the shared university cluster staging record b46b598ebd47f6854ac8b1e7ee2591ba: %s)\n", a[2], md5,
            if (md5 == "b46b598ebd47f6854ac8b1e7ee2591ba") "EQUAL" else "differs; identity is checked on designs_verify.rds"))
cat(md5, "\n", file = paste0(a[2], ".md5"))
