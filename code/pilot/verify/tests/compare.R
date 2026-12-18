# compare.R -- one check between two local case outputs. Prints PASS/FAIL and exits 0/1.
#   Rscript compare.R identical|different|frozen_fields <a.rds> <b.rds>    (M4 case .rds or M1 result.rds)
#   Rscript compare.R m4wiring <case.rds> <off|on|default>                switch log + worker probe values
#   Rscript compare.R m4pair <on.rds> <off.rds>                           zero non-admin censoring off, >0 on;
#                                                                          aligned-start trials; events check
a <- commandArgs(TRUE); M <- a[1]
r <- function(f) { x <- readRDS(f); x$res }
out <- function(ok, msg) { cat(if (isTRUE(ok)) "PASS" else "FAIL", msg, "\n"); quit(status = if (isTRUE(ok)) 0 else 1) }
lab <- function(f) basename(dirname(f)) %in% c("", ".")
nm <- function(f) if (basename(f) == "result.rds") basename(dirname(f)) else sub("\\.rds$", "", basename(f))
if (M == "identical") out(identical(r(a[2]), r(a[3])), sprintf("identical(%s, %s)", nm(a[2]), nm(a[3])))
if (M == "different") out(!identical(r(a[2]), r(a[3])), sprintf("differs (positive control): %s vs %s", nm(a[2]), nm(a[3])))
if (M == "frozen_fields") { x <- r(a[2]); y <- r(a[3])
  y2 <- y; y2$event_model <- NULL
  out(identical(y2, x) && identical(setdiff(names(y), names(x)), "event_model") && identical(y$event_model, "exponential"),
      sprintf("frozen fields identical, only echo added: %s vs %s", nm(a[2]), nm(a[3]))) }
if (M == "m4wiring") { x <- readRDS(a[2]); sw <- a[3]
  want_pass <- switch(sw, off = "FALSE", on = "TRUE", default = "absent"); want_probe <- if (sw == "off") "FALSE" else "TRUE"
  out(nrow(x$log) >= 1 && all(x$log$passed == want_pass) && nrow(x$probe) >= 2 && all(x$probe$value == want_probe),
      sprintf("switch %s: passed %s in %d call(s); %d worker probe(s) saw %s (%s)", sw, want_pass, nrow(x$log), nrow(x$probe), want_probe, nm(a[2]))) }
if (M == "m4pair") {
  A <- readRDS(a[2])$trials; B <- readRDS(a[3])$trials
  ta <- A$T[order(A$T$hyp, A$T$sim), ]; tb <- B$T[order(B$T$hyp, B$T$sim), ]
  al <- ta$rng0 == tb$rng0; first <- !duplicated(paste(ta$hyp, ta$chunk))
  viol <- 0L; ncmp <- 0L
  for (j in which(al)) { sa <- A$S[A$S$key == ta$key[j], ]; sb <- B$S[B$S$key == tb$key[j], ]; kk <- intersect(sa$k, sb$k)
    sa <- sa[match(kk, sa$k), ]; sb <- sb[match(kk, sb$k), ]; ali <- cumprod(sa$rng == sb$rng & sa$time == sb$time) == 1
    ncmp <- ncmp + sum(ali); viol <- viol + sum(ali & (sa$n != sb$n | sb$events < sa$events)) }
  ok <- sum(B$S$nonadmin) == 0 && sum(A$S$nonadmin) > 0 && all(al[first]) && ncmp > 0 && viol == 0 && identical(ta$sim, tb$sim)
  out(ok, sprintf("T-R4 pairing %s: non-admin censored off %d (on %d); chunk-first trials aligned %d/%d; aligned-start %d/%d; events check %d analyses, %d violations",
                  nm(a[3]), sum(B$S$nonadmin), sum(A$S$nonadmin), sum(al[first]), sum(first), sum(al), length(al), ncmp, viol)) }
stop("unknown mode")
