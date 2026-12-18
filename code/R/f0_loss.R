# f0_loss.R -- the BATON search loss (weighted_EN_N) of the F0 objective, as a standalone function.
#
# Transcribes the weighted objective of scripts/sim_fun_evolveTrial_unified.R (lines 439-527 at commit
# 1863cecb, the F0 code of every corrected-model search and certification): EN = w_null E0[N] + w_alt
# E1[N]; both EN and N_max are normalized by the fixed normalization bounds of the search (from
# R/scenario_parser.R lines 548-555, stage-1 total_n bounds, EN bounds 0.3 and 0.8 times them) and
# clamped to [0, 1]; the weighted sum is mapped back to the N_max range when w_N > w_EN and to the EN
# range otherwise. f0_lnorm() returns the normalized weighted sum before the back-scaling, which is the
# scale on which criteria with different back-scalings can be compared. Callers check the transcription
# by reproducing recorded weighted_EN_N values. Base R.

f0_lnorm <- function(N_max, E0N, E1N, w_N, w_EN, w_null, w_alt, nb) {
  EN <- w_null * E0N + w_alt * E1N
  en <- pmax(0, pmin(1, (EN - nb$bounds_EN_min) / (nb$bounds_EN_max - nb$bounds_EN_min)))
  nn <- pmax(0, pmin(1, (N_max - nb$bounds_total_n_min) / (nb$bounds_total_n_max - nb$bounds_total_n_min)))
  w_EN * en + w_N * nn
}

f0_weighted_EN_N <- function(N_max, E0N, E1N, w_N, w_EN, w_null, w_alt, nb) {
  l <- f0_lnorm(N_max, E0N, E1N, w_N, w_EN, w_null, w_alt, nb)
  if (w_N > w_EN) l * (nb$bounds_total_n_max - nb$bounds_total_n_min) + nb$bounds_total_n_min
  else l * (nb$bounds_EN_max - nb$bounds_EN_min) + nb$bounds_EN_min
}
