# Stage II recalibrated seamless designs (Scenario B, Weibull model)

Copied 2026-10-21 from the shared university cluster output tree `~/pilot_r1/recal_stageII/` after
`sha256sum -c SHA256SUMS` passed. These files feed Web Appendix H.3 to H.5, Web Appendix F.6
(family F4-R), Web Appendix I.2 and the main-text Section 3.4 sentences on the seamless family.
Committed readouts: `docs/reviews/jasa_round1/rev2-now/recal/F4-READOUT.md` and `SELECT-READOUT.md`.

## Provenance

- Harness: commit 6d6fa5bf (Stage II search harness, rulings 21j/21k: four BATON 0.4.0 searches,
  warm start = all 300 Stage I Weibull evaluations, frozen selection, certification seeds
  48001-48005) and commit 86a14e9a (family F4-R fixed before certification, ruling 21n: m = 20,
  all five seamless constraints, exact one-sided Clopper-Pearson at alpha 0.05/20).
- Search: BATON 0.4.0, F0 evaluator at 1863cecb, BO_LOW_REPS 3000, BO_HIGH_REPS 10000,
  BO_BUDGET_S1 700 (warm start included), buffer 0.02, gate tiers 5,5, min_stop 10,
  BATON_DISABLE_KSNAP=1. Search seeds: minimax 50001, H0 51001, balanced 52001, H1 53001.
- Simulator: evolveTrial 422eb40 plus the hybrid Weibull patch (branch verify/hybrid-weibull,
  version 0.0.0.9001.1, patch md5 d12a0e20901ab56f23b675ea91ed56e9, switch md5
  3d6767acdccd845b0ce1dcb164cb6a1d), Weibull shape 1.3, seamless timing.
- Certification: seeds 48001-48005, R = 10,000 per seed and hypothesis (n = 50,000 pooled).

## Files (md5)

| File | Source in `~/pilot_r1/recal_stageII/` | md5 |
|---|---|---|
| `f4_recal.csv` | `readout_rcert1/f4_recal.csv` (pooled certification, limits at alpha 0.05/20) | 27ea4d871a8832e85aac9bf7a26f8f19 |
| `selected.csv` | `select_rsrch1/selected.csv` (frozen selection, full design vectors, gate values) | b741dc0b316aec3bb81435c0a333f3da |
| `cert_design.csv` | `select_rsrch1/cert_design.csv` (20 certification rows) | 250961428efa6a687a782b0e2f3257c9 |
| `certify_{1..4}_rows.csv` | `rcert1/certify_{1..4}/rows.csv` (per-seed certification rows) | c742445e578746d59ebfa8dc8c8b654e, a307854fcad74d17105eddc9aa6901b4, ab214951e6b27a8228e4e9010c4c3e17, 0484e21095047e556b072acd55430671 |
| `search_{i}_cohortB_hybrid_*_summary.csv` | `rsrch1/search_{i}/f0_out/*_summary.csv` (F0 stage timers and evaluation counts) | 3aafd06ebde3b09be56159f981415bfd, 356ee7ee195f62702285707d2410f51e, 59970d0d6532992fe8c5766f96bbc54b, ae9c743ccc28b6be423e074f6ef4de37 |
| `search_{i}_manifest.txt` | `rsrch1/search_{i}/manifest.txt` | f6945c69c41a9f0267585cfbb86a1775, 4e53a22b65c1e4fb9735dbb512b76fd8, 756d295d170500bd393a317ab3013e6a, 8d5c60707d1517c3e64af4fc6eca78c6 |
| `seamless_recal_summary.csv` | written by `scripts/create_fig5_seamless_design.R --recal results/recal_stageII` | (derived) |

`results/*` is gitignored. These files must be added with `git add -f`, as the other tracked result
directories were.
