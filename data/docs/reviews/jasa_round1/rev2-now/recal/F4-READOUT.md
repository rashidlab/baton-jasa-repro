# Stage II F4-R certification readout (recalibrated seamless designs; all five constraints in the family)

F4: m = 20, alpha = 0.05/20 = 0.0025000, exact one-sided Clopper-Pearson on pooled counts (seeds 48001-48005 x 10000 per check).
Certified iff power LL >= 0.80, type I UL <= 0.10, between-arm type I UL <= 0.10, Pr(convert | H1) LL >= 0.50 and Pr(convert | H0) UL <= 0.10, all at alpha 0.05/20 (columns Pc_H1_LL, Pc_H0_UL). Pointwise one-sided 95% limits (Pc_H1_LL95, Pc_H0_UL95) and Pr(convert | H0) against 0.50 are also reported.
Philosophies without a selected design (failed searches) are listed in SELECT-READOUT.md; m stays 20.

| philosophy | N_max | verdict | n | power | power_LL | type1 | type1_UL | t1b | t1b_UL | Pc_H1 | Pc_H1_LL | Pc_H1_LL95 | Pc_H0_UL | Pc_H0 | Pc_H0_UL95 | Pc_H0_le_0.10 | Pc_H0_le_0.50 | E0N | E0N_mcse | E1N | E1N_mcse | note |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| minimax |  76 | certified | 50000 | 0.8448 | 0.8402 | 0.0784 | 0.0818 | 0.0667 | 0.0699 | 0.5874 | 0.5812405 | 0.5838 | 0.03274240 | 0.0305 | 0.0318 | TRUE | TRUE | 57.31 | 0.05 | 65.51 | 0.03 |  |
| H0 |  98 | certified | 50000 | 0.8458 | 0.8412 | 0.0645 | 0.0676 | 0.0515 | 0.0543 | 0.5658 | 0.5595808 | 0.5622 | 0.02380145 | 0.0219 | 0.0230 | TRUE | TRUE | 54.10 | 0.04 | 67.14 | 0.04 |  |
| balanced | 132 | certified | 50000 | 0.8222 | 0.8174 | 0.0865 | 0.0901 | 0.0748 | 0.0782 | 0.6368 | 0.6306976 | 0.6332 | 0.04200711 | 0.0395 | 0.0410 | TRUE | TRUE | 51.77 | 0.03 | 65.02 | 0.02 |  |
| H1 | 132 | certified | 50000 | 0.8215 | 0.8166 | 0.0787 | 0.0822 | 0.0595 | 0.0626 | 0.6018 | 0.5956136 | 0.5982 | 0.03648215 | 0.0341 | 0.0355 | TRUE | TRUE | 57.34 | 0.05 | 65.56 | 0.03 |  |
