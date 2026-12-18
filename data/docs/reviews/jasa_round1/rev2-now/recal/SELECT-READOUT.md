# Stage II frozen selection

Written 2026-10-21 17:59 EDT, before any certification job. Gate = F0 top-10 re-screen at R 10,000 (Stage 1) or F0's final R 10,000 verification (Stages 2/3), nominal constraints (type1_between <= 0.10).

| task | philosophy | scenario_id | search_seed | n_history | bo_calls | gate_calls | status | why |
|---|---|---|---|---|---|---|---|---|
| 1 | minimax | cohortB_hybrid_minimax_bidir | 50001 | 360 | 60 | 10 | selected: Stage 1 gate (top-10 re-screen) |  |
| 2 | H0 | cohortB_hybrid_H0_bidir | 51001 | 333 | 33 | 10 | selected: Stage 1 gate (top-10 re-screen) |  |
| 3 | balanced | cohortB_hybrid_balanced_bidir | 52001 | 390 | 90 | 10 | selected: Stage 1 gate (top-10 re-screen) |  |
| 4 | H1 | cohortB_hybrid_H1_bidir | 53001 | 387 | 87 | 10 | selected: Stage 1 gate (top-10 re-screen) |  |

## Selected designs (gate values at R 10,000)

| philosophy | gate_stage | N_max | objective | gate_power | gate_type1 | gate_type1_between | gate_P_conversion | gate_P_conversion_null | recheck |
|---|---|---|---|---|---|---|---|---|---|
| minimax | Stage 1 gate (top-10 re-screen) |  76 | 76.17403 | 0.8347 | 0.0813 | 0.0663 | 0.5866 | 0.0321 | TRUE |
| H0 | Stage 1 gate (top-10 re-screen) |  98 | 54.30780 | 0.8394 | 0.0676 | 0.0515 | 0.5670 | 0.0250 | TRUE |
| balanced | Stage 1 gate (top-10 re-screen) | 132 | 58.45500 | 0.8187 | 0.0893 | 0.0815 | 0.6441 | 0.0392 | TRUE |
| H1 | Stage 1 gate (top-10 re-screen) | 132 | 65.59380 | 0.8240 | 0.0769 | 0.0570 | 0.6064 | 0.0327 | TRUE |

selected.csv md5 b741dc0b316aec3bb81435c0a333f3da; cert_design.csv md5 250961428efa6a687a782b0e2f3257c9 (20 rows, seeds 48001-48005)
