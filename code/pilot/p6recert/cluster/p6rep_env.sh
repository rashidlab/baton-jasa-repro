# p6rep_env.sh -- paths and constants of the P6 verification of the 10 reported designs
# (p6-reported-designs-prelaunch-2026-10-20.md). Reuses the E2 recert constants (p6r_env.sh: library, F0 worktree,
# E2 harness, account) read-only; writes only under $P6REP.
. /proj/LAB/USER/e2_ll/harness_p6recert/cluster/p6r_env.sh
P6REP=$E2/harness_p6reported                  # this harness (R/, cluster/, staged/ read-only, out/, logs/, ports/)
P6R_E2_HARNESS=$P6R                           # E2 recert harness: p6r_protocol.R and GATE-lib.txt read from here
P6REP_DESIGN_ORDER=(R01 R02 R03 R04 R23 R24 R25 R26 R27 R28)   # array task i -> design ${P6REP_DESIGN_ORDER[i-1]}
