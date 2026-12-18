# p6r_env.sh -- paths and constants of the E2 P6 recertification (e2-p6-recert-plan.md). Sourced by every p6recert script.
# Read-only inputs: E2 results (results/, results_certrecovery/), E2 harness (harness/pilot), frozen library and F0 worktree
# (pilot_ll). Written: only $P6R (harness_p6recert) and $P6R_LIB.
E2=/proj/LAB/USER/e2_ll
P6R=$E2/harness_p6recert                      # this harness (R/, cluster/, src/, out/, logs/, ports/)
P6R_LIB=$E2/R_libs_p6recert                   # frozen library copy with evolveTrial replaced by 7565a17
E2_PILOT=$E2/harness/pilot                    # PILOT_ROOT of E2 (sourced read-only: job_header, problems, evaluator, certify)
LL_LIBROOT=/proj/LAB/USER/pilot_ll
E2_FROZEN_LIB=$LL_LIBROOT/R_libs_frozen       # BATON 0.4.0 + evolveTrial 422eb40 (E2 as run); read-only
E2_F0=$LL_LIBROOT/f0                          # F0 worktree at 1863cecb; read-only
F0_SHA=1863cecb928eca56d4e52fe202542630568a5f35
P6_ET_SHA=7565a17c625573d2a697d0d4a85efb2fa6c58ad9
P6R_ET_SRC=$P6R/src/evolveTrial_7565a17c6255  # cp -a of smoke src, verified file-identical to git archive 7565a17
P6R_ACCOUNT=rc_ACCOUNT_pi
P6R_PARTITION=general

p6r_modules() {
  if ! type module >/dev/null 2>&1; then
    # shellcheck disable=SC1091
    . /etc/profile.d/modules.sh >/dev/null 2>&1 || . /usr/share/lmod/lmod/init/bash
  fi
  module load gcc/12.2.0 r/4.5.0 >/dev/null 2>&1
  command -v Rscript >/dev/null || { echo "Rscript not on PATH after module load" >&2; return 1; }
}
