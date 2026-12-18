# Level (a) reproduction: Tier 1 summaries, seamless Stage II readout, Figure 1, the manuscript PDF, and a check
# against the shipped outputs. No simulation, no cluster. Run from this directory: `make` (about 2 minutes).
RSCRIPT ?= Rscript
QUARTO ?= quarto
.PHONY: all level-a stage tier1 stageII fig1 render check f0check figconv comparators scenA clean
.NOTPARALLEL:
all: level-a
level-a: stage tier1 stageII fig1 render check
stage:    ## work/ = code/ + data/ merged into the repository layout the scripts expect
	bash code/reproduce/stage.sh
tier1:    ## results/retune_t1/t1_*.csv from the per-seed and per-search Tier 1 files (exact-reproduction asserts)
	cd work && $(RSCRIPT) scripts/build_tier1_summary.R retune_t1_raw
stageII:  ## seamless Stage II certification readout (f4_recal.csv) from the per-seed rows and the frozen selection
	cd work && $(RSCRIPT) pilot/recal/R/recal_select_readout.R --phase readout --cert recal_stageII_raw/rcert1 \
	  --select recal_stageII_raw/select_rsrch1 --out recal_stageII_readout
fig1:     ## Figure 1 (figures/fig4_combined.pdf and .png) from results/retune_t1/t1_summary_designs.csv
	cd work && $(RSCRIPT) scripts/create_fig1_tier1.R
render:   ## the manuscript, reading the regenerated Tier 1 files and Figure 1
	cd work && $(QUARTO) render manuscript/jasa_manuscript_blinded.qmd --to jasa-pdf
check:    ## compare the regenerated files with output/ and with the committed Stage II readout
	bash code/reproduce/check_outputs.sh
f0check:  ## evaluator files in code/f0/ against their shipped md5 list; counts those equal to the F0 originals
	cd code/f0 && md5sum -c --quiet f0_files_shipped.md5 && \
	  echo "f0check: $$(wc -l < f0_files_shipped.md5) shipped evaluator files intact;" \
	    "$$(md5sum -c ../pilot/retune/staged/f0_files.md5 2>/dev/null | grep -c ': OK$$') equal the F0 originals" \
	    "(f0_files.md5); any other is a redacted copy listed in code/REDACTED_FILES.tsv"
figconv:  ## Supplementary Appendix D.2 convergence figure from results/validation/reproducibility_trajectories.csv (after stage)
	rm -rf work/figconv && mkdir -p work/figconv/results/validation
	cp work/results/validation/reproducibility_trajectories.csv work/results/validation/reproducibility_10runs.csv \
	  work/figconv/results/validation/
	cd work/figconv && $(RSCRIPT) ../archive/deprecated_scripts/old-figure-scripts/generate_convergence_plots.R
	pdftotext -layout work/figconv/figures/fig_convergence_with_bands.pdf - > work/figconv/new.txt
	pdftotext -layout work/figures/fig_convergence_with_bands.pdf - > work/figconv/ref.txt
	cmp -s work/figconv/new.txt work/figconv/ref.txt && echo "figconv: PASS (text and labels identical to the shipped figure)" || \
	  { echo "figconv: FAIL (text differs from the shipped figure)"; exit 1; }
comparators:  ## E2c (Table 5) and E2u (Supplementary Appendix D.5.3) readouts rerun from data/e2c_raw, data/e2u_raw (after stage)
	RSCRIPT=$(RSCRIPT) bash code/reproduce/check_comparators.sh
scenA:    ## Scenario A comparison (Section 4.3, Supplementary Appendices D.0, D.5.1, D.5.2, D.6): both certification rules from the pooled counts (after stage)
	rm -rf work/scenA && mkdir -p work/scenA
	cd work && $(RSCRIPT) scripts/check_scenA_certification.R results/comparators scenA/scenA_certification_check.csv
	cmp -s work/scenA/scenA_certification_check.csv output/results/comparators/scenA_certification_check.csv && \
	  echo "scenA: PASS (every check passed; output byte-identical to the shipped reference)" || \
	  { echo "scenA: FAIL (output differs from output/results/comparators/scenA_certification_check.csv)"; exit 1; }
clean:
	rm -rf work
