# Contemporary reanalysis of the Sámi gift network

This directory is additive: no legacy data, scripts, or outputs are overwritten.

## Analysis design

- `R/02_strand_srm_sbm.R`: directed STRAND social-relations model (SRM), plus an SRM + summer-siida stochastic block model.
- `R/03_bison.R`: BISoN directed binary edge uncertainty with posterior-network propagation into a crossed sender/recipient regression. The primary sparse edge prior is `Beta(1,20)` and `Beta(1,1)` is a sensitivity.
- `R/04_specification_curves.R`: 60 younger-kin specifications, 8 recipient-age count specifications, and Simonsohn et al.'s three-statistic global permutation tests.
- `R/05_build_report.R`: generates the canonical report artifact and R session record.

Only the 30 interviewed license owners are treated as observed givers. All 75 district members remain possible recipients. The 45 non-interviewed outgoing rows are masked, not recoded as non-gifts.

## Reproduce

From the repository root:

```sh
Rscript reanalysis-2026/R/00_install_packages.R
Rscript reanalysis-2026/R/run_all.R
```

The full STRAND and BISoN runs require CmdStan and can take substantial time. To rebuild data, specification curves, and the report from the saved model summaries:

```sh
SAAMI_SKIP_MODEL_REFIT=1 Rscript reanalysis-2026/R/run_all.R
```

The specification-curve script attempts 500 null permutations by default and can take approximately 25–30 minutes. Existing permutation estimates can be re-summarized without refitting them:

```sh
SAAMI_SPEC_SUMMARIZE_ONLY=1 Rscript reanalysis-2026/R/04_specification_curves.R
```

Optional environment variables include `CMDSTAN`, `SAAMI_R_LIB`, `SAAMI_SAVE_FULL_OBJECTS=1`, `SAAMI_BISON_RUN_POOLED=1`, `SAAMI_SPEC_PERMUTATIONS`, `SAAMI_SPEC_PERMUTATION_CORES`, and `SAAMI_SPEC_PERMUTATION_SEED`. The pooled BISoN Stan sensitivity is off by default because the attempted fit failed the E-BFMI criterion and is excluded from inference.

## Interpretation

STRAND is the primary contemporary network analysis. BISoN is reported as an uncertainty and prior-sensitivity analysis because the dataset contains only one binary record per eligible dyad and the nomination instrument capped each giver at one to three gifts. See `report.html` for results, diagnostics, limitations, and next steps.
