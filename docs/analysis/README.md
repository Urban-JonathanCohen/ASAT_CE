# Reproducing the companion analysis

The site publishes aggregate model estimates and weighted response frequencies. It does **not** publish the respondent-level survey data.

## Requirements

- R 4.2 or newer
- The project input `01_data/df_tpb.rds` (not included in the Pages site)
- R packages `survey` and `jsonlite`

From the project root, run:

```powershell
Rscript .\docs\analysis\companion_analysis.R
```

The script writes:

- `docs/data/results.json` — machine-readable aggregate estimates
- `docs/data/results.js` — the same estimates for the static interactive site

The primary models are survey-weighted ordinal logistic regressions fitted separately for six project outcomes, with the socio-economic predictors used by the project’s `03_analysis/08_model.r`. Supplementary survey-weighted binary logistic models cover second-hand purchasing, repair and recycling, using the outcome-specific predictors in `03_analysis/12_separation.r`; the binary threshold is Never/Rarely versus Sometimes/Often. Predictor columns absent from the supplied RDS are omitted from the supplementary model, matching the source analysis script’s “available variables” behavior. Confidence intervals are normal-based Wald intervals using the survey-design covariance matrix.

These are reproducible **project analyses**, not a claim that every displayed coefficient appears in the published article. The article’s abstract names upcycling as its sixth domain, whereas the local project input and working analyses label CE6 as recycling. The outputs preserve the working-data label; they do not relabel recycling estimates as upcycling findings.

The input file contains respondent-level data and must remain local unless its data-access and publication terms explicitly allow redistribution. Only aggregate outputs are written to the site.
