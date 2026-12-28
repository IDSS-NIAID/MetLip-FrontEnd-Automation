Metabolomics (TCM) report source

This folder re-renders the completed report from a fixed data snapshot and figure images.
It does not rerun cleaning, filtering, imputation or normalization.
Keep report.qmd, report_data.rds, report_helpers.R, report-layout.css, report.js and the figures folder together.
With R, knitr, rmarkdown, htmltools and Quarto CLI installed, run:
  quarto render report.qmd --to html

The report includes bounded data/PCA previews. Download tables or the full results ZIP for complete matrices and audit tables.
Reproducing the analysis itself also requires the original inputs, processing code and matching software versions.
