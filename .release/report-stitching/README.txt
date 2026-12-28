Omics stitching report bundle

report.qmd is standalone: its report tables and figures are embedded.
Render with: quarto render report.qmd (requires jsonlite, htmltools, knitr, rmarkdown).
committed_result.rds retains prepared matrices, masks, settings, factors, PCA and decisions.
tables/ contains full numerical exports. figures/ contains PDF figures.
Run Rscript replay.R from this folder to reproduce stitching from the prepared matrices.
The original uploaded files are identified by filename and checksum, and are not copied into this bundle.
The report and final PCA reflect overlap resolution; handle ranking uses the full candidate matrices.
Reference total-sum factors use reviewed matched study samples and retained reference features only.
