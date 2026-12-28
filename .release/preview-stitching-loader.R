pkgload::load_all(".", quiet = TRUE)
css <- paste(readLines("inst/stitching/www/stitching.css", warn = FALSE), collapse = "\n")
page <- paste0('<!DOCTYPE html><html><head><meta charset="utf-8"><title>Droplet loading indicator</title><style>', css,
  '</style></head><body style="margin:60px;font:16px system-ui;background:#f7fafc;color:#203c48;">',
  '<h2>Droplet loading indicator</h2><div class="metlip-stitching"><div style="display:flex;align-items:center;gap:18px;padding:30px;background:white;border-radius:12px;">',
  as.character(stitch_ion_orbit()), '<span>Preparing Quarto report...</span></div></div></body></html>')
writeLines(page, ".release/loader-preview-2.12.4.html", useBytes = TRUE)
stopifnot(grepl('<style>', page, fixed = TRUE), grepl('stitch-fluid-droplet', page, fixed = TRUE))