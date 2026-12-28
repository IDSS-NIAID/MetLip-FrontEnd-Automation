# Merge and Connect deployment: 2.12.7

The package and deployment environment target **2.12.7**, including all four
Shiny tabs. MetLip Processing keeps its independent v2.6.0 component label.
This document describes release preparation; no merge or deployment is implied.

`renv.lock` and `DEPENDENCIES.csv` record 113 runtime/report packages for
MetLipAutomation **2.12.5**, installed from GitHub commit
`a939c664928933e9f1a98086b39bd96a897189c4` using **R 4.6.2**.
The qcdrift dependency remains pinned to
`d4cc6399e0ed54748d787290494d0118a0ab9c2c`. There are no local-archive package
records. The complete lock was restored into a second, empty library and all
locked versions and GitHub provenance were verified.

The snapshot and release-validation.json describe 2.12.5 only. They do not include the new 2.12.7 fixes. After publishing the new application commit, rebuild and revalidate the snapshot for that revision before deployment. This is not production-release approval for 2.12.7.
Full tests still report two Processing component-version assertion failures;
package-check warnings/notes and target-host/browser acceptance need review.
See `release-validation.json` and the release validation section below.

The installed package contains the dashboard, browser resources, Stitching replay
helper and report templates. `app.R` sets the 100 MiB upload limit and calls
`MetLipAutomation::load_MetLip_FrontEnd()`. This folder is excluded from package
builds. Its helper scripts validate dependency versions and GitHub provenance.

## Local validation status (2026-12-28)

### Dependency snapshot refresh

- Application version remains 2.12.5; this change updates deployment metadata
  and helpers without changing dashboard or Processing behavior.
- Installed the exact merged GitHub revision above and recorded its actual
  runtime dependencies. The report renderer ragg is an explicit deployment root.
- Restored all 113 packages into a second library using renv's base-package
  sandbox. This prevents packages installed in R's own library from concealing
  an incomplete restore. Validation also rejects empty libraries and wrong SHAs.
- The restored app served HTTP 200 with all four dashboard tabs, version 2.12.5
  and the Charge with example data button. No live TAS records were changed.
- Lipidomics, metabolomics and full Stitching HTML reports rendered using the
  restored environment. Stitching retained the 81-sample example, final result
  and all three ranked handles. Quarto CLI 1.6.37 was available locally.
- Full installed-package tests: 1,672 assertions passed, two failed, zero test
  errors/warnings, and one Node-dependent browser-unit test was skipped.
  Both failures are at `test-processing-blanks.R:117`: Processing deliberately
  reports component version 2.6.0, while those assertions expect package 2.12.5.
  Neither the implementation nor these assertions was altered by this refresh.
- R CMD check of the exact application source: zero errors, two warnings and
  three notes (`--as-cran --no-manual --no-tests`; tests ran separately).
  Warnings cover non-ASCII R source and unavailable CRAN index access during
  the test-dependency check. Notes cover DESCRIPTION conventions, unused Imports
  and existing global-variable binding checks. These findings remain open.
- This validation ran on Windows. Live browser behavior, target Connect OS/R
  availability, target-host restoration and staging acceptance remain pending.
  No Connect deployment, publication, git commit or push was performed.

### Application change history

Version 2.12.7 returns the viewer to the top immediately on Run stitching
assessment, and again when results appear, using the shared scroll handler. The shared loader
point is a plain opaque circle with a soft outer glow; text, child glyphs and
pseudo-elements are suppressed. Both report and PCA-pairs indicators retain
the visible infinity guide and short blended trail. Processing is unchanged.
All 546 Stitching checks passed with no failures, test warnings or skips.
Server tests verify the post-assessment scroll message; browser-script checks
verify immediate click scrolling, heading focus, file-browse preservation and
report preparation visibility. Rendered markup confirms a glyph-free marker.
Live visual browser verification remains pending.

Version 2.12.6 prevents initial client-side settings from showing a false
Dataset B changed warning. File-setting changes still invalidate existing
reviews, and late defaults for an unreviewed file preserve the current stage.
The shared loader restores a faint infinity outline, uses a soft rounded point
and blends a shorter trail into it. Processing and report plot counts are unchanged.
All 544 Stitching checks passed, with no failures, test warnings or skips.
Regression coverage includes delayed initial input binding, preservation of
Dataset A when Dataset B defaults arrive, and invalidation after a real change
to an already reviewed file. A local loader preview was generated; browser
animation verification was unavailable because the access host could not connect.

Version 2.12.5 renames the example button to **Charge with example data**.
The example loading workflow is unchanged, and current usage documentation
uses the new label.

Version 2.12.4 replaces the charged loader point with a fluid droplet and
a short fading wake on the same infinity path. The wake passes and fades
with the droplet; the full stationary guide appears only in reduced-motion
mode. Both report preparation and PCA-pairs loading use this shared symbol.
All 185 PCA-view and workflow checks passed with no failures, test warnings
or skips. A self-contained preview was generated locally. Live animation
verification remains pending because the browser access host was unavailable.
Processing is unchanged.

Version 2.12.3 uses the HTML title Omics Stitching Report. Commit/report
timestamps use fixed MST (UTC-07:00) year-round, including conversion of
legacy UTC commit strings. Selected preprocessing parameters appear side by
side by method, followed by labeled Stitching/PCA settings. Measurement and
audit data tables remain excluded. Processing is unchanged.
All 532 Stitching checks passed with no failures, test warnings or skips.
Tests cover fixed-MST conversion in both winter and summer and legacy UTC
conversion. Quarto rendered the actual example with the requested title,
MST timestamp and exactly two parameter-summary tables, retaining all 22
static figures and eight Plotly widgets without measurement/audit tables.

Version 2.12.2 removes the empty results preview entirely. QMD/HTML reports
include the same agreement box/point plot and handle-ranking plot as the
dashboard, without displaying data tables. Reference-total reports explain
that handle diagnostics do not apply. Processing is unchanged.
All 527 Stitching checks passed with no failures, test warnings or skips.
Diagnostic rendering prefers optional ragg, with Cairo PNG fallback, to avoid missing axis
labels in the local Windows graphics device. The actual example HTML was
rendered with 22 embedded static figures (including both diagnostics), eight
Plotly widgets and no data tables; the diagnostic figures were visually
checked. The compact example QMD remained about 77 KB.

Version 2.12.1 replaces the report-preparation emoji with the shared
infinity-path ion animation used for PCA pairs loading. Existing download
visibility handling and reduced-motion preferences are retained.
All 185 PCA-view and workflow checks passed with no failures, test warnings
or skips.

Version 2.12.0 removes report data tables, trims methods to selected parameters
and displays the final handle prominently. PCA pairs, interactive 3D and 2D
views use nested tabs for the final result and top three assessed handles.
Compressed plotting snapshots replace embedded numerical tables and PNGs;
HTML skips archive generation and is cached per committed result. A thinking
indicator covers QMD/HTML preparation. Dashboard results show column headers
only, and final CSV omits Feature_ID/Dataset. Separate audit tables and replay
assets remain in the reproducible bundle. Processing is unchanged.
All 527 Stitching checks passed with no failures, test warnings or skips.
Fifteen browser-script behavior checks passed, including the preparation icon.
The actual example QMD was about 72 KB and wrote in 0.02 seconds in the local
benchmark (not an end-to-end download timing). Quarto 1.6.37 rendered a
self-contained HTML report with eight Plotly widgets, twenty embedded static
figures, fifteen tabsets and no data tables. XML inspection verified the
selected handle and exact parameter values. Live browser interaction could
not be checked because the browser access host was unavailable.

Version 2.11.1 limits the palette selector to PCA scores. All loadings keep
dodgerblue for the reference set and goldenrod for the second set in pairs
(including diagonal fills), 3D, 2D and committed report figures. The selector
label and report settings explicitly distinguish scores from loadings.
All 279 PCA-view, workflow and core Stitching/report checks passed with no
failures, test warnings or skips. Palette changes were checked against fixed
loading point colors and diagonal histogram fills in both Dark2 and fishualize.

Version 2.11.0 adds a shared PCA color selector with Dark2 as default and the
Processing fishualize catalog. Scores and loadings share the selected palette
across pairs, 3D, 2D and committed report figures. Dark2 switches to HCL Dark 3
above eight categories. Processing source and behavior are unchanged.
All 503 Stitching checks passed with no failures, test warnings or skips.
Checks cover group-color consistency across views, fishualize choices, twelve
categories, continuous/missing metadata, reference-only feature exclusions and
committed palette settings. Actual example pairs/2D figures were rendered and
visually checked; live browser selector interaction remains unverified.

Version 2.10.3 updates the Stitching workspace introduction and reduces PCA
variance bar width from 0.9 to 0.45 in the 2D view and shared report figures.
All 117 PCA-view and Stitching workflow checks passed with no failures, test
warnings or skips.

Version 2.10.2 shortens the Sample review and preprocessing methods to explain
alignment by submitted sample ID and the preprocessing steps. Import-format,
review-interface and audit implementation details are omitted from that section.
The analysis and other methods sections are unchanged. The 82 Stitching workflow checks passed with no failures, test warnings or skips.

Version 2.10.1 disables the preprocessing button in example mode. Assessment
reprepares retained example inputs when route/reference settings change.
Assessment displays omit diagnostic count columns, show scores to three decimals
and use shorter plot labels without captions; exports retain full numerical data.
PCA pairs use a CSS ion animation on an infinity path during initial rendering
and recalculation, with a static indicator for reduced-motion preferences.
All 443 Stitching checks passed under R 4.6.2 with no failures, test warnings
or skips, including example/manual controls, route changes, score display,
loader markup and full-detail exports. Live browser verification of the
animation remains pending.

Version 2.10.0 adds GGally PCA pairs, Plotly 3D PCA and 2D PCA tabs, each with
ranked-handle subtabs for up to three usable assessed fits. Loading colors are
dodgerblue/goldenrod by method. Component choices and visualizations require
at least 5% contribution per PC; insufficient-dimensional views explain the
limitation. Complete models and the existing ranking calculations are retained.
`GGally` and `plotly` are now declared runtime dependencies; regenerate the
deployment dependency closure/lockfile for this release. Processing is unchanged.
All 430 Stitching checks passed under R 4.6.2 with no failures, warnings or skips.
Validation used GGally 2.5.0 and plotly 4.12.1 and covered ranked selection,
per-handle PC choices, the exact 5% boundary, insufficient-dimensional states,
method palettes, report exports and interactive widget construction. Actual
example scores/loading pairs and 2D loadings were rendered and visually checked.
The 2.10.0 source package was built/installed in an isolated workspace library;
the installed namespace loaded the example and built GGally/Plotly views.
Live browser interaction remains pending because the browser access host was
unavailable. Full package-check and deployment acceptance remain pending.

Version 2.9.2 moves the example controls into a section below Author. The
publication button is visible only while example mode is active. Incomplete
progress cards use empty squares and completed stages keep check marks.
Rendered section placement, conditional link visibility and square/check states
were verified; the scoped example and workflow regression tests passed.

Version 2.9.1 adds **See corresponding publication** directly below the example
button. It opens the supplied DOI publication in a new tab; no example-loading
or processing behavior changes.
The rendered URL/new-tab attributes and scoped Stitching workflow tests passed.

Version 2.9.0 adds the **Use example data** button. It loads and preprocesses
bundled shared metadata, TCMU peak areas/annotations and SCFA peak areas/annotations,
then opens stitching without manual file review. TCMU is the reference with
annotation filtering, a 10,000 cutoff, 50% detection, 20%-minimum imputation and
initial handle-route TSN. SCFA uses annotation filtering, detection/imputation,
no intensity cutoff and no within-method normalization. The example has 81
paired samples, 191/37 retained metabolites and 7 shared handle candidates.
**Use own files** returns to manual review. No OneDrive or network access is needed.
The 2.9.0 source package was built and installed into an isolated workspace
library. All five input files, the preset and example documentation were verified
in the archive, and the installed namespace successfully loaded/preprocessed the
example. Stitching regression coverage includes direct example entry, both
stitching routes, final export snapshots, route synchronization on reload and
returning to manual uploads. All 389 Stitching checks passed under R 4.6.2 with
no failures, warnings or skips. Full package-check and live browser/deployment
acceptance remain pending.

Version 2.8.4 uses unnumbered icon progress cards with completed check marks,
preserves viewer position during file browsing/upload updates, and retains
explicit review/confirmation scrolling. Orientation detection accepts optional
Sample Type rows in feature-row exports, prioritizing metadata IDs and annotation
placement over ambiguous headers. The preprocessing bar plot is removed.
Agreement points are larger, with deterministic display coordinates and native
hover cards for metabolite/handle names and all three agreement components.
All 331 Stitching checks passed under R 4.6.2 with no failures, warnings or
skips, including optional Sample Type rows across CSV/TXT/Excel, exact plotted
hover targets, and standard/high-DPI hover geometry. A JavaScript harness passed
13 browse/review assertions, including native file-dialog focus, upload flushes,
deliberate navigation and late review responses during browsing. Full package,
live browser acceptance and deployment checks remain pending.

Version 2.8.3 removes the peak-area import dimension summary, adds completion
cards and a current-step indicator, and returns the viewer to the page top after
file review and confirmation. Annotation-filtered raw data now removes stacked
signal/polarity suffixes before selecting the approved signal with the largest
paired-study total; ties retain original input order. Original and cleaned
identifiers and selection decisions are retained in the feature audit.
All 285 Stitching checks passed under R 4.6.2 with no failures, warnings or
skips. JavaScript handler checks covered focus, scrolling to the page top and
missing-container handling. Live browser layout/scroll verification remains
pending because the browser access host was unavailable; full package and
deployment checks have not been rerun.

Version 2.8.2 retains acquired sample names in method-prefixed metadata columns
and excludes those names from shared-sample conflict checks. Regression coverage
includes 81 paired samples with different acquired names, automatic readiness,
preserved names in report-bundle metadata, retained-acquisition filtering,
generated-column collisions and genuine treatment-group conflicts.
All 268 Stitching checks passed under R 4.6.2 with no failures, warnings or
skips. Full package, browser acceptance and deployment validation remain pending.

Version 2.8.1 standardized the Stitching metadata header
`Acquired Sample ID (blank if new)` to `Acquired Sample ID` and prefers the
standardized column for acquired-ID selection. ID values remain unchanged;
rename collisions produce an import error.
The updated Stitching suites passed 250 checks under R 4.6.2 with no failures,
warnings or skips, including CSV, TXT and Excel header-normalization coverage.

Version 2.8.0 introduced sequential shared-metadata, Dataset A and Dataset B
review. The Stitching suites passed 243 checks under R 4.6.2 with no failures,
warnings or skips, covering review gates, tab-separated uploads, automatic
cross-method pairing, control/unmapped exclusions, metadata conflicts and
downstream invalidation. The 2.7.1 `base::table()` rendering fix is retained.
Full package, browser acceptance and deployment validation remain pending.

R 4.6.2 is installed and all declared Imports are available. Stitching tests
passed without skips. Temporary Processing provenance and source-encoding edits
made during release validation were subsequently reverted at the user's request;
all six affected Processing files match their original committed contents.
Previous package-check results therefore do not describe the final release tree.
Re-run release validation before deployment. Processing retains its existing
v2.6.0 result provenance; two existing assertions expecting the package version
will report a mismatch with package version 2.12.5. The non-ASCII source warning
may also recur. No Processing behavior or tests were changed to suppress these
findings. The Stitching `tail()` namespace correction is retained.

The missing Quarto dependency is resolved: **quarto R package 1.5.1** and
**Quarto CLI 1.6.37** are available under R 4.6.2. Synthetic lipidomics,
metabolomics and Stitching HTML reports rendered successfully before the
Processing edits were reverted, with embedded styles, tables and figures.
The render checks required child-process execution
outside the agent sandbox. These local renders do not establish host readiness.

CRAN/Bioconductor index access through R's default downloader still fails; the
Quarto package was installed using the working R `curl` downloader. The
`rcmdcheck` wrapper also reported missing Rtools; direct `R CMD build` and
installation of this package succeeded. Run the full checks below and review
the recorded warnings/notes before claiming release acceptance.

On Windows, release checks must run in a UTF-8 locale. In a fresh PowerShell
session, set these process-local values before invoking R/Rscript:

```powershell
$env:LC_ALL = 'English_United States.utf8'
$env:LC_CTYPE = 'English_United States.utf8'
$env:LANG = 'English_United States.utf8'
```

This replaces the agent environment's unsupported `C.UTF-8` setting. Confirm
`l10n_info()[["UTF-8"]]` is `TRUE` in the R process used for release validation.

## Before merging to main

The current local release-validation runtime is **R 4.6.2** (the package minimum
remains R 4.4). Confirm that runtime is available on the target host and record
the exact runtime and Quarto CLI version. Use a fresh R
session and an isolated library for release validation. From the repository root:

```r
install.packages(c("remotes", "devtools", "rcmdcheck"))
remotes::install_deps(dependencies = TRUE, upgrade = "never")
devtools::test()
rcmdcheck::rcmdcheck(args = "--as-cran", error_on = "warning")
devtools::install(dependencies = FALSE, upgrade = "never")
stopifnot(as.character(packageVersion("MetLipAutomation")) == "2.12.7")
options(shiny.maxRequestSize = 100 * 1024^2)
MetLipAutomation::load_MetLip_FrontEnd()
```

Run checks against the full reviewed change set, including the new
`R/stitching_*.R`, `inst/stitching/`, `man/tsn_long.Rd`,
`scripts/check_stitching.R` and `tests/testthat/test-stitching.R` files.
Review `git diff --check` and `git status --short` before committing. Keep local
libraries, generated reports, input workbooks and credentials out of commits.
`Rscript --vanilla scripts/check_stitching.R` is a supplemental source check;
it does not replace installed-package checks or browser acceptance.

Confirm the acceptance checklist below locally. Record test output, any skips,
package-check findings and the tested commit in the PR. Resolve failures and
review warnings before merging. After merge, validate the final main commit again
if it differs from the tested revision. Retain the previous production bundle
and its configuration for rollback.

## Prepare the exact published revision

After the reviewed commit is available on GitHub, copy this folder to a fresh
release directory outside the checkout. In a fresh R session, set real absolute
paths and the full 40-character commit SHA. Use an available R >= 4.4 runtime
supported by the target Connect host; the snapshot records that runtime.

```r
candidate <- normalizePath("/absolute/path/to/fresh-release-folder")
release_lib <- file.path(candidate, "library")
dir.create(release_lib, recursive = TRUE, showWarnings = FALSE)
.libPaths(c(release_lib, .Library), include.site = FALSE)
options(repos = c(CRAN = "https://cloud.r-project.org"))
sha <- "REPLACE_WITH_THE_TESTED_40_CHARACTER_GITHUB_SHA"
stopifnot(grepl("^[0-9a-f]{40}$", sha))
install.packages(c("renv", "remotes", "rsconnect", "quarto", "knitr",
                   "rmarkdown", "htmltools", "testthat", "rcmdcheck"))
remotes::install_github(
  paste0("IDSS-NIAID/MetLip-FrontEnd-Automation@", sha),
  lib = release_lib, dependencies = TRUE, upgrade = "never")
stopifnot(as.character(packageVersion("MetLipAutomation")) == "2.12.7")
stopifnot(identical(packageDescription("MetLipAutomation")$RemoteSha, sha))
```

Run the tests and package check against a checkout of that same SHA and this
library. Launch `shiny::runApp(candidate)` and complete the acceptance checklist
against the installed package. Mock TAS calls for automated checks; a live TAS
upload changes production records and requires a designated test workflow.

Snapshot the actual installed environment from that session (the helper reads
its arguments through `commandArgs(TRUE)`, so invoke it using Rscript):

```text
Rscript --vanilla /absolute/path/to/fresh-release-folder/scripts/snapshot.R /absolute/path/to/fresh-release-folder /absolute/path/to/fresh-release-folder/library github FULL_SHA
```

The snapshot writes `renv.lock` and `DEPENDENCIES.csv` with actual package versions,
the R runtime and GitHub provenance. Preserve the pinned qcdrift revision
`d4cc6399e0ed54748d787290494d0118a0ab9c2c`; `environment.R` rejects a different pin.
Review and retain the generated records with the release evidence. Update the
repository copies with the validated records for future releases.

Use a second, empty library to prove restoration from the new lock rather than
relying on the packages used to create it. Bootstrap `renv` in the calling R
session's library, then run:

```text
Rscript --vanilla /absolute/path/to/fresh-release-folder/scripts/restore.R /absolute/path/to/fresh-release-folder /absolute/path/to/restore-library
```

Use the exact R version now recorded in the generated lock. Re-run startup and
report acceptance with the restored library selected. Test restoration on the
Connect host's operating system as well; Windows validation alone does not
establish Linux compatibility.

## Generate the manifest and stage

After the exact revision and restored environment pass validation:

```text
Rscript --vanilla /absolute/path/to/fresh-release-folder/scripts/write_manifest.R /absolute/path/to/fresh-release-folder /absolute/path/to/restore-library FULL_SHA
```

The helper checks the locked versions, full application SHA and qcdrift pin,
then writes a strict dependency manifest for `app.R`, `DESCRIPTION` and
`renv.lock`. It does not deploy. Review the manifest and retain it with the SHA,
lockfile, dependency list, R/Quarto/rsconnect versions and test logs. Regenerate
it after any bundled-file or dependency change. Install `rsconnect` in the
restored library too if generating a manifest from that library.

Deploy the reviewed bundle to a separate staging app using the organization's
existing Connect publishing process. Complete the checklist under the staging
runtime identity before production promotion. Preserve the existing production
access controls and environment configuration. If acceptance fails, retain or
restore the previous production bundle and investigate before promotion.

## Acceptance checklist

- Confirm all four tabs load from the installed 2.12.7 package, including the
  Stitching version badge and installed CSS/report resources.
- TAS and Sequence: confirm sample retrieval and confirmation in the designated
  test workflow, upload an acquired-samples workbook, assign matrices and export
  plate metadata, sequence ZIP and injection order with QC/blank rows.
- Processing: exercise raw adduct stripping, raw-data processing, prepared-data
  loading, normalization/scaling, PCA, plot downloads and a styled HTML report.
- Stitching: confirm shared metadata, then review and confirm Dataset A and
  Dataset B individually. Verify TXT/TSV tab parsing and CSV comma parsing,
  exception-only decisions, automatic Blank/QC and unmapped exclusions,
  automatic cross-method submitted-ID pairing, metadata conflicts and hidden
  stitching/PCA controls before review. Verify edits invalidate downstream results.
- Stitching: run handle and reference-total routes, raw preprocessing for B and
  optional prepared mode for A, overlap decisions, final PCA and commit. Open CSV, editable QMD, HTML and
  report bundle exports; render the standalone QMD and exercise the bundle replay.
- Run two independent sessions; confirm uploads, decisions and results remain
  separate. Check temporary cleanup and representative memory/CPU usage, worker
  timeouts and concurrent report rendering.
- Verify the 100 MiB application limit against host/proxy limits and confirm
  failed uploads and invalid inputs produce useful messages.

## Host configuration

Install the selected R runtime and required system build libraries. Install
**Quarto CLI separately** from the R package and expose it on the app process's
`PATH`, or set `QUARTO_PATH` to the full executable filename. Confirm real,
fully styled Processing and Stitching reports under the runtime identity;
executable discovery alone is insufficient.

Allow writes to R temporary storage and Quarto/Sass caches. Permit approved
CRAN/GitHub dependency retrieval. Store credentials in Connect environment
configuration. Preserve `TAS_PCS_API_KEY`, `TAS_PCS_UPN`, the production TAS URL
and current Connect access policy. Never include secrets or uploaded research
data in the manifest, lockfile or deployment bundle.
