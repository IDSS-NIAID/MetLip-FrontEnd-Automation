# MetLip Front-End Automation

`MetLipAutomation` is an R package and four-tab Shiny dashboard for metabolomics and lipidomics. Version **2.12.7** supports Technology Accessioning System (TAS) sample retrieval, acquired-sample naming, plate metadata, SciexOS sequence files, independent processing of acquired data with MetLip Processing v2.6.0, and Omics Stitching v2.12.7.

Version `2.12.7` is a **release candidate until the merge and deployment checks pass**. A version label alone does not identify a tested GitHub commit. See [merge and Connect deployment instructions](deploy/connect/README.md) for validation, revision pinning, staging acceptance and rollback.

Version 2.12.7 scrolls to the top after Run stitching assessment and uses a plain, softly glowing loader point with no text or charge glyph. The shared-metadata welcome message, visible infinity path and short blended trail are retained.

The repository contains:

| Path | Purpose |
|------------------------------------|------------------------------------|
| `R/` | Reusable package functions for metadata, plate, and sequence generation. |
| `R/load_MetLip_FrontEnd.R` | Public launcher for TAS Accelerator, Sequence Generator, MetLip Processing and Omics Stitching. |
| `R/processing_*.R` | Processing helpers and session-scoped modules. |
| `R/stitching_*.R` | Stitching numerical core, acquisition review, Shiny modules and portable report exports. |
| `inst/processing/` | Installed browser assets, report templates and portable report helpers. |
| `inst/stitching/` | Installed Stitching report template, plotting helpers and browser assets. |
| `inst/branding/` | Installed dashboard branding. |
| `deploy/connect/` | Deployment entry point, dependency lockfile and local preparation instructions. |
| `tests/testthat/` | Automated tests for TAS, sequences, plate metadata, processing, plots and stitching. |
| `scripts/` | Development and exploratory scripts; these are not the supported application entry point. |

## Requirements and installation

The package requires **R 4.4 or later**. The deployment lockfile still pins the previously validated application version **2.12.5** to GitHub commit `a939c664928933e9f1a98086b39bd96a897189c4`, with **113 runtime/report packages** recorded under **R 4.6.2** and verified by an isolated clean restore. Lipidomics, metabolomics and Stitching reports rendered from that environment. Two existing Processing version assertions and package-check findings remain open; review the [release validation record](deploy/connect/release-validation.json) before staging. The snapshot does not yet include the 2.12.7 source changes; refresh it after publishing the new application revision. Confirm the recorded R version is available on the target host. `qcdrift` is pinned to `Hood-BIFX/qcdrift@d4cc6399e0ed54748d787290494d0118a0ab9c2c`. Report R packages are declared in the package's `Suggests` and explicitly included in the deployment environment: `quarto`, `knitr`, `rmarkdown` and `htmltools`.

From the repository root, install dependencies and the local package with a supported R runtime:

```r
install.packages(c("remotes", "devtools", "rcmdcheck"))
remotes::install_deps(dependencies = TRUE, upgrade = "never")
devtools::install(dependencies = FALSE, upgrade = "never")
```

Use `devtools::test()` and `rcmdcheck::rcmdcheck(args = "--as-cran", error_on = "warning")` before merging. See [Connect preparation](deploy/connect/README.md) for installation from an exact GitHub revision, dependency snapshots, manifest generation and host checks. The former `integration/phase*` scripts are not included in this repository.

### Run the dashboard

With the package installed, the public launcher remains:

``` r
MetLipAutomation::load_MetLip_FrontEnd()
```

For the deployment entry point, use `shiny::runApp("deploy/connect")` from the package root after selecting the restored library. Its `app.R` sets `shiny.maxRequestSize = 100 * 1024^2` (100 MiB) before calling the public launcher. Direct callers of the public launcher should set the same option when accepting uploads of that size. Package loading itself does not change global options.

Styled HTML reports also require the **Quarto executable**, separately from the R package. Local synthetic lipidomics, metabolomics and Stitching reports rendered successfully with **R 4.6.2**, the **quarto R package 1.5.1** and **Quarto CLI 1.6.37**. On the host, expose the executable through `PATH` or set `QUARTO_PATH` to its full executable filename. Confirm an actual report render under the application's runtime identity; local validation does not establish host readiness.

### TAS access

The **TAS Accelerator** tab calls the production TAS API at `https://rtb.nih.gov`. Before starting the dashboard with TAS access, set:

| Environment variable | Purpose |
|------------------------------------|------------------------------------|
| `TAS_PCS_API_KEY` | Shared secret used to sign the short-lived TAS identity JWT. |
| `TAS_PCS_UPN` | TAS user principal name placed in the JWT subject claim. |

On Posit Connect, configure these as environment variables in the deployment environment rather than placing them in code or files. The dashboard caches a TAS API token per R process and refreshes it before expiry.

Without valid TAS credentials, the Sequence Generator can still be used by uploading an acquired-samples Excel workbook. MetLip Processing uses its own uploads and does not require TAS. Retain the existing Connect access policy and TAS environment configuration during a later deployment.

## Dashboard workflow

### 1. TAS Accelerator

This tab creates and confirms acquired samples in TAS.

1.  Enter a **Project Request ID** and select **Search**. The app downloads the submitted-samples workbook from TAS. It recognizes submitted-ID columns named `Submitted Sample Ids`, `SubmittedSampleIds`, `SubmittedSampleId`, or `SampleId`.
2.  Add one or more MS methods. Each submitted sample is repeated once for each method, and its acquired sample name is formed as `<submitted-sample-id>_<MS-method>`.
3.  Select **Generate** to review the expanded acquired-sample table.
4.  Select **Send to TAS** to upload it. The TAS-confirmed workbook becomes the input for the second tab and can also be downloaded as Excel.

The upload includes the acquired sample name, submitted sample ID, and `Notes` for each row. Keep the `Notes` column when it is present.

### 2. Sequence Generator

This tab creates plate-loading files and run sequences.

1.  Choose the data source:
    - **Use acquired samples directly from the TAS Accelerator tab** uses the confirmed TAS workbook from the current session.
    - **Upload Excel file** accepts `.xlsx` or `.xls` acquired-sample workbooks. Supply a project ID when uploading. The app removes a trailing `(blank if new)` from column headers automatically.
2.  Select **Load Data**. Uploaded files must include a supported submitted-sample ID column, `Acquired Sample ID`, `Acquired Sample Name`, and `Notes`.
3.  Assign sample matrix/matrices:
    - For one matrix, enter its name.
    - For multiple matrices, enter each matrix name, choose **Select sample range**, then click the first and last sample in the reference table and add the range. The table shows each submitted sample ID once, with available metadata, and omits acquisition IDs, acquired names and MS methods. Ranges follow original workbook order, including samples on other pages or hidden by a search. Matrix assignments apply to every acquired record for each submitted sample; the full acquisition data is retained for sequences. Differing metadata values are displayed together, separated by `|`.
4.  Select **Validate & Preview**. The app adds `Project_ID`, `Acquired_Sample_ID`, and processing date fields. It derives `MS_method` from the text following the final underscore in each acquired sample name.
5.  Choose randomization behavior:
    - **No Randomization** preserves plate-loading order.
    - Otherwise, optionally select uploaded extra columns as grouping variables. The app randomizes group order and randomizes samples within each group. You can drag level tiles into a fixed order and select **Save Order**; unspecified variables and levels retain randomized ordering.
6.  Select **Generate Plate Meta Data**. Review each matrix's plate loading table, provide LC and full SciexOS MS method names, and configure QC/blank plate and vial locations, injection volume, and the QC/blank interval.
7.  Select **Generate Sequence**, then **Download**. The ZIP contains:
    - `plate_data/`: one CSV and one Excel plate-loading file per matrix.
    - `sequences/`: CSV sequence files, one per MS method, matrix, and batch.
    - `injection_order.csv`: one row per planned injection, in the exact generated sequence order, including QC and blanks. `IO` starts at 1 within each `Sequence_File`. `Sample_Name` preserves the instrument sequence name, including existing QC/Blank counters; `Injection_Type` and `Injection_Counter` identify the controls separately. Sample rows include the full acquisition-level metadata, acquired sample ID and MS method. Control rows leave unavailable sample metadata blank. An uploaded column that conflicts with a generated export column is retained under a `Metadata_` name.

Sequence files begin with four blanks, then one QC and one blank; insert a QC and blank between sample chunks at the selected interval; and end with one QC and one blank. Default QC and blank locations are plate 3, vials 53 and 54, respectively; the dashboard exposes them as editable inputs.

### 3. MetLip Processing

For name cleanup alone, choose **Strip adducts only — export raw data**. Upload only the peak-area CSV/TSV/TXT file, click **Review inputs**, then **Strip adducts** and download CSV or TSV from **Results & downloads**. This uses the existing feature-name cleanup (including trailing annotations after the last closing parenthesis and cholesterol water-loss labels). Repeated cleaned names receive `_1`, `_2`, etc.; signals are never combined. Every sample occurrence, QC, blank, standard, Sample Type/batch annotation and measurement string is retained, including zeros, negatives and missing-value labels. Exports retain the input orientation and ordering; only feature names and file quoting change. Metadata, peak-picking notes, filtering, imputation, normalization and PCA are not used. If headers do not identify the orientation, select it explicitly.

Upload processing data and metadata independently of the first two tabs. Choose metabolomics or lipidomics, review duplicate/sample mappings, then run processing or load prepared data. In **Input review**, **Include blanks in downstream analysis** defaults to unchecked. Checking it includes blanks alongside study samples in detection filtering, imputation, normalization, PCA and exported analysis tables, while preserving their Blank sample role. With prepared data, only the selected adjustments apply. Changing this choice requires rerunning processing or reloading prepared data; the input review is retained. The integrated workflow retains all four normalizations (including PQN), the PCA 5% component-selection rule, PCA controls, comparisons and pathway annotations.

By default, Processing recognizes any sample ID starting with `QC`, including `QC1`, `QC-01-Chloroform` and `qcPool`. It also recognizes `QC` separated from surrounding text by punctuation or spaces, as in `Pooled_QC` and `Sample_QC_1`. An ID such as `StudyQC1` remains a study sample. Matching ignores case. To change the rule, edit **Import and sample-role settings → QC sample-ID pattern**, click **Review inputs** and check **Sample roles and metadata matching**.

In **Compare preprocessing**, lipidomics starts with **Total sum + Pareto** on the left and **PQN + Z-scaling** on the right. Metabolomics starts with **Total sum + Z-scaling** on both sides. The separate workflow selection for PCA and exports starts with Total sum and uses Pareto for lipidomics or Z-scaling for metabolomics.

Final PCA defaults to **Exclude QCs**. Choose **Include QCs** to fit eligible QCs alongside the study samples and any included blanks. **Compare preprocessing** still projects QCs onto the study fit.

The **PCA** summary shows the workflow, sample and feature counts, QC handling, and the combined contribution of the displayed components. For uncentered fits, percentages refer to the uncentered sum of squares. Switch views to see the relevant controls and a short reading guide. Expand **Plot guide and fit details** for the selection rules or **Pathway annotations (optional)** to upload a pathway file.

Choose a field under **Color scores by**, then open **Palette chooser** to edit group colors. Categorical **Scores** start with **Dark 2** and **Loadings** start with **NPG (Nature)**. Numeric fields use a gradient in Automatic mode. Select Categorical for numeric group codes. Search journal and fishualize palettes by name or enter a hex color beside a group. Sample colors also appear in Pairs and Biplot. Biplot arrows use the Loadings colors when both views use the same categorical pathway field.

In **Pairs**, select two to six components or drag inside a panel to focus on one pair. The summary follows the displayed components. Grid axes use fewer ticks when space is tight and abbreviate large numbers (for example, −100k means −100,000). This formatting also applies to comparison grids, PDFs and report figures. Score tables retain the original values. On phones, scroll horizontally to see the full grid.

Downloads include CSV/TSV matrices, PDFs, PCA models, ZIP bundles, HTML reports and portable report sources. Plot downloads preserve screen canvas dimensions, axis layout, display settings and zoom. Scores, loadings, biplot and the full pairs grid share the same plotting area and use the latest measured size across those tabs after resizing. Hidden tabs retain their measurements; plots not yet viewed use the corresponding container size when available. Long legends continue separately without reducing the plotting area.

Reports open with the selected workflow, QC criteria and recorded rationale. The run overview stays above the contents links on wide screens and collapses on smaller screens. Expand the supporting evidence, settings and methods for details. Printing expands the sections automatically.

Reports include all available PCA figures (scores, loadings, biplot, pairs and scree). The current exploratory comparison views appear side by side when space allows. Both comparisons and their legends render at 300 DPI and retain the captured geometry and zoom. Reports use template 0.15.0 and snapshot schema 6 with older-field compatibility. Results and exports belong to the current session and use temporary storage.

### 4. Omics Stitching (v2.12.7)

The **Example data** section sits below Author. **See corresponding publication** appears after **Charge with example data** successfully loads the example and opens the [publication supplied for the example data](https://www.tandfonline.com/doi/full/10.1080/19490976.2026.2778845) in a new tab. Returning to **Use own files** hides the publication button.

Select **Charge with example data** in that section to load the bundled metadata (Data sheet), TCMU reference peak areas and annotations, and SCFA peak areas and annotations. The button pairs and preprocesses the data, opens **Stitch diagnostics**, and makes the stitching controls available. The **Preprocess paired samples** button is disabled in example mode. Select **Run stitching assessment** to compare handles; final selection and export commitment remain interactive. **Use own files** returns to manual upload/review while retaining any files already selected in the session.

Both example methods use exact-Y annotation filtering, 50% minimum detection and 20%-of-minimum imputation. TCMU uses the inclusive 10,000 intensity cutoff and within-method TSN for the initial handle route. SCFA intensity filtering is disabled and it receives no within-method normalization. Blanks and QCs are excluded. The paired example contains 81 submitted samples, 191 TCMU metabolites, 37 SCFA metabolites and 7 shared handle candidates; one TCMU-only submitted sample is excluded and audited. After changing the route or reference in example mode, **Run stitching assessment** prepares inputs again from retained raw reviews as needed. Reference-total stitching requires the before-normalization confirmation and bypasses within-method normalization for both methods. The example files, preset and provenance notes are installed with the package and require no external paths or network access.

The sidebar reviews one file at a time: shared metadata, Dataset A, then Dataset B. Upload and confirm the shared metadata, using its preview to check formatting. After each peak-area upload, review its import result and processing settings, then confirm that file before continuing. Only shared metadata is supported. TXT/TSV uploads use tabs and CSV uploads use commas; there is no delimiter selector. Excel files retain sheet selection. Orientation is detected from headers and metadata ID matches; select it explicitly if ambiguous. For samples in rows, a sample-ID column can be selected anywhere in the table. Method labels include TCMU, SCFA, TBL, LM and GS.

Unnumbered sidebar cards use empty square icons for current/upcoming stages and check marks for completed stages; the main card identifies the current action. Browsing for metadata, peak-area or annotation files preserves the viewer position through file-dialog focus and upload/render updates. Deliberate scrolling or navigation takes precedence. File-review and confirmation actions return the viewer to the top, including when review reports an error. Completion and paired-sample counts are displayed as cards. Successful peak-area imports do not display a filename/row/column summary; file-specific errors remain visible.

Metadata imports accept `Acquired Sample ID (blank if new)` and display it as `Acquired Sample ID` in the preview, column selection and downstream metadata. Values are preserved, and duplicate headers created by the rename require correction. Acquired sample names are retained in method-prefixed metadata columns, such as `TBL_Acquired Sample Name` and `LM_Acquired Sample Name`, including report and metadata exports. Name differences between methods do not create conflicts. Only names belonging to the retained acquisition are included; multiple distinct names for that acquisition are preserved together using ` | `. Existing uploaded columns are preserved by adding a unique suffix to a generated column when needed. Shared sample attributes, such as treatment group, still require review if their values differ.

SciexOS sample-row exports with `Sample Name` and `Sample Type` columns are coerced automatically, including LM peak-area TXT exports. A leading non-measurement record populated with `UNKNOWN` (or `UNKOWN`) is removed; a genuine first sample with numeric measurements is retained. `Sample Name` supplies acquisition IDs, `Sample Type` is excluded, and the data is transposed internally to feature rows and sample columns. Area strings containing `N/A` become missing matrix cells, preserving all sample occurrences and the detection-filter denominator. Import review and provenance record the coercion and removed data-row positions. Other vendor preambles and unrelated annotation columns still require correction before upload.

For feature-row exports, a `Sample Type` annotation row below the headers is optional, including when a TXT export is saved as CSV in Excel. Orientation uses metadata sample-ID matches and the row/column placement of Sample Type/Batch annotations before ambiguous header labels such as `Sample Name`. The annotation row is excluded from measurements when present; deleting it does not change the imported measurements or sample order. Truly ambiguous layouts still require an explicit orientation.

Raw-data cleanup applies equally to CSV, TXT and Excel and follows the supplied transpose/adduct/all-missing cleanup strategies in memory. It removes `d7_SPLASH` standards and all-missing feature rows, preserving zero as a measurement at this stage. Shared Processing adduct/name cleanup includes TBL adduct and cholesterol water-loss labels, with unique suffixes for repeated cleaned names. When annotation filtering is enabled, TCM exact-`Y` approval, supported suffix removal and largest-total approved-signal selection occur before all-missing removal instead of generic adduct cleanup. Subsequent intensity, detection, imputation and normalization settings still apply; all-zero features can therefore be removed by detection filtering. Prepared-data mode preserves feature names and values and bypasses these preprocessing steps, while structural SciexOS coercion still applies. Report bundles include per-method `cleanup_exclusions` and `removed_NA_metab_list` tables. The Processing tab is unchanged.

Annotation approval matches the original feature identifier and requires uppercase `Y`. Stitching then removes trailing signal/polarity tokens (`_1`, `_2`, `_3`, `_pos`, `_neg`, `_1pos`, `_1neg`), including stacked suffixes: `Malate_2` becomes `Malate`, `5-Oxoproline_neg` becomes `5-Oxoproline`, and `Acetyl-CoA_1_neg` becomes `Acetyl-CoA`. Approved signals with the same cleaned name are grouped; the signal with the largest total across paired study samples is retained, with ties resolved by original input order. Original names, cleaned names, totals and decisions remain in the feature-selection audit. These extended suffix rules apply only to annotation-filtered raw data in Stitching; Processing retains its existing behavior.

1. **Review each file.** Each original acquisition occurrence retains its position even if its identifier is duplicated. The review table shows only unmapped IDs, conflicting mappings and repeated acquisitions within a method. Unmapped study samples default to **Remove**; conflicting mappings and repeated acquisitions require a decision. Names containing `Blank` or `QC` anywhere (case-insensitive) are identified without metadata and excluded from all Stitching preprocessing and analysis. Summary counts show these controls; they do not need individual decisions. Role and input-signal columns are omitted, and native dropdowns avoid the previous scrolling/header overlap.
2. **Pair samples automatically.** One acquired ID in each method maps to the same submitted ID: two acquired IDs across the pair of files are expected. No separate sample-matching confirmation is required. Submitted IDs present in only one file are removed, with their IDs shown in the sample-pairing summary. Genuine conflicting metadata values still require a choice. Changing a confirmed file invalidates that file's review and all dependent results; changing Dataset A requires reviewing Dataset B again. Stitching and PCA controls remain hidden until both files and any metadata conflicts are confirmed.
3. **Preprocess paired samples.** Independently enable annotation filtering, inclusive intensity threshold (default 10,000), detection filtering (default 50%), and feature-minimum imputation (default 20%). Annotation filtering uses exact-Y approval, suffix cleanup and largest-total approved-signal selection across paired study samples only; controls are excluded. Prepared-data mode and optional within-method TSN remain available for Dataset A, which initially defaults to TSN in the handle route. Dataset B is always a raw, unnormalized peak-area export: prepared-data and normalization questions are omitted and its within-method normalization is fixed to none. Reference-total stitching bypasses within-method normalization for both files. Processing is unchanged.
4. **Assess stitching.** The handle route tests every shared prepared feature, with an optional exact class-token filter for TBL+GS (for example Cer or GlcCer). Class scope changes handle candidates only. Box plots show agreement across other paired metabolites; larger points have native hover cards identifying the metabolite, candidate handle, agreement score, angle error and length error. Display jitter is deterministic so hover targets match the drawn points. Ranked dots show mean agreement + 1.5 x SD. The optimal-handle card preserves ties and insufficient-evidence cases. Manual selection is available among successfully fitted candidates. Choose **Use optimized handle** or **Choose manually**. The displayed assessment table omits evaluation-metabolite and imputed-handle counts and formats overall scores to three decimal places; full precision and diagnostic counts remain in the embedded report snapshot. Failed candidates remain visible. The preprocessing tab retains its audit table without the former bar plot. Reference-total stitching uses pre-normalization inputs and applies `mean(reference sample totals) / reference sample total` to BOTH methods once, matching the TBL-to-LM workflow. Reports include static pairs/2D figures and interactive 3D PCA; handle-ranking and agreement evidence is embedded in the standalone QMD for its diagnostic plots.
5. **Commit and export.** Select a source method for overlapping metabolites, keep both, or choose per metabolite. The policy applies to all shared features regardless of handle scope. PCA supports transformation, feature scaling, component selection and optional metadata color/shape (None means one point color). Candidate PCA uses both method measurements for diagnostics; final exported PCA follows overlap resolution. Commit before downloading final CSV, standalone editable QMD, HTML or a report bundle. The Results & downloads tab contains no matrix preview. Final CSV omits Feature_ID and Dataset. QMD embeds compressed plotting data and selected settings, without measurement or audit data tables. Reports show the final result and up to three ranked assessed handles in pairs, 3D and 2D subtabs. The compact bundle keeps report.qmd and README.txt at its root. The data/ subfolder contains stitched_data.csv, pca_scores.csv, pca_loadings.csv, pca_variance.csv, sample_metadata.csv, scaling_factors.csv and input_files.csv. The images/ subfolder contains 300 dpi JPEGs for every available report view: pairs scores, pairs loadings, 2D scores and 2D loadings. Filenames identify the view and plot type; automatic handle selection includes all reported ranked views. Images use the report settings, with pairs at least 7 x 7 inches and 2D plots at 9 x 6 inches. PCA CSVs contain all fitted components from the final stitched data after overlap resolution; if final PCA is unavailable, these three files are omitted and README.txt explains why. The QMD embeds report settings and plots independently of the CSVs. Replay scripts, RDS snapshots, intermediate matrices, detailed audit tables and separate PDFs are omitted. HTML bypasses archive generation and is cached until the committed result changes. Original uploads are not copied into the bundle. HTML requires the same Quarto setup as Processing.

The numerical core has no Shiny dependencies. Run `Rscript scripts/check_stitching.R` from the repository root for source-level numerical and export checks; the package's usual `testthat` workflow also includes these tests. Full dashboard acceptance requires the declared package dependencies and R >= 4.4.

#### Ranked PCA comparisons

The three PCA tabs follow the supplied Quarto report's ranked-handle layout. Each has subtabs for up to three successfully assessed handles, ordered by finite overall score; ties use the existing stable handle-name order. Choosing a different final handle does not replace this ranked comparison. If fewer than three ranked fits are available, only the available results are shown. Reference-total stitching has one PCA result rather than artificial handle ranks.

* **PCA Pairs:** GGally score and loading matrices across all components contributing at least 5%, with contribution percentages in the labels. Large matrices scroll horizontally.
* **3D PCA:** interactive Plotly scores and loadings. Each handle has its own X/Y/Z selectors; axes must be different and meet the 5% threshold. Hover identifies the sample or metabolite, method for loadings, and coordinates.
* **2D PCA:** scores, loadings and a component-contribution plot for each ranked handle, with independent X/Y selectors. Score color/shape fields are shared controls in the sidebar. The shared PCA scores palette selector applies to scores throughout all three views and committed report figures. Loadings always use dodgerblue for the reference set and goldenrod for the second set. Dark2 is the default, with fishualize palettes searchable by common or scientific name. When more than eight categories need colors, Dark2 switches automatically to the expandable HCL Dark 3 palette. Missing metadata values use gray.

Exactly 5% qualifies; components below 5% are not drawn or offered in selectors. If fewer than two/three components qualify, the affected view explains that it cannot be drawn instead of introducing low-contribution axes. This is a display rule: complete fitted PCA models, variance tables, and the existing PC1-PC2 handle-ranking calculation are retained. These dashboard comparisons precede overlap resolution. Reports include the final selected feature matrix PCA and up to three ranked assessments in separate subtabs, with the same component threshold. Final PCA follows overlap resolution; ranked assessments retain both method measurements. Exported 3D plots support rotation and hover, using the first three qualifying PCs; axis selectors remain available in the dashboard.

Runtime dependencies now include `GGally` and `plotly`; install the updated package dependencies before launching this version. Processing's PCA workflow is unchanged.

## Package functions

Load the package with:

``` r
library(MetLipAutomation)
```

| Function | Description |
|------------------------------------|------------------------------------|
| `generate_sample_meta_data()` | Expands project, subject, condition, matrix, and replicate inputs into submitted sample metadata; optionally writes CSV. |
| `generate_plate_meta_data()` | Assigns submitted samples to batches, plates, and 54-vial positions, reserving QC and blank locations; optionally writes CSV. |
| `process_plate_data()` | Joins plate metadata and acquired-sample data and returns plate loading, QC, blank, and project-ID data. |
| `generate_sequence()` | Writes SciexOS-formatted CSV sequences with randomization and QC/blank insertion controls. |
| `process_acquisition_ids()` | Expands submitted samples by selected built-in MS methods and creates acquired IDs; it expects an Excel workbook in the working directory and writes an acquired-samples workbook. |
| `process_acquisition_ids_reduced()` | Adds a project ID parsed from the first Excel filename in the working directory. |
| `append_project_name()` | Adds or replaces a project-ID column in a data frame. |
| `vectorize_input()` | Converts delimited interactive console input to a vector. |

### Typical programmatic pipeline

``` r
sample_meta <- generate_sample_meta_data(
  project_id = "example-project",
  conditions = c("control", "treated"),
  matrices = c("plasma"),
  replicates = 1,
  num_subjects = 12,
  path = NULL
)

plate_meta <- generate_plate_meta_data(sample_meta, path = NULL)
# Acquired data must contain Project_ID, Submitted Sample Ids, Matrix,
# MS_method, Acquired_Sample_ID, and the fields used by process_plate_data().
plate_results <- process_plate_data(plate_meta, acquired_samples)

generate_sequence(
  plate_results$plate_loading,
  plate_results$qc_plate_data,
  plate_results$blank_plate_data,
  plate_results$project_id,
  injection_vol = 5,
  output_dir = "sequence-output"
)
```

## Data and output conventions

- `generate_plate_meta_data()` uses 54 positions per plate, one blank per batch, one QC per matrix, and three plates per batch unless its parameters are changed.
- Plate assignment deduplicates by `Matrix` and `Submitted Sample Ids`; the same submitted ID can therefore be represented once per matrix.
- Randomized sequence generation is reproducible: it uses deterministic, independent seeds for each MS method, matrix, and batch combination.
- Sequence CSVs use the SciexOS columns `Sample Name`, `MS Method`, `LC Method`, `Rack Type`, `Plate Type`, `Plate Position`, `Vial Position`, `Injection Volume`, `Sample Type`, and `Data File`.
- `process_acquisition_ids()` and `process_acquisition_ids_reduced()` infer project details from the first `.xlsx` filename in the current working directory. Run them in a directory containing only the intended input workbook.

## Development

Run the package tests from the repository root:

``` r
devtools::test()
```

Generate or refresh package documentation after changing roxygen comments:

``` r
devtools::document()
```

The project is distributed under the [MIT License](LICENSE.md).
