# MetLip Front-End Automation

`MetLipAutomation` is an R package and four-tab Shiny dashboard for metabolomics and lipidomics. Version **2.8.2** supports Technology Accessioning System (TAS) sample retrieval, acquired-sample naming, plate metadata, SciexOS sequence files, independent processing of acquired data with MetLip Processing v2.6.0, and Omics Stitching v2.8.2.

Version `2.8.2` is a **release candidate until the merge and deployment checks pass**. A version label alone does not identify a tested GitHub commit. See [merge and Connect deployment instructions](deploy/connect/README.md) for validation, revision pinning, staging acceptance and rollback.

Version 2.8.2 preserves acquired sample names separately per method and excludes them from shared-sample metadata conflict checks. Genuine disagreements in attributes such as treatment group still require review. Header standardization from 2.8.1 and the sequential file-review workflow from 2.8.0 are retained.

The repository contains:

| Path | Purpose |
|------------------------------------|------------------------------------|
| `R/` | Reusable package functions for metadata, plate, and sequence generation. |
| `R/load_MetLip_FrontEnd.R` | Public launcher for TAS Accelerator, Sequence Generator, MetLip Processing and Omics Stitching. |
| `R/processing_*.R` | Processing helpers and session-scoped modules. |
| `R/stitching_*.R` | Stitching numerical core, acquisition review, Shiny modules and portable report exports. |
| `inst/processing/` | Installed browser assets, report templates and portable report helpers. |
| `inst/stitching/` | Installed Stitching report template and replay helper. |
| `inst/branding/` | Installed dashboard branding. |
| `deploy/connect/` | Deployment entry point, dependency lockfile and local preparation instructions. |
| `tests/testthat/` | Automated tests for TAS, sequences, plate metadata, processing, plots and stitching. |
| `scripts/` | Development and exploratory scripts; these are not the supported application entry point. |

## Requirements and installation

The package requires **R 4.4 or later**. The checked-in deployment lockfile is a historical 2.6.0 local snapshot recording **R 4.6.1**; it has not been regenerated or validated for 2.8.2. Select an available supported R runtime on the target host and regenerate the lockfile from the tested installation before deploying. `qcdrift` is pinned to `Hood-BIFX/qcdrift@d4cc6399e0ed54748d787290494d0118a0ab9c2c`. Report R packages are declared in the package's `Suggests` and explicitly included in the deployment environment: `quarto`, `knitr`, `rmarkdown` and `htmltools`.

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

In **Compare preprocessing**, Left scaling and Right scaling both start with **Z-scaling**. The other choices are Pareto, Center only, and None, in that order. When you commit a workflow for PCA and exports, **Feature scaling** defaults to Pareto for lipidomics and Z-scaling for metabolomics.

In PCA, open **Palette chooser** after **Tables** to edit categorical group colors. **Scores** start with **Dark 2** and **Loadings** with **Coho salmon** (*Oncorhynchus kisutch*). Both menus list Dark 2 first, followed by five ggsci palettes (NPG, AAAS, NEJM, Lancet, JAMA) and then fishualize palettes sorted by common name. Search by common or scientific name, or enter a hex color beside a group. Sample colors also appear in Pairs and Biplot. Biplot arrows use the Loadings colors when both views use the same categorical pathway field.

Downloads include CSV/TSV matrices, PDFs, PCA models, ZIP bundles, HTML reports and portable report sources. Plot downloads preserve screen canvas dimensions, axis layout, display settings and zoom. Scores, loadings, biplot and the full pairs grid share the same plotting area and use the latest measured size across those tabs after resizing. Hidden tabs retain their measurements; plots not yet viewed use the corresponding container size when available. Long legends continue separately without reducing the plotting area.

Reports include all available PCA figures (scores, loadings, biplot, pairs and scree) and the current left/right exploratory comparison views, labeled separately from the committed workflow. Report images scale proportionally, and the source archive retains their captured geometry and settings. Reports use template 0.14.0 and snapshot schema 6 with older-field compatibility. Normalization-factor tables and exports remain available; the retired factor plot remains excluded. Results and exports belong to the current session and use temporary storage.

### 4. Omics Stitching (v2.8.2)

The sidebar reviews one file at a time: shared metadata, Dataset A, then Dataset B. Upload and confirm the shared metadata, using its preview to check formatting. After each peak-area upload, review its import result and processing settings, then confirm that file before continuing. Only shared metadata is supported. TXT/TSV uploads use tabs and CSV uploads use commas; there is no delimiter selector. Excel files retain sheet selection. Orientation is detected from headers and metadata ID matches; select it explicitly if ambiguous. For samples in rows, a sample-ID column can be selected anywhere in the table. Method labels include TCMU, SCFA, TBL, LM and GS.

Metadata imports accept `Acquired Sample ID (blank if new)` and display it as `Acquired Sample ID` in the preview, column selection and downstream metadata. Values are preserved, and duplicate headers created by the rename require correction. Acquired sample names are retained in method-prefixed metadata columns, such as `TBL_Acquired Sample Name` and `LM_Acquired Sample Name`, including report and metadata exports. Name differences between methods do not create conflicts. Only names belonging to the retained acquisition are included; multiple distinct names for that acquisition are preserved together using ` | `. Existing uploaded columns are preserved by adding a unique suffix to a generated column when needed. Shared sample attributes, such as treatment group, still require review if their values differ.

SciexOS sample-row exports with `Sample Name` and `Sample Type` columns are coerced automatically, including LM peak-area TXT exports. A leading non-measurement record populated with `UNKNOWN` (or `UNKOWN`) is removed; a genuine first sample with numeric measurements is retained. `Sample Name` supplies acquisition IDs, `Sample Type` is excluded, and the data is transposed internally to feature rows and sample columns. Area strings containing `N/A` become missing matrix cells, preserving all sample occurrences and the detection-filter denominator. Import review and provenance record the coercion and removed data-row positions. Other vendor preambles and unrelated annotation columns still require correction before upload.

Raw-data cleanup applies equally to CSV, TXT and Excel and follows the supplied transpose/adduct/all-missing cleanup strategies in memory. It removes `d7_SPLASH` standards and all-missing feature rows, preserving zero as a measurement at this stage. Shared Processing adduct/name cleanup includes TBL adduct and cholesterol water-loss labels, with unique suffixes for repeated cleaned names. When annotation filtering is enabled, TCM exact-`Y` approval, supported suffix removal and largest-total approved-signal selection occur before all-missing removal instead of generic adduct cleanup. Subsequent intensity, detection, imputation and normalization settings still apply; all-zero features can therefore be removed by detection filtering. Prepared-data mode preserves feature names and values and bypasses these preprocessing steps, while structural SciexOS coercion still applies. Report bundles include per-method `cleanup_exclusions` and `removed_NA_metab_list` tables. The Processing tab is unchanged.

1. **Review each file.** Each original acquisition occurrence retains its position even if its identifier is duplicated. The review table shows only unmapped IDs, conflicting mappings and repeated acquisitions within a method. Unmapped study samples default to **Remove**; conflicting mappings and repeated acquisitions require a decision. Names containing `Blank` or `QC` anywhere (case-insensitive) are identified without metadata and excluded from all Stitching preprocessing and analysis. Summary counts show these controls; they do not need individual decisions. Role and input-signal columns are omitted, and native dropdowns avoid the previous scrolling/header overlap.
2. **Pair samples automatically.** One acquired ID in each method maps to the same submitted ID: two acquired IDs across the pair of files are expected. No separate sample-matching confirmation is required. Submitted IDs present in only one file are removed, with their IDs shown in a summary and recorded in exports. Genuine conflicting metadata values still require a choice. Changing a confirmed file invalidates that file's review and all dependent results; changing Dataset A requires reviewing Dataset B again. Stitching and PCA controls remain hidden until both files and any metadata conflicts are confirmed.
3. **Preprocess paired samples.** Independently enable annotation filtering, inclusive intensity threshold (default 10,000), detection filtering (default 50%), and feature-minimum imputation (default 20%). Annotation filtering uses exact-Y approval, suffix cleanup and largest-total approved-signal selection across paired study samples only; controls are excluded. Prepared-data mode and optional within-method TSN remain available for Dataset A, which initially defaults to TSN in the handle route. Dataset B is always a raw, unnormalized peak-area export: prepared-data and normalization questions are omitted and its within-method normalization is fixed to none. Reference-total stitching bypasses within-method normalization for both files. Processing is unchanged.
4. **Assess stitching.** The handle route tests every shared prepared feature, with an optional exact class-token filter for TBL+GS (for example Cer or GlcCer). Class scope changes handle candidates only. Box plots show agreement across other paired metabolites; ranked dots show mean agreement + 1.5 x SD. The optimal-handle card preserves ties and insufficient-evidence cases. Manual selection is available among successfully fitted candidates. Imputed handle cells and failed candidates are recorded. Reference-total stitching uses pre-normalization inputs and applies `mean(reference sample totals) / reference sample total` to BOTH methods once, matching the TBL-to-LM workflow.
5. **Commit and export.** Select a source method for overlapping metabolites, keep both, or choose per metabolite. The policy applies to all shared features regardless of handle scope. PCA supports transformation, feature scaling, component selection and optional metadata color/shape (None means one point color). Candidate PCA uses both method measurements for diagnostics; final exported PCA follows overlap resolution. Commit before downloading final CSV, standalone editable QMD, HTML or a report bundle. QMD embeds its tables and figure snapshot; the bundle adds complete tables, PDFs, fitted models, prepared matrices, imputation masks, settings, file checksums and a replay script. Original uploads are not copied into the bundle. HTML requires the same Quarto setup as Processing.

The numerical core has no Shiny dependencies. Run `Rscript scripts/check_stitching.R` from the repository root for source-level numerical and export checks; the package's usual `testthat` workflow also includes these tests. Full dashboard acceptance requires the declared package dependencies and R >= 4.4.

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
