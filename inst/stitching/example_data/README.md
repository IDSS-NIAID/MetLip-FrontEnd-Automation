# Stitching example inputs

**Charge with example data** loads these installed files, applies `example.json`, pairs
and preprocesses the datasets, and opens Stitch diagnostics. The user runs the
stitching assessment and commits a final selection interactively. No external
paths or network access are required. **Use own files** returns to manual review.

The example controls are in their own section below Author. After loading the
example, the **See corresponding publication** button opens the user-supplied
[publication corresponding to these example data](https://www.tandfonline.com/doi/full/10.1080/19490976.2026.2778845)
in a new browser tab. Returning to **Use own files** hides this link.

| Role | Bundled file | Source |
| --- | --- | --- |
| Shared metadata | `shared_metadata.xlsx` | `TAS namasivayams-20250408-ML1 Acquired Samples.xlsx`, Data sheet only |
| Reference TCMU peak areas | `tcmu_peak_areas.csv` | `namasivayams-20250408-ML1 TCMU Data.csv` |
| Reference annotations | `tcmu_peak_picking_notes.csv` | `TCMU_Peak_Picking_Notes.csv` |
| Second SCFA peak areas | `scfa_peak_areas.csv` | `namasivayams-20250408-ML1 SCFA Data.csv` |
| Second annotations | `scfa_peak_picking_notes.csv` | `SCFA_Peak_Picking_Notes.csv` |

The CSV files are unchanged copies of the supplied inputs. The metadata retains
the original Data sheet; Sheet1 was removed as requested. Its acquired-ID header
is standardized during import by Stitching.

Both methods use raw data, exact-uppercase-Y annotation approval, supported
signal/polarity suffix cleanup, highest-total approved signal per cleaned name,
minimum study-sample detection 50%, and imputation at 20% of the feature's minimum
positive intensity. Blanks and QCs are excluded. TCMU uses the inclusive 10,000
intensity cutoff and within-method TSN for the initial handle route. SCFA intensity
filtering is disabled and within-method normalization is none. Reference-total
stitching reruns preprocessing from the retained raw reviews, bypassing TSN.

Paired validation retains 81 submitted samples, 191 TCMU metabolites and 37 SCFA
metabolites, including 7 shared handle candidates. One TCMU-only submitted sample
is excluded and audited. TCMU begins with 275 features and 98 acquisitions
(82 study, 7 blank, 9 QC); SCFA begins with 60 features and 102 acquisitions
(81 study, 11 blank, 10 QC). Annotation approval retains 196 TCMU signals and 37
SCFA signals before subsequent filters. Prepared values are finite and positive.
