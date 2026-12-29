# CVFcentroid

<img src="man/figures/logo-hex.png" alt="CVFcentroid hex sticker with eight sectors and a central dot" width="160">

**CVFcentroid** analyzes paired Organizational Culture Assessment Instrument
(OCAI) responses using the Competing Values Framework (CVF). It locates each
respondent in the CVF space for their perceived culture (**NOW**) and their
preferred culture (**PREFERRED**). It identifies four pure orientations, four
blended orientations, and a central **Balanced** category. The paired positions
show the direction and magnitude of desired change.

## Installation

The package requires R 4.1.0 or later. Once CVFcentroid is available on CRAN,
install it and the optional Excel reader with:

```r
install.packages(c("CVFcentroid", "readxl"))
```

To install from the local source archive,
run the following from the directory containing the archive.

```r
install.packages(c("dplyr", "ggrepel", "ggplot2", "gt", "svglite", "tidyr", "writexl", "readxl"))
install.packages("CVFcentroid_0.1.8.tar.gz", repos = NULL, type = "source")
```

The analysis takes an R data frame. The optional `readxl` package is useful when
starting from an Excel workbook.

## Input format

Supply one row per respondent. `ID` must be unique and nonmissing. Each
condition has four nonnegative scores expected to sum to 100. The columns hold
the four final culture-type scores for that condition.

| Culture type | NOW | PREFERRED |
| --- | --- | --- |
| Clan | `An` | `Ap` |
| Adhocracy | `Bn` | `Bp` |
| Market | `Cn` | `Cp` |
| Hierarchy | `Dn` | `Dp` |

For Excel, use `readxl::read_excel("your-ocai-data.xlsx")` and map the column
names to those shown above. Keep the respondent identifier available if you
plan to join the individual results to other variables.

## Analyze an Excel file

```r
library(CVFcentroid)

accept_pct <- 2
rescale_pct <- 6

input_file <- file.choose()
scores <- readxl::read_excel(input_file, sheet = 1)
result <- ocai_analyze(scores, accept_pct = accept_pct, rescale_pct = rescale_pct)

output_dir <- file.path(dirname(input_file), "output")
ocai_export(result, output_dir)

cat("Included respondents:", nrow(result$respondents), "of", nrow(scores), "\n")
print(result$composition)
cat("Output directory:", normalizePath(output_dir, mustWork = TRUE), "\n")
```

The example accepts deviations of up to 2% and rescales deviations above 2%
through 6%. Omit both arguments to use the 1% and 5% defaults. The export
creates the output directory and writes the citation file automatically.
Rerunning the workflow in the same directory replaces files with matching names.

## Try the analysis without an Excel file

This runnable example uses invented scores.

```r
library(CVFcentroid)

scores <- data.frame(
  ID = c("A", "B", "C", "D"),
  An = c(42, 25, 16, 25), Bn = c(24, 21, 20, 25),
  Cn = c(14, 33, 39, 25), Dn = c(20, 21, 25, 25),
  Ap = c(48, 34, 24, 25), Bp = c(24, 32, 27, 25),
  Cp = c(12, 16, 30, 25), Dp = c(16, 18, 19, 25)
)

result <- ocai_analyze(scores, accept_pct = 1, rescale_pct = 5)
result$composition
result$change

ocai_plots(result)$PREF_subc_Coxcomb
ocai_tables(result)$Table5_organizational_profile
ocai_export(result, "ocai-results")
```

## Validation and classification

The thresholds are percentages relative to the target total of 100. NOW and
PREFERRED totals are checked separately.

| Default deviation | Action |
| --- | --- |
| At most 1% | Accept as supplied |
| Above 1% through 5% | Rescale the four scores proportionally to 100 |
| Above 5% through 10% | Flag for review and omit from the current analysis |
| Above 10%, or an invalid score | Exclude the respondent from the analysis |

Both conditions must pass for a respondent to enter the paired analysis.
Run `ocai_validate(scores)` to inspect the audit before calculating any
results. The `accept_pct` and `rescale_pct` arguments let you set the first
two thresholds.

For each condition, the CVF coordinates are `x = (B - D) / 2` and
`y = (A - C) / 2`. Non-Balanced positions are assigned to a pure or blended
sector by their direction. A position at the origin or with a radius below
the Balanced threshold is classified as Balanced. By default that threshold
is the standard deviation of radial lengths divided by their mean, calculated
separately for NOW and PREFERRED. See `?ocai_analyze` for alternative
denominator settings.

## Results and export

| Result | Contents |
| --- | --- |
| `result$validation` | Original totals, validation decision per condition, and inclusion flag |
| `result$individual_profile` | Paired scores, vector lengths and directions, and nominal subculture labels |
| `result$composition` | Subculture counts and shares by condition |
| `result$subcultures` | PREFERRED-defined group summaries including both centroid positions and the H index |
| `result$profile` | Culture-type means, standard deviations, paired differences, confidence intervals, and tests |
| `result$positions`, `result$change` | Centroids, dispersion, and movement statistics |

The distance between the NOW and PREFERRED centroids describes the overall
direction and magnitude of movement. The mean of individual movement lengths
describes how far respondents typically wish to move. These values can
differ when individual changes point in different directions.

`ocai_plots()` returns editable ggplot objects for the profile radar, point
clouds, two Coxcomb charts, and the final subculture centroid diagram. The
Coxcomb charts use a common scale and show Balanced at the center. All
percentages use the included respondents as the denominator.

`ocai_tables()` returns formatted `gt` tables. `ocai_export()` writes them as
HTML with the underlying results in XLSX, and saves figures in PNG and SVG.
It also writes `OCAI_SPSS_profile.xlsx` and `OCAI_SPSS_profile.csv`, which can
be joined to other data by `ID`. An angle in `NP_Direction` is measured in
degrees counterclockwise from the positive x-axis. A zero-length movement
has no direction and its direction field is blank in the export.

## Citation and license

If you use CVFcentroid in a publication, please cite the original method
article [Kasa (2025)](https://doi.org/10.1057/s41599-025-05819-3). R provides
the full citation and a BibTeX entry. Each export also writes
`please cite me.txt` with the full reference and DOI.

```r
citation("CVFcentroid")
toBibtex(citation("CVFcentroid"))
```

CVFcentroid is distributed under the
[GNU General Public License, version 3](https://www.gnu.org/licenses/gpl-3.0.html).
