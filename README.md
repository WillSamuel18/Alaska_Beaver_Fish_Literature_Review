# Damming evidence? A synthesis of beaver effects on fish in Alaska

Data and R code for:

Samuel, W. T., & Larson, E. I. (submitted). Damming evidence? A synthesis of beaver effects on fish in Alaska. *Fisheries*.

The review compiles 75 documents (peer-reviewed papers, theses, agency reports, and written records of traditional ecological knowledge) describing beaver effects on fish in Alaska and transboundary Yukon River watersheds. This repository holds the coded dataset and the script that produces the summary statistics and Figures 2–4.

## Contents

| File | Description |
|---|---|
| `Lit review.R` | Summary statistics and Figures 2–4 |
| `Annotated bibliography Final.xlsx` | Coded dataset (see below) |
| `Figures/` | Figure outputs (see below) |
| `Alaska_Beaver_Fish_Literature_Review.Rproj` | RStudio project file |

## Data

`Annotated bibliography Final.xlsx` has two tabs that the script reads:

- **Final Literature Used for Figs**: one row per document (79 rows). The 75 documents with `Include in Map = Y` are the documents analyzed in the review; the other 4 were reviewed and excluded (reasons in `Notes`). Columns record the citation, year, title, data type (empirical, management action, or TEK), document type, region, approximate coordinates, overall effect on fish (positive, mixed, neutral, or negative), lateral dam position, and representative quotes.
- **Species effects**: one row per document × species (138 rows), with the effect on that species, the life stages involved, and a supporting quote with page number.

Supplement S1 of the paper is the formatted version of these data, with full field definitions, coding rules, and the literature search terms.

## Figures

Each figure is saved in two versions:

- `... (colorblind).jpeg`: colorblind-friendly palette, produced by the current script and used in the manuscript.
- Files without "(colorblind)": the same data in the original color palette, produced by an earlier version of the script (see the commit history).

| File | Manuscript figure |
|---|---|
| `panel` | Figure 2 (A–D combined) |
| `effects_plot` | Figure 2A: effects by region |
| `datatype_plot` | Figure 2B: effects by data type |
| `Regions_plot` | Figure 2C: data type by region |
| `pubs_over_time` | Figure 2D: documents by decade |
| `species_effects_effort` | Figure 3: effects and research effort by species |
| `lifestage_position_plot` | Figure 4 (A–B combined) |
| `lifestage_plot` | Figure 4A: effects by life stage |

Figure 1 (map) and the photographs in Figures 5–8 were not produced with this code.

## Reproducing the analysis

1. Open `Alaska_Beaver_Fish_Literature_Review.Rproj` in RStudio.
2. Install the packages if needed: `install.packages(c("tidyverse", "readxl", "cowplot", "patchwork"))`.
3. Run `Lit review.R`. Summary counts print to the console (expected values are noted in the script) and figures are written to `Figures/`.

## Contact

Will Samuel, International Arctic Research Center, University of Alaska Fairbanks (wtsamuel@alaska.edu)
