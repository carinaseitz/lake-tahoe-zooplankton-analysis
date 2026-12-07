# Beyond vertical migration: seasonal, spatial, and diel heterogeneity of zooplankton communities in a deep oligotrophic lake

This repository contains data and R code for analyzing seasonal, diel, vertical,
and spatial variation in zooplankton abundance in Lake Tahoe. The workflow
also relates zooplankton community composition to temperature, dissolved oxygen, and chlorophyll-*a*.

## Repository structure

```text
.
├── R/                    Numbered analysis scripts
├── data/
│   ├── raw/              Original analysis inputs
│   └── processed/        Prepared inputs used by specific analyses
├── docs/                 Data dictionary and repository notes
├── outputs/
│   ├── figures/          Generated figures
	└── generated/
	└── generated svg
	└── final
│   └── tables/           Generated tables and model results
├── run_all.R             Runs the complete workflow in order
├── DESCRIPTION           R package dependencies
├── CITATION.cff          Citation metadata
└── LICENSES.md           License scope
```

## Requirements

- R 4.3 or newer is recommended.
- Required packages are listed in `DESCRIPTION`.

Install missing packages with:

```r
install.packages(c(
  "car", "emmeans", "ggforce", "ggrepel", "lme4", "lmerTest",
  "scales", "tidyverse", "vegan"
))
```

## Reproduce the analysis

1. Download or clone this repository.
2. Open `lake-tahoe-zooplankton-analysis.Rproj` in RStudio, or set the repository
   root as the R working directory.
3. Start a clean R session.
4. Run:

```r
source("run_all.R")
```

The scripts write results to `outputs/figures/` and `outputs/tables/`. Each
numbered script can also be run independently from the repository root.

## Analysis workflow

| Script | Purpose |
| --- | --- |
| `R/01_physical_chemical_analysis.R` | Physical profiles, maximum chlorophyll-*a* depth, and an operational epilimnion-depth estimate |
| `R/02_zooplankton_summaries_figures.R` | Abundance summaries and descriptive figures |
| `R/03_multivariate_rda.R` | Hellinger-transformed redundancy analysis (RDA) and permutation tests |
| `R/04_abundance_models.R` | Mixed and linear models plus diel-comparison summaries |
| `R/05_spatial_zooplankton_plot.R` | Spatial pie-symbol plot of epilimnetic density and taxonomic composition |

## Important analytical notes

- `EpilimnionDepth` is an operational estimate: the shallower depth bounding the
  interval with the largest absolute temperature gradient. It is not a
  density-based mixed-layer estimate.
- The 5-m linear-model analysis retains the original `< 20,000` abundance filter.
  Excluded records are written to `outputs/tables/excluded_5m_high_abundance.csv`
  for transparency. 

## Citation

Seitz, C., Scordo, F., Suenaga, E., Bess, Z., Carlson, E., Senft, K., & Chandra, S. (2026). Beyond vertical migration: seasonal, spatial, and diel heterogeneity of zooplankton communities in a deep oligotrophic lake (Version v1.0.1) [Computer software]. Zenodo. https://doi.org/10.5281/zenodo.24950683

> Data and R code supporting this study are available in the project's GitHub
> repository. The exact release used for the publication is archived in Zenodo
> at DOI: [[(https://doi.org/10.5281/zenodo.24950683)]]
## Licenses

- R code and software-related files: MIT License.
- Data, figures, tables, and documentation: Creative Commons Attribution 4.0
  International (CC BY 4.0).

See `LICENSES.md` for the precise file-level scope and attribution guidance.

