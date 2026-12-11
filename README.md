# ESD_BMS_Curriculum_Mapping_Strathclyde

R scripts for the analysis and figures in the ESD curriculum mapping paper:
student (SOS-UK) and staff ESD mapping of the BMS curriculum, significance
testing, and staff/student comparison.

Archived on Zenodo: https://doi.org/10.5281/zenodo.22231832

## Project structure

```
ESD_BMS_Curriculum_Mapping_Strathclyde/
├── ESD_BMS_Curriculum_Mapping_Strathclyde.Rproj
├── run_all.R                    # reruns the full analysis
├── R/
│   ├── 00_setup.R               # packages, paths, palette, theme, save_figure()
│   ├── 01_student_mapping.R     # student figures
│   ├── 02_sdg_wedding_cake.R    # SDG wedding cake figure
│   ├── 03_staff_mapping.R       # staff data prep and staff/student comparison
│   ├── 04_significance_tests.R  # Kruskal-Wallis / Wilcoxon tests, annotated figures
│   └── 05_significance_table.R  # supplementary significance table (S5)
├── data/
│   ├── raw/                     # input files (not shared - see data/raw/README.md)
│   └── processed/               # created by the scripts
└── outputs/                     # created by the scripts
    ├── figures/pdf/             # vector PDF (Cairo)
    ├── figures/png/             # 600 dpi PNG
    ├── interactive/             # plotly HTML
    └── tables/
```

## How to run

1. Open `ESD_BMS_Curriculum_Mapping_Strathclyde.Rproj` in RStudio.
2. Copy the two input files into `data/raw/` (names in `data/raw/README.md`).
3. Run `run_all.R`. Missing packages are installed on first run.

Any single script in `R/` can also be run on its own; each one loads
`00_setup.R` and any earlier script it depends on.

The raw data contain participant responses and are not included in this
repository. The scripts document every cleaning and analysis step.

## Requirements

R 4.6.0 and the packages listed in `R/00_setup.R`. PDF export uses the Cairo
device; on macOS this needs XQuartz (https://www.xquartz.org) if
`capabilities("cairo")` returns `FALSE`.
