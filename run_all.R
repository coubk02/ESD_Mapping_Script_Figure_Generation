# =============================================================================
# run_all.R
# Reruns the full analysis from the raw data in data/raw/.
#
# 1. Open ESD_Mapping_Script_Figure_Generation.Rproj in RStudio.
# 2. Put both input files in data/raw/ (see data/raw/README.md).
# 3. Run this script.
#
# Outputs:
#   data/processed/       cleaned staff data, student hand-off file, name lookup
#   outputs/figures/pdf/  vector figures (journal / Inkscape)
#   outputs/figures/png/  600 dpi figures (Word manuscript)
#   outputs/interactive/  plotly HTML heatmaps
#   outputs/tables/       supplementary tables (CSV and xlsx)
# =============================================================================

source(here::here("R", "01_student_mapping.R"))    # student figures
source(here::here("R", "02_sdg_wedding_cake.R"))   # SDG wedding cake figure
source(here::here("R", "03_staff_mapping.R"))      # staff data prep, staff figures, staff/student comparison
source(here::here("R", "05_significance_table.R")) # runs 04_significance_tests.R (stats and
                                                   # annotated figures), then writes Table S5

sessionInfo()   # records package versions used for this run
