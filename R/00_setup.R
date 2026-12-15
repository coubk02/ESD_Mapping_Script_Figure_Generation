# =============================================================================
# 00_setup.R
# Shared set-up for every script in this project: packages, folder paths,
# the shared colour palette and theme, and the figure export helper.
#
# Every other script starts with source(here::here("R", "00_setup.R")), so
# each one can be run on its own, or all together through run_all.R.
#
# Paths are built with here::here(), which finds the project folder from the
# .Rproj file. Open ESD_Mapping_Script_Figure_Generation.Rproj before running anything and no file
# paths need editing.
# =============================================================================

# ---- 1. Packages --------------------------------------------------------------
required_packages <- c(
  "here", "readxl", "tidyverse", "plotly", "htmlwidgets", "ggh4x", "ggtext",
  "ggsignif", "ggnewscale", "scales", "patchwork", "gridExtra", "writexl"
)
missing_packages <- setdiff(required_packages, rownames(installed.packages()))
if (length(missing_packages) > 0) install.packages(missing_packages)

library(here)
library(readxl)
library(tidyverse)     # dplyr, tidyr, readr, stringr, forcats, ggplot2
library(plotly)        # hover tooltips on any ggplot via ggplotly()
library(htmlwidgets)   # saveWidget() for standalone interactive HTML
library(ggh4x)         # per-panel facet strip colours (programme heatmap)
library(scales)

# ---- 2. Folder paths ----------------------------------------------------------
RAW_DIR   <- here("data", "raw")          # untouched input files (not on GitHub)
PROC_DIR  <- here("data", "processed")    # files the scripts create from raw data
FIG_DIR   <- here("outputs", "figures")   # pdf/ and png/ subfolders
HTML_DIR  <- here("outputs", "interactive")
TABLE_DIR <- here("outputs", "tables")

# Input file names. Put both files in data/raw/ with exactly these names.
STUDENT_FILE <- file.path(RAW_DIR, "SOS_mapping_cleaned.xlsx")
STAFF_FILE   <- file.path(RAW_DIR, "ESD_Mapping_Tool_SCI_Pharmacy_Biomedical_Sciences_June24_ALL_MODULES.xlsx")

for (d in c(PROC_DIR, file.path(FIG_DIR, "pdf"), file.path(FIG_DIR, "png"), HTML_DIR, TABLE_DIR)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

for (f in c(STUDENT_FILE, STAFF_FILE)) {
  if (!file.exists(f)) {
    stop("Input file not found: ", f,
         "\nCopy it into data/raw/ and check the name matches 00_setup.R.", call. = FALSE)
  }
}

# ---- 3. Figure export helper --------------------------------------------------
# Writes every figure twice:
#   outputs/figures/pdf/<name>.pdf  vector PDF via Cairo (fonts embedded) - for
#                                   the journal and for editing in Inkscape
#   outputs/figures/png/<name>.png  600 dpi PNG - for the Word manuscript
# Give width and height at the size the figure will appear on the page.
save_figure <- function(name, plot, width_cm = 16, height_cm = 12, bg = "white") {
  ggsave(file.path(FIG_DIR, "pdf", paste0(name, ".pdf")), plot,
         width = width_cm, height = height_cm, units = "cm",
         device = cairo_pdf, bg = bg)
  ggsave(file.path(FIG_DIR, "png", paste0(name, ".png")), plot,
         width = width_cm, height = height_cm, units = "cm",
         dpi = 600, bg = bg)
  invisible(name)
}

# ---- 4. Shared palette and theme ----------------------------------------------
# Shared visual language — keep this identical across every chart in the story
# so a reader learns the encoding once (matches the HTML prototype's palette).
SCALE_LOW  <- "#ECEAE3"   # 0 - not covered
SCALE_MID  <- "#A9D3C8"   # 1 - included a little (implicit)
SCALE_HIGH <- "#2F6F6B"   # 2 - included a lot (explicit)

# One fixed programme -> colour mapping, defined ONCE and reused everywhere a
# programme needs a colour (2b's dot colours, and the facet strip colours on
# the programme heatmap). This guarantees a colour always means the same
# programme across every plot in the script, rather than each plot picking
# its own colours independently (which risks the same colour meaning two
# different programmes in two different charts).
PROGRAMME_COLOURS <- c(
  "BSc (Hons) Biomedical Science"             = "#1B9E77",
  "BSc (Hons) Immunology and Pharmacology"    = "#D95F02",
  "BSc (Hons) Biochemistry and Pharmacology"  = "#7570B3",
  "MSci Immunology"                           = "#E7298A",
  "MSci Pharmacology"                         = "#66A61E",
  "BSc (Hons) Immunology and Microbiology"    = "#E6AB02"
)

# Year of study is ORDINAL (Year 1 < Year 2 < Year 3 < Year 4), unlike
# programme, which is just categorical — so this uses a sequential ramp
# (light to dark) rather than qualitative colours like PROGRAMME_COLOURS.
# Reader intuition: darker = further into the degree.
YEAR_COLOURS <- c(
  "Year 1" = "#C3CA08",
  "Year 2" = "#9BC43C",
  "Year 3" = "#537B2F",
  "Year 4" = "#2D5128"
)
theme_sos <- function() {
  theme_minimal(base_family = "sans") +
    theme(
      panel.grid = element_blank(),
      axis.text = element_text(size = 9, colour = "#1C2A2E"),
      axis.title.x = element_text(size = 9, colour = "#1C2A2E", margin = margin(t = 8)),   # bigger + extra top margin so it doesn't sit tight against the week-number tick labels
      axis.title.y = element_text(size = 9, colour = "#1C2A2E", margin = margin(r = 8)),   # bigger + extra right margin, same reasoning on the y side
      plot.title = element_text(size = 14, face = "bold", colour = "#1C4A47"),
      plot.subtitle = element_text(size = 9, colour = "#6B7472"),
      strip.text = element_text(size = 9, face = "bold", colour = "#1C4A47"),
      legend.title = element_text(size = 8),
      legend.text = element_text(size = 8)
    )
}
# academic_week reference: 1-13 = Semester 1, 14-27 = Semester 2 (wk 14 = Sem2 wk1)
sem2_start <- 14
