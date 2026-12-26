# =============================================================================
# 00_master.R — runs the full Earnings_disparities_PLFS pipeline in order.
#
# Before running: download PLFS 2022-23 and place hhv1.txt, perv1.txt,
# hhrv.txt and perrv.txt in 01_data_raw/ (see 01_data_raw/README.md).
#
# Usage: open Earnings_disparities_PLFS.Rproj in RStudio, then source("00_master.R")
# =============================================================================

library(here)

source(here("00_install_packages.R"))

scripts <- c(
  "01_clean_merge.R",   # raw PLFS files -> 02_data_clean/analysis_data.rds
  "02_descriptives.R",  # 04_output/figures/descriptives.pdf
  "03_regressions.R"    # earnings regressions -> 04_output/tables/
)

for (s in scripts) {
  message("\n>>> Running ", s)
  source(here("03_scripts", s))
}
message("\nAll scripts finished.")
