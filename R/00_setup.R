# =============================================================================
# 00_setup.R  —  Installs missing packages and creates output folders.
# =============================================================================
needed <- c("tidyverse", "scales", "patchwork")
missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing) > 0) {
  message("Installing: ", paste(missing, collapse = ", "))
  install.packages(missing)
}
suppressPackageStartupMessages({
  library(tidyverse)
  library(scales)
  library(patchwork)
})
dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)
dir.create("output/tables",  recursive = TRUE, showWarnings = FALSE)
