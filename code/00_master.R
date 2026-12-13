# =============================================================================
# 00_master.R
# Replication of Miguel, Satyanath & Sergenti (2004, JPE):
# "Economic Shocks and Civil Conflict: An Instrumental Variables Approach"
#
# Runs the whole analysis from the raw data, in order.
# How to run: open MSS_Replication.Rproj in RStudio (this sets the working
# directory to the project root), then run this script (Cmd+Shift+S / "Source").
# =============================================================================

rm(list = ls())

# --- 0. Packages --------------------------------------------------------------
pkgs <- c("haven", "AER", "sandwich", "lmtest")
missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing) > 0) install.packages(missing, repos = "https://cloud.r-project.org")
invisible(lapply(pkgs, library, character.only = TRUE))

# --- 1. Check working directory (must be the project root) -------------------
if (!file.exists("data/raw/mss_repdata.dta")) {
  stop("Working directory is not the project root. Open MSS_Replication.Rproj ",
       "in RStudio, or setwd() to the MSS_Replication folder.")
}
dir.create("output/tables",  recursive = TRUE, showWarnings = FALSE)
dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)

# --- 2. Run all steps ---------------------------------------------------------
source("code/01_data_prep.R")      # load data, build variables
source("code/02_helpers.R")        # estimation helpers (clustered SEs, F-stats, LIML)
source("code/03_benchmark.R")      # Tables 2, 3, 4 (col. 4 & 6) of the paper
source("code/04_weak_iv.R")        # weak-instrument diagnostics
source("code/05_ciccone.R")        # Ciccone (2011) critique: rainfall levels
source("code/06_exclusion.R")      # placebo + sensitivity to exclusion violations
source("code/07_appendix_table.R") # Table A1: results reported only in the text
source("code/08_website_data.R")   # numbers for the PS4 website (website/data.js)

sink("output/sessionInfo.txt"); print(sessionInfo()); sink()
cat("\nDone. All tables in output/tables, figures in output/figures.\n")
