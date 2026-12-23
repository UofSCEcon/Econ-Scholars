# =============================================================================
# run_all.R -- run the whole pipeline in order.
#
#   RStudio:  open this file and click "Source" (or press Ctrl+Shift+S)
#   Terminal: Rscript run_all.R
#
#   1. 01_prepare_data.R  reads the raw Census file, filters it, runs data checks
#   2. 02_build_tables.R  builds every TSI table into saved_data/sc_tsi_tables.xlsx
#   3. 03_make_charts.R   draws the slide charts into saved_data/charts/
#   4. 04_earnings.R      adds earnings: E sheets in the workbook, charts 09-10
#   5. 05_out_of_state.R  adds out-of-state enrollment analysis: O sheets, charts 11-13
# =============================================================================

# ---- Find this script's folder (works with Rscript, source(), or RStudio) ----
script_dir <- function() {
  for (i in rev(seq_len(sys.nframe()))) {
    f <- sys.frame(i)$ofile
    if (!is.null(f)) return(dirname(normalizePath(f)))
  }
  a <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(a)) return(dirname(normalizePath(sub("^--file=", "", a[1]))))
  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    p <- rstudioapi::getSourceEditorContext()$path
    if (nzchar(p)) return(dirname(normalizePath(p)))
  }
  getwd()
}
RUN_DIR <- script_dir()

for (step in c("01_prepare_data.R", "02_build_tables.R", "03_make_charts.R", "04_earnings.R",
              "05_out_of_state.R")) {
  message("\n=== ", step, " ===")
  source(file.path(RUN_DIR, step), local = new.env())   # each step runs in its own clean space
}
message("\nDone. Outputs are in the saved_data folder.")
