# Open the .Rproj file in this folder and source Run.R.
if (!dir.exists("DataSnapshot")) stop("Open the project file in this folder first.")
packages <- read.csv("docs/packages.csv")$package
missing_packages <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages)) {
  stop("Install missing packages in the R console with: install.packages(c(",
       paste(shQuote(missing_packages), collapse = ", "), "))")
}
archive <- "DataSnapshot/public-tables.zip"
inputs <- unzip(archive, list = TRUE)$Name
if (!dir.exists("raw_data")) {
  unzip(archive)
} else {
  message("Using existing raw_data. For the original study, start from a fresh copy.")
}
missing_files <- inputs[!file.exists(inputs)]
if (length(missing_files)) stop("Incomplete raw_data. Use a fresh copy. Missing: ", paste(missing_files, collapse = ", "))
source("code/run_all.R")

# Both the pooled and common-cohort rows matter. Check each horizon separately.
local({
  headline <- function(path) {
    x <- openxlsx::read.xlsx(path, sheet = "T01 Headline", sep.names = " ")
    x[startsWith(x$Group, "SC public universities"),
      c("Group", "Cohorts", "Y1 employed", "Y5 employed", "Y10 employed",
        "Y1 TSI", "Y5 TSI", "Y10 TSI")]
  }
  actual <- headline("saved_data/sc_tsi_tables.xlsx")
  expected <- headline("Results/Tables.xlsx")
  same_counts <- isTRUE(all.equal(actual[1:5], expected[1:5], tolerance = 0))
  rates <- as.matrix(actual[6:8])
  if (nrow(expected) == 2 && same_counts && all(is.finite(rates)) &&
      all(abs(rates - as.matrix(expected[6:8])) <= 0.00001)) {
    message("Baseline check passed. All six T01 employment counts match and ",
            "the six in-state shares match within 0.001 percentage points.")
  } else {
    message("Baseline differs. Compare the SC public university rows on T01 Headline ",
            "in saved_data/sc_tsi_tables.xlsx and Results/Tables.xlsx. Check raw_data/.")
  }
})
