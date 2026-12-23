# Open the .Rproj file in this folder and source Run.R.
if (!dir.exists("DataSnapshot")) stop("Open the project file in this folder first.")
packages <- read.csv("docs/packages.csv")$package
missing_packages <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages)) {
  stop("Install missing packages in the R console with: install.packages(c(",
       paste(shQuote(missing_packages), collapse = ", "), "))")
}
master <- "data/processed/career_readiness_master.csv"
if (!file.exists(master)) {
  dir.create(dirname(master), recursive = TRUE, showWarnings = FALSE)
  stopifnot(file.copy("DataSnapshot/career_readiness_master.csv", master))
} else {
  message("Using existing ", master, ". For the original study, start from a fresh copy.")
}
source("scripts/regressions/run_regressions.R")
