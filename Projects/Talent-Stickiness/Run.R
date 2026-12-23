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
