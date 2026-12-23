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

# Compare the rerun with the archived school samples and response-scale estimates.
# A planned change can legitimately produce a different result.
local({
  folder <- "outputs/regressions/fractional_logit"
  samples <- function(path) {
    x <- read.csv(file.path(path, "diagnostics.csv"))
    x[order(x$outcome, x$sample), c("outcome", "sample", "observations", "school_clusters")]
  }
  effects <- function(path) {
    x <- read.csv(file.path(path, "effects.csv"))
    x[order(x$outcome, x$sample, x$term, x$contrast),
      c("outcome", "sample", "term", "contrast", "estimate")]
  }
  expected <- effects("Results")
  actual <- effects(folder)
  same_samples <- isTRUE(all.equal(samples(folder), samples("Results"), check.attributes = FALSE))
  same_keys <- isTRUE(all.equal(actual[1:4], expected[1:4], check.attributes = FALSE))
  if (same_samples && same_keys && all(is.finite(actual$estimate)) &&
      all(abs(actual$estimate - expected$estimate) <= 0.001)) {
    message("Baseline check passed. Model sample sizes and school counts match. All ",
            nrow(expected), " estimates match within 0.001 percentage points.")
  } else {
    message("Baseline differs. Compare diagnostics.csv and effects.csv in ", folder,
            " with Results/ and check which master file you used.")
  }
})
