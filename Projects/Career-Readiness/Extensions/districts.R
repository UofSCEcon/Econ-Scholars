# Open Career-Readiness.Rproj and click Source. This example uses only base R.
# First run the example as written. Then save a copy and change one setting.
study_year <- "2025-26"
pathway <- "overall_readiness"  # Try "cte_readiness" or "wbl_readiness".

# Keep one year at a time. District names can change between years.
schools <- read.csv("DataSnapshot/career_readiness_master.csv",
                    colClasses = c(school_id = "character", nces_school_id = "character"))
stopifnot(study_year %in% schools$academic_year, pathway %in% names(schools))
current <- schools[schools$academic_year == study_year, ]
stopifnot(!anyDuplicated(current$school_id))

# For each district label, compare the highest and lowest reported school rates.
# A district with one reported rate has no within-district comparison.
rates <- current[[pathway]]
reported <- !is.na(rates) & !is.na(current$district_name) & nzchar(current$district_name)
by_district <- split(rates[reported], current$district_name[reported])
spread <- function(x) {
  if (length(x) < 2) return(NA_real_)
  max(x) - min(x)
}
districts <- data.frame(
  district = names(by_district),
  schools = lengths(by_district),
  range_pp = vapply(by_district, spread, numeric(1)),
  row.names = NULL
)

comparable <- districts[districts$schools >= 2, ]
cat(study_year, pathway, "\n")
cat(sum(reported), "schools with reported rates in", nrow(districts), "district groups\n")
cat(nrow(comparable), "groups with at least two rates\n")
if (nrow(comparable)) {
  cat("Mean range across those groups:", round(mean(comparable$range_pp), 2), "percentage points\n")
  print(head(comparable), row.names = FALSE)
}
# Inspect 'districts' in RStudio. How does the range vary with the number of schools?
