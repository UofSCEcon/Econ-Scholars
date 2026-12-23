# Open Talent-Stickiness.Rproj and click Source. Save a copy before experimenting.
# Use a two-digit field code from T10 Majors. Keep leading zeros.
major <- "52"  # Business. Try "13" for Education or "09" for Communication.
workbook <- "Results/Tables.xlsx"
if (!requireNamespace("openxlsx", quietly = TRUE)) {
  stop('Run install.packages("openxlsx") in the R console, then try again.')
}

# Compare public universities at the same horizon, five years after graduation.
fields <- openxlsx::read.xlsx(workbook, sheet = "T10 Majors", sep.names = " ")
cells <- openxlsx::read.xlsx(workbook, sheet = "E03 Major cells", sep.names = " ")
field <- subset(fields, CIP == major)
if (nrow(field) != 1 || is.na(field$`Y5 TSI`) || isTRUE(field$`Y5 small cell`)) {
  stop("Choose a CIP code with a published, non-small five-year rate in T10 Majors.")
}

# Keep the study's 50-person threshold. A suppressed rate is missing, never zero.
eligible <- subset(cells, CIP == major & `Y5 employed` >= 50 & !is.na(`Y5 TSI`))
if (nrow(eligible) == 0) stop("No institutions meet the threshold for this major.")

# T10 pools covered employment across the study's public institutions.
# That benchmark includes the school being compared and is not a simple average.
benchmark <- field$`Y5 TSI`
comparison <- data.frame(
  institution = eligible$Institution,
  employed = eligible$`Y5 employed`,
  sc_percent = round(100 * eligible$`Y5 TSI`, 1),
  gap_pp = round(100 * (eligible$`Y5 TSI` - benchmark), 1)
)
cat(field$`Major (2-digit CIP)`, " / public university benchmark:",
    round(100 * benchmark, 1), "%\n")
print(comparison, row.names = FALSE)
# Which institutions enter or leave the comparison when you change the field?
